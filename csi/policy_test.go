package main

import (
	"context"
	"encoding/base64"
	"encoding/json"
	"fmt"
	"net/http"
	"net/http/httptest"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"github.com/container-storage-interface/spec/lib/go/csi"
	"google.golang.org/grpc/codes"
)

func policy(repo string, ns, snaps, subs []string) policyObj {
	var p policyObj
	p.Spec.Repository, p.Spec.Namespaces, p.Spec.Snapshots, p.Spec.SubPaths = repo, ns, snaps, subs
	return p
}

func TestAllowed(t *testing.T) {
	ps := []policyObj{
		policy("r", []string{"team-a"}, nil, nil),
		policy("r", []string{"team-b"}, []string{"2026-*", "latest"}, []string{"docs", "data/public"}),
		policy("other", []string{"team-c"}, nil, nil),
		policy("r", []string{"*"}, []string{"public"}, []string{"pub"}),
	}
	cases := []struct {
		ns, snap, sub string
		want          bool
	}{
		{"team-a", "latest", "", true},
		{"team-a", "anything", "a/b", true},
		{"team-b", "latest", "docs", true},
		{"team-b", "2026-12-01", "docs/x/y", true},
		{"team-b", "2025-01-01", "docs", false}, // snapshot outside
		{"team-b", "latest", "", false},         // the whole repository is more than the prefixes
		{"team-b", "latest", "docsx", false},    // a prefix of the name is no parent directory
		{"team-b", "latest", "data", false},
		{"team-b", "latest", "data/public/z", true},
		{"team-b", "latest", "docs/../secret", false}, // cleaned: "secret"
		{"team-c", "latest", "", false},               // a policy of another repository
		{"nobody", "latest", "", false},
		{"nobody", "public", "pub", true}, // "*"
		{"nobody", "public", "", false},
		{"", "latest", "", false},
	}
	for _, c := range cases {
		if got := allowed(ps, "r", c.ns, c.snap, c.sub); got != c.want {
			t.Errorf("%+v: %v", c, got)
		}
	}
	if allowed(nil, "r", "team-a", "latest", "") {
		t.Error("no policy must mean no")
	}
}

type fakeAPI struct {
	repo     repositoryObj
	policies []policyObj
	secret   map[string]string
	err      error
}

func (f *fakeAPI) Repository(string) (repositoryObj, error) { return f.repo, f.err }
func (f *fakeAPI) Policies() ([]policyObj, error)           { return f.policies, f.err }
func (f *fakeAPI) Secret(string) (map[string]string, error) { return f.secret, f.err }

func newFake() *fakeAPI {
	f := &fakeAPI{secret: map[string]string{secretReader: "REPOPRIVATE", secretSigner: "REPOPUBLIC", secretSinks: "{}"}}
	f.repo.Spec.Path, f.repo.Spec.Identity, f.repo.Spec.Signer = "r1/db", "them", fpr
	f.repo.Spec.SecretRef.Name = "keys"
	f.policies = []policyObj{policy("r", []string{"team-a"}, nil, nil)}
	return f
}

func refReq(root, ns string, extra map[string]string) *csi.NodePublishVolumeRequest {
	r := publishReq(root, nil, map[string]string{secretReader: "FROMUSER", secretSigner: "FROMUSER"})
	r.VolumeContext = map[string]string{"repositoryRef": "r", podNamespaceKey: ns}
	for k, v := range extra {
		r.VolumeContext[k] = v
	}
	return r
}

func TestPublishRef(t *testing.T) {
	d, f, root := setup(t)
	d.api = newFake()
	// allowed: the repository, not the volume, says path, identity and signer; its secret is used
	req := refReq(root, "team-a", map[string]string{"snapshot": "2026-12-01", "subPath": "src"})
	if _, err := d.NodePublishVolume(context.Background(), req); err != nil {
		t.Fatal(err)
	}
	a := strings.Join(f.started[0], " ")
	for _, want := range []string{"-d " + filepath.Join(d.cfg.reposRoot, "r1/db"), "-i them", "--signer " + fpr, "--snapshot 2026-12-01", "--subpath src"} {
		if !strings.Contains(a, want) {
			t.Errorf("no '%s' in: %s", want, a)
		}
	}
	kf := filepath.Join(d.cfg.stateRoot, dirID(req.TargetPath), secretReader)
	if b, _ := readFile(kf); b != "REPOPRIVATE" {
		t.Errorf("the key is %q: the secret of the volume was used", b)
	}
	// another namespace: refused, nothing started
	n := len(f.started)
	r2 := refReq(root, "team-b", nil)
	r2.TargetPath += "2"
	if _, err := d.NodePublishVolume(context.Background(), r2); code(err) != codes.PermissionDenied {
		t.Errorf("team-b: %v", err)
	}
	// no namespace given
	if _, err := d.NodePublishVolume(context.Background(), refReq(root, "", nil)); code(err) != codes.PermissionDenied {
		t.Errorf("no namespace: %v", err)
	}
	if len(f.started) != n {
		t.Error("a mount was started after a refusal")
	}
}

func TestPublishRefRefused(t *testing.T) {
	d, _, root := setup(t)
	// no API
	if _, err := d.NodePublishVolume(context.Background(), refReq(root, "team-a", nil)); code(err) != codes.FailedPrecondition {
		t.Errorf("no api: %v", err)
	}
	d.api = newFake()
	// the attributes of a repository next to the name
	for _, k := range []string{"repository", "identity", "signer"} {
		if _, err := d.NodePublishVolume(context.Background(), refReq(root, "team-a", map[string]string{k: "x"})); code(err) != codes.InvalidArgument {
			t.Errorf("with %s: %v", k, err)
		}
	}
	// an error of the API is no permission
	bad := newFake()
	bad.err = fmt.Errorf("503")
	d.api = bad
	if _, err := d.NodePublishVolume(context.Background(), refReq(root, "team-a", nil)); code(err) != codes.Internal {
		t.Errorf("api error: %v", err)
	}
	// without direct volumes, the attributes of a repository are refused, and a repository is not
	d.api = newFake()
	d.cfg.direct = false
	if _, err := d.NodePublishVolume(context.Background(), publishReq(root, nil, nil)); code(err) != codes.PermissionDenied {
		t.Errorf("direct: %v", err)
	}
	if _, err := d.NodePublishVolume(context.Background(), refReq(root, "team-a", nil)); err != nil {
		t.Errorf("ref with direct off: %v", err)
	}
}

func TestKubeClient(t *testing.T) {
	var got []string
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		got = append(got, r.URL.EscapedPath()+" "+r.Header.Get("Authorization"))
		switch {
		case strings.HasSuffix(r.URL.Path, "/lxrrepositories/r"):
			fmt.Fprint(w, `{"metadata":{"name":"r"},"spec":{"path":"p/db","identity":"i","signer":"`+fpr+`","secretRef":{"name":"keys"}}}`)
		case strings.HasSuffix(r.URL.Path, "/lxraccesspolicies"):
			fmt.Fprint(w, `{"items":[{"spec":{"repository":"r","namespaces":["a"]}}]}`)
		case strings.HasSuffix(r.URL.Path, "/secrets/keys"):
			fmt.Fprintf(w, `{"data":{"reader.asc":"%s"}}`, base64.StdEncoding.EncodeToString([]byte("PRIV\n")))
		default:
			http.NotFound(w, r)
		}
	}))
	defer srv.Close()
	k := &kube{base: srv.URL, namespace: "lxr-system", token: func() (string, error) { return "tok", nil }, client: srv.Client()}
	r, err := k.Repository("r")
	if err != nil || r.Spec.Path != "p/db" || r.Spec.SecretRef.Name != "keys" {
		t.Fatalf("%v %v", r, err)
	}
	ps, err := k.Policies()
	if err != nil || len(ps) != 1 || ps[0].Spec.Namespaces[0] != "a" {
		t.Fatalf("%v %v", ps, err)
	}
	s, err := k.Secret("keys")
	if err != nil || s["reader.asc"] != "PRIV\n" {
		t.Fatalf("%v %v", s, err)
	}
	if _, err := k.Repository("missing"); err == nil {
		t.Error("a missing object was found")
	}
	// names that are no names never reach the server
	n := len(got)
	for _, bad := range []string{"..", "a/b", "", "A", "-x"} {
		if _, err := k.Repository(bad); err == nil {
			t.Errorf("name %q accepted", bad)
		}
		if _, err := k.Secret(bad); err == nil {
			t.Errorf("secret name %q accepted", bad)
		}
	}
	if len(got) != n {
		t.Errorf("requests for bad names: %v", got[n:])
	}
	if !strings.HasSuffix(got[0], "Bearer tok") || !strings.HasPrefix(got[0], "/apis/lxr.elykseer.org/v1alpha1/lxrrepositories/r") {
		t.Errorf("request: %s", got[0])
	}
	if !strings.Contains(strings.Join(got, "\n"), "/api/v1/namespaces/lxr-system/secrets/keys") {
		t.Errorf("the secret is read in the namespace of the plugin: %v", got)
	}
}

func readFile(p string) (string, error) { b, err := os.ReadFile(p); return string(b), err }

func TestSnapshotTimes(t *testing.T) {
	db := t.TempDir()
	mk := func(rel, body string) {
		p := filepath.Join(db, ".git", rel)
		os.MkdirAll(filepath.Dir(p), 0o755)
		os.WriteFile(p, []byte(body), 0o644)
	}
	mk("refs/heads/snapshot/id1/20260102T000000.000001Z", "x\n")
	mk("refs/heads/snapshot/id1/20260101T000000.000001Z", "x\n")
	mk("refs/heads/snapshot/other/20260103T000000.000001Z", "x\n")
	mk("refs/heads/main", "x\n")
	mk("packed-refs", "# pack-refs\nabc refs/heads/snapshot/id1/20250101T000000.000001Z\nabc refs/heads/snapshot/other/2024\n")
	got, err := snapshotTimes(db, "id1")
	if err != nil || strings.Join(got, " ") != "20250101T000000.000001Z 20260101T000000.000001Z 20260102T000000.000001Z" {
		t.Fatalf("%v %v", got, err)
	}
	if _, err := snapshotTimes(t.TempDir(), "id1"); err == nil {
		t.Error("no database is no snapshots")
	}
	if refPart("a b") == "a b" || len(refPart("a b")) != 64 || refPart("id_1-x") != "id_1-x" {
		t.Error("ref part")
	}
}

func TestSyncSnapshots(t *testing.T) {
	root := t.TempDir()
	db := filepath.Join(root, "r", "db")
	os.MkdirAll(filepath.Join(db, ".git", "refs", "heads", "snapshot", "id1"), 0o755)
	for _, n := range []string{"20260101T000000.000001Z", "20260102T000000.000001Z"} {
		os.WriteFile(filepath.Join(db, ".git", "refs", "heads", "snapshot", "id1", n), []byte("x\n"), 0o644)
	}
	var calls []string
	srv := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		calls = append(calls, r.Method+" "+r.URL.Path)
		switch {
		case r.Method == "GET" && strings.HasSuffix(r.URL.Path, "/lxrrepositories"):
			fmt.Fprint(w, `{"items":[{"metadata":{"name":"r","uid":"u"},"spec":{"path":"r/db","identity":"id1"}},{"metadata":{"name":"far","uid":"v"},"spec":{"path":"far/db","identity":"id1"}}]}`)
		case r.Method == "GET":
			fmt.Fprint(w, `{"items":[{"metadata":{"name":"r-20260101t000000.000001z"}},{"metadata":{"name":"r-gone"}}]}`)
		case r.Method == "POST":
			w.WriteHeader(201)
		default:
			w.WriteHeader(200)
		}
	}))
	defer srv.Close()
	k := &kube{base: srv.URL, namespace: "n", token: func() (string, error) { return "t", nil }, client: srv.Client()}
	if err := k.syncSnapshots(root); err != nil {
		t.Fatal(err)
	}
	all := strings.Join(calls, "\n")
	// one new, one gone; the repository that is not on this node is left alone
	if strings.Count(all, "POST") != 1 || !strings.Contains(all, "DELETE /apis/lxr.elykseer.org/v1alpha1/lxrsnapshots/r-gone") || strings.Count(all, "DELETE") != 1 || strings.Contains(all, "far") {
		t.Errorf("calls:\n%s", all)
	}
}

// the vectors are generated from theories/Policy.v (test/policyvectors.ml)
func TestAllowedVectors(t *testing.T) {
	data, err := os.ReadFile("testdata/policy_vectors.json")
	if err != nil {
		t.Fatal(err)
	}
	var v struct {
		Cases []struct {
			Policies []struct {
				Repository string   `json:"repository"`
				Namespaces []string `json:"namespaces"`
				Snapshots  []string `json:"snapshots"`
				SubPaths   []string `json:"subPaths"`
			} `json:"policies"`
			Repository, Namespace, Snapshot, SubPath string
			Allowed                                  bool `json:"allowed"`
		} `json:"cases"`
	}
	if err := json.Unmarshal(data, &v); err != nil {
		t.Fatal(err)
	}
	if len(v.Cases) < 100 {
		t.Fatalf("only %d vectors", len(v.Cases))
	}
	for i, c := range v.Cases {
		var ps []policyObj
		for _, p := range c.Policies {
			ps = append(ps, policy(p.Repository, p.Namespaces, p.Snapshots, p.SubPaths))
		}
		if got := allowed(ps, c.Repository, c.Namespace, c.Snapshot, c.SubPath); got != c.Allowed {
			t.Errorf("vector %d %+v: got %v", i, c, got)
		}
	}
}

func TestInvalidPatternIgnored(t *testing.T) {
	ps := []policyObj{policy("r", []string{"*"}, []string{"a?"}, nil)}
	if allowed(ps, "r", "x", "ab", "") {
		t.Error("a policy with '?' must grant nothing")
	}
}
