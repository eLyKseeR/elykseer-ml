package main

import (
	"context"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"syscall"
	"testing"
	"time"
	"unicode/utf8"

	"github.com/container-storage-interface/spec/lib/go/csi"
	"google.golang.org/grpc/codes"
	"google.golang.org/grpc/status"
)

const fpr = "0123456789ABCDEF0123456789ABCDEF01234567"

// fake: the mount table, the processes and the commands
type fake struct {
	mu         sync.Mutex
	mounted    map[string]bool
	started    [][]string
	envs       [][]string
	ran        [][]string
	procs      []*proc
	garbage    string
	exitAtOnce bool // lxr_mount ends before it mounts
	unmounts   []string
	signals    []syscall.Signal
	ignoreTerm bool // ends only on SIGKILL
}

func (f *fake) isMounted(t string) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	return f.mounted[t], nil
}
func (f *fake) unmount(t string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.unmounts = append(f.unmounts, t)
	delete(f.mounted, t)
	return nil
}
func (f *fake) run(_ context.Context, name string, args, env []string) ([]byte, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.ran = append(f.ran, append([]string{name}, args...))
	f.envs = append(f.envs, env)
	return nil, nil
}
func (f *fake) start(name string, args, env []string) (*proc, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.started = append(f.started, append([]string{name}, args...))
	p := &proc{done: make(chan struct{}), out: &tail{}}
	p.stop = func(s syscall.Signal) {
		f.mu.Lock()
		f.signals = append(f.signals, s)
		f.mu.Unlock()
		if s == syscall.SIGKILL || !f.ignoreTerm {
			select {
			case <-p.done:
			default:
				close(p.done)
			}
		}
	}
	f.procs = append(f.procs, p)
	if f.exitAtOnce {
		p.out.Write([]byte("lxr_mount: no keyring" + f.garbage))
		close(p.done)
		return p, nil
	}
	f.mounted[args[len(args)-1]] = true // the last argument is the mount point
	return p, nil
}

func setup(t *testing.T) (*driver, *fake, string) {
	root, err := filepath.EvalSymlinks(t.TempDir()) // /var is a link on macOS
	if err != nil {
		t.Fatal(err)
	}
	if err := os.MkdirAll(filepath.Join(root, "repos", "r1", "db"), 0o755); err != nil {
		t.Fatal(err)
	}
	f := &fake{mounted: map[string]bool{}}
	d := newDriver(config{nodeID: "n1", reposRoot: filepath.Join(root, "repos"),
		stateRoot: filepath.Join(root, "state"), cacheRoot: filepath.Join(root, "cache"),
		mountBin: "lxr_mount", gpgBin: "gpg", direct: true, mountWait: 2 * time.Second, unmountEnd: 50 * time.Millisecond}, "test")
	d.start, d.run, d.isMounted, d.unmount = f.start, f.run, f.isMounted, f.unmount
	return d, f, root
}

func publishReq(root string, ctxOverride map[string]string, sec map[string]string) *csi.NodePublishVolumeRequest {
	c := map[string]string{"repository": "r1/db", "identity": "me", "signer": fpr}
	for k, v := range ctxOverride {
		c[k] = v
	}
	if sec == nil {
		sec = map[string]string{secretReader: "PRIVATE", secretSigner: "PUBLIC", secretSinks: "{}"}
	}
	return &csi.NodePublishVolumeRequest{
		VolumeId: "v1", TargetPath: filepath.Join(root, "pods", "a", "mount"),
		VolumeCapability: &csi.VolumeCapability{AccessType: &csi.VolumeCapability_Mount{Mount: &csi.VolumeCapability_MountVolume{}}},
		VolumeContext:    c, Secrets: sec,
	}
}

func code(err error) codes.Code { return status.Code(err) }

func TestParseSpec(t *testing.T) {
	ok := map[string]string{"repository": "r1/db", "identity": "me", "signer": fpr}
	s, err := parseSpec(ok)
	if err != nil || s.snapshot != "latest" {
		t.Fatalf("valid: %v %v", s, err)
	}
	bad := map[string]map[string]string{
		"no repository":    {"repository": ""},
		"outside":          {"repository": "../x"},
		"absolute":         {"repository": "/etc"},
		"dots inside":      {"repository": "a/../../x"},
		"no identity":      {"identity": ""},
		"identity with /":  {"identity": "a/b"},
		"short signer":     {"signer": "abcd"},
		"signer not hex":   {"signer": strings.Repeat("z", 40)},
		"snapshot with /":  {"snapshot": "a/b"},
		"subPath outside":  {"subPath": "../x"},
		"subPath absolute": {"subPath": "/x"},
	}
	for name, o := range bad {
		a := map[string]string{}
		for k, v := range ok {
			a[k] = v
		}
		for k, v := range o {
			a[k] = v
		}
		if _, err := parseSpec(a); err == nil {
			t.Errorf("%s: accepted", name)
		}
	}
}

func TestRepositoryPath(t *testing.T) {
	root := t.TempDir()
	os.MkdirAll(filepath.Join(root, "in", "db"), 0o755)
	os.MkdirAll(filepath.Join(t.TempDir()), 0o755)
	outside := t.TempDir()
	os.Symlink(outside, filepath.Join(root, "link"))
	if _, err := repositoryPath(root, "in/db"); err != nil {
		t.Errorf("valid: %v", err)
	}
	if _, err := repositoryPath(root, "link"); err == nil {
		t.Error("a link out of the root was accepted")
	}
	if _, err := repositoryPath(root, "none"); err == nil {
		t.Error("a missing directory was accepted")
	}
}

func TestMountedIn(t *testing.T) {
	info := "36 25 0:32 / /var/lib/kubelet/pods/a b/mount rw - fuse.lxr lxr rw\n" +
		"37 25 0:33 / /other rw - tmpfs tmpfs rw\n"
	info = strings.Replace(info, "a b", `a\040b`, 1)
	if !mountedIn(info, "/var/lib/kubelet/pods/a b/mount") {
		t.Error("escaped space not found")
	}
	if mountedIn(info, "/var/lib/kubelet") || mountedIn(info, "/nope") {
		t.Error("a parent or another path was found")
	}
}

func TestPublishUnpublish(t *testing.T) {
	d, f, root := setup(t)
	req := publishReq(root, map[string]string{"snapshot": "2026-12-01", "subPath": "src"}, nil)
	if _, err := d.NodePublishVolume(context.Background(), req); err != nil {
		t.Fatal(err)
	}
	target := req.TargetPath
	if len(f.started) != 1 {
		t.Fatalf("started %d", len(f.started))
	}
	a := strings.Join(f.started[0], " ")
	for _, want := range []string{"-d " + filepath.Join(d.cfg.reposRoot, "r1/db"), "-i me", "--signer " + fpr,
		"--snapshot 2026-12-01", "--subpath src", "--sources " + filepath.Join(d.cfg.stateRoot, dirID(target), "sinks.json")} {
		if !strings.Contains(a, want) {
			t.Errorf("no '%s' in: %s", want, a)
		}
	}
	if !strings.HasSuffix(a, " "+target) {
		t.Errorf("the mount point is not last: %s", a)
	}
	// the keys: a file for the owner only, in the state of the mount; gpg gets its own home
	kf := filepath.Join(d.cfg.stateRoot, dirID(target), secretReader)
	st, err := os.Stat(kf)
	if err != nil || st.Mode().Perm() != 0o400 {
		t.Errorf("key file: %v %v", st, err)
	}
	if len(f.ran) != 1 || !strings.Contains(strings.Join(f.ran[0], " "), "--import "+kf) {
		t.Errorf("gpg: %v", f.ran)
	}
	if !strings.HasPrefix(f.envs[0][0], "GNUPGHOME="+d.cfg.stateRoot) {
		t.Errorf("GNUPGHOME not in the state: %v", f.envs[0])
	}
	// again: nothing new
	if _, err := d.NodePublishVolume(context.Background(), req); err != nil || len(f.started) != 1 {
		t.Errorf("second publish: %v, started %d", err, len(f.started))
	}
	// the same volume for another pod: a mount of its own
	req2 := publishReq(root, nil, nil)
	req2.TargetPath = filepath.Join(root, "pods", "b", "mount")
	if _, err := d.NodePublishVolume(context.Background(), req2); err != nil || len(f.started) != 2 {
		t.Errorf("other target: %v, started %d", err, len(f.started))
	}
	// unpublish: unmounted, the keys are gone
	if _, err := d.NodeUnpublishVolume(context.Background(), &csi.NodeUnpublishVolumeRequest{VolumeId: "v1", TargetPath: target}); err != nil {
		t.Fatal(err)
	}
	if len(f.unmounts) != 1 || f.unmounts[0] != target {
		t.Errorf("unmounts %v", f.unmounts)
	}
	if _, err := os.Stat(filepath.Join(d.cfg.stateRoot, dirID(target))); !os.IsNotExist(err) {
		t.Error("the keys stay after unpublish")
	}
	if _, err := os.Stat(filepath.Join(d.cfg.cacheRoot, dirID(target))); !os.IsNotExist(err) {
		t.Error("the chunks stay after unpublish")
	}
	if _, err := os.Stat(filepath.Join(d.cfg.stateRoot, dirID(req2.TargetPath))); err != nil {
		t.Error("the keys of the other mount are gone")
	}
	// twice is fine
	if _, err := d.NodeUnpublishVolume(context.Background(), &csi.NodeUnpublishVolumeRequest{VolumeId: "v1", TargetPath: target}); err != nil {
		t.Errorf("second unpublish: %v", err)
	}
}

func TestNoSinks(t *testing.T) {
	d, f, root := setup(t)
	req := publishReq(root, nil, map[string]string{secretReader: "P", secretSigner: "S"})
	if _, err := d.NodePublishVolume(context.Background(), req); err != nil {
		t.Fatal(err)
	}
	if strings.Contains(strings.Join(f.started[0], " "), "--sources") {
		t.Error("--sources without sinks")
	}
}

func TestPublishRefused(t *testing.T) {
	d, f, root := setup(t)
	cases := map[string]struct {
		req  *csi.NodePublishVolumeRequest
		want codes.Code
	}{
		"no reader key": {publishReq(root, nil, map[string]string{secretSigner: "S"}), codes.InvalidArgument},
		"no signer key": {publishReq(root, nil, map[string]string{secretReader: "P"}), codes.InvalidArgument},
		"bad attribute": {publishReq(root, map[string]string{"repository": "../x"}, nil), codes.InvalidArgument},
		"no repository": {publishReq(root, map[string]string{"repository": "none"}, nil), codes.NotFound},
	}
	blk := publishReq(root, nil, nil)
	blk.VolumeCapability = &csi.VolumeCapability{AccessType: &csi.VolumeCapability_Block{Block: &csi.VolumeCapability_BlockVolume{}}}
	cases["block"] = struct {
		req  *csi.NodePublishVolumeRequest
		want codes.Code
	}{blk, codes.InvalidArgument}
	for name, c := range cases {
		if _, err := d.NodePublishVolume(context.Background(), c.req); code(err) != c.want {
			t.Errorf("%s: %v", name, err)
		}
	}
	if len(f.started) != 0 {
		t.Error("a mount was started")
	}
}

func TestMountEndsAtOnce(t *testing.T) {
	d, f, root := setup(t)
	f.exitAtOnce = true
	req := publishReq(root, nil, nil)
	_, err := d.NodePublishVolume(context.Background(), req)
	if code(err) != codes.Internal || !strings.Contains(err.Error(), "no keyring") {
		t.Fatalf("%v", err)
	}
	for _, dir := range []string{d.cfg.stateRoot, d.cfg.cacheRoot} {
		if e, _ := os.ReadDir(dir); len(e) != 0 {
			t.Errorf("%s is not empty after the failure", dir)
		}
	}
}

func TestErrorTextIsUTF8(t *testing.T) {
	d, f, root := setup(t)
	f.exitAtOnce = true
	f.garbage = "\xe2\x82" // half of a euro sign
	_, err := d.NodePublishVolume(context.Background(), publishReq(root, nil, nil))
	if err == nil || !utf8.ValidString(status.Convert(err).Message()) {
		t.Fatalf("not valid UTF-8: %q", err)
	}
}

func TestUnpublishKillsAStuckMount(t *testing.T) {
	d, f, root := setup(t)
	f.ignoreTerm = true
	req := publishReq(root, nil, nil)
	if _, err := d.NodePublishVolume(context.Background(), req); err != nil {
		t.Fatal(err)
	}
	if _, err := d.NodeUnpublishVolume(context.Background(), &csi.NodeUnpublishVolumeRequest{VolumeId: "v1", TargetPath: req.TargetPath}); err != nil {
		t.Fatal(err)
	}
	if len(f.signals) != 2 || f.signals[0] != syscall.SIGTERM || f.signals[1] != syscall.SIGKILL {
		t.Errorf("signals %v", f.signals)
	}
}

func TestUnpublishAfterRestart(t *testing.T) {
	d, f, root := setup(t)
	target := filepath.Join(root, "pods", "old", "mount")
	f.mounted[target] = true // a mount of the plugin before, no process of ours
	if _, err := d.NodeUnpublishVolume(context.Background(), &csi.NodeUnpublishVolumeRequest{VolumeId: "v", TargetPath: target}); err != nil {
		t.Fatal(err)
	}
	if len(f.unmounts) != 1 {
		t.Errorf("unmounts %v", f.unmounts)
	}
}

func TestInfo(t *testing.T) {
	d, _, _ := setup(t)
	i, _ := d.GetPluginInfo(context.Background(), nil)
	n, _ := d.NodeGetInfo(context.Background(), nil)
	if i.Name != driverName || n.NodeId != "n1" {
		t.Errorf("%v %v", i, n)
	}
}
