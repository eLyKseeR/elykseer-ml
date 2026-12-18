package main

import (
	"fmt"
	"path"
	"path/filepath"
	"strings"
)

// the objects of group lxr.elykseer.org/v1alpha1 that the plugin reads (cluster scoped)

type repositoryObj struct {
	Metadata struct {
		Name string `json:"name"`
		UID  string `json:"uid"`
	} `json:"metadata"`
	Spec struct {
		Path      string `json:"path"` // the database, below the repositories of the plugin
		Identity  string `json:"identity"`
		Signer    string `json:"signer"`
		SecretRef struct {
			Name string `json:"name"` // in the namespace of the plugin
		} `json:"secretRef"`
	} `json:"spec"`
}

type policyObj struct {
	Metadata struct {
		Name string `json:"name"`
	} `json:"metadata"`
	Spec struct {
		Repository string   `json:"repository"`
		Namespaces []string `json:"namespaces"` // "*": all
		Snapshots  []string `json:"snapshots"`  // patterns, "*" is the only wildcard; none: all
		SubPaths   []string `json:"subPaths"`   // prefixes; none: the whole repository
	} `json:"spec"`
}

// allowed: the default is no. A valid policy of the repository has to name the namespace and to
// cover the snapshot and the sub path. The same rules are proven in theories/Policy.v; the test
// vectors csi/testdata/policy_vectors.json are generated from there (dune test, test/policyvectors.ml).
func allowed(policies []policyObj, repository, namespace, snapshot, subPath string) bool {
	sub := filepath.Clean("/" + subPath)[1:] // "" for the whole repository
	for _, p := range policies {
		if p.Spec.Repository != repository || !validPolicy(p) {
			continue
		}
		if contains(p.Spec.Namespaces, namespace) && snapshotOK(p.Spec.Snapshots, snapshot) && subPathOK(p.Spec.SubPaths, sub) {
			return true
		}
	}
	return false
}

// validPolicy: a pattern with '?', '[' or '\\' is refused as a whole, as the wildcards beyond '*'
// are not part of the contract
func validPolicy(p policyObj) bool {
	for _, g := range p.Spec.Snapshots {
		if strings.ContainsAny(g, "?[\\") {
			return false
		}
	}
	return true
}

func contains(l []string, ns string) bool {
	for _, n := range l {
		if n == ns || n == "*" {
			return true
		}
	}
	return false
}

func snapshotOK(globs []string, snapshot string) bool {
	if len(globs) == 0 {
		return true
	}
	for _, g := range globs {
		if ok, err := path.Match(g, snapshot); err == nil && ok {
			return true
		}
	}
	return false
}

// subPathOK: sub (cleaned, no ..) is a prefix directory of an allowed one, or the same
func subPathOK(prefixes []string, sub string) bool {
	if len(prefixes) == 0 {
		return true
	}
	for _, p := range prefixes {
		p = filepath.Clean("/" + p)[1:]
		if p == "" || sub == p || (len(sub) > len(p) && sub[:len(p)] == p && sub[len(p)] == '/') {
			return true
		}
	}
	return false
}

// kubeAPI is what the plugin needs of the Kubernetes API
type kubeAPI interface {
	Repository(name string) (repositoryObj, error)
	Policies() ([]policyObj, error)
	Secret(name string) (map[string]string, error) // in the namespace of the plugin
}

const podNamespaceKey = "csi.storage.k8s.io/pod.namespace"

// resolveRef turns the attributes of a volume that names a repository into the direct form,
// checks the policies, and fetches the secret
func resolveRef(api kubeAPI, attr map[string]string) (map[string]string, map[string]string, error) {
	for _, k := range []string{"repository", "identity", "signer"} {
		if attr[k] != "" {
			return nil, nil, fmt.Errorf("attribute '%s' cannot be used with 'repositoryRef'", k)
		}
	}
	name, ns := attr["repositoryRef"], attr[podNamespaceKey]
	repo, err := api.Repository(name)
	if err != nil {
		return nil, nil, fmt.Errorf("repository '%s': %v", name, err)
	}
	policies, err := api.Policies()
	if err != nil {
		return nil, nil, fmt.Errorf("the policies cannot be read: %v", err)
	}
	snapshot := attr["snapshot"]
	if snapshot == "" {
		snapshot = "latest"
	}
	if ns == "" || !allowed(policies, name, ns, snapshot, attr["subPath"]) {
		msg := fmt.Sprintf("no policy allows namespace '%s' to mount repository '%s' (snapshot '%s', sub path '%s')", ns, name, snapshot, attr["subPath"])
		for _, p := range policies {
			if p.Spec.Repository == name && !validPolicy(p) {
				msg += fmt.Sprintf("; policy '%s' is ignored: snapshots allow only '*' as wildcard", p.Metadata.Name)
			}
		}
		return nil, nil, errDenied{msg}
	}
	sec, err := api.Secret(repo.Spec.SecretRef.Name)
	if err != nil {
		return nil, nil, fmt.Errorf("secret of repository '%s': %v", name, err)
	}
	direct := map[string]string{"repository": repo.Spec.Path, "identity": repo.Spec.Identity, "signer": repo.Spec.Signer,
		"snapshot": snapshot, "subPath": attr["subPath"]}
	return direct, sec, nil
}

// errDenied is a refusal by a policy, not a failure
type errDenied struct{ msg string }

func (e errDenied) Error() string { return e.msg }
