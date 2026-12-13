package main

import (
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"strings"
)

// the attributes of a volume (volumeAttributes of a persistent volume or of an inline volume)
type volumeSpec struct {
	repository string // directory below the repositories root: the meta data database
	identity   string // the identifier of the backup (-i)
	signer     string // full fingerprint of the key that signed the keyring (public)
	snapshot   string // "latest", or the name of a snapshot
	subPath    string // mounts this directory of the snapshot only
}

var (
	reIdentity = regexp.MustCompile(`^[A-Za-z0-9._-]{1,128}$`)
	reSigner   = regexp.MustCompile(`^[0-9A-Fa-f]{40,64}$`)
	reSnapshot = regexp.MustCompile(`^[A-Za-z0-9._:-]{1,128}$`)
	// a name of Kubernetes (a DNS subdomain): it goes into the path of a request to the API
	reName = regexp.MustCompile(`^[a-z0-9]([-a-z0-9.]{0,251}[a-z0-9])?$`)
)

// the names of the files in the secret of a volume
const (
	secretReader = "reader.asc" // the private key of a reader of the keyring
	secretSigner = "signer.asc" // the public key of the signer
	secretSinks  = "sinks.json" // optional: where the chunks are
)

// secretsMax: a key or a sink list is far smaller; a secret is limited to 1 MiB by Kubernetes anyway
const secretMax = 1 << 20

// parseSpec checks the attributes: they come from the user of a volume, and the path is joined to a path of the plugin
func parseSpec(attr map[string]string) (volumeSpec, error) {
	s := volumeSpec{
		repository: attr["repository"], identity: attr["identity"], signer: attr["signer"],
		snapshot: attr["snapshot"], subPath: attr["subPath"],
	}
	if s.snapshot == "" {
		s.snapshot = "latest"
	}
	switch {
	case s.repository == "" || !filepath.IsLocal(s.repository) || filepath.Clean(s.repository) != s.repository:
		return s, fmt.Errorf("attribute 'repository' must be a relative path inside the repositories")
	case !reIdentity.MatchString(s.identity):
		return s, fmt.Errorf("attribute 'identity' is missing or has characters that are not allowed")
	case !reSigner.MatchString(s.signer):
		return s, fmt.Errorf("attribute 'signer' must be the full fingerprint of the signer of the keyring")
	case !reSnapshot.MatchString(s.snapshot):
		return s, fmt.Errorf("attribute 'snapshot' is not a snapshot name")
	case s.subPath != "" && (!filepath.IsLocal(s.subPath) || filepath.Clean(s.subPath) != s.subPath):
		return s, fmt.Errorf("attribute 'subPath' must be a relative path")
	}
	return s, nil
}

// repositoryPath: the database below root; a link must not lead out of root
func repositoryPath(root, repository string) (string, error) {
	p := filepath.Join(root, repository)
	real, err := filepath.EvalSymlinks(p)
	if err != nil {
		return "", fmt.Errorf("repository '%s' not found", repository)
	}
	realRoot, err := filepath.EvalSymlinks(root)
	if err != nil {
		return "", err
	}
	if rel, err := filepath.Rel(realRoot, real); err != nil || !filepath.IsLocal(rel) {
		return "", fmt.Errorf("repository '%s' is outside the repositories", repository)
	}
	if st, err := os.Stat(real); err != nil || !st.IsDir() {
		return "", fmt.Errorf("repository '%s' is not a directory", repository)
	}
	return real, nil
}

// mountedIn tells whether target is a mount point in the text of /proc/self/mountinfo
func mountedIn(mountinfo, target string) bool {
	for _, line := range strings.Split(mountinfo, "\n") {
		f := strings.Fields(line)
		// the fifth field is the mount point; a space is written as \040
		if len(f) > 4 && unescape(f[4]) == target {
			return true
		}
	}
	return false
}

func unescape(s string) string {
	return strings.NewReplacer(`\040`, " ", `\011`, "\t", `\012`, "\n", `\134`, `\`).Replace(s)
}

func isMounted(target string) (bool, error) {
	b, err := os.ReadFile("/proc/self/mountinfo")
	if err != nil {
		return false, err
	}
	return mountedIn(string(b), filepath.Clean(target)), nil
}
