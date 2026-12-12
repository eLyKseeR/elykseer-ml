package main

import (
	"crypto/sha3"
	"encoding/hex"
	"fmt"
	"log"
	"net/http"
	"net/url"
	"os"
	"path/filepath"
	"sort"
	"strings"
	"time"
)

// The snapshots of a repository are git branches "snapshot/<id>/<time>" of its meta data database.
// The node plugin mirrors them as read-only LxrSnapshot objects. It reads the names of the branches
// only: no key is needed.
// shortcut: every node that sees the repository writes the objects (same content, a conflict is no
// error), and polls; a repository on a volume of one node only is mirrored by that node. Use a
// leader and a watch when the polling or the writes of many nodes matter.

const repoLabel = "lxr.elykseer.org/repository"

// refPart: as Relfiles.ref_part: git ref names allow less than identifiers do
func refPart(id string) string {
	if id != "" && strings.IndexFunc(id, func(r rune) bool {
		return !(r >= 'a' && r <= 'z' || r >= 'A' && r <= 'Z' || r >= '0' && r <= '9' || r == '-' || r == '_')
	}) < 0 {
		return id
	}
	h := sha3.Sum256([]byte(id))
	return hex.EncodeToString(h[:])
}

// snapshotTimes: the times of the snapshots of the identity, oldest first
func snapshotTimes(db, identity string) ([]string, error) {
	prefix := "snapshot/" + refPart(identity) + "/"
	seen := map[string]bool{}
	heads := filepath.Join(db, ".git", "refs", "heads")
	_ = filepath.WalkDir(filepath.Join(heads, "snapshot"), func(p string, d os.DirEntry, err error) error {
		if err == nil && !d.IsDir() {
			rel, _ := filepath.Rel(heads, p)
			if n := filepath.ToSlash(rel); strings.HasPrefix(n, prefix) {
				seen[n[len(prefix):]] = true
			}
		}
		return nil
	})
	// after "git gc" they are in packed-refs
	if b, err := os.ReadFile(filepath.Join(db, ".git", "packed-refs")); err == nil {
		for _, line := range strings.Split(string(b), "\n") {
			if f := strings.Fields(line); len(f) == 2 && strings.HasPrefix(f[1], "refs/heads/"+prefix) {
				seen[strings.TrimPrefix(f[1], "refs/heads/"+prefix)] = true
			}
		}
	}
	if _, err := os.Stat(filepath.Join(db, ".git")); err != nil {
		return nil, err
	}
	out := []string{}
	for t := range seen {
		if reSnapshot.MatchString(t) {
			out = append(out, t)
		}
	}
	sort.Strings(out)
	return out, nil
}

type snapshotObj struct {
	Metadata struct {
		Name string `json:"name"`
	} `json:"metadata"`
	Spec struct {
		Time string `json:"time"`
	} `json:"spec"`
}

func snapshotName(repo, t string) string { return repo + "-" + strings.ToLower(t) }

// syncSnapshots: makes the LxrSnapshot objects of every repository as the branches are
func (k *kube) syncSnapshots(reposRoot string) error {
	var repos struct {
		Items []repositoryObj `json:"items"`
	}
	if err := k.get(apiGroup+"/lxrrepositories", &repos); err != nil {
		return err
	}
	var firstErr error
	for _, r := range repos.Items {
		name := r.Metadata.Name
		db, err := repositoryPath(reposRoot, r.Spec.Path)
		if err != nil || !reName.MatchString(name) {
			continue
		}
		times, err := snapshotTimes(db, r.Spec.Identity)
		if err != nil {
			continue // the database is not on this node
		}
		var have struct {
			Items []snapshotObj `json:"items"`
		}
		if err := k.get(apiGroup+"/lxrsnapshots?labelSelector="+url.QueryEscape(repoLabel+"="+name), &have); err != nil {
			firstErr = err
			continue
		}
		want := map[string]string{}
		for _, t := range times {
			want[snapshotName(name, t)] = t
		}
		for _, h := range have.Items {
			if _, ok := want[h.Metadata.Name]; ok {
				delete(want, h.Metadata.Name)
			} else if err := k.send(http.MethodDelete, apiGroup+"/lxrsnapshots/"+url.PathEscape(h.Metadata.Name), nil, nil); err != nil {
				firstErr = err
			}
		}
		for n, t := range want {
			obj := map[string]any{
				"apiVersion": "lxr.elykseer.org/v1alpha1", "kind": "LxrSnapshot",
				"metadata": map[string]any{
					"name": n, "labels": map[string]string{repoLabel: name},
					// the snapshots go with their repository
					"ownerReferences": []map[string]any{{"apiVersion": "lxr.elykseer.org/v1alpha1", "kind": "LxrRepository", "name": name, "uid": r.Metadata.UID}},
				},
				"spec": map[string]any{"repository": name, "time": t},
			}
			if err := k.send(http.MethodPost, apiGroup+"/lxrsnapshots", obj, nil); err != nil && !strings.HasPrefix(err.Error(), "409") {
				firstErr = fmt.Errorf("snapshot %s: %w", n, err)
			}
		}
	}
	return firstErr
}

func (k *kube) mirrorSnapshots(reposRoot string, every time.Duration) {
	for {
		if err := k.syncSnapshots(reposRoot); err != nil {
			log.Printf("mirroring the snapshots: %v", err)
		}
		time.Sleep(every)
	}
}
