package main

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"log"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"syscall"
	"time"

	"github.com/container-storage-interface/spec/lib/go/csi"
	"google.golang.org/grpc/codes"
	"google.golang.org/grpc/status"
)

const driverName = "lxr.csi.elykseer.org"

type config struct {
	nodeID      string
	reposRoot   string // the meta data databases, read only
	stateRoot   string // keys of the mounts: memory
	cacheRoot   string // chunks that were fetched
	mountBin    string // lxr_mount
	gpgBin      string
	mirrorEvery time.Duration // how often the snapshots are mirrored; 0: never
	direct      bool          // volumes with the attributes of the repository in them, not under a policy
	mountWait   time.Duration
	unmountEnd  time.Duration
}

// one mount: its process and its directories
type mount struct {
	p     *proc
	state string
	cache string
}

type driver struct {
	csi.UnimplementedIdentityServer
	csi.UnimplementedNodeServer
	cfg       config
	api       kubeAPI // nil: no access to the Kubernetes API
	version   string
	start     startFunc
	run       runFunc
	isMounted func(string) (bool, error)
	unmount   func(string) error

	mu     sync.Mutex
	mounts map[string]*mount      // by target path: one volume can be on a node for several pods
	locks  map[string]*sync.Mutex // one request at a time for a target
}

func newDriver(cfg config, version string) *driver {
	return &driver{cfg: cfg, version: version, start: startProc, run: runCmd,
		isMounted: isMounted, unmount: unmount,
		mounts: map[string]*mount{}, locks: map[string]*sync.Mutex{}}
}

// lock serialises the requests of one target; the others go on
func (d *driver) lock(target string) func() {
	d.mu.Lock()
	l, ok := d.locks[target]
	if !ok {
		l = &sync.Mutex{}
		d.locks[target] = l
	}
	d.mu.Unlock()
	l.Lock()
	return l.Unlock
}

// ---- identity

func (d *driver) GetPluginInfo(context.Context, *csi.GetPluginInfoRequest) (*csi.GetPluginInfoResponse, error) {
	return &csi.GetPluginInfoResponse{Name: driverName, VendorVersion: d.version}, nil
}

func (d *driver) GetPluginCapabilities(context.Context, *csi.GetPluginCapabilitiesRequest) (*csi.GetPluginCapabilitiesResponse, error) {
	return &csi.GetPluginCapabilitiesResponse{}, nil // no controller: the volumes are static or inline
}

func (d *driver) Probe(context.Context, *csi.ProbeRequest) (*csi.ProbeResponse, error) {
	return &csi.ProbeResponse{}, nil
}

// ---- node

func (d *driver) NodeGetCapabilities(context.Context, *csi.NodeGetCapabilitiesRequest) (*csi.NodeGetCapabilitiesResponse, error) {
	return &csi.NodeGetCapabilitiesResponse{}, nil // no staging, no statistics
}

func (d *driver) NodeGetInfo(context.Context, *csi.NodeGetInfoRequest) (*csi.NodeGetInfoResponse, error) {
	return &csi.NodeGetInfoResponse{NodeId: d.cfg.nodeID}, nil
}

// id of the directories of a target: short, as the socket of gpg-agent lies in it
func dirID(target string) string {
	h := sha256.Sum256([]byte(target))
	return hex.EncodeToString(h[:8])
}

func (d *driver) NodePublishVolume(ctx context.Context, req *csi.NodePublishVolumeRequest) (*csi.NodePublishVolumeResponse, error) {
	target := filepath.Clean(req.GetTargetPath())
	if req.GetVolumeId() == "" || req.GetTargetPath() == "" {
		return nil, status.Error(codes.InvalidArgument, "volume id and target path are needed")
	}
	if req.GetVolumeCapability().GetMount() == nil {
		return nil, status.Error(codes.InvalidArgument, "only a file system can be mounted, no block device")
	}
	attr, sec := req.GetVolumeContext(), req.GetSecrets()
	if attr["repositoryRef"] != "" {
		// a repository of the cluster: the policies decide, the secret is the one of the repository
		if d.api == nil {
			return nil, status.Error(codes.FailedPrecondition, "this plugin cannot read the Kubernetes API")
		}
		var err error
		if attr, sec, err = resolveRef(d.api, attr); err != nil {
			code := codes.Internal
			if _, denied := err.(errDenied); denied {
				code = codes.PermissionDenied
			} else if strings.Contains(err.Error(), "cannot be used") {
				code = codes.InvalidArgument
			}
			log.Printf("publish %s refused: %v", req.GetTargetPath(), err)
			return nil, status.Error(code, strings.ToValidUTF8(err.Error(), "?"))
		}
	} else if !d.cfg.direct {
		return nil, status.Error(codes.PermissionDenied, "volumes need a 'repositoryRef' (directVolumes is off)")
	}
	spec, err := parseSpec(attr)
	if err != nil {
		return nil, status.Error(codes.InvalidArgument, err.Error())
	}
	for _, n := range []string{secretReader, secretSigner} {
		if v := sec[n]; v == "" || len(v) > secretMax {
			return nil, status.Errorf(codes.InvalidArgument, "the secret of the volume needs '%s'", n)
		}
	}
	if len(sec[secretSinks]) > secretMax {
		return nil, status.Errorf(codes.InvalidArgument, "'%s' is too large", secretSinks)
	}
	db, err := repositoryPath(d.cfg.reposRoot, spec.repository)
	if err != nil {
		return nil, status.Error(codes.NotFound, err.Error())
	}

	defer d.lock(target)()
	if m := d.mounts[target]; m != nil {
		if mounted, _ := d.isMounted(target); mounted {
			select {
			case <-m.p.done: // dead: make it again
			default:
				return &csi.NodePublishVolumeResponse{}, nil
			}
		}
		d.release(target, m)
	}
	// a mount that an earlier plugin left behind, maybe dead
	if mounted, _ := d.isMounted(target); mounted {
		if err := d.unmount(target); err != nil {
			return nil, status.Errorf(codes.Internal, "an old mount cannot be removed: %v", err)
		}
	}
	m, err := d.mountVolume(ctx, target, db, spec, sec)
	if err != nil {
		// the output of a process can be cut in the middle of a character: gRPC refuses such a text
		msg := strings.ToValidUTF8(err.Error(), "?")
		log.Printf("publish %s failed: %s", target, msg)
		return nil, status.Error(codes.Internal, msg)
	}
	d.mu.Lock()
	d.mounts[target] = m
	d.mu.Unlock()
	log.Printf("published %s (repository %s, identity %s)", target, spec.repository, spec.identity)
	return &csi.NodePublishVolumeResponse{}, nil
}

func writeSecret(path, content string) error {
	return os.WriteFile(path, []byte(content), 0o400)
}

// mountVolume puts the keys into a GnuPG home in memory and starts lxr_mount
func (d *driver) mountVolume(ctx context.Context, target, db string, s volumeSpec, sec map[string]string) (m *mount, err error) {
	id := dirID(target)
	m = &mount{state: filepath.Join(d.cfg.stateRoot, id), cache: filepath.Join(d.cfg.cacheRoot, id)}
	defer func() {
		if err != nil {
			d.release(target, m)
		}
	}()
	gnupg := filepath.Join(m.state, "gnupg")
	for _, dir := range []string{gnupg, m.cache, target} {
		if err := os.MkdirAll(dir, 0o700); err != nil {
			return m, err
		}
	}
	reader, signer := filepath.Join(m.state, secretReader), filepath.Join(m.state, secretSigner)
	if err := writeSecret(reader, sec[secretReader]); err != nil {
		return m, err
	}
	if err := writeSecret(signer, sec[secretSigner]); err != nil {
		return m, err
	}
	env := []string{"GNUPGHOME=" + gnupg}
	ictx, cancel := context.WithTimeout(ctx, 30*time.Second)
	defer cancel()
	if out, err := d.run(ictx, d.cfg.gpgBin, []string{"--batch", "--import", reader, signer}, env); err != nil {
		return m, fmt.Errorf("the keys cannot be imported: %v: %s", err, out)
	}
	args := []string{"-x", m.cache, "-d", db, "-i", s.identity, "--signer", s.signer, "--snapshot", s.snapshot}
	if s.subPath != "" {
		args = append(args, "--subpath", s.subPath)
	}
	if sec[secretSinks] != "" {
		sinks := filepath.Join(m.state, secretSinks)
		if err := writeSecret(sinks, sec[secretSinks]); err != nil {
			return m, err
		}
		args = append(args, "--sources", sinks)
	}
	args = append(args, target)
	if m.p, err = d.start(d.cfg.mountBin, args, env); err != nil {
		return m, err
	}
	deadline := time.Now().Add(d.cfg.mountWait)
	for {
		if mounted, _ := d.isMounted(target); mounted {
			return m, nil
		}
		if m.p.ended(100 * time.Millisecond) {
			return m, fmt.Errorf("lxr_mount ended: %s", m.p.out)
		}
		if time.Now().After(deadline) {
			return m, fmt.Errorf("no mount after %v: %s", d.cfg.mountWait, m.p.out)
		}
	}
}

// release ends the process and removes the keys and the chunks of a mount
func (d *driver) release(target string, m *mount) {
	if m.p != nil {
		if mounted, _ := d.isMounted(target); mounted {
			if err := d.unmount(target); err != nil {
				log.Printf("unmount %s: %v", target, err)
			}
		}
		// lxr_mount ends with its mount; if it does not, it is asked, and then made to
		if !m.p.ended(d.cfg.unmountEnd) {
			m.p.stop(syscall.SIGTERM)
			if !m.p.ended(d.cfg.unmountEnd) {
				m.p.stop(syscall.SIGKILL)
				m.p.ended(d.cfg.unmountEnd)
			}
		}
	}
	for _, dir := range []string{m.state, m.cache} {
		if dir != "" {
			_ = os.RemoveAll(dir)
		}
	}
	_ = os.Remove(target)
	d.mu.Lock()
	delete(d.mounts, target)
	d.mu.Unlock()
}

func (d *driver) NodeUnpublishVolume(_ context.Context, req *csi.NodeUnpublishVolumeRequest) (*csi.NodeUnpublishVolumeResponse, error) {
	if req.GetVolumeId() == "" || req.GetTargetPath() == "" {
		return nil, status.Error(codes.InvalidArgument, "volume id and target path are needed")
	}
	target := filepath.Clean(req.GetTargetPath())
	defer d.lock(target)()
	d.mu.Lock()
	m := d.mounts[target]
	d.mu.Unlock()
	if m == nil {
		m = &mount{} // after a restart of the plugin: there may be a mount, but no process of ours
		if mounted, _ := d.isMounted(target); mounted {
			if err := d.unmount(target); err != nil {
				return nil, status.Errorf(codes.Internal, "unmount: %v", err)
			}
		}
	}
	d.release(target, m)
	log.Printf("unpublished %s", target)
	return &csi.NodeUnpublishVolumeResponse{}, nil
}
