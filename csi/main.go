// lxr-csi-driver: the node plugin of the Container Storage Interface for eLyKseeR.
// It mounts a snapshot of a backup (lxr_mount) where the kubelet asks for a volume.
// shortcut: the mount processes are children of this process, so a restart of the
// plugin ends the mounts of its pods; per-volume mount pods would not (see PLAN, M5).
package main

import (
	"flag"
	"log"
	"net"
	"net/url"
	"os"
	"os/signal"
	"syscall"
	"time"

	"github.com/container-storage-interface/spec/lib/go/csi"
	"google.golang.org/grpc"
)

var version = "dev"

func main() {
	host, _ := os.Hostname()
	var cfg config
	endpoint := flag.String("endpoint", "unix:///csi/csi.sock", "where the kubelet finds the plugin")
	flag.StringVar(&cfg.nodeID, "node-id", host, "the name of this node")
	flag.StringVar(&cfg.reposRoot, "repos-root", "/repos", "the directory with the meta data databases (read only)")
	flag.StringVar(&cfg.stateRoot, "state-root", "/run/lxr", "keys of the mounts: this should be memory")
	flag.StringVar(&cfg.cacheRoot, "cache-root", "/var/cache/lxr", "fetched chunks")
	flag.StringVar(&cfg.mountBin, "lxr-mount", "/usr/local/bin/lxr_mount", "the program that mounts")
	flag.StringVar(&cfg.gpgBin, "gpg", "gpg", "the GnuPG program")
	flag.DurationVar(&cfg.mountWait, "mount-wait", 60*time.Second, "how long a mount may take")
	flag.BoolVar(&cfg.direct, "direct-volumes", true, "volumes may carry the attributes of the repository themselves (they are not under a policy)")
	flag.DurationVar(&cfg.mirrorEvery, "mirror-snapshots", 30*time.Second, "how often the snapshots of the repositories are mirrored as LxrSnapshot objects (0: never)")
	asController := flag.Bool("controller", false, "runs the controller service (dynamic provisioning) instead of the node service")
	showVersion := flag.Bool("version", false, "prints the version")
	flag.Parse()
	cfg.unmountEnd = 10 * time.Second
	if *showVersion {
		println(version)
		return
	}

	u, err := url.Parse(*endpoint)
	if err != nil || u.Scheme != "unix" {
		log.Fatalf("endpoint '%s': only unix:// is possible", *endpoint)
	}
	_ = os.Remove(u.Path) // of an earlier run
	l, err := net.Listen("unix", u.Path)
	if err != nil {
		log.Fatal(err)
	}
	d := newDriver(cfg, version)
	if k, err := inCluster(); err == nil {
		d.api = k
		if cfg.mirrorEvery > 0 && !*asController {
			go k.mirrorSnapshots(cfg.reposRoot, cfg.mirrorEvery)
		}
	} else {
		log.Printf("no access to the Kubernetes API (%v): volumes cannot name a repository", err)
	}
	srv := grpc.NewServer()
	if *asController {
		c := &controller{api: d.api, version: version}
		csi.RegisterIdentityServer(srv, c)
		csi.RegisterControllerServer(srv, c)
	} else {
		csi.RegisterIdentityServer(srv, d)
		csi.RegisterNodeServer(srv, d)
	}

	sig := make(chan os.Signal, 1)
	signal.Notify(sig, syscall.SIGTERM, syscall.SIGINT)
	go func() { <-sig; srv.GracefulStop() }()
	log.Printf("%s %s on %s, node %s", driverName, version, *endpoint, cfg.nodeID)
	if err := srv.Serve(l); err != nil {
		log.Fatal(err)
	}
}
