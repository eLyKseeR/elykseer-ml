package main

import (
	"context"
	"testing"

	"github.com/container-storage-interface/spec/lib/go/csi"
	"google.golang.org/grpc/codes"
	"google.golang.org/grpc/status"
)

func capOf(m csi.VolumeCapability_AccessMode_Mode) []*csi.VolumeCapability {
	return []*csi.VolumeCapability{{
		AccessType: &csi.VolumeCapability_Mount{Mount: &csi.VolumeCapability_MountVolume{}},
		AccessMode: &csi.VolumeCapability_AccessMode{Mode: m}}}
}

func TestCreateVolume(t *testing.T) {
	f := newFake()
	c := &controller{api: f}
	ro := capOf(csi.VolumeCapability_AccessMode_MULTI_NODE_READER_ONLY)
	ok, err := c.CreateVolume(context.Background(), &csi.CreateVolumeRequest{Name: "pvc-1", VolumeCapabilities: ro,
		Parameters: map[string]string{"repositoryRef": "r", "subPath": "src", "csi.storage.k8s.io/pvc/name": "x"}})
	if err != nil || ok.Volume.VolumeId != "pvc-1" || ok.Volume.VolumeContext["repositoryRef"] != "r" || ok.Volume.VolumeContext["subPath"] != "src" || len(ok.Volume.VolumeContext) != 2 {
		t.Fatalf("%v %v", ok, err)
	}
	bad := []struct {
		name string
		req  *csi.CreateVolumeRequest
		code codes.Code
	}{
		{"no name", &csi.CreateVolumeRequest{VolumeCapabilities: ro, Parameters: map[string]string{"repositoryRef": "r"}}, codes.InvalidArgument},
		{"writer", &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: capOf(csi.VolumeCapability_AccessMode_MULTI_NODE_MULTI_WRITER), Parameters: map[string]string{"repositoryRef": "r"}}, codes.InvalidArgument},
		{"no capabilities", &csi.CreateVolumeRequest{Name: "n", Parameters: map[string]string{"repositoryRef": "r"}}, codes.InvalidArgument},
		{"no repository", &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: ro}, codes.InvalidArgument},
		{"unknown parameter", &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: ro, Parameters: map[string]string{"repositoryRef": "r", "path": "x"}}, codes.InvalidArgument},
		{"sub path out", &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: ro, Parameters: map[string]string{"repositoryRef": "r", "subPath": "../x"}}, codes.InvalidArgument},
		{"snapshot", &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: ro, Parameters: map[string]string{"repositoryRef": "r", "snapshot": "a b"}}, codes.InvalidArgument},
	}
	for _, b := range bad {
		if _, err := c.CreateVolume(context.Background(), b.req); status.Code(err) != b.code {
			t.Errorf("%s: %v", b.name, err)
		}
	}
	if _, err := (&controller{}).CreateVolume(context.Background(), &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: ro, Parameters: map[string]string{"repositoryRef": "r"}}); status.Code(err) != codes.FailedPrecondition {
		t.Errorf("no api: %v", err)
	}
	f.err = errDenied{"no such repository"}
	if _, err := c.CreateVolume(context.Background(), &csi.CreateVolumeRequest{Name: "n", VolumeCapabilities: ro, Parameters: map[string]string{"repositoryRef": "r"}}); status.Code(err) != codes.InvalidArgument {
		t.Errorf("unknown repository: %v", err)
	}
}
