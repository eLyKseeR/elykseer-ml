package main

import (
	"context"
	"fmt"
	"path/filepath"
	"strings"

	"github.com/container-storage-interface/spec/lib/go/csi"
	"google.golang.org/grpc/codes"
	"google.golang.org/grpc/status"
)

// Dynamic provisioning: a volume is a read-only view of an existing repository, so nothing is
// created. CreateVolume only checks the parameters of the StorageClass and returns the volume
// context that a static volume would have (repositoryRef, snapshot, subPath). Who may mount it is
// decided by the policies at publish time, in the namespace of the pod.

type controller struct {
	csi.UnimplementedIdentityServer
	csi.UnimplementedControllerServer
	api     kubeAPI
	version string
}

func (c *controller) GetPluginInfo(context.Context, *csi.GetPluginInfoRequest) (*csi.GetPluginInfoResponse, error) {
	return &csi.GetPluginInfoResponse{Name: driverName, VendorVersion: c.version}, nil
}

func (c *controller) GetPluginCapabilities(context.Context, *csi.GetPluginCapabilitiesRequest) (*csi.GetPluginCapabilitiesResponse, error) {
	return &csi.GetPluginCapabilitiesResponse{Capabilities: []*csi.PluginCapability{{
		Type: &csi.PluginCapability_Service_{Service: &csi.PluginCapability_Service{Type: csi.PluginCapability_Service_CONTROLLER_SERVICE}}}}}, nil
}

func (c *controller) Probe(context.Context, *csi.ProbeRequest) (*csi.ProbeResponse, error) {
	return &csi.ProbeResponse{}, nil
}

func (c *controller) ControllerGetCapabilities(context.Context, *csi.ControllerGetCapabilitiesRequest) (*csi.ControllerGetCapabilitiesResponse, error) {
	return &csi.ControllerGetCapabilitiesResponse{Capabilities: []*csi.ControllerServiceCapability{{
		Type: &csi.ControllerServiceCapability_Rpc{Rpc: &csi.ControllerServiceCapability_RPC{Type: csi.ControllerServiceCapability_RPC_CREATE_DELETE_VOLUME}}}}}, nil
}

// readOnly: the volumes are mounted read only, by many pods
func readOnly(caps []*csi.VolumeCapability) error {
	if len(caps) == 0 {
		return fmt.Errorf("volume capabilities are missing")
	}
	for _, vc := range caps {
		if vc.GetMount() == nil {
			return fmt.Errorf("only file systems (no block volumes)")
		}
		switch vc.GetAccessMode().GetMode() {
		case csi.VolumeCapability_AccessMode_SINGLE_NODE_READER_ONLY, csi.VolumeCapability_AccessMode_MULTI_NODE_READER_ONLY:
		default:
			return fmt.Errorf("a repository is read only: use the access mode ReadOnlyMany")
		}
	}
	return nil
}

func (c *controller) CreateVolume(_ context.Context, req *csi.CreateVolumeRequest) (*csi.CreateVolumeResponse, error) {
	if req.GetName() == "" {
		return nil, status.Error(codes.InvalidArgument, "name is missing")
	}
	if err := readOnly(req.GetVolumeCapabilities()); err != nil {
		return nil, status.Error(codes.InvalidArgument, err.Error())
	}
	vc := map[string]string{}
	for k, v := range req.GetParameters() {
		switch {
		case strings.HasPrefix(k, "csi.storage.k8s.io/"): // of the provisioner
		case k == "repositoryRef" || k == "snapshot" || k == "subPath":
			if v != "" {
				vc[k] = v
			}
		default:
			return nil, status.Errorf(codes.InvalidArgument, "parameter '%s' is not known (repositoryRef, snapshot, subPath)", k)
		}
	}
	if s := vc["snapshot"]; s != "" && !reSnapshot.MatchString(s) {
		return nil, status.Error(codes.InvalidArgument, "parameter 'snapshot' is not a snapshot name")
	}
	if p := vc["subPath"]; p != "" && (!filepath.IsLocal(p) || filepath.Clean(p) != p) {
		return nil, status.Error(codes.InvalidArgument, "parameter 'subPath' must be a relative path")
	}
	if vc["repositoryRef"] == "" {
		return nil, status.Error(codes.InvalidArgument, "parameter 'repositoryRef' is missing")
	}
	if c.api == nil {
		return nil, status.Error(codes.FailedPrecondition, "no access to the Kubernetes API")
	}
	if _, err := c.api.Repository(vc["repositoryRef"]); err != nil {
		return nil, status.Errorf(codes.InvalidArgument, "repository '%s': %v", vc["repositoryRef"], err)
	}
	return &csi.CreateVolumeResponse{Volume: &csi.Volume{VolumeId: req.GetName(), VolumeContext: vc}}, nil
}

func (c *controller) DeleteVolume(context.Context, *csi.DeleteVolumeRequest) (*csi.DeleteVolumeResponse, error) {
	return &csi.DeleteVolumeResponse{}, nil // nothing was made
}

func (c *controller) ValidateVolumeCapabilities(_ context.Context, req *csi.ValidateVolumeCapabilitiesRequest) (*csi.ValidateVolumeCapabilitiesResponse, error) {
	if err := readOnly(req.GetVolumeCapabilities()); err != nil {
		return &csi.ValidateVolumeCapabilitiesResponse{Message: err.Error()}, nil
	}
	return &csi.ValidateVolumeCapabilitiesResponse{Confirmed: &csi.ValidateVolumeCapabilitiesResponse_Confirmed{
		VolumeCapabilities: req.GetVolumeCapabilities()}}, nil
}
