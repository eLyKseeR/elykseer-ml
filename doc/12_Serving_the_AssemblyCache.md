[Content](00_Content.md)

# Serving the AssemblyCache: read-only mounts and the CSI plugin

A snapshot of a backup can be mounted as a read-only file system, on a host and in Kubernetes pods.
The files are decrypted on read. Nothing is written through a mount.

How to use it: [sidecar](../deploy/sidecar/README.md), [CSI plugin](../deploy/csi/README.md).
Related: [05 AssemblyCache](05_AssemblyCache.md), [11 Sinks and sources](11_Sinks_and_Sources.md).

## Parts

```mermaid
flowchart LR
  DB[(meta data<br/>git, encrypted<br/>snapshot branches)] --> M
  SK[(sinks<br/>chunks, encrypted)] --> M
  KR[keys from a Secret<br/>in memory] --> M
  subgraph M[lxr_mount, one process per mount]
    L[listings and attributes]
    C[AssemblyCache<br/>read only]
    F[FUSE, libfuse3]
    L --> F
    C --> F
  end
  CN[CSI node plugin] --> M
  CT[CSI controller<br/>StorageClass] --> CN
  CR[LxrRepository, LxrAccessPolicy,<br/>LxrSnapshot] --> CN
  M --> APP[application pod<br/>sees the files]
```

* **Meta data.** One listing per directory and one git branch `snapshot/<id>/<time>` per backup run.
  Entries are encrypted and their names are hidden. The keys of an identity are kept in a signed keyring
  that is encrypted to several OpenPGP recipients. A reader pins the fingerprint of the signer.
* **Mount** (`bin/lxr_mount.ml`). A FUSE file system. A read maps a byte range to the blocks of the file,
  takes them from the AssemblyCache and fetches missing chunks from the sinks. The SHA3 of every block is
  checked. A failure is reported as `EIO`, never as short or wrong data. The cache is created read only.
* **Sidecar** (`deploy/sidecar/`). A privileged container that mounts a snapshot and passes the mount to
  the application container.
* **CSI plugin** (`csi/`, Helm chart in `deploy/csi/chart`). The node plugin starts one `lxr_mount` per
  volume, so application pods need no privilege. Persistent and inline volumes are supported, and a
  controller provisions volumes from a `StorageClass`. Keys are held in memory for the duration of the
  mount only.
* **Custom resources** (cluster scoped, `lxr.elykseer.org/v1alpha1`). `LxrRepository`: where a backup is
  and which Secret holds its keys. `LxrAccessPolicy`: which namespaces may mount which snapshots and sub
  paths; everything not granted is denied. `LxrSnapshot`: a read-only list of the snapshots, readable
  without a key.

## Limits

* Read only.
* The sidecar and the CSI plugin pod are privileged. Application pods are not.
* A restart of the CSI plugin ends the mounts on that node.
* A policy is read when a volume is mounted; a change does not end existing mounts.
* Each mount has its own cache. Memory per mount is the number of slots (`--cache`, default 3) times the
  size of an assembly.
* Extended attributes and hard links are not recorded.
