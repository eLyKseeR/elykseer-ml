# Roadmap

Where _eLyKseeR_ stands and what comes next. This is a plan, not a promise: order and scope may
change, and there are no dates. Released changes are in the [CHANGELOG](CHANGELOG.md).

**Goal:** mount an encrypted backup into a Kubernetes pod, with the meta data encrypted as well,
and control these volumes from Kubernetes.

## Released (0.11.0)

- backup and restore with deduplication; assemblies encrypted with AES-256-GCM, each under its
  own key ([format](doc/08_Format.md))
- chunks distributed to and fetched from several sinks (S3, WebDAV, SFTP, rclone, IMAP, file
  system), with audit and repair ([sinks and sources](doc/11_Sinks_and_Sources.md))

## Released (0.12.0)

The goal above is reached, as a first version (API group `lxr.elykseer.org/v1alpha1`):

- directory listings with attributes, symlinks, empty files and directories, deletions, and one
  snapshot per backup run
- `lxr_mount`: a snapshot as a read-only file system (FUSE, Linux)
- **encrypted meta data:** nothing in the database is readable without a private key. A keyring
  per identity (`lxr_keyring`): data keys encrypted to several recipients with OpenPGP (GnuPG) and
  signed; every entry is encrypted (AES-256-GCM) and its name hidden. Existing databases are not
  migrated: back up again
- a [Kubernetes sidecar](deploy/sidecar/README.md) that mounts a snapshot for an application
  container; the private key of a reader comes from a Secret and stays in memory. The sidecar is
  privileged
- a [CSI node plugin](deploy/csi/README.md) (Go, Helm chart): the application pod is not privileged,
  with persistent and inline volumes
- from Kubernetes: `LxrRepository` (where a backup is, and its keys), `LxrAccessPolicy` (which
  namespaces may mount which snapshots and sub paths; default deny), `LxrSnapshot` (the snapshots,
  read only), and dynamic provisioning from a `StorageClass`
- a read-only AssemblyCache for mounting and restoring (no write buffer)
- images on ghcr.io: `elykseer-ml-binaries` (the programs), `-mount`, `-csi`, and the development
  image; those on Docker Hub are outdated

Limits to know:

- the policies are a limit of the cluster; the cryptographic separation is per identity, and whoever
  has the keys of an identity reads all of it
- removing a recipient does not revoke a data key that was already seen: use a new identity and back
  up again. A rollback of the whole database is not detected
- a restart of the plugin ends the mounts of the pods of that node
- a policy applies at the next mount; mounts that exist stay

## Next

Not scheduled, in about this order:

1. check the new images and workflows on all CI systems and on amd64
2. a `status` for `LxrRepository` (database found, secret found, number and time of the snapshots)
3. mounts that survive a restart of the plugin (one mount pod per volume)
4. a volume attribute for the size of the cache (`--cache`), and eviction of the chunk cache

Starting backups from Kubernetes is not planned.

## Later, not scheduled

- faster updates of large directories in the meta data database
- network access over NFS or WebDAV, and writing through a mount
  ([evaluation](doc/12_Serving_the_AssemblyCache.md))
- AssemblyCache in GPU memory ([design study](doc/10_GPU_AssemblyCache.md))

## Contributing

Ideas and help are welcome: open an issue, and see [CONTRIBUTING](CONTRIBUTING.md).
