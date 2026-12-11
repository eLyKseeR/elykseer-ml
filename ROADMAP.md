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

## Done, not yet released

- directory listings with attributes, symlinks, empty files and directories, deletions, and one
  snapshot per backup run
- `lxr_mount`: a snapshot as a read-only file system (FUSE, Linux)
- a [Kubernetes sidecar](deploy/sidecar/README.md) that mounts a snapshot for an unprivileged
  application container

> **Note:** the meta data database still holds the encryption keys in plain text, also on the
> volume used by the sidecar. Use the sidecar with test data only until the meta data is
> encrypted. The sidecar itself runs privileged.

## In progress: encrypted meta data

Nothing in the database is readable without a private key.

- [x] OpenPGP (GnuPG) bindings in [elykseer-crypto](https://github.com/eLyKseeR/elykseer-crypto)
- [ ] build images with the new library
- [ ] key management per identity: data keys encrypted to several recipients and signed
- [ ] encrypt all meta data entries and hide their names
- [ ] private key for the sidecar from a Kubernetes Secret

Existing databases will **not** be migrated: back up again with the new version.

## Next

1. **CSI node plugin:** volumes mounted by Kubernetes, so that no application pod needs a
   privileged container.
2. **Operator:** custom resources for repositories, snapshots and access policies, and dynamic
   provisioning.

Starting backups from Kubernetes is not planned.

## Later, not scheduled

- faster updates of large directories in the meta data database
- network access over NFS or WebDAV, and writing through a mount
  ([evaluation](doc/12_Serving_the_AssemblyCache.md))
- AssemblyCache in GPU memory ([design study](doc/10_GPU_AssemblyCache.md))

## Contributing

Ideas and help are welcome: open an issue, and see [CONTRIBUTING](CONTRIBUTING.md).
