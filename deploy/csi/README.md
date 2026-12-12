# Backups as volumes: the CSI plugin

The plugin lets a pod that is **not privileged** use a backup as a read-only volume. On every
node a plugin pod mounts the snapshot with [`lxr_mount`](../../README.md#lxr_mount---mount-a-snapshot-as-a-read-only-file-system-linux)
where the kubelet asks for the volume; only the plugin is privileged. The sidecar in
[`../sidecar`](../sidecar/README.md) does the same inside the pod of the application.

## Install

Kubernetes 1.29 or later. The meta data databases must be where the plugin pod can read them:
a directory of every node (`repositories.hostPath`), or a claim that every node can mount
(`repositories.claimName`, `ReadOnlyMany`). A volume names its database as a path below it.

```
helm install lxr-csi chart -n lxr-system --create-namespace --set repositories.hostPath=/srv/lxr
```

## Use

1. Make a secret with what the plugin needs to read the backup, in the namespace of the plugin:
   `reader.asc` (the private key of a reader of the keyring, without passphrase: use a key of
   its own, not the recovery key), `signer.asc` (the public key of the signer) and `sinks.json`
   (where the chunks are, see [sinks and sources](../../doc/11_Sinks_and_Sources.md)).

   ```
   gpg --armor --export-secret-keys <reader> > reader.asc; gpg --armor --export <signer> > signer.asc
   # --armor: the secret of a CSI volume is text; a key in binary form cannot be passed
   kubectl -n lxr-system create secret generic lxr-keys-example \
     --from-file=reader.asc --from-file=signer.asc --from-file=sinks.json
   ```

2. A persistent volume and its claim, as in [example.yaml](example.yaml), or an inline volume in
   the pod, as in [example-inline.yaml](example-inline.yaml).

The attributes of a volume:

| attribute | |
|---|---|
| `repository` | the database (the `-d` of `lxr_backup`), a path below the repositories of the plugin |
| `identity` | the identifier of the backup (`-i`) |
| `signer` | the full fingerprint of the key that signed the keyring (public) |
| `snapshot` | `latest` (default), or the name of a snapshot |
| `subPath` | mounts this directory of the snapshot only |

## Behaviour

* The volume is read-only; the kernel checks the recorded owner, group and permissions of every
  file, as with the sidecar. Several pods can use one volume.
* The keys of a volume are in memory of the node (`/run/lxr` of the plugin pod) from the mount to
  the unmount, and removed then. Fetched chunks stay in an `emptyDir` of the plugin pod until the unmount.
* The secret of a **persistent volume** can be in a namespace that no application can read; the
  secret of an **inline volume** is in the namespace of its pod. Both are protected by the keys
  only: anyone who has them reads the backup.
* Missing or damaged chunks give an I/O error, never other data. The mount of a pod that is
  started again is made again.
* **Limit:** the mounts are processes of the plugin pod. If the plugin pod is restarted (an upgrade),
  the mounts of the pods on its node end: their files give errors until the pods are started
  again. One thread serves all reads of a volume.

## Test

`test/test_kind.sh` installs the chart in a [kind](https://kind.sigs.k8s.io) cluster and reads a
backup from pods that are not privileged.
