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

## Repositories and policies: who may mount what

The volumes above carry the path, the identity and the signer themselves, and the plugin mounts
what they say. To control access from Kubernetes, the cluster admin makes two kinds of objects
(cluster scoped, group `lxr.elykseer.org/v1alpha1`), and sets `directVolumes: false` in the chart,
so that only these volumes are mounted:

```yaml
apiVersion: lxr.elykseer.org/v1alpha1
kind: LxrRepository
metadata: { name: team-data }
spec:
  path: example/db            # below the repositories of the plugin
  identity: change-me
  signer: change-me-signer
  secretRef: { name: lxr-keys-example }   # in the namespace of the plugin: reader.asc, signer.asc, sinks.json
---
apiVersion: lxr.elykseer.org/v1alpha1
kind: LxrAccessPolicy
metadata: { name: team-data-team-a }
spec:
  repository: team-data
  namespaces: [team-a]
  snapshots: ["latest", "2026-*"]   # "*" is the only wildcard; none: all
  subPaths: ["docs"]                # with everything below; none: the whole repository
```

A pod then names the repository, and has no secret (see [example-ref.yaml](example-ref.yaml)):

```yaml
  volumes:
    - name: backup
      csi:
        driver: lxr.csi.elykseer.org
        readOnly: true
        volumeAttributes: { repositoryRef: team-data, snapshot: latest, subPath: docs }
```

* **The default is no.** A pod can mount a repository only if a policy of that repository lists the
  namespace of the pod (`*` is every namespace) and covers the snapshot and the sub path. Otherwise
  the pod stays in `ContainerCreating`, and its events say `no policy allows namespace ...`.
* The namespace is the one the kubelet reports for the pod. The keys stay in the namespace of the
  plugin: the pod and its namespace never see them.
* The plugin reads the objects and the secret through the Kubernetes API (its role is in the chart:
  get and list of the two kinds, get of secrets in its own namespace). A policy applies at the next
  mount; mounts that exist stay.
* The policies are a limit of the cluster. The cryptographic separation is per identity only: whoever
  has the keys of an identity reads all of it.

## Snapshots as objects

Every backup ends with a snapshot, a git branch `snapshot/<id>/<time>` of the meta data database. The
plugin mirrors them as read-only `LxrSnapshot` objects (every 30 s, `--mirror-snapshots`; `0` switches it
off), so that `kubectl get lxrsnapshots` shows what can be mounted. The name of a snapshot is the
`snapshot` attribute of a volume (`spec.time`). The plugin reads the names of the branches only, no key.
Deleting a repository deletes its snapshot objects. Several nodes may see the same repository and write
the same objects: that is harmless, only polling is used (no watch, no leader).

```
kubectl get lxrsnapshots -l lxr.elykseer.org/repository=<name>
```

## Claims from a StorageClass

With `controller.enabled` (default) the chart also runs a controller (a Deployment with the
`csi-provisioner` sidecar). A class names the repository, and every claim of it is a volume:

```yaml
apiVersion: storage.k8s.io/v1
kind: StorageClass
metadata: { name: lxr-docs }
provisioner: lxr.csi.elykseer.org
parameters: { repositoryRef: myrepo, snapshot: latest, subPath: docs }   # snapshot, subPath: optional
---
apiVersion: v1
kind: PersistentVolumeClaim
metadata: { name: docs }
spec:
  accessModes: [ReadOnlyMany]      # the only mode: a repository is read only
  storageClassName: lxr-docs
  resources: { requests: { storage: 1Mi } }   # no meaning, but Kubernetes wants a size
```

Nothing is created and nothing is deleted: the controller only checks that the repository exists
(otherwise the claim stays `Pending`, see its events). Who may mount the volume is decided by the
policies when a pod mounts it, with the namespace of the pod, not the one of the claim.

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
backup from pods that are not privileged; with a repository and policies, it checks that one namespace
mounts, another is refused, and a sub path outside a policy is refused.
