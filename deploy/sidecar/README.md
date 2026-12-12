# Mounting a backup into a pod with a sidecar

[pod.yaml](pod.yaml) runs [`lxr_mount`](../../README.md#lxr_mount---mount-a-snapshot-as-a-read-only-file-system-linux)
next to an application. The application sees the backup read-only below `/lxr/data`.

The meta data database is encrypted (see [`lxr_keyring`](../../README.md)). The sidecar gets the
private key of a reader from a Secret, and keeps it only in memory (`emptyDir` with
`medium: Memory`, used as `GNUPGHOME`).

## What you need

1. Kubernetes 1.29 or later, and permission to run a **privileged** container in the namespace.
2. A persistent volume claim `lxr-repo` with the database directory as `db` (the `-d` of
   `lxr_backup`). Copy the directory as it is, or `git clone --mirror <dbpath>/.git db/.git`; a
   plain `git clone` does not bring the snapshots. The database must have been written by a version
   with directory listings.
3. A secret with the sinks that hold the chunks (see
   [sinks and sources](../../doc/11_Sinks_and_Sources.md)):

   ```
   kubectl create secret generic lxr-sinks --from-file=sinks.json
   ```

4. A secret with the keys of the keyring: `reader.asc`, the secret key of a **dedicated reader key
   without passphrase** (one of the recipients of the keyring, not your recovery key), and
   `signer.asc`, the public key of the signer:

   ```
   gpg --armor --export-secret-keys <reader-fingerprint> > reader.asc
   gpg --armor --export <signer-fingerprint> > signer.asc
   kubectl create secret generic lxr-keys --from-file=reader.asc --from-file=signer.asc
   ```

5. In `pod.yaml`: your identifier in `LXR_ID`, the full fingerprint of the signer in `LXR_SIGNER`,
   and your application instead of `app`.

```
kubectl apply -f pod.yaml
kubectl exec lxr-sidecar-example -c app -- ls -l /lxr/data
```

## Behaviour

* The application starts after the mount is there, and the sidecar stops after the application.
* `LXR_SNAPSHOT` selects the snapshot (`latest`, or a time as in the branch
  `snapshot/<id>/<time>`). A running mount does not change when new backups are written.
* The kernel checks the recorded owner, group and permissions of every file: the application
  needs to run as a user that may read them (root may).
* A missing or damaged chunk gives an I/O error, never other data.
* If the sidecar is restarted, a file that the application had open at that time gives an error
  and has to be opened again.
* If the whole sidecar container is killed while the pod is deleted (out of memory, or it does not
  end within the grace period), the pod can stay `Terminating` with a dead mount on its node.
  `umount -l` of that mount on the node (see `grep fuse.lxr /proc/mounts`) releases it.
* One thread serves all requests. Fetched chunks stay in the `cache` volume: give it enough room
  for the chunks of the files that are read.

## Test

`test/test_kind.sh` runs this manifest in a [kind](https://kind.sigs.k8s.io) cluster.
