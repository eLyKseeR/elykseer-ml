# Examples

A walkthrough of all tools. The `sh` blocks are executed in this order by `test/test_examples.sh` (in CI: IT workflow), so they must keep working. They assume the `lxr_*` tools and `gpg` are on the `PATH` (as in the Docker image), and work in the current directory.

setup
=====

```sh
MYID=test1
ELYKSEER_db=${PWD}/elykseer.db
ELYKSEER_chunks=${PWD}/elykseer.chunks
mkdir -p ${ELYKSEER_chunks}
```

The meta data (file names, attributes, keys of the assemblies) is encrypted. Its keys are made once per identity and stored in the database, as a message that is encrypted to the keys of its readers and signed by the writer. These are GnuPG keys, named by their full fingerprint. For the examples, make three without a passphrase: one that signs, one that reads, and a recovery key, which in practice is kept offline: **without a private key of a recipient the backups cannot be read any more**.

```sh
for n in writer reader recovery; do
  gpg --batch --pinentry-mode loopback --passphrase '' --quick-gen-key $n default default never 2> /dev/null
done
fpr() { gpg --batch --with-colons --list-keys "=$1" 2> /dev/null | awk -F: '$1=="fpr"{print $10; exit}'; }
export LXR_SIGNER=$(fpr writer)
lxr_keyring init -d ${ELYKSEER_db} -i $MYID --recipient $(fpr reader) --recipient $(fpr recovery)
lxr_keyring show -d ${ELYKSEER_db} -i $MYID
```

Every tool names the signer it trusts, with the environment variable `LXR_SIGNER` or the option `--signer`, and reads the keyring with a secret key of GnuPG (`GNUPGHOME`).


lxr_backup
==========

create some test data:

```sh
dd if=/dev/urandom of=test1M bs=1M count=1 2>/dev/null
dd if=/dev/urandom of=test4M bs=1M count=4 2>/dev/null
dd if=/dev/urandom of=test8M bs=1M count=8 2>/dev/null
md5sum test1M test4M test8M > md5sums
```

back up the files, then look at the blocks of one file (CSV):

```sh
lxr_backup -v -x ${ELYKSEER_chunks} -d ${ELYKSEER_db} -n 16 -i $MYID test1M test4M test8M
lxr_relfiles -d ${ELYKSEER_db} -i $MYID test1M > relfiles.csv
```


lxr_restore
===========

```sh
mkdir -p restored
lxr_restore -v -x ${ELYKSEER_chunks} -d ${ELYKSEER_db} -o restored -i $MYID test1M test8M test4M
```

test the restored files:

```sh
(cd restored && md5sum -c ../md5sums)
```

verify all files of the identifier without keeping them (restores into a temporary directory and compares the checksums):

```sh
lxr_restore --verify -x ${ELYKSEER_chunks} -d ${ELYKSEER_db} -i $MYID
```


lxr_relfiles and lxr_relkeys
============================

the blocks of the files (CSV), and the keys of their assemblies:

```sh
lxr_relfiles -d ${ELYKSEER_db} -i $MYID test8M test4M test1M
lxr_relkeys -d ${ELYKSEER_db} -i $MYID test8M test4M test1M
```

the assembly id of the first block of a file:

```sh
AID=$(lxr_relfiles -d ${ELYKSEER_db} -i $MYID test1M | sed -n 2p | cut -d, -f6 | tr -d '"')
echo $AID
```


lxr_chunks
==========

the paths of the chunks of an assembly:

```sh
lxr_chunks -a $AID -x ${ELYKSEER_chunks} -n 16 -i $MYID
```


lxr_distribute
==============

A sink configuration with an S3/MinIO and a filesystem sink, `sinks.json`:
```json
{
  "version": "1.0.0",
  "sinks": [
    {
        "type": "S3",
        "name": "s3_minio",
        "description": "minio storage cluster",
        "credentials": {
            "access-key-env": "MINIO_ACCESS_KEY",
            "secret-key-env": "MINIO_SECRET_KEY"
        },
        "access": {
            "bucket": "lxr",
            "prefix": "lxr",
            "host": "minio.example.com",
            "port": "9000",
            "protocol": "https"
        }
    },
    {
        "type": "FS",
        "name": "fs_copy",
        "description": "filesystem copy",
        "credentials": {
            "user": "*",
            "group": "root",
            "permissions": "640"
        },
        "access": {
            "basepath": "/data/secure_stick"
        }
    }
  ]
}
```

Credentials:
- S3 requests are signed with AWS SigV4 (by curl); this works with AWS S3 and MinIO.
- instead of inline secrets (`"access-key"`, `"secret-key"`), `"access-key-env"` and `"secret-key-env"` name environment variables that hold the secrets; these take precedence.
- a configuration file with inline secrets must not be readable by group or others: `chmod 600 sinks.json`
- only `https` is accepted as protocol, `http` only for `localhost`/loopback.
- `--insecure` disables the last two checks.

Without the database (`-D`, below), `-n` is required. There is one weight per sink: the number of chunks this sink gets. The weights must add up to at least the number of chunks (`-n`); a larger sum stores chunks on more than one sink, e.g. `16 16` puts a full copy on each of two sinks.

Sink names must be unique. An invalid sink in the configuration (unknown type, missing field, rejected protocol, name used twice) or weights that do not cover all chunks make `lxr_distribute` exit with code 2; a chunk that could not be copied makes it exit with code 1.

Here, with two filesystem sinks: copy half of the chunks of the assembly to each:

```sh
mkdir -p sink1 sink2
cat << EOF > sinks-fs.json
{ "sinks": [
  { "type": "FS", "name": "sink1", "credentials": { "user": "*" }, "access": { "basepath": "${PWD}/sink1" } },
  { "type": "FS", "name": "sink2", "credentials": { "user": "*" }, "access": { "basepath": "${PWD}/sink2" } } ] }
EOF

lxr_distribute -v -d PUT -n 16 -x ${ELYKSEER_chunks} -i $MYID -a $AID -c sinks-fs.json 8 8
```

and get them back into an empty chunk directory, then restore from there:

```sh
lxr_distribute -d GET -n 16 -x ${PWD}/chunks.copy -i $MYID -a $AID -c sinks-fs.json 8 8
mkdir -p restored.copy
lxr_restore -x ${PWD}/chunks.copy -d ${ELYKSEER_db} -o restored.copy -i $MYID test1M
cmp test1M restored.copy/test1M
```

With the meta data database (`-D`), `PUT` records which sink holds which chunk, and `GET` needs neither weights nor `-n`:

```sh
lxr_distribute -d PUT -D ${ELYKSEER_db} -x ${ELYKSEER_chunks} -i $MYID -a $AID -c sinks-fs.json 16 16
lxr_distribute -d GET -D ${ELYKSEER_db} -x ${PWD}/chunks.record -i $MYID -a $AID -c sinks-fs.json
```

A repeated `PUT` adds copies to the record. The record refers to sinks by their name: do not rename them. For an assembly without a record, `GET` asks the sinks which chunks they hold, and records them without hashes. `PUT` stores tags next to every chunk (`<chunk>.tag`, HMACs with a key derived from the assembly id), against which such chunks are verified.

`GET` fetches every chunk from one sink, the one expected to be fastest and cheapest, checks it against the recorded hash and takes it from another sink if that fails. With `-m` a chunk that takes longer than twice the 95th percentile of its sink is also asked of the next best sink. With `-m`, the transfers are measured and remembered in a repository of their own (created if missing), and later runs prefer the sinks that did well. `--dry-run` shows what would go where and what it costs, without transferring anything:

```sh
lxr_distribute -d PUT -D ${ELYKSEER_db} -x ${ELYKSEER_chunks} -i $MYID -a $AID -c sinks-fs.json --dry-run 16 16
lxr_distribute -d GET -D ${ELYKSEER_db} -x ${PWD}/chunks.best -i $MYID -a $AID -c sinks-fs.json -m ${PWD}/metrics
```

`lxr_restore --sources` does the fetching itself, when it reads an assembly of the files to be restored:

```sh
mkdir -p restored.sinks
lxr_restore -x ${PWD}/chunks.sinks -d ${ELYKSEER_db} -o restored.sinks -i $MYID --sources sinks-fs.json -m ${PWD}/metrics test1M
```

Other kinds of sinks, with the same `roles`, `hints`, `cost` and `retry` (secrets as `...-env` too):

```json
{ "sinks": [
    { "type": "WebDAV", "name": "nextcloud",
      "credentials": { "user": "lxr", "password-env": "DAV_PASSWORD" },
      "access": { "protocol": "https", "host": "cloud.example.com", "port": "443", "basepath": "/remote.php/dav/files/lxr/chunks" } },
    { "type": "SFTP", "name": "box",
      "credentials": { "user": "lxr", "identity-file": "/home/lxr/.ssh/id_ed25519", "passphrase-env": "SSH_PASSPHRASE" },
      "access": { "host": "box.example.com", "port": "22", "basepath": "/srv/lxr", "known-hosts": "/home/lxr/.ssh/known_hosts" } },
    { "type": "rclone", "name": "drive",
      "access": { "remote": "gdrive", "path": "lxr", "config": "/home/lxr/.config/rclone/rclone.conf" } },
    { "type": "IMAP", "name": "mail",
      "credentials": { "user": "lxr@example.com", "password-env": "IMAP_PASSWORD" },
      "access": { "protocol": "imaps", "host": "imap.example.com", "port": "993", "mailbox": "lxr", "prefix": "lxr" } } ] }
```

- WebDAV: collections are created as needed; Apache `mod_dav`, Nextcloud and ownCloud work. Basic authentication, so only `https` (`http` for loopback, or `--insecure`)
- SFTP: through libcurl, which must have been built with libssh2. The host key is checked against `known-hosts` (default `~/.ssh/known_hosts`); without `--insecure` there is no way around it. A key (`identity-file`), a `password`, or what ssh offers
- rclone: any remote that `rclone` is configured for, with its own credentials; `rclone` must be installed. One process per transfer: slow, but 70 kinds of storage
- IMAP: one message per chunk in an existing `mailbox`, with the chunk base64 encoded (about 350 KiB). Slow; use a mailbox of its own. Needs UIDPLUS (`UID EXPUNGE`)
- SMB and NFS are not sinks: mount the share and use an FS sink

Optional settings in the sink configuration; prices are per sink, all in one currency:

```json
{ "version": "1.1.0",
  "defaults": { "time-value": 3600, "currency": "EUR" },
  "sinks": [
    { "type": "FS", "name": "sink1", "credentials": { "user": "*" }, "access": { "basepath": "/data/sink1" },
      "roles": ["put", "get"],
      "hints": { "latency_ms": 1, "bandwidth_mbps": 200 },
      "cost": { "storage-gb-month": 0.02, "egress-gb": 0.09, "get-per-1000": 0.0004, "put-per-1000": 0.005 } } ] }
```

- `roles`: a sink without `"get"` is never fetched from; one without `"put"` must get the weight 0
- `hints`: what to expect before anything is measured; `bandwidth_mbps` is in MB/s
- `time-value`: the seconds you accept to wait to save one unit of currency; `0` ignores cost


lxr_audit
=========

Check that the sinks still hold what is recorded: the size of every copy, one 16 KiB segment of a tenth of them, 1 % in full (the defaults). The results are kept in the repository `-m`, which is created if missing:

```sh
lxr_audit -d ${ELYKSEER_db} -m ${PWD}/metrics -c sinks-fs.json -i $MYID -a $AID
# read every copy in full
lxr_audit -d ${ELYKSEER_db} -m ${PWD}/metrics -c sinks-fs.json -i $MYID --full 1
```

A sink whose storage is on a host of its own can be checked without a download. Give it the command that runs `lxr_respond` there; the next `PUT -D` makes the challenges:

```json
"respond": ["ssh", "lxr@box.example.com", "lxr_respond", "-r", "/srv/lxr"]
```

Without `-a` all recorded assemblies are checked. `--repair` writes lost and damaged copies again from a healthy copy, which has to have its hash in the record. It exits with code 1 if a copy is missing, damaged or unreachable (after the repair, if asked for). `lxr_audit` starts `lxr_probe`, which reads requests as JSON lines and can also be used on its own:

```sh
# a chunk key "ab/cd/<cident>.lxr" of the first sink
KEY=$(cd sink1 && find . -name '*.lxr' | sed -n '1s|^\./||p')
echo '{"sink":"sink1","key":"'$KEY'","mode":"exists"}' | lxr_probe -c sinks-fs.json
```
