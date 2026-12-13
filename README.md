# eLyKseeR

This project is about developing the cryptographic data archive _eLyKseeR_ using formal methods and implementing it in the functional language _Rocq_ (former _Coq_).

📍 [Roadmap](ROADMAP.md): where the project stands and what comes next.

## Quickstart (Docker)

Back up a file from the current directory and restore it again:

```sh
docker run --rm -it -v "$PWD:/data" -w /data ghcr.io/elykseer/elykseer-ml-binaries:main bash
# inside the container:
MYID=$(head -c 16 /dev/urandom | od -An -tx1 | tr -d ' \n')
# keys for the meta data (see lxr_keyring below): three GnuPG keys without a passphrase, for the demo only
for n in writer reader recovery; do gpg --batch --passphrase '' --quick-gen-key $n default default never 2> /dev/null; done
fpr() { gpg --batch --with-colons --list-keys "=$1" 2> /dev/null | awk -F: '$1=="fpr"{print $10; exit}'; }
export LXR_SIGNER=$(fpr writer)
lxr_keyring init -d ~/lxr.db -i $MYID --recipient $(fpr reader) --recipient $(fpr recovery)
lxr_backup  -x ~/lxr.chunks -d ~/lxr.db -i $MYID myfile
lxr_restore -x ~/lxr.chunks -d ~/lxr.db -i $MYID -o /tmp myfile && cmp myfile /tmp/myfile
```

This demo keeps chunks and database inside the container, they are gone when it exits; for real use mount volumes for both (see [docker/README.md](docker/README.md)).
The chunks (`-x`) can be stored anywhere; the database (`-d`) is encrypted, but without it, or without a private key of a recipient of its keyring, nothing can be restored: keep both safe, see [Operations](doc/09_Operations.md).

## What it protects against

_eLyKseeR_ keeps backups confidential and tamper-evident on storage you do not trust (USB sticks, S3/MinIO, other people's disks):

- file data is split into blocks, collected in assemblies of 16–256 chunks of 256 KiB, and each assembly is encrypted with AES-256-GCM under its own random key; the assembly id is authenticated, so chunks cannot be swapped or modified unnoticed ([format](doc/08_Format.md), [keys and nonces](doc/07_Keys_and_Nonces.md))
- chunk file names are hashes; they reveal neither file names nor sizes, only the total amount of data
- blocks are deduplicated, so unchanged data is not stored twice

It does **not** protect:

- the private keys of the meta data (GnuPG): the meta data database (`-d`) holds the keys of the assemblies, the names and attributes of the files, encrypted with the keys of its keyring ([lxr_keyring](#lxr_keyring---keys-that-encrypt-the-meta-data-of-an-identity)); whoever has a private key of a recipient, the database and the chunks can read the backup, whoever loses all of them cannot. Not hidden: the identifier, the times of the backups, and the number and size of the entries
- availability: deleted or lost chunks make the affected files unrecoverable; distribute chunks to several sinks with `lxr_distribute`, and check them with `lxr_audit`
- the machine running the backup, and data before it is encrypted

[License](LICENSE): [GNU General Public License v3 or later](https://www.gnu.org/licenses)

## Contributing

Contributions are welcome! Before submitting your first pull request, please review our
[Contributor License Agreement](CLA.md) (CLA). The CLA allows us to maintain _eLyKseeR_ under a
dual-licensing model (GPLv3 for open source use, with commercial licenses available for proprietary
applications). It is the same for all eLyKseeR repositories. See [CONTRIBUTING.md](CONTRIBUTING.md) for how to sign.

## Project setup and preparations

0.) if not yet done: `opam init -a --bare`

1.) create a compiler switch: `opam switch create 5.2.1`

### Rocq version used

(the opam package is still called `coq`)

`opam pin add coq 9.0.0`

### more packages

`opam repo add coq-released https://coq.inria.fr/opam/released`

see [docker/Dockerfile.base](docker/Dockerfile.base) and [docker/Dockerfile](docker/Dockerfile) which other packages are installed.

### libcurl with SFTP (macOS)

The SFTP sink needs a libcurl that was built with libssh2 (and IMAP for the IMAP sink). The one in macOS has
neither SFTP nor a recent SMB. Build ocurl and ezcurl against Homebrew's curl:

```sh
brew install curl
PKG_CONFIG_PATH=/opt/homebrew/opt/curl/lib/pkgconfig opam reinstall curl
# ezcurl is installed with dune: rebuild it after the reinstall
```

Debian's `libcurl4-gnutls-dev` (the base image) has SFTP. The `rclone` sink runs the `rclone` program, which
has to be installed.

### Tests of the sinks

`dune test` runs the conformance tests (`test/test_sinks.sh`) of every sink against local stand-ins
(Python servers, a user mode `sshd`, rclone's local backend; skipped if the program is missing).
`docker/sinks/run.sh` runs them against the real servers (Apache, OpenSSH, Dovecot, an S3 gateway) as containers.

### Tests of the mount (Linux)

`test/test_mount.sh` mounts backups with `lxr_mount` and compares them with their sources; it is skipped without `/dev/fuse`. On other systems it runs in a container with `test/linux.sh`:

```
bash test/linux.sh 'dune build && bash test/test_mount.sh'
```

### Sidecar in Kubernetes

[deploy/sidecar](deploy/sidecar/README.md) shows a pod whose application reads a backup through a sidecar that mounts it. `bash test/test_kind.sh` runs it in a [kind](https://kind.sigs.k8s.io) cluster; the Forgejo job uses the image of [docker/Dockerfile.kind](docker/Dockerfile.kind) (kind, kubectl, helm, docker client).

[deploy/csi](deploy/csi/README.md) is the next step: a CSI plugin (`csi/`, Go) with a Helm chart, so that pods that are **not privileged** get a backup as a read-only volume, from a persistent volume or inline.

## Code generation

0. create _Coq_'s Makefile
   `coq_makefile -f _CoqProject -o Makefile`

1. run proofs in _Coq_ and extract _ML_ code:
   `make`

2. build library:
   `dune build`

3. build and run executable (shows help):
   `dune exec lxr_backup -- -h`

## Dependencies

- [elykseer-crypto](https://github.com/eLyKseeR/elykseer-crypto)
  provides cryptographic primitives

- [mlcpp_filesystem](https://github.com/CodiePP/ml-cpp-filesystem)
  OCaml integration with C++ standard library `<filesystem>`

- [mlcpp_cstdio](https://github.com/CodiePP/ml-cpp-cstdio)
  OCaml integration with C++ standard library `<cstdio>`

- [mlcpp_chrono](https://github.com/CodiePP/ml-cpp-chrono)
  OCaml integration with C++ standard library `<chrono>`

## Docker image

The images are available for Linux/amd64 and Linux/arm64 on the GitHub container registry (`ghcr.io/elykseer`).
Docker picks the matching architecture automatically. The older images on Docker Hub (`codieplusplus/elykseer-ml`) are outdated.

| image | contents |
| ----- | -------- |
| `ghcr.io/elykseer/elykseer-ml-binaries` | the programs (`lxr_*`, `irmin`), GnuPG and FUSE on a plain Debian: **use this to run the tools** |
| `ghcr.io/elykseer/elykseer-ml-mount` | `lxr_mount` only: the sidecar of a pod (see [deploy/sidecar](deploy/sidecar/README.md)) |
| `ghcr.io/elykseer/elykseer-ml-csi` | the CSI plugin (see [deploy/csi](deploy/csi/README.md)) |
| `ghcr.io/elykseer/elykseer-ml` | the development environment: OCaml, Rocq, the proofs and the sources (large) |
| `ghcr.io/elykseer/elykseer-ml-base` | the toolchain the others are built on |

download the programs:

```sh
docker pull ghcr.io/elykseer/elykseer-ml-binaries:main
```

run the image:

```sh
docker run --rm -it ghcr.io/elykseer/elykseer-ml-binaries:main
```

(for development use the large image `ghcr.io/elykseer/elykseer-ml`; one can attach a local Visual Code editor to it; install extensions "VsCoq" and "OCaml Platform" for source code highlighting)

### building the images

The build is split into two images (the programs-only image [docker/Dockerfile.binaries](docker/Dockerfile.binaries) is built on the base image, from the repository root: `docker build -f docker/Dockerfile.binaries -t elykseer-ml-binaries .`):

| image | Dockerfile | tag | contents | rebuild when |
| ----- | ---------- | --- | -------- | ------------ |
| base  | [docker/Dockerfile.base](docker/Dockerfile.base) | `elykseer-ml-base:${BASE_VERSION}` | Debian, OCaml, Rocq, opam packages (irmin, lwt, ezcurl, ...), Boost/zlib, ml-cpp-*, elykseer-crypto | upgrading OCaml, Rocq, opam packages or the pinned C++ dependencies |
| main  | [docker/Dockerfile](docker/Dockerfile) | `elykseer-ml:${VERSION}`, `latest` | proofs, extracted code, `lxr_*` binaries | every release |

Building the base image takes a long time; it only needs to be done once, and again on upgrades.
All commands are run from within `docker/` and need `docker buildx`.

Both images in one step, without pushing the base image first ([docker/docker-bake.hcl](docker/docker-bake.hcl)):

```sh
cd docker/
export BASE_VERSION=9
export VERSION=v0.12.0

# Build for both platforms (linux/amd64, linux/arm64) locally
docker buildx bake --allow=fs.read=../.git

# Or build and push multi-platform manifest to registry
docker buildx bake --allow=fs.read=../.git --push
```

The bake target builds for both `linux/amd64` and `linux/arm64` and creates a multi-platform manifest automatically.
To build for a single platform: `PLATFORMS=linux/amd64 docker buildx bake ...`

Alternatively, build platforms separately (avoids slow emulation) and combine with `imagetools create`.
Use different VERSION values or tags for each leg, then combine:

```sh
cd docker/
export BASE_VERSION=9
export IMG_VERSION=v0.12.0

# Build amd64 leg
PLATFORMS=linux/amd64 VERSION=${IMG_VERSION}-amd64 docker buildx bake --allow=fs.read=../.git --push

# Build arm64 leg (e.g. native Apple Silicon)
PLATFORMS=linux/arm64 VERSION=${IMG_VERSION}-arm64 docker buildx bake --allow=fs.read=../.git --push

# Combine into multi-platform manifest
docker buildx imagetools create \
  -t ghcr.io/elykseer/elykseer-ml:latest \
  -t ghcr.io/elykseer/elykseer-ml:${IMG_VERSION} \
  ghcr.io/elykseer/elykseer-ml:${IMG_VERSION}-amd64 \
  ghcr.io/elykseer/elykseer-ml:${IMG_VERSION}-arm64
```

The main image contains a shallow clone of the committed `HEAD` only (no other branches, reflogs, or remotes of the build machine).

#### 1. base image

OCaml and Rocq versions are build arguments (defaults: `OCAML_VERSION=5.2.1`, `COQ_VERSION=9.0.0`).

in one step, both architectures:

```sh
cd docker/
BASE_VERSION=9  # increment on every upgrade

docker buildx build -f Dockerfile.base --platform linux/amd64,linux/arm64 \
  --build-context ext=../ext \
  --build-arg OCAML_VERSION=5.2.1 --build-arg COQ_VERSION=9.0.0 \
  -t ghcr.io/elykseer/elykseer-ml-base:${BASE_VERSION} \
  --push .
```

or, in two separate steps (each on a native builder, which avoids slow emulation), then combined:

```sh
cd docker/
BASE_VERSION=9

# amd64 leg
docker buildx build -f Dockerfile.base --platform linux/amd64 \
  --build-context ext=../ext \
  -t ghcr.io/elykseer/elykseer-ml-base:amd64_${BASE_VERSION} \
  --push .

# arm64 leg (e.g. native Apple Silicon)
docker buildx build -f Dockerfile.base --platform linux/arm64 \
  --build-context ext=../ext \
  -t ghcr.io/elykseer/elykseer-ml-base:arm64_${BASE_VERSION} \
  --push .

docker buildx imagetools create \
  -t ghcr.io/elykseer/elykseer-ml-base:${BASE_VERSION} \
  ghcr.io/elykseer/elykseer-ml-base:amd64_${BASE_VERSION} \
  ghcr.io/elykseer/elykseer-ml-base:arm64_${BASE_VERSION}
```

#### 2. main image

The main image builds from the committed state of this repository: its `.git` is passed in as the named build context `elykseer-ml-git`.
Uncommitted changes are not included.
Select the base image with `--build-arg BASE_VERSION=...`.

in one step, both architectures:

```sh
cd docker/
VERSION="v0.12.0"  # adapt
BASE_VERSION=9

docker buildx build --build-context elykseer-ml-git=../.git \
  --build-arg BASE_VERSION=${BASE_VERSION} \
  --platform linux/amd64,linux/arm64 \
  -t ghcr.io/elykseer/elykseer-ml:latest \
  -t ghcr.io/elykseer/elykseer-ml:${VERSION} \
  --push -f Dockerfile .
```

or, in two separate steps, then combined (the legs pull `elykseer-ml-base:${BASE_VERSION}` from the registry, so push the base image first):

```sh
cd docker/
VERSION="v0.12.0"  # adapt
BASE_VERSION=9

# inspect base image
docker buildx imagetools inspect ghcr.io/elykseer/elykseer-ml-base:${BASE_VERSION}

# amd64 leg
docker buildx build --build-context elykseer-ml-git=../.git \
  --build-arg BASE_VERSION=${BASE_VERSION} --platform linux/amd64 \
  -t ghcr.io/elykseer/elykseer-ml:amd64_${VERSION} \
  --push -f Dockerfile .

# arm64 leg (e.g. native Apple Silicon)
docker buildx build --build-context elykseer-ml-git=../.git \
  --build-arg BASE_VERSION=${BASE_VERSION} --platform linux/arm64 \
  -t ghcr.io/elykseer/elykseer-ml:arm64_${VERSION} \
  --push -f Dockerfile .

docker buildx imagetools create \
  -t ghcr.io/elykseer/elykseer-ml:latest \
  -t ghcr.io/elykseer/elykseer-ml:${VERSION} \
  ghcr.io/elykseer/elykseer-ml:amd64_${VERSION} \
  ghcr.io/elykseer/elykseer-ml:arm64_${VERSION}
```

check that both architectures are present:

```sh
docker buildx imagetools inspect ghcr.io/elykseer/elykseer-ml:${VERSION}
```

Each two-platform build needs about 20 GB in the Docker VM. If space is short, run the legs one after the other and clear the build cache in between (`docker buildx prune -af`); every leg is pushed, so nothing is lost.

The CI workflows (`.github/workflows/{ci,it}.yml`, `.forgejo/workflows/{CI,IT}.yaml`) pin the main image by digest; after a release, update them with the digest printed by `imagetools inspect` (line `Digest:`).

## Executables

<details>
<summary>Backup</summary>

### lxr_backup - backup files indicated on the command line to LXR

```
lxr_backup -x chunkpath -d dbpath [-v] [-y] [-n nchunks] [-i myid] [--signer fingerprint] [-D directory [-R]] [<file1> ...]
  -v verbose output
  -y dry run
  -x sets output path for encrypted chunks
  -d sets database path
  -n sets number of chunks (16-256) per assembly
  -i sets own identifier
  --signer full fingerprint of the key that signed the keyring of the meta data (default: environment variable LXR_SIGNER)
  -R recursively backup the directory
  -D directory to backup
  -help  Display this list of options
  --help  Display this list of options
```

`-x` and `-d` are required: the database holds the encryption keys and must be kept (see [Operations](doc/09_Operations.md)).
The exit code is 1 if any file could not be backed up or if the meta data is inconsistent, 2 on a usage error.

Besides the blocks of each file, the database keeps a listing per directory with permissions, owner, group, modification time, symlinks and empty files and directories. A directory backup (`-D`) removes from the listing what no longer exists; backing up single files only adds or updates. Each run names the resulting state as the git branch `snapshot/<myid>/<UTC time>` in the database.

##### example

This examples assumes that an _irmin_ database exists at path `/data/elykseer.db`.
Create here a file `irmin.yml` with content:

```
root: /data/elykseer.db
store: git
contents: json-value
```

and initialise: `irmin init`

Moreover, the environment variable `$MYID` contains a unique string to distinguish between setups.

```
MYID="424242"
```

backup three files:

`dune exec lxr_backup -- -v -x /data/elykseer.chunks -d /data/elykseer.db -n 16 -i $MYID ./test1M ./test4M ./test8M`

compute file hash:

`FHASH=$(./_build/default/bin/lxr_filehash.exe -f ./test1M)`

get block meta data for this file as CSV output:

```
irmin get ${MYID}/relfiles/${FHASH:4:2}/${FHASH} | jq -r '
  .blocks[] | [.blockaid,.blockapos,.filepos,.blocksize] | @csv' | awk "{print \"${FHASH},\"\$0}"
```

lists:

```
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","0","0","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","131072","131072","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","262144","262144","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","393216","393216","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","524288","524288","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","655360","655360","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","786432","786432","131072"
86b16ef62a8334325e612629cf25b26a77aaa0a59f50024ba9be5b3eb64d90b5,"0fd37df6acbce4a3c99a89161ce7f629aab205cac51cc71126dca0540c4ce437","917504","917504","131072"
```

</details>

<details>
<summary>Restore</summary>

### lxr_restore - restore file(s) from LXR

```
lxr_restore -x chunkpath -d dbpath [-o outpath] [-v] [-i myid] [--signer fingerprint] [--sources sinks.json [-m metricspath]] <file1> [<file2>] ...
       lxr_restore --verify -x chunkpath -d dbpath [-v] [-i myid] [--signer fingerprint] [--sources sinks.json] [<file1> ...]
  -v verbose output
  -x sets path for encrypted chunks
  -o sets output path for restored files (default: temp directory)
  -d sets database path
  -n sets number of chunks (16-256) per assembly
  -i sets own identifier
  --signer full fingerprint of the key that signed the keyring of the meta data (default: environment variable LXR_SIGNER)
  --verify restores into a temporary directory, compares each file with its checksum from the meta data, and removes it; without file names: all files of the identifier
  --sources sets path of a sink configuration: the missing chunks of an assembly are fetched from the sinks into the chunk directory when it is read
  -m sets path of the repository for transfer measurements (with --sources)
  --insecure with --sources: allows http to non-local hosts and a sink configuration with inline secrets that is readable by group or others
  -help  Display this list of options
  --help  Display this list of options
```

The exit code is 1 if any file could not be restored completely (an incomplete file is removed), 2 on a usage error or if there is no database at `-d`.

`--verify` checks files without keeping them: each file is restored into a temporary directory and compared with its checksum from the meta data; without file names, all files of the identifier are checked.

#### example

```
./_build/default/bin/lxr_restore.exe -v -x /data/elykseer.chunks -d /data/elykseer.db -o /tmp/ -i $MYID test4M test8M
```

outputs:

```
  restoring 8388607 bytes in file 'test8M' from 64 blocks
+✅ 'test8M'    restored with 8388607 bytes in total
  restoring 4194304 bytes in file 'test4M' from 32 blocks
+✅ 'test4M'    restored with 4194304 bytes in total
  restored 2 files with 12582911 bytes in total
```

File names are restored relative to the output directory: an absolute name like `/home/me/test4M` is restored to `/tmp/home/me/test4M`; names containing `..` are refused.

The files were extracted to `/tmp/` and can be compared with: `md5sum /tmp/test4M test4M /tmp/test8M test8M`

```
83b1a2506a5d1a50dd645ac59c35d147  /tmp/test4M
83b1a2506a5d1a50dd645ac59c35d147  test4M
e4379d58904294ab7ab6431191cd9801  /tmp/test8M
e4379d58904294ab7ab6431191cd9801  test8M
```

</details>

### lxr_mount - mount a snapshot as a read-only file system (Linux)

```
lxr_mount -x chunkpath -d dbpath [-i myid] [--signer fingerprint] [--snapshot latest|<name>] [--subpath dir] [--sources sinks.json [--insecure]] [--cache n] [-v] <mountpoint>
```

Mounts a snapshot of the database with libfuse3 and runs in the foreground until it gets `SIGTERM` or `SIGINT`, or `fusermount3 -u <mountpoint>`. File data is read and verified block by block; a missing chunk or key gives an I/O error, never wrong data. With `--sources`, missing chunks are fetched from the sinks into the chunk directory. The database is not written.

The meta data is encrypted: the mount needs the fingerprint of the signer of the keyring (`--signer` or `LXR_SIGNER`) and, in `GNUPGHOME`, a private key of one of its recipients; with the sidecar they come from Secrets (see [deploy/sidecar](deploy/sidecar/README.md)).

The image `ghcr.io/elykseer/elykseer-ml-mount` ([docker/Dockerfile.mount](docker/Dockerfile.mount)) holds only `lxr_mount` and its libraries; in a container it needs `--device /dev/fuse --cap-add SYS_ADMIN`.

The kernel checks the recorded owner, group and permissions, and other users may access the mount (`allow_other`): as an unprivileged user this needs `user_allow_other` in `/etc/fuse.conf`. One thread serves all requests, and the chunk directory is not cleaned up.

<details>
<summary>Encryption keys</summary>

### lxr_relkeys - export keys from meta data

```
lxr_relkeys -d dbpath [-v] [-x] [-i myid] [--signer fingerprint] <file1> [<file2>] ...
  -v verbose output
  -x XML output
  -d sets database path
  -i sets own identifier
  --signer full fingerprint of the key that signed the keyring of the meta data (default: environment variable LXR_SIGNER)
  -help  Display this list of options
  --help  Display this list of options
```

#### example

This examples assumes that an _irmin_ database exists at path `/data/elykseer.db`.
And, the environment variable `$MYID` is set to the same value as in the backup.

extract keys to XML:

`./_build/default/bin/lxr_relkeys.exe -v -x -d /data/elykseer.db -i $MYID test1G > k.xml`

verify data against XML schema:

`xmllint --schema schema/keys.xsd k.xml --noout`

</details>

<details>
<summary>File information and blocks</summary>

### lxr_relfiles - export file meta data

```
lxr_relfiles -d dbpath [-v] [-x] [-i myid] [--signer fingerprint] <file1> [<file2>] ...
  -v verbose output
  -x XML output
  -d sets database path
  -i sets own identifier
  --signer full fingerprint of the key that signed the keyring of the meta data (default: environment variable LXR_SIGNER)
  -help  Display this list of options
  --help  Display this list of options
```

#### example

This examples assumes that an _irmin_ database exists at path `/data/elykseer.db`.
And, the environment variable `$MYID` is set to the same value as in the backup.

extract keys to XML:

`./_build/default/bin/lxr_relfiles.exe -v -x -d /data/elykseer.db -i $MYID test1G > b.xml`

verify data against XML schema:

`xmllint --schema schema/fileinformation.xsd b.xml --noout && echo OK || echo failed`

</details>

<details>
<summary>Keyring for the meta data</summary>

### lxr_keyring - keys that encrypt the meta data of an identity

```
lxr_keyring init|show|recipients -d dbpath -i myid --signer fingerprint [--recipient fingerprint]...
  -d sets database path
  -i sets own identifier
  --signer full fingerprint of the key that signs the keyring: the only one that is trusted
  --recipient full fingerprint of a key that can read the keyring
```

The keyring holds two random keys of an identity (one to encrypt entries, one to hide their names). It is stored in
the database as an OpenPGP message, encrypted to the recipients and signed. GnuPG makes the keys: the secret key of the signer
is needed to write, the secret key of one recipient to read (`GNUPGHOME`). Keys are named by their full
fingerprint (`gpg --list-keys --with-colons`), not by name.

- `init` makes the keys; at least two different recipients are required, one of them a recovery key that is kept
  offline: **without a private key of a recipient everything that is encrypted with these keys is lost**
- `show` prints the key id, the signer and the recipients, never the keys
- `recipients` encrypts the same keys to another list of recipients. A recipient that is removed can still read what it
  has already seen: this does not take back keys

A reader names the signer it trusts and accepts no other: whoever can write to the database cannot plant keys of their own.
All tools use it: a database made by an earlier version is not read, back up again.

</details>

# copyright

Copyright 2022-2026 by Alexander Diemand

# license

This work is licensed under the
[GNU General Public License v3](https://www.gnu.org/licenses/gpl.html)