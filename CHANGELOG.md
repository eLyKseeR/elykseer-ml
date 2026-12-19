# Changelog

## [Unreleased]

### Change

- `AssemblyCache.run_read_requests` no longer stops at the first request it cannot read: it carries on with the others and
  returns the failed requests (assembly not restorable, empty read, checksum mismatch) as well. The new
  `iterate_read_queue_report` gives them to the caller; `iterate_read_queue` keeps its type and returns the successful results only.
  Proven: `run_read_requests_unreadable` (an unreadable request is moved to the failed list and the rest of the batch is processed).
  `run_read_requests` has one more argument and result. The trust base did not grow
- Rules that depend on data alone moved from OCaml into Rocq, with proofs, and are extracted: `Paths.v` (restore
  of file names, `is_below`, directory names), `SinkRules.v` (protocols, hosts, paths, secrets, retry limits, unique
  sink names), `KeyringRules.v` (fingerprints, recipients, the plain text of a keyring), `Environment.consolidate_files`
  (now one sort, n log n) and the S3 region (`Distribution.extract_s3_region`). The OCaml modules keep their
  interfaces and call the extracted code. The trust base (`theories/Assumptions.expected`) did not grow.
  QCheck tests compare the extracted code with the OCaml it replaced
- Phase 2 of the same move: `Relchunks.v` (merge of the record of an assembly: no copy lost, first hashes kept, conflicts reported, `merge r r = r`;
  taking a challenge removes exactly one challenge of exactly one chunk, by key instead of physical equality) and `Reader.v`
  (coverage of a file by its blocks, number of bytes of a read, the plan of a read is a slice of the file). A block of length 0
  in a file's blocks is now refused when the file is opened. QCheck tests for the line formats of `lxr_probe`/`lxr_audit` and for the
  encryption of the meta data
- Phase 3: `Policy.v`, the access check of the CSI plugin (default deny, other repositories grant nothing, `..` cannot leave the
  granted sub path, `data` does not grant `data2`), proven in Rocq; `dune test` generates 800 test vectors from it
  (`csi/testdata/policy_vectors.json`) that `csi/policy_test.go` checks the Go code against.
  **Behaviour:** the snapshots of an `LxrAccessPolicy` allow only `*` as wildcard; a policy with `?`, `[` or `\` in a pattern is
  ignored (it grants nothing, and the refusal names it) instead of being interpreted by `path.Match`
- Phase 4: `Listing.v`: what a backup run writes into the listing of a directory (per name: seen wins, a directory that was
  walked lists exactly what was seen, a file that could not be read keeps its entry) and when it is written (never over a
  listing that cannot be read; not when unchanged). **Behaviour:** a directory listing in the meta data that cannot be read
  (damaged, of an unknown version) is no longer taken for "not found" and silently replaced by the next backup:
  `lxr_backup` stops, names each such listing, and writes nothing. `lxr_backup --repair` replaces them, naming each one.
  `Reldirs.find` raises `Metacrypt.Unreadable` for such a listing (`lxr_mount` reports it). Other relations (Relfiles, Relkeys,
  Relchunks, Relmetrics) still read a value that does not parse as not found

## [0.12.0] - 2026-12-13

### Add

- Image `ghcr.io/elykseer/elykseer-ml-binaries`: the programs, GnuPG and FUSE without the toolchain
  (`docker/Dockerfile.binaries`, built on the base image, published with the main image). The Dockerfiles and READMEs use the images on
  ghcr.io; those on Docker Hub are outdated
- CSI plugin: dynamic provisioning. A `StorageClass` with `repositoryRef` (and `snapshot`, `subPath`) makes
  claims (`ReadOnlyMany`) volumes of a repository; controller service and `csi-provisioner` in the chart
- CSI plugin: `LxrSnapshot` objects, mirrored (read-only) from the git branches `snapshot/<id>/<time>` of each
  `LxrRepository`; no key needed
- CSI node plugin (`csi/`, Go) and Helm chart (`deploy/csi/`): a pod that is not privileged uses a backup
  as a read-only volume, from a persistent volume or inline. Only the plugin pod is privileged. The keys of
  the keyring come from a Secret, and are in memory from the mount to the unmount. New image
  `docker/Dockerfile.csi`; the kind job image has helm now (`elykseer-ml-kind:2`)
- CSI plugin: access control from Kubernetes. Objects `LxrRepository` (path, identity, signer and key secret of a
  repository) and `LxrAccessPolicy` (which namespaces may mount it, which snapshots and sub paths); a volume
  names its repository (`repositoryRef`) and has no secret. Default deny; with `directVolumes: false` in the
  chart only such volumes are mounted

### Change

- `AssemblyCache`: the write environment is optional (`prepare_assemblycache c size writeable`). `lxr_restore`, `lxr_mount` and `Reader` use a cache without it: it refuses every write, and no write buffer is allocated. `Processor.prepare_processor` takes the same flag
- **the meta data is encrypted**: the entries of the database (`-d`) are encrypted with AES-256-GCM
  and their names are hidden, with the keys of a keyring that is stored in the database as an
  OpenPGP message, encrypted to its readers and signed. New program "lxr_keyring" (`init`, `show`,
  `recipients`); every other tool needs the fingerprint of the signer (`--signer` or the environment
  variable `LXR_SIGNER`) and a secret key of a recipient in GnuPG. A database of an earlier version is
  not read: back up again. Needs `gnupg` and gpgme (elykseer-crypto 3.1.0)
- "lxr_distribute": `-m` needs `-D`

## [0.11.0] - 2026-12-08

### Add

- remote challenges (`doc/11_Sinks_and_Sources.md` §7.4): new program "lxr_respond", run next to the data
  through the new `"respond"` command of a sink. `PUT -D` keeps 16 challenges per chunk in `relchunks`;
  "lxr_audit" uses them instead of downloading data, so it now also writes to the meta data database.
  After restoring an old copy of the database, run `lxr_audit --discard-challenges`
- tags next to the chunks (`doc/11_Sinks_and_Sources.md` §7.3): `PUT` and `--repair` store 17 HMAC-SHA3-256
  tags of every chunk as `<chunk>.tag`, with keys derived from the assembly id. Where no hash is recorded,
  `GET` and `lxr_audit` verify against them, so a damaged copy is found without a record. Chunks without
  tags stay valid; run `PUT` again to add them. A `PUT` takes one more upload per chunk (and one more
  message per chunk in IMAP); `--dry-run` counts it
- new sinks, types `WebDAV`, `SFTP`, `rclone` and `IMAP` in the sink configuration (`doc/11_Sinks_and_Sources.md` §4, §9).
  They share one proved implementation with the S3 sink (`ObjectSink`); the low-level access is in
  `elykseer-base` (`davaccess`, `sftpaccess`, `imapaccess`, `rcloneaccess`). Values that reach a command
  or an argument vector are checked in the configuration. SMB and NFS are not added: mount the share
  and use an FS sink
- "lxr_audit": new option `--repair`: a lost copy is written again, a damaged one removed and written
  again, from a healthy copy that has the recorded hash. Nothing on a sink is touched without such a chunk
  (proved)
- "lxr_distribute", "lxr_restore": `GET` asks a second sink for a chunk that takes longer than twice
  the 95th percentile of the transfers of its sink (needs `-m`), and the first verified result wins;
  the other transfer is cancelled. A cancelled transfer lowers the estimate of its sink but is no failure
- "lxr_restore --sources": the chunks of an assembly are fetched when the assembly cache reads it
  (`Assembly.recall`), not all before the restore. A file that is not restored fetches nothing
- conformance tests of the sinks (`test/test_sinks.sh`): against local stand-ins in `dune test`, against
  the real servers with `docker/sinks/run.sh` and in the CI job `Sinks`

### Fix

- IMAP: only messages with exactly the wanted subject are used. The search of Dovecot 2.4 also returns
  messages with a similar one
- S3: the region that signs a request was taken from the host name also for IP addresses and hosts
  that do not name one (`s3.example.com` gave region `s3`), so servers that check it refused every request;
  now a label that looks like a region (`eu-west-3`) or `us-east-1`

### Change

- needs `elykseer_crypto` >= 3.0.3, the first with HMAC-SHA3-256; the base image is now version 7
- building needs a libcurl with SFTP (libssh2) for the SFTP sink: on macOS build `curl` (ocurl) against
  Homebrew curl, see the README
- `elykseer_base` depends on `base64` and `yojson`

## [0.10.4] - 2026-12-04

### Change

- AssemblyCache: decrypted assemblies are held as sealed, linearised slots (`elykseer-base/slot_core.*`,
  `Slot`): one SIMD transpose when an assembly is loaded, reads are a copy plus an XOR of the keystream;
  the cache no longer keeps them in plaintext. Slots are sealed with AES-256-CTR (default) or ChaCha20,
  with a random key per process and a random nonce per slot. Restoring a 200 MB file with 64 MiB
  assemblies: 3.4-4.1 s -> 1.95 s. See `doc/05a_Sealed_Slots.md`
- "lxr_restore": new options `--cipher`, `--threads` and `--no-seal`; environment `LXR_CIPHER`,
  `LXR_THREADS`, `LXR_SEAL`
- "lxr_distribute": plan, copies and retries are now Coq code (`theories/Distribution.v`). Transient
  failures are retried with exponential backoff, configurable per sink (`retry`: `max_attempts`,
  `base_delay_ms`, `max_delay_ms`, `deadline_ms`); GET succeeds if every chunk was restored from at least
  one sink
- "lxr_distribute": new option `-D <db>`: `PUT` records which sink holds which chunk, with the SHA3 of the
  encrypted chunk and of its 16 KiB segments (new relation `relchunks`); `GET` without weights fetches the
  chunks from the recorded sinks. Sink names must be unique, a name used twice is a configuration error
- logs and reports show only the first 8 characters of assembly ids; "lxr_distribute", "lxr_audit" and
  "lxr_chunks" read the id from stdin with `-a -`
- new tools "lxr_audit" and "lxr_probe": check that the sinks still hold the recorded chunks, by size, by one
  16 KiB segment (`--sample`) or in full (`--full`), and report lost or damaged copies, assemblies at risk
  and, with `cost` in the sink configuration, costs. The results are kept in their own repository
  (new relation `relmetrics`, `-m`). The verdict and the selection are proved Coq code
- "lxr_distribute": `-d GET -D` without weights asks the sinks which chunks they hold if the assembly has
  no record, and records the answer if every sink gave one
- "lxr_distribute": a sink configuration that cannot be read is reported as an error (exit code 2)
- "lxr_distribute": `-d GET` fetches every chunk from one sink, chosen by measured latency and bandwidth,
  recent failures and price, checks it against the recorded hash and falls back to the other sinks; the
  sinks transfer in parallel. The selection is proved Coq code
- a fetched chunk is received into a temporary file, verified, and only then moved to its place. A local
  chunk that differs from the record is fetched again, and kept as `*.corrupt` once replaced
- "lxr_distribute": a `GET` that finds an assembly without a record records the copies without hashes
  (it took them from the local chunk directory, where a chunk may be damaged); a `PUT -D` adds them
- "lxr_distribute": new options `-m <metrics>` (transfer measurements, in relation `relmetrics`) and
  `--dry-run` (plan and cost)
- "lxr_restore": new option `--sources sinks.json` (with `-m`, `--insecure`): missing chunks are fetched
  from the sinks before restoring
- sink configuration: new optional keys `roles`, `hints`, `cost.put-per-1000` and `defaults.time-value`;
  an unknown sink `type` is named in the error
- filesystem sinks: a chunk is written to a temporary file and renamed
- **breaking:** "lxr_distribute" without `-D` requires `-n`; it defaulted to 16, which silently left out
  chunks of larger assemblies. With `-D` the number comes from the database
- format: no random header in new assemblies, data starts at apos 0 (leftover from AES-CBC; with
  AES-256-GCM and a fresh key/nonce per assembly it added nothing). Existing assemblies restore
  unchanged since each block stores its own `blockapos`.

### Fix

- **data loss:** if a full assembly could not be written during a backup, "lxr_backup" kept appending to
  the same, possibly already encrypted, buffer. It now aborts, saves no meta data and exits with code 1
- if the last assembly cannot be written at the end of a backup, "lxr_backup" aborts without saving meta
  data
- a file that fails during its backup no longer rolls the cache back; assemblies finalised while reading it
  keep their keys
- "lxr_backup": an `Elykseer_base.Assembly.Content_error` now aborts the run; before, it continued with
  the next file
- "lxr_restore" exits with code 1 if the output directory does not exist

### Incompatible

- requires elykseer-crypto >= 3.0.1 (stream ciphers)
- library API: `EnvironmentWritable.backup`, `AssemblyCache.iterate_write_queue`, `AssemblyCache.flush`,
  `AssemblyCache.close`, `Processor.file_backup`, `Processor.close` and related functions return `option`;
  `None` means an assembly could not be written and the state must be discarded
- library API: `Assembly.restore` and `assembly_get_content` use the sealed slot type

### Proofs

- CheckApos: prove the incremental (cnum, cidx) stepping in `assembly.cxx` equals the closed-form
  striped index `(pos mod nch) * chunksize + pos / nch` (`incremental_eq_stripe`)
- CheckApos: prove the striped index is a bijection on `[0, nch * chunksize)` (`stripe_range`,
  `unstripe_stripe`, `stripe_unstripe`, `stripe_injective`)
- Distribution: proofs on the plan (every chunk is covered, group sizes follow the weights) and on the
  retry schedule (bounded attempts and delays, deadline respected, one result per planned copy)
- Distribution: proofs on replication: the exact number of sinks that hold a chunk (`copies_exact`);
  weights summing to `k` times the number of chunks give at least `k` copies (`plan_replicas`)
- Distribution: the plan of a `GET` from the record only asks a sink for a chunk it holds, and plans every
  chunk that a configured sink holds (`plan_get_only_holders`, `plan_get_covers`)
- trust base (`Assumptions.expected`): axiom `adopt_sealed` and type `sealed_slot` replace the identity
  cast `id_assembly_plain_buffer_t_from_buf`

### Test

- unit tests for sealed slots (`test/testSlot.ml`, standalone `qa/bench/slot_test.cpp`) and for failing
  backups; command line tests for the new exit codes and for retries in "lxr_distribute"
- QuickChick tests for the distribution (`theories/tests/quickchick.sh`)

### Build

- container images are published to ghcr.io; the base image is built only if its `BASE_VERSION` tag does
  not exist yet
- GitHub workflows renamed to `*.yaml`

## [0.10.3] - 2026-11-12

### Fix

- restore_assembly takes a config now; saves an assembly buffer
- Utilities.rnd256 not used anymore in Processor.file_restore
- light speedup by not compute division and remainder on each byte
- look up metadata once in "lxr_restore"
- check minimal length in `mk_cid_subdir`
- simplified file permission derivation
- clean helper.cxx and move it to elykseer_base
- remove unused rqueuesz and wqueuesz
- remove commented out proofs and dead code
- weights in "lxr_distribute"
- "lxr_backup": commit all at once at the end not every file and key
- AssemblyCache: check block checksum when reading

### Change

- the argument '-n' is now unused in `lxr_restore` and marked obsolete 

## [0.10.2] - 2026-10-19

### Changes

- dep type "Nchunks"
- introduce property-based tests in OCaml

## [0.10.1] - 2026-10-05

### Security

- "lxr_restore" keeps restored files below the output directory (`-o`): leading `/` is dropped (an absolute name is restored relative to `-o`, like tar), names containing `..` and paths escaping through symlinks are refused
- "lxr_distribute" accepts only `https`, `http` only to localhost/loopback; credentials can be read from environment variables (`access-key-env`, `secret-key-env`); a sink configuration with inline secrets must not be readable by group or others (`chmod 600`); `--insecure` disables these checks
- "lxr_distribute" exits with code 2 on an invalid sink configuration instead of silently skipping the sink
- tests and documentation (`doc/07_Keys_and_Nonces.md`) for the uniqueness of key and GCM nonce per assembly
- the assembly id (aid) is derived from 256 random bits instead of 32 bits plus time and host name; a collision would have replaced the key of an earlier assembly
- C glue (`elykseer-base/assembly.cxx`): the error paths returned without `CAMLreturn`, which corrupted the GC roots and hung the program at the next garbage collection

### Fix

- **data loss:** the GCM tag could overwrite up to 15 bytes of a block in the last rows of a full assembly (data is striped over the chunks, the tag is in the last 16 bytes of the last chunk); the last 16 rows (16 × nchunks bytes) are now reserved. Affected files of 0.10.0 archives fail to restore with a checksum error, see `doc/09_Operations.md`
- "lxr_backup" crashed with a stack overflow for 145 to 256 chunks per assembly (`-n`); the random header is limited to 128 bytes. `Conversion.i2n`/`i2p` raise `Invalid_argument` on negative input instead of looping
- "lxr_backup" returns exit code 1 if a file could not be read or backed up, or if a block refers to an assembly without key; a missing file no longer aborts the run with an exception
- "lxr_distribute" returns exit code 1 if any chunk failed; result codes are negative on failure; HTTP errors on GET are no longer written as chunk files, short chunks are removed; GET into a new chunk directory creates the subdirectories
- copying data into or out of an assembly reported a rejected copy as 0 bytes written; it now raises `Elykseer_base.Assembly.Content_error`, the file is reported as failed (exit code 1)
- errors when storing keys or file meta data (`Relkeys.add`, `Relfiles.add`) were only printed; they are returned as `result` and make "lxr_backup" exit with code 1
- "lxr_restore", "lxr_relfiles" and "lxr_relkeys" refuse a database path without database (exit code 2) instead of silently creating an empty one; "lxr_backup" notes when it creates a new database

### Change

- "lxr_backup" and "lxr_restore" require `-x` and `-d`, "lxr_relfiles" and "lxr_relkeys" require `-d` (the database used to default to a temp directory, where keys could be lost); "lxr_distribute" requires `-a`, `-x`, `-c` and weights; all tools warn when the default identifier is used and show a proper usage line
- "lxr_distribute": removed option `-j`, it had no effect
- `-n` outside 16–256 is a usage error (exit 2) in "lxr_backup", "lxr_restore", "lxr_distribute" and "lxr_chunks"; it was silently clamped before
- the sink configuration parser moved to `Elykseer_utils.Sinkconfig`
- "lxr_restore --verify": restores into a temporary directory and compares each file with its checksum from the meta data; without file names all files of the identifier are checked (finds files damaged by the 0.10.0 bug)
- `Relfiles.hashes` lists all file hashes of an identifier
- removed unused code: `Elykseer_utils.Utils` (with the broken JSON of `as2j`), `Actrl`, `Zip`
- `Env.consolidate_files` groups blocks by file in one pass (was quadratic)

### Documentation

- `doc/08_Format.md`: assembly layout, encryption, identifiers, meta data database
- `doc/09_Operations.md`: what to back up, protecting the key database, restore drills, exit codes, failure modes, upgrading from 0.9.x and 0.10.0
- README: Docker quickstart, threat model, current usage of the tools; removed the section about "lxr_compare" (no longer exists); documentation URL in `dune-project`

### Test

- unit tests for decryption failures (tag, first byte, wrong ivec, truncated), header size, full assembly restore, `Env.consolidate_files`, `Fsutils`, sink configuration, `Relutils`, `Relfiles`
- command line tests (`test/test_cli.sh`, run by `dune test`): exit codes, no partial file after a failed restore, incremental backup, distribute PUT/GET
- coverage with bisect_ppx: `bash test/coverage.sh`; CI (Forgejo IT) runs `dune test` and the coverage report
- `test/test_incremental.sh` repaired (used the removed `lxr_incremental` and the removed field `localid`)
- `EXAMPLES.md` is executable: its `sh` blocks are run by `test/test_examples.sh` in the IT workflows

### Build

- removed the Tekton pipeline (`.tekton/`), it is no longer used
- Docker images: base image pinned by version and digest, all third-party `git clone`s pinned to commits
- prebuilt Boost/zlib tarballs are verified against `docker/prebuilt/SHA256SUMS`; provenance and rebuild script in `docker/prebuilt/`
- GitHub Actions bumped and pinned to commit SHAs; semgrep runs on `ubuntu-latest`; Docker publish builds `docker/Dockerfile` with the required build context and signs with cosign v3
- GitHub workflows CI (proofs, extraction check) and IT (tests, coverage, examples, roundtrip, verify), mirroring Forgejo; the CI image is pinned by digest in both
- Dockerfiles: `CMD` in JSON form; `bisect_ppx` in the base image
- the main image contains only a shallow clone of the built commit; before, the whole `.git` of the build machine (all branches, reflogs, remotes) was in an image layer
- `docker/docker-bake.hcl` builds base and main image together

## [0.10.0] - 2026-10-04

### Change

- assemblies are encrypted with AES-256-GCM instead of AES-256-CBC; the last 16 bytes of an assembly hold the authentication tag
- the assembly id (aid) is bound to the encryption as additional authenticated data (AAD)
- the GCM nonce is the first 12 bytes of the 16-byte ivec; the key information format is unchanged
- the random header of an assembly is now up to 128 bytes (as in elykseer-rs)

### Fix

- decryption fails explicitly on a wrong key, a wrong aid, or tampered/corrupted data, instead of returning garbage
- log levels disabled in the tracer no longer skip the traced computation; "lxr_backup" without "-v" did not write any chunks
- "lxr_restore" checks that a file was completely restored; an incomplete file is removed, the failure is reported, and the exit code is 1
- the Relkeys tests are run again (Alcotest.run exited the process before)

### Incompatible

- archives written by 0.9.x (AES-256-CBC) cannot be decrypted by this version
- requires elykseer-crypto with module Aes256gcm

## [0.9.16] - 2026-10-03

### Change

- upgraded to OCaml 5.2.1
- upgraded to Rocq 9.0.0

## [0.9.15] - 2025-04-18

### Added

- export metadata as XML in utilities "lxr_relfiles" and "lxr_relkeys"
- provided XML schema for validating XML data


## [0.9.14] - 2024-11-05

### Change

- field "localid" removed from structure "keyinformation"
- the utility "lxr_relfiles" now outputs file meta data in CSV format


## [0.9.13] - 2024-07-14

### Fix

- adapt Dockerfile


## [0.9.12] - 2024-05-24

### Added

- tracing messages to log output
- binary-only Docker image
- enable deduplication in backup of directory (_lxr\_backup_ flag '-D')

### Fix

- fixing a bug in dependency _ml-cpp-filesystem_ that prevented restoring files in subdirectories


## [0.9.11] - 2024-05-13

### Added

- deduplication at file level, checked by comparing file checksums, and at level of single block, checked by comparing block's checksum, vs. meta data


## [0.9.10] - 2024-04-30

### Added

- **Breaking:** _fileinformation_ now contains new field _fhash_
- all identifiers depend on _myid_


## [0.9.9] - 2024-02-18

### Fix

Simplified code base and updated documentation


## [0.9.8] - 2024-02-04

### Added

Processor for read and write requests towards a cache


## [0.9.7] - 2024-02-03

### Added

Key-value store: _KeyListStore_ and _FBlockListStore_


## [0.9.6] - 2024-01-29

### Added

_EnvironmentWritable_ and _EnvironmentReadable_


## [0.9.5] - 2024-01-14

_Started the changelog with this version_

### Added

- [CHANGELOG.md](CHANGELOG.md) was added

### Fix

- **Breaking:** Configuration.my_id is now a string so it allows for more readable identification. ([b99d286](https://github.com/eLyKseeR/elykseer-ml/commit/b99d286df15f345d6029c998d5fc7f8a4cebba53))


----

[0.9.5]: https://github.com/eLyKseeR/elykseer-ml/releases/tag/v0.9.5