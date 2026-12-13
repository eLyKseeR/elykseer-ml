[Content](00_Content.md)

# Operations: what to keep, how to verify, what can go wrong

## What a backup consists of

| item | option | if lost |
|---|---|---|
| meta data database (irmin git store) | `-d` (`-D` of `lxr_distribute`) | **nothing can be restored**: it holds the encryption keys and the file → block → assembly mapping, and the record of which sink holds which chunk |
| a private key of a recipient of the keyring (GnuPG), and the fingerprint of the signer | `GNUPGHOME`, `--signer` or `LXR_SIGNER` | **nothing can be read**: the entries of the database are encrypted with keys that only the recipients of the keyring can open ([lxr_keyring](../README.md#lxr_keyring---keys-that-encrypt-the-meta-data-of-an-identity)). Make at least two recipients, one of them a recovery key that is kept offline, and copy the private keys off the machine as you would the database |
| chunks | `-x` (and sinks of `lxr_distribute`) | files with blocks in a lost assembly cannot be restored |
| identifier | `-i` | meta data and chunks cannot be found (all identifiers depend on it) |
| number of chunks per assembly | `-n` | assemblies cannot be read; use the same value for backup, restore and distribute (`lxr_distribute` requires it without `-D`, with `-D` it takes it from the database) |
| file names as given to `lxr_backup` | | restore is by name; list them with `lxr_relfiles` |

Record `-i` and `-n` next to the database, they are not secret.

## Protecting the database

The entries are encrypted (see [Format](08_Format.md#meta-data-database)), but the database is what restore starts from, and losing it loses everything. Treat it like the data itself:

- keep it on trusted storage, readable only by the backup user: `chmod -R go-rwx <dbpath>`
- copy it off the machine after every backup run, encrypted, and never next to the chunks; it is a git repository (in `<dbpath>/.git`), so either of these works while no backup is running:
  ```sh
  tar czf - -C "$(dirname "$DB")" "$(basename "$DB")" | age -r "$RECIPIENT" > lxr-db-$(date +%F).tgz.age
  git -C "$DB" bundle create /secure/lxr-db-$(date +%F).bundle --all   # absolute path: -C changes the directory
  ```
- keep several generations: a damaged database copy is only noticed on restore
- distribute with `lxr_distribute -D <dbpath>` and copy the database **after** that: only then does the copy record where the chunks are. Do not run it while a backup writes to the same database

## Restore drill

Run it regularly (e.g. monthly) and after every upgrade, on a different machine if possible, from the off-site copies only:

```sh
MYID=...; NCHUNKS=16
mkdir -p drill/chunks drill/out
# 1. database from the off-site copy (or unpack the tar archive)
git clone --no-checkout /secure/lxr-db-YYYY-MM-DD.bundle drill/db
# 2. chunks from the sinks, for each assembly id (see lxr_relfiles output, column "aid"),
#    from the sinks recorded in the database (without a record the sinks are asked)
lxr_distribute -d GET -D drill/db -a "$AID" -i $MYID -x drill/chunks -c sinks.json
#    chunks distributed without -D: give the same weights as for PUT (e.g. 8 8 for two sinks)
#    lxr_distribute -d GET -a "$AID" -n $NCHUNKS -i $MYID -x drill/chunks -c sinks.json 8 8
# 3. verify all files against their checksums
lxr_restore --verify -x drill/chunks -d drill/db -i $MYID
#    steps 2 and 3 in one: lxr_restore fetches the chunks it needs
#    lxr_restore --verify -x drill/chunks -d drill/db -i $MYID --sources sinks.json
# 4. restore a sample of files and compare with the originals
lxr_restore -x drill/chunks -d drill/db -i $MYID -o drill/out file1 file2
cmp file1 drill/out/file1 && cmp file2 drill/out/file2
```

A drill passes if all commands exit with 0 and the files compare equal.

## Assembly ids

Logs and reports show the first 8 characters of an assembly id; `lxr_relfiles` lists them in full.
`lxr_distribute`, `lxr_audit` and `lxr_chunks` read the id from stdin with `-a -`, which keeps it
out of the process list:

```
echo "$AID" | lxr_distribute -a - -d GET -D "$DB" -i $MYID -x chunks -c sinks.json
```

## Fetching from the sinks

`lxr_distribute -d GET` and `lxr_restore --sources` fetch every chunk from one sink: the one expected
to be fastest and cheapest (see [11 §6](11_Sinks_and_Sources.md#6-sourcing-get)).

- give the same `-m <metrics>` every time: transfers are measured per machine, and a sink that failed lately is left alone for a while. The repository is not needed for a restore
- a chunk is checked against the recorded hash; a sink that delivers something else is named, and the chunk comes from another one. Run `lxr_audit` afterwards
- a chunk is received into a `*.part` file and moved to its place once verified. A chunk in `-x` that differs from the record is replaced by a verified copy and kept as `<key>.<hash>.corrupt`; without a good copy it stays as it is. Delete `*.corrupt` files once they are not needed, and `*.part` files of killed runs
- an assembly without a record has no hashes: `GET` checks a fetched chunk against the tags next to it on the sink (`<chunk>.tag`, written by `PUT`), without tags only its size; chunks that are in `-x` already are only checked for their size. Run `lxr_distribute -d PUT -D` with good chunks to add the hashes
- a sink that does not answer is retried according to its `retry` settings (S3 by default up to 10 minutes) before its chunks are taken from elsewhere
- check prices before a large restore: `lxr_distribute -d GET -D <db> ... --dry-run`

A transfer that takes longer than twice the 95th percentile of the recent ones of its sink (with `-m`) is also asked of the next best sink; the first verified chunk wins and the other transfer is cancelled. That may cost one more request or download. A transfer through curl or rclone is cancelled; a copy between file systems runs to its end. A cancelled transfer on a connection that sends nothing is noticed within about a second.

`lxr_restore --sources` fetches the chunks of an assembly when the restore reads it, so files that are not restored cost nothing.

## Checking the sinks

Run regularly (e.g. weekly), after distributing:

```sh
lxr_audit -d "$DB" -m /var/lib/lxr/metrics -c sinks.json -i $MYID --sample 0.1 --full 0.01
# and write lost or damaged copies again
lxr_audit -d "$DB" -m /var/lib/lxr/metrics -c sinks.json -i $MYID --repair
```

- every recorded copy is asked for its size; `--sample` and `--full` set the fractions that are also read, by one 16 KiB segment or in full. Reading from a remote sink may cost money
- the results are kept in the repository `-m`. It is not needed for a restore: no backup of it is needed, and it may be deleted
- a copy listed as `missing`, `wrong-size` or `corrupt`: run again with `--repair`. A healthy copy is fetched, checked against the recorded hash, and written to the sink; a `corrupt` or `wrong-size` object is removed before. Nothing is changed without a good chunk in hand, and healthy or unreachable copies are never touched. Chunks without a recorded hash, sinks without the role `put` and chunks without a healthy copy are listed as not repaired. In an IMAP mailbox only the messages of that chunk are removed, never others that are marked as deleted
- `AT RISK` means a chunk has no healthy copy left: the files of that assembly cannot be restored from the sinks
- copies recorded without hashes (found by `GET` without a record) are checked against their tags; those without tags only for their size, and the report counts them. A `PUT -D` with the chunks adds hashes and tags
- a sink on an own host can be checked without downloading: install `lxr_respond` there and name the command as `"respond"` of the sink ([11 §7.4](11_Sinks_and_Sources.md#74-remote-challenges-phase-6)). The audit then writes to the meta data database, so not while a backup runs. When it reports copies without a challenge left, run `PUT -D` with the chunks again. After restoring an old copy of the database: `lxr_audit --discard-challenges`

## Exit codes

| tool | 0 | 1 | 2 |
|---|---|---|---|
| `lxr_backup` | all files backed up | a file could not be read or backed up, or a block refers to an assembly without key | usage error |
| `lxr_restore` | all files restored (or verified) completely | a file has no meta data, already exists, escapes `-o`, could not be restored completely (it is removed), or fails `--verify` | usage error, no database |
| `lxr_distribute` | `PUT`: every planned copy is there; `GET`: every chunk is here | a chunk could not be copied (`GET`: from no sink), no configured sink holds it, the measurements (`-m`) could not be written, or the record (`-D`) is damaged, could not be written, or is missing and no sink has a chunk | usage error, invalid sink configuration, `-n` missing without `-D`, `-D` without database or without a key for the assembly |
| `lxr_audit` | every recorded copy is healthy | a copy is missing, damaged or unreachable, nothing is recorded, or a record or the results cannot be read or written | usage error, invalid sink configuration, no database |
| `lxr_probe` | all probes `ok` | another result | usage error, invalid sink configuration or request |
| `lxr_respond` | every challenge answered, also with `missing` | – | usage error or invalid request |

## Failure modes

| situation | what you see | remedy |
|---|---|---|
| chunk missing | restore: `failed to restore file ...: restored 0 of N bytes`, exit 1 | restore with `--sources sinks.json`, or fetch the chunks of the assembly (`lxr_distribute -d GET`) and restore again |
| chunk corrupted or modified | same: GCM authentication fails for the whole assembly | replace the chunk from another sink |
| wrong `-n` | same | use the value from the backup |
| wrong `-i` | `no meta data found`, exit 1 | use the identifier from the backup |
| database missing or wrong path | `no meta data database found at ...`, exit 2 | restore the database from a copy |
| database lost, no copy | — | none; the archive cannot be decrypted |
| file unreadable during backup | `cannot backup file ...`, exit 1; the other files are backed up | fix permissions and run the backup again (unchanged files are deduplicated) |
| backup interrupted | meta data is only written at the end of a run, so the files of that run are not in the database; chunks already written are orphaned | run the backup again |
| encryption or chunk output failed | `no key for assembly ...`, exit 1 | check free space and permissions of `-x`, back up the reported files again |
| archive written by 0.9.x | decryption fails | see [upgrading from 0.9.x](#upgrading-from-09x) |

## Upgrading from 0.9.x

Version 0.10 encrypts with AES-256-GCM instead of AES-256-CBC; there is no converter, 0.9.x archives cannot be read by 0.10.

1. keep the old tools: Docker image `codieplusplus/elykseer-ml:v0.9.16`
2. restore all files from the old archive with the old tools into a staging directory, verify them
3. back up the staging directory with 0.10 into a **new database and a new chunk directory** (or at least a new `-i`): with the old database, deduplication would find the unchanged files in the meta data and keep referring to the old CBC assemblies
4. run a restore drill against the new archive
5. only then retire the old archive

## Upgrading from 0.10.0

0.10.0 could overwrite up to 15 bytes in the last rows of a full assembly with the GCM tag (see [Format](08_Format.md#data-layout-in-an-assembly)). Archives remain readable with 0.10.1, but files with a block at the end of an assembly fail to restore with a checksum error.

1. check all files with 0.10.1 while the originals still exist: `lxr_restore --verify -x ... -d ... -i ...` lists every file that fails
2. back up files that failed again into a new database or with a new `-i`; with the same database, deduplication keeps the damaged blocks
