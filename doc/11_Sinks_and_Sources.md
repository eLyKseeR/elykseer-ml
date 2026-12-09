[Content](00_Content.md)

# Sinks and sources — plan

Status: **phases 1 to 6 (§12) are implemented**. This document plans (1) a record of which sink holds which chunk, (2) checking
that the sinks still hold what they should, and (3) **sourcing** chunks from several places, with
access latency, transfer speed and cost, so that faster and cheaper sources get priority. It also
lists further sinks (WebDAV, SFTP, rclone, IMAP; SMB and NFS through a mount).

---

## 1. Current state

Before phase 1:

| piece | where | what it does |
|---|---|---|
| sink model | `theories/Distribution.v` | `Module Type SINK` (`init`, `put`, `get`, `list_n`), implemented by `FSSink` and `S3Sink`; closed variant `sink_type = S3 \| FS` |
| placement | `chunk_key_of_cid`, `distribute_by_weight`, `plan` | key `ab/cd/<cident>.lxr`; weights per sink, with proofs on coverage and group sizes |
| scheduler | `schedule`, `run_plan`, `run` | every planned copy is tried; transient failures are retried with exponential backoff and a deadline, per-sink `retrypolicy`; proved |
| result | `copy_result`, `run_ok`, `restore_ok` | `PUT` needs every planned copy, `GET` needs every chunk from at least one sink |
| low-level I/O | `theories/Filesystem.v`, `elykseer-base/s3access.ml` | the axioms behind `FSSink` and `S3Sink` |
| configuration | `elykseer-utils/sinkconfig.ml`, `sinkcheck.ml`, `sinks.json` | JSON → `Distribution.sink_type option`; secrets via `*-env`, https enforcement, file mode check |
| binary | `bin/lxr_distribute.ml` | thin wrapper: arguments, configuration, `plan`, `run`, report |

Problems this plan addresses:

1. **No record of placement.** `GET` needs the same weights and sink order as `PUT`.
2. **Sequential transfers**, one copy after the other.
3. **No per-chunk integrity:** a chunk is only verified indirectly when the whole assembly fails
   AES-GCM authentication — a corrupt chunk from one sink cannot be attributed or replaced
   selectively.
4. **No measurements** of latency, speed or errors, and no notion of cost.
5. **No check of the sinks:** nothing tells whether the chunks are still there, until a restore.
6. **Only two kinds of sinks.**

Constraints to keep:

* Chunk names are `SHA3-256(my_id ‖ cid ‖ aid)` (`chunk_identifier` in `MakeML.v`): sinks never
  learn the assembly id or chunk order. Nothing in this plan may leak them to a sink.
* An assembly needs **all `n` chunks** to decrypt.
* Existing `sinks.json` files (version `1.0.0`), command lines and remote layouts must keep working.

---

## 2. Target architecture

```mermaid
flowchart TB
  subgraph bins[binaries]
    D[lxr_distribute]:::b
    R[lxr_restore]:::b
    A[lxr_audit]:::b
    P[lxr_probe]:::b
  end
  subgraph coq[theories/Distribution.v]
    PL[plan · schedule]
    SEL[source selection]
    VER[probe verdict · sampling]
    SK[SINK: FSSink · S3Sink · …]
  end
  subgraph rel[relations, irmin]
    RC[(relchunks<br/>database -d)]
    RM[(relmetrics<br/>repository -m)]
  end
  IO[low-level I/O<br/>Filesystem · s3access · …]
  D --> PL
  R --> SEL
  A -- JSON lines --> P
  A --> VER
  P --> VER
  PL --> SK
  SEL --> SK
  P --> SK
  SK --> IO
  D --> RC & RM
  R --> RC & RM
  A --> RC & RM
  classDef b fill:#eee,stroke:#999
```

* **Coq-centric**, as today: decisions (what to copy, from where, what a probe result means) are
  Coq code; OCaml supplies the low-level access as axioms.
* The new relations live next to the existing ones in `elykseer-utils` (`relchunks.ml`,
  `relmetrics.ml`, same pattern as `relkeys.ml`).

---

## 3. The sink interface

### 3.1 Keys

`chunk_key_of_cid` yields `ab/cd/<cident>.lxr`, independent of the local chunk directory. Each sink
maps the key into its own namespace (`resource` for S3: `/<prefix>/<key>`; `sink_path` for FS:
`<basepath>/<key>`).

### 3.2 Module type

Before phase 2:

```coq
Module Type SINK.
    Definition K := string.
    Parameter CONN : Type.
    Parameter CREDS : Type.
    Definition Sink : RecordSink := sink CONN CREDS.
    Parameter init : configuration -> SMap.t string -> option Sink.
    Parameter put : K -> Sink -> (Sink * copy_result).
    Parameter get : K -> Sink -> (Sink * copy_result).
    Parameter list_n : N -> Sink -> (Sink * list K).
End SINK.
```

Since phase 3 `get` takes the local file to write: `get : K -> string -> Sink -> …`.

Added in phase 2, for probing and discovery (`lookup A` = `Found` a value, `Missing`, or
`Unreachable` with a code):

```coq
    Parameter size : K -> Sink -> (Sink * lookup N).
    Parameter hash_range : K -> N (* offset *) -> N (* length *) -> Sink -> (Sink * lookup string).
```

`hash_range` returns the SHA3 of exactly that many bytes, not the bytes: nothing else needs them,
and no local file is written.

| sink | `size` | `hash_range` |
|---|---|---|
| FS | `is_regular_file`, `file_size`; a missing sink directory is `Unreachable` | `fopen`, `fseek`, `fread` (`theories/Cstdio.v`) |
| S3, WebDAV | `HEAD`; 404 is `Missing` | `GET` with a `Range` header; an answer of another length is `Unreachable` |
| SFTP | the size of the remote file (curl, `NOBODY`); error 78 is `Missing` | `CURLOPT_RANGE` |
| rclone | `rclone lsjson --stat`; exit status 3 and 4 are `Missing` | `rclone cat --offset --count` |
| IMAP | `UID SEARCH` by subject, then the size of the body from `BODYSTRUCTURE`; no message is `Missing` | the message is fetched whole and cut (`shortcut`) |

Added in phase 4, for repair: `remove : K -> Sink -> Sink * copy_result`. It asks for the size first (an
absent object is `Present`: removing is idempotent) and then deletes. `S3`, `WebDAV`, `SFTP`, `rclone` and
`IMAP` are instances of one functor, `ObjectSink`, over a `TRANSPORT` of seven low-level operations (`put`,
`get`, `head`, `range`, `delete`, `list`, and how to classify a status code); `put`, `get`, `size`,
`hash_range` and `remove` and their theorems (`put_copied_is_chunk`, `get_copied_size`, `remove_ok`) are
proved once. A transport says whether a `put` may add a second object (`skip_present`: IMAP).

Changed and added in phase 5: `hash_range` takes a tag key (`""`: SHA3, else the tag of §7.3), and
`put_side` / `get_side` write and read a small object next to a chunk. `get_side` asks for the size
first, so a sink cannot send more than expected.

Limit of the FS sink: a chunk below a directory that cannot be read counts as `Missing`.

### 3.3 Adding a sink

A new kind of sink is:

1. a Coq module implementing `SINK`, with its decisions and theorems as for `FSSink` / `S3Sink`,
2. a few low-level axioms and their OCaml implementation,
3. a constructor in `sink_type` and the matching branches (`put_chunk`, `get_file`, `sink_policy`, …),
4. a parser in `sinkconfig.ml`.

Rules every sink follows:

* `get` writes into the file it is given and leaves there either a chunk of exactly 262 144 bytes or
  nothing. It never writes into the chunk directory's own files (§6.1).
* `put` is atomic where the protocol allows it (temp name + rename), otherwise the size is checked
  afterwards. `put` of the tags happens after that of the chunk. The temporary name differs per sink entry (`<chunk>.<sha3 of the sink name>.part`):
  two entries may share storage and write in parallel.
* Failures are classified as `Retry` or `Failed`; only the former is retried.
* Secrets come only from `Sinkcheck.resolve_secret` (`*-env` first) and are never logged.

---

## 4. Sinks to add

`ezcurl`/`ocurl` is already a dependency, and libcurl speaks HTTP(S), SFTP, SCP, SMB, IMAP(S),
FTP(S). Most new sinks can therefore reuse one transport.

| sink | transport | key mapping | notes | phase |
|---|---|---|---|---|
| **FS** | local file API | `<basepath>/<key>` | exists; also covers *mounted* NFS/SMB/USB | – |
| **S3** | curl + SigV4 | `/<prefix>/<key>` | exists; also Backblaze B2, Wasabi, GCS interop, MinIO | – |
| **WebDAV** (done) | curl: `PUT` to `<name>.part` then `MOVE`, `GET`, `HEAD`, `DELETE`, `MKCOL`, `PROPFIND` | `<basepath>/<key>` | Nextcloud/ownCloud, Apache mod_dav; collections are created on demand; basic authentication | 4 |
| **SFTP** (done) | curl `sftp://` (libssh2): upload to `<name>.part`, then `rename` | `<basepath>/<key>` | key or password; the host key is always checked against `known-hosts`, unless `--insecure` and none is named; needs a libcurl with libssh2 | 4 |
| **rclone** (done) | the `rclone` program: `copyto` + `moveto`, `lsjson --stat`, `cat --offset --count`, `deletefile` | `<remote>:<path>/<key>` | covers ~70 providers (Azure, Drive, Dropbox, …) with the credentials of rclone's configuration; one process per transfer | 4 |
| **IMAP** (done) | curl `imaps://`: `APPEND`, `UID SEARCH`, `UID FETCH`, `UID STORE` + `UID EXPUNGE` | one message per chunk, subject = `[prefix/key]`, chunk as base64 body (≈ 350 KiB) | slow, but replicated by mail providers; mailbox quotas; the mailbox must exist; needs UIDPLUS | 4 |
| **SMB** (not done) | mount + FS; libsmb2 only dynamically linked | `\\share\path\key` | curl's SMB is SMBv1 only; libsmb2 is LGPL-2.1, so dynamic linking only ([13](13_License_Audit.md#5-consequences-for-the-plans-in-docs-1012)); use a mount | – |
| **NFS** (not done) | mount + FS; libnfs only dynamically linked | `<export>/<key>` | the mount route needs no code; libnfs is LGPL-2.1 | – |

---

## 5. Distribution (PUT)

### 5.1 Placement and replication

There is **no erasure coding**. Durability comes from copies on several sinks, which the existing
weights already express: `distribute_by_weight` takes consecutive windows from the chunk list
repeated, each window at most `n` long.

With `n` chunks and `S = Σ min(wᵢ, n) ≥ n`, chunk `i` (from 0) gets `⌊S/n⌋ + [i < S mod n]` copies,
each in a different sink entry. So **`S ≥ k·n` gives at least `k` copies of every chunk, and any
`k − 1` sinks may be lost.** Examples for `n = 16`: weights `16 16` mirror two sinks; weights
`8 8 8 8` give two copies spread over four sinks.

This is proved in `theories/DistributionReplicas.v`: `copies_exact` (the number of sink entries that hold
chunk `i`), `distribute_replicas` and `plan_replicas` (at least `k` of them when `S ≥ k·n`). The
premise is that the `n` chunk keys are distinct, which rests on SHA3 collision resistance.
`test/test_cli.sh` also checks that `GET` succeeds with one of two sinks missing (weights `16 16`).

Limits:

* Different sink entries need not be different storage.
* `FSSink.put` reports `Present` when a file of the right size exists, `ImapSink.put` too (an `APPEND`
  would add a second message), and the others overwrite. A corrupt copy of the right size (`lxr_audit`,
  §7) must be removed before it can be replaced: `lxr_audit --repair` does it.

### 5.2 The manifest: relation `relchunks`

Stored in the meta data database (`-d`), next to `relkeys` and `relfiles`, so it is part of the same
backup. One entry per assembly; numbers are strings, as in the other relations:

```
<myid>/relchunks/<d1>/<aid>          d1 = String.sub aid 4 2, as in relkeys.ml
```

```json
{
  "version": { "major": "0", "minor": "11", "build": "0" },
  "chunks": [
    {
      "cid": "1",
      "key": "ab/cd/<cident>.lxr",
      "sha3": "<sha3_256 of the encrypted chunk>",
      "segments": ["<sha3_256 of each 16 KiB segment, 16 entries>"],
      "copies": [ { "sink": "s3_aws", "stored": "2026-12-05T17:00:00Z" } ]
    }
  ]
}
```

* `lxr_distribute -D <db>` records every successful copy, one commit per run (as
  `Relkeys.add_all`); a repeated `PUT` merges the copies. Without `-D` nothing is recorded, and `-n` is required.
* With `-D` the number of chunks comes from the key of the assembly in the database, and the entry
  lists all of them, also those without a copy.
* A chunk whose hashes differ from the recorded ones keeps its record; `lxr_distribute` reports it
  and exits with 1. A damaged entry is reported, not replaced.
* A copy reported as `Present` is recorded too: an FS sink only compares the size (§5.1);
  `lxr_audit` checks the content (§7).
* The history of the distribution is the git log of the database.
* The entry only changes when the placement changes. Check results go to `relmetrics` (§6.2), so
  audits do not grow the database that holds the keys.
* Hashes are computed from the local encrypted chunk. They allow **per-chunk verification** of
  anything fetched from a source (problem 3), and the segment hashes allow checking a part of a
  chunk without downloading it (§7).
* The manifest stays local. The `aid` in it never reaches a sink.
* Logs and reports show only the first 8 characters of an `aid` (`short_aid`). The databases and the
  listings of `lxr_relfiles` and `lxr_relkeys` hold it in full. `-a -` reads it from stdin, which
  keeps it out of the process list.
* Limit: no writing while `lxr_backup` writes to the same database.

### 5.3 Execution

The Coq scheduler is unchanged. `run` runs the plan of every sink through it, all sinks in parallel
(`parallel_map`, one OCaml domain per sink in `elykseer-base/parallel.ml`; `s3access.ml` keeps a
client table per domain). Every attempt is measured (`timed`). `run_all_result_each`: one result per
planned copy; `run_ok_was_copied`: a reported success is what that sink answered.

---

## 6. Sourcing (GET)

### 6.1 Which sources hold which chunk

1. **Manifest** (`relchunks`) — used by `-d GET -D <db>` without weights and by `lxr_restore --sources`.
2. **Weights replay** — with the old `-d GET <weights>` arguments, the same placement as for `PUT`
   says which sinks hold what (backward compatibility).
3. **Discovery** — for an assembly without a record: every sink is asked for the `size` of every chunk
   (`ask`, `holders`, `holders_have_chunk`). The chunks found are fetched. They are recorded only if
   every sink answered (`all_answered`): a partial record would hide the other copies from the next
   `GET`. The entry has no hashes: a local chunk may be damaged. A `PUT -D` with the chunks adds them.
   A discovered chunk is verified against the tags on its sink (§7.3).

In all three cases the chunk is then fetched from **one** of its holders (§6.3).

The local chunk directory is itself a source (`local_chunk`): a full-size chunk with the recorded
hash, or without a recorded hash, is used as it is. One that differs is fetched again.

A chunk is received into a temporary file next to its place (`<key>.<run>.<sink>.part`), verified,
and only then renamed to the key (`get_verified`, `install`). So an interrupted or wrong transfer
never appears as a chunk. A differing local chunk stays where it is until a verified copy has
arrived; it is then renamed to `<key>.<its hash>.corrupt`, nothing of it is deleted. A killed run may
leave `*.part` files, which may be deleted. Without a recorded hash the chunk is verified against the
tags of the sink it came from (§7.3), and without tags only its size. A local chunk without a record is
still used as it is.

### 6.2 Measuring: relation `relmetrics`

Measurements go into their **own irmin repository** (`-m <path>`). It changes with every run and
holds nothing needed for a restore: it may be deleted or its history squashed.

```
<myid>/relmetrics/transfer/<host>/<sink>      speed depends on the machine that measures
<myid>/relmetrics/audit/<d1>/<aid>            last check of each copy (§7)
```

```json
{
  "version": { "major": "0", "minor": "11", "build": "0" },
  "get": { "lat_us": "52000", "bw_bytes_s": "48000000", "samples": "412", "ok": "410",
           "failed": "2", "consecutive_failures": "0", "updated_s": "1796490000" },
  "put": { "lat_us": "61000", "bw_bytes_s": "21000000", "samples": "160", "ok": "160",
           "failed": "0", "consecutive_failures": "0", "updated_s": "1796490000" }
}
```

```json
{
  "version": { "major": "0", "minor": "11", "build": "0" },
  "copies": [
    { "key": "ab/cd/<cident>.lxr", "sink": "s3_aws", "result": "ok", "mode": "range",
      "checked": "2026-12-05T17:00:00Z", "sampled": "2026-12-05T17:00:00Z",
      "full_checked": "2026-11-01T09:00:00Z", "verified_full": "2026-11-01T09:00:00Z" }
  ]
}
```

One commit per run; the history is the git log, there is no per-run subtree. A `/` in a sink name
becomes `_` in the path.

| statistic | how | use |
|---|---|---|
| `lat` — time to first byte | EWMA, α = 0.2. S3: from curl (uploads: until the transfer starts); FS: 0 | access cost |
| `bw` — bytes / transfer time after first byte | EWMA, α = 0.2 | transfer cost |
| success and failure counts, consecutive failures | counters, per attempt | penalty, circuit breaker |
| sample count, time of the last transfer | counters | confidence, decay |

`recent_us` (optional, older entries have none) holds the durations of the last 20 transfers, newest
first; their 95th percentile (`p95`, needs 5) is what hedging uses (§6.3).

* **Priors:** `hints` from the configuration, or defaults per sink kind (FS 0.1 ms / 1000 MB/s,
  S3 50 ms / 50 MB/s). A prior counts as 3 pseudo-samples, so measurements take over quickly.
* **Decay:** the number of samples halves every 7 days without being renewed.

### 6.3 Choosing a source per chunk

Time and money of fetching chunk `c` from source `s`:

```
t1(s)    = lat(s) + 262144 / bw(s)
C(s)     = 262144 / 1e9 · egress-gb(s) + get-per-1000(s) / 1000
score(s) = ((load(s) + 1) · t1(s) + time-value · C(s)) · (1 + consecutive failures(s))
```

`load` is the number of chunks already given to `s`. `time-value` is the number of seconds one
accepts to wait to save one unit of currency (default 3600; `0` ignores cost). A missing `cost`
counts as 0. With the illustrative S3 prices of §9, `C` adds about 0.09 s per chunk, more than the
transfer time of a fast remote sink, so a free source wins unless it is clearly slower. Scores use
integer units (µs, millionths of the currency): the selection is a Coq function.

Storage and upload costs do not change the choice of a source. They are shown by
`lxr_distribute --dry-run` (upload and monthly cost of a plan) and in the audit report. Weights
remain the user's decision. Not modelled: free tiers, minimum storage duration.

Algorithm for one assembly (all `n` chunks needed):

1. For every chunk, candidates = sources holding it whose circuit breaker allows it. If there is
   none, all holders: an open breaker never makes a restore fail.
2. **Greedy** (`assign`): the chunk with the fewest candidates first, to the source with the smallest
   `score`. This spreads the load over several good sources.
3. **Exploration**, only with `-m` (else nothing would be remembered): a source with fewer than 3
   samples gets chunks first until it has them; else with probability 5 % a chunk goes to another
   candidate than the best.
4. **Rounds** (`fetch`): the assignment is run as a plan (§5.3), the measurements are taken in, and
   every chunk that was not fetched is assigned again without the source that failed, until none is
   left. A source is only left for another after the attempts its `retry` policy allows.
5. **Verification** (`get_verified`): every fetched chunk is checked against the manifest `sha3`,
   or else against the tag on its sink, before it is moved to its place; a mismatch removes the temporary file, counts as
   failure of that source, and is reported with sink name and key.
6. **Circuit breaker** (`breaker`): after 3 consecutive failures a source is skipped for 300 s, then
   tried with one chunk.
7. **Hedging** (`hedges`, `backup_of`, `race`): if the transfer of a chunk runs longer than
   `2 · p95(s)`, the same chunk is also asked of the next best candidate whose breaker is not open; the
   first verified result wins and the other transfer is cancelled. Without measurements (`-m`) there is
   no p95, so no hedging. The primary runs in its own domain, which keeps its connections; a timer
   starts a domain for the other one only if the time runs out. The result of the second sink is one
   more `final` and measurement. A primary that was given up ends as `Failed hedged_out`: it is not
   retried, and `observe` takes it as a slow sample (it can only lower the speed and adds its time to
   `recent`), not as a failure. A second sink that was given up is not measured. Curl and rclone transfers
   are cancelled (the progress callback of curl runs about once a second on a silent connection; rclone is
   killed); `shortcut:` a copy between file systems cannot be, it runs to its end. A hedge costs an
   extra request and download; the score does not count it.

Theorems: `assign_each_once`, `assign_only_holders` (a chunk only goes to a known source that holds
it), `assign_covers` (only a chunk without such a source is left out), `assign_breaker`,
`get_chunks_complete` (every chunk is fetched, or failed on every source that holds it),
`get_chunks_verified` (a fetched chunk had the recorded hash before it was moved to its place); with
hedging: `run_all_covers` (every planned copy has a result), `run_all_ok_was_copied` (also for the result
of a second sink), `backup_other` (the second source is another holder), `p95_measured`,
`observe_recent_bounded`.

### 6.4 Integration with restore

* `lxr_restore --sources sinks.json` — before restoring, the missing chunks of the assemblies of the
  files' blocks are fetched into the chunk directory, from the record or after discovery. A restore
  does not write the database, so it records nothing it discovers. No change to the verified restore
  code. A chunk that cannot be fetched is reported; the restore then decides
  for each file.
* `Assembly.recall` calls `source_chunks` (an axiom, which returns its argument) before it reads the
  chunks, and `lxr_restore --sources` sets the hook of `elykseer-base/source_hook.ml`: the missing
  chunks of an assembly are fetched when the `AssemblyCache` reads it, once per assembly and run. A file
  that is not restored fetches nothing. The records and keys are read before: `recall` cannot wait for
  the database. `shortcut:` one hook per process. Together with the tiers proposed in
  [10_GPU_AssemblyCache §3.5](10_GPU_AssemblyCache.md#35-tiers) (T2 local, T3 remote sinks) this would
  fetch ahead.

---

## 7. Checking the sinks: `lxr_probe` and `lxr_audit`

`lxr_audit` is the tool to use. It selects what to check and reports; it has `lxr_probe` do the
access to the sinks. What a probe result means and which copies are read are Coq functions
(`probe`, `select`).

### 7.1 `lxr_probe`

```
lxr_probe -c sinks.json [--insecure]
```

Stateless: it opens no database. It reads one request per line (JSON) from stdin and writes one
result per line to stdout; anything else goes to stderr.

```
in:  {"sink":"s3_aws","key":"ab/cd/<cident>.lxr","mode":"range","segment":7,"sha3":"<expected>"}
out: {"sink":"s3_aws","key":"ab/cd/<cident>.lxr","result":"ok","lat_us":48000,"us":99000,"bytes":16384}
```

With `"tagkey":"<K_tag>"` instead of `sha3`, the data is compared with the tags on the sink (§7.3). A
chunk without tags is only asked for its size: the result then has `"bytes":0`.

| mode | checks | download |
|---|---|---|
| `exists` | the object is there and has 262 144 bytes | none |
| `range` | also one 16 KiB segment against its hash | 16 KiB |
| `full` | also the whole chunk against `sha3` | 256 KiB |

* The size is always asked first; data is only read from a chunk of the right size. So `range` and
  `full` take two requests.
* `result` = `ok | missing | wrong-size | corrupt | unreachable`; `unreachable` comes with a `code`.
* `lat_us` is the time until the sink told the size, `us` that of the whole probe.
* The input is validated: a `key` must have the form `ab/cd/<cident>.lxr` with 64 hex digits (no
  path traversal), and the sink must be configured.
* Exit code 0: all `ok`; 1: at least one other result; 2: usage or configuration error, or an
  invalid request.

Theorems: `probe_healthy` (`ok` only with the right size and, if data was read, the expected hash),
`probe_damaged` (`corrupt` only for data that was read and differs), `probe_no_answer`.

### 7.2 `lxr_audit`

```
lxr_audit -d <db> -m <metrics> -c sinks.json -i <myid> [-a <aid>] [--sample P] [--full P] [-v]
```

1. Read `relchunks` (all assemblies, or one) and the last results from `relmetrics`.
2. Select the copies (`select`). `--full` (default 0.01) is the fraction read in full, `--sample`
   (default 0.1) the fraction of which one random segment is read; all others get `exists`. Each
   fraction is rounded up and takes the copies read longest ago first (never read before all), plus
   a tenth as many drawn at random. A copy remembered as `corrupt` is always read in full. Copies
   without hashes are checked against their tags (§7.3); the report counts those that have none. Their
   times of the last read advance anyway, so that they do not stay first in line.
3. Start one `lxr_probe` per sink (the one next to `lxr_audit`, else on the `PATH`; argument vector,
   no shell), so the sinks are probed in parallel. A request without a result line counts as
   `unreachable`.
4. Write the results to `relmetrics`, one commit per run. A copy found `corrupt` stays so while its
   sink does not answer (`remember`).
5. Report: every copy that is not `ok`; results and median latency per sink; healthy copies per
   assembly and **assemblies at risk** (a chunk without a copy that is `ok` now, `at_risk`); with
   `cost` in the configuration (§9), the monthly storage cost of the recorded copies and the cost
   of this audit.

Exit code 0: every copy `ok` and no assembly at risk; 1: otherwise, also if nothing is recorded or
a record cannot be read or written; 2: usage or configuration error. Copies on a sink that is not
configured count as `unreachable`.

Theorems: `select_each_once`, `select_reads_hashed`, `select_damaged_full`, `select_all_full`
(`--full 1` reads every copy with hashes), `not_at_risk_healthy`, `at_risk_not_healthy`.

What sampling gives:

* With a fraction `p` of the copies read and `f` corrupt copies, the chance to detect at least one
  is about `1 − (1 − p)^f`. Taking those read longest ago first covers every copy within about
  `1/p` runs.
* A lost or truncated object is found by every run, as every copy is asked for its size. A single damaged segment is found by one
  `range` probe with probability 1/16.
* This detects loss and corruption. It is not a proof of storage against a malicious provider.

`--repair` (phase 4): for every copy that is `missing`, `wrong-size` or `corrupt` (not `unreachable`:
nothing is known about it), on a sink with the role `put`, of a chunk with a recorded hash:

1. the chunk is fetched into a temporary directory from a sink where the probe found it healthy, and
   verified against the record (`get_chunks`, so the sinks are chosen as for a `GET`);
2. `repair_copy` runs for every target, on all sinks in parallel and with their retry policy: it
   refuses unless the local chunk has the recorded hash; it asks the sink again, in full (`probe_full`)
   — a copy that is healthy now is left alone —; an object of the wrong size or content is removed, and
   the chunk is written again and read back. Success means the sink answered with the recorded chunk;
3. the results of the repaired copies go to `relmetrics` as healthy, mode `full`, and the report lists
   what was repaired and why something was not (no hash, role, no healthy copy). The exit code is that
   of the state after the repair.

Theorems: `repair_needs_local` (without a good local chunk the sink is not accessed), `repair_ok`.
The repair does not change `relchunks`: the copies were recorded already.

### 7.3 Tags on the sinks (phase 5)

The SHA3 hashes of §5.2 are only as good as `relchunks`. A tag stored next to the chunk can be
checked without a record: after losing it, or for copies found by discovery (§6.1).

```
K_tag = HMAC-SHA3-256(aid, "lxr chunk tag v1" ‖ chunk_key)
tag   = HMAC-SHA3-256(K_tag, offset ‖ length ‖ bytes)       offset, length: 8 bytes, big endian
```

`aid` and `K_tag` enter the HMAC as their 64 hex digits.

* 17 tags per chunk: the whole chunk, then its 16 segments of 16 KiB. Offset and length are part of
  the input, the chunk key is part of the key: a tag cannot be moved elsewhere.
* Stored as the object `<chunk_key>.tag` (1088 hex digits) next to the chunk, in every kind of sink;
  in IMAP a second message. One mechanism for all sinks, at the price of a request: S3 object metadata
  is not used.
* `PUT` and `--repair` write them; a copy only counts when they were written. A `PUT` over an existing
  distribution adds them. No tags are written for a local chunk that differs from the record
  (`taggable`).
* Chunks without tags stay valid. An object of another size counts as damaged. Only a transient failure
  to read the tags is retried; any other one counts as "no tags" (S3 answers 403 for a missing object
  without the right to list).
* They are read where no hash is recorded: `GET` (§6.1) and `lxr_audit` (§7.2). A damaged tag next to a
  recorded copy goes unnoticed until the next `PUT`.
* The key comes from the `aid` (256 random bits), so no access to `relkeys` is needed. The `aid`
  itself is never sent, and the key differs per chunk, so a sink cannot group chunks by assembly by
  their tags.
* What they do not do: a sink can delete the tags, the chunk is then only checked for its size, as
  before; the AES-GCM tag of the assembly remains the guarantee. `relchunks` and `relfiles` hold the
  `aid`, so the tags protect against sinks, not against somebody who can read the meta data.
* `--repair` still needs a recorded hash.

Theorems: `probe_tagged_healthy`, `put_tagged_ok`, `get_verified_ok` and `get_chunks_verified`
(`passed`: the recorded hash, else the tags if the sink has any).

### 7.4 Remote challenges (phase 6)

`lxr_respond`, a program running close to the data (own host; a plain S3 bucket or mailbox
cannot), computes an HMAC with a key sent to it, and the answer is compared locally: a check
without downloading the chunk.

```
K_i      = HMAC-SHA3-256(aid, "lxr challenge v1" ‖ chunk_key ‖ i)     i in decimal
expected = HMAC-SHA3-256(K_i, offset ‖ length ‖ bytes)                the whole chunk: 0, 262144
```

```
lxr_respond -r <directory>
in:  {"key":"ab/cd/<cident>.lxr","k":"<K_i>"}
out: {"key":"ab/cd/<cident>.lxr","size":262144,"mac":"<HMAC>"}      or "missing": true, or "code": n
```

* It reads a directory laid out like an FS sink (`<directory>/<key>`): the storage of an FS, SFTP or
  WebDAV sink. It only accepts chunk keys, stores nothing and holds no key.
* The sink says how to run it, as `"respond"`: an argument vector, no shell (§9). `lxr_audit` starts
  one per sink, all in parallel with the probes, and sends the requests on stdin.
* With a fixed key the answers could be computed once and replayed after the data is gone; hence a
  key per challenge. Another label than for the tags: whoever gets `K_i` cannot forge a tag.
* The expected answers are kept in `relchunks` with `i`, per chunk. `PUT -D` makes them when a
  sink has `respond`, from a local chunk that has the recorded hash, and tops them up to 16 unused
  ones. New ones need the local chunk: after a `GET`, run `PUT -D` again.
* `i = max(last i + 1, unix seconds)`, so new challenges do not repeat earlier numbers, even after
  an old copy of the database was restored.
* `lxr_audit` uses a challenge where it would read data (`range`, `full`, §7.2) of a copy on such a
  sink; each one reads the whole chunk and counts as a full check. Copies only asked for their size
  are asked at the sink as before. Without a challenge left, the data is read from the sink, and the
  report says so.
* A challenge is committed as used **before** its key is sent. So `lxr_audit` writes to the meta data
  database: not while `lxr_backup` writes to it.
* After restoring an old copy of the database, run `lxr_audit --discard-challenges` and make new
  ones. Nothing detects this by itself. One machine does the remote checks.
* What an answer shows: the program could get the bytes at that moment, not where from. A sink that
  does not answer is `unreachable`.

Theorems: `new_challenges_fresh` (a new number is after the last one and not before the clock),
`challenge_healthy` (`ok` only for the right size and the expected HMAC).

---

## 8. Coq side

Changes to `theories/Distribution.v`:

* **Keep** the plan, the scheduler, `SINK`, `sink_type` and their theorems.
* Done in phase 2: `size` and `hash_range` in `SINK` for `FSSink` and `S3Sink` (new axioms
  `s3_head_object`, `s3_get_range`), the probe verdict, the selection of §7.2 and discovery.
* Done in phase 3: statistics, breaker, selection, rounds and verification of §6, the parallel run of
  §5.3 (new axioms `parallel_map` and `timed`, with their specifications), atomic `FSSink.put`.
  `plan_get` is replaced by `assign`.
* Done in phase 4: `remove`, the functor `ObjectSink` and its four new instances (axioms `dav_*`,
  `sftp_*`, `imap_*`, `rclone_*`, `s3_delete_object`), `needs_repair`, `repair_copy`, `recent` and `p95`,
  `hedges`, `backup_of`, the axiom `race` with its specification, `source_chunks` in `Assembly.v`.
  `run_all` takes the second sinks (`hedge_for`) and keeps `run_all_covers`; `fetch` takes a `round` that
  gets the hedges of the round.
* Done in phase 5: tags (`chunk_tag_key`, `put_tagged`, `get_tags`, `probe_tagged`), `put_side` and
  `get_side` in `SINK` (new axioms `hmac_sha3_256`, `buffer_mac`, `write_file`, `read_file`).
* Done in phase 6: `chunk_challenge_key`, `new_challenges`, `make_challenges`, `respond`,
  `challenge_verdict` (no new axioms).
* Update `Assumptions.expected`. After extraction, check that `lxr.ml` still contains the new I/O
  calls: extraction can drop a call whose result is not used,
  and a `let` bound call runs where it is bound, not where it is used.

---

## 9. Configuration (`sinks.json` 1.1, backward compatible)

```json
{
  "version": "1.1.0",
  "defaults": { "time-value": 3600, "currency": "EUR" },
  "sinks": [
    {
      "type": "S3", "name": "s3_aws",
      "credentials": { "access-key-env": "AWS_ACCESS_KEY_ID", "secret-key-env": "AWS_SECRET_ACCESS_KEY" },
      "access": { "bucket": "mybucket", "prefix": "lxr", "host": "mybucket.s3.eu-west-3.amazonaws.com",
                  "port": "443", "protocol": "https" },
      "roles": ["put", "get"],
      "retry": { "max_attempts": 5, "base_delay_ms": 500, "max_delay_ms": 30000, "deadline_ms": 600000 },
      "hints": { "latency_ms": 40, "bandwidth_mbps": 80 },
      "cost":  { "storage-gb-month": 0.023, "egress-gb": 0.09, "get-per-1000": 0.0004, "put-per-1000": 0.005 }
    },
    {
      "type": "FS", "name": "fs_copy",
      "credentials": { "user": "*" },
      "access": { "basepath": "/data/secure_stick" },
      "hints": { "latency_ms": 1, "bandwidth_mbps": 200 }
    }
  ]
}
```

* The prices are **illustrative**; enter those of the actual contract, all in one currency.
  `bandwidth_mbps` is in MB/s.
* `cost` and `defaults.currency` are used by the selection (§6.3), `lxr_distribute --dry-run` and the
  report of `lxr_audit`. A price that is not given counts as 0, one that is not a non-negative number
  is a configuration error; so are invalid `roles`, `hints` and `time-value`.
* `cost`, `hints`, `roles` and `defaults` are optional. Older versions ignore unknown keys, so a 1.1
  file also works with them.
* Sink names must be unique: the manifest and the measurements refer to them. Renaming a sink needs
  an update of the manifest.
* `roles` lets a sink be source-only (e.g. a read-only mirror: give it the weight 0 for `PUT`) or
  sink-only (never fetched from; discovery and audits still ask it).
* `respond` (optional, any type): the command that runs `lxr_respond` next to the data of the sink
  (§7.4), e.g. `["ssh", "-o", "ConnectTimeout=30", "lxr@box.example.com", "lxr_respond", "-r", "/srv/lxr"]`.
  It is run as it is: whoever can change the configuration file can run programs. A command that hangs
  holds the audit.
* An unknown `type` gets an error that names the known kinds.
* For the other sinks, `Sinkcheck.resolve_secret` applies to every credential field (`<field>-env`)
  and `check_protocol` is per scheme (`https`, `sftp`, `imaps`; plain variants only for local hosts
  or with `--insecure`).
* The sinks of phase 4:

```json
{ "type": "WebDAV", "name": "cloud", "credentials": { "user": "lxr", "password-env": "DAV_PASSWORD" },
  "access": { "protocol": "https", "host": "cloud.example.com", "port": "443", "basepath": "/dav/lxr" } }
{ "type": "SFTP", "name": "box", "credentials": { "user": "lxr", "identity-file": "/home/lxr/.ssh/id_ed25519", "passphrase-env": "SSH_PASSPHRASE" },
  "access": { "host": "box.example.com", "port": "22", "basepath": "/srv/lxr", "known-hosts": "/home/lxr/.ssh/known_hosts" } }
{ "type": "rclone", "name": "drive", "access": { "remote": "gdrive", "path": "lxr", "config": "" } }
{ "type": "IMAP", "name": "mail", "credentials": { "user": "lxr@example.com", "password-env": "IMAP_PASSWORD" },
  "access": { "protocol": "imaps", "host": "imap.example.com", "port": "993", "mailbox": "lxr", "prefix": "lxr" } }
```

  Defaults: WebDAV port 443 (`http`: 80), no base path; SFTP port 22, host key file `$HOME/.ssh/known_hosts`
  (`""` only with `--insecure`), a password or a key or what ssh offers; rclone `path` `""` and the
  default configuration file; IMAP `imaps`, port 993 (`imap`: 143), mailbox `INBOX`, prefix `lxr`.
  Values that reach a command are checked at load time: no control characters, quotes or backslashes in
  paths, mailboxes, remotes; no leading `-` in a host or a remote (it would be an option); an IMAP prefix has
  only ASCII and no brackets. Retry defaults: as S3 (IMAP: 4 attempts, 1 s, a longer deadline).

---

## 10. Binaries

* **`lxr_distribute`** — `-D <db>` to record the manifest, `-m <metrics>`, `--dry-run` (plan and
  cost; nothing is transferred or written, sinks are not asked); `-d GET` without weights uses the
  manifest. Note that `-d` is already the direction here, so the database gets another letter than in
  the other tools.
* **`lxr_restore`** — `--sources sinks.json`, `-m <metrics>`, `--insecure` (§6.4).
* **`lxr_audit`** — also `--repair` (§7.2) and `--discard-challenges` (§7.4).
* **`lxr_respond`** — `-r <directory>`, answers challenges next to the data (§7.4).
* **`lxr_distribute`**, **`lxr_audit`**, **`lxr_chunks`** — `-a -` reads the assembly id from stdin.
* **`lxr_audit`** and **`lxr_probe`** — §7. Exit codes and the audit as a regular task:
  [09_Operations](09_Operations.md).

---

## 11. Testing

* **QuickChick** (`theories/tests/DistributionQC.v`): probe, selection of the copies to check and
  discovery, the assignment of sources and the completeness of the rounds, as stated by their
  theorems.
* **Selection** (`test/testUtils.ml`): faster and cheaper sources receive more chunks; exploration
  keeps estimates alive; the circuit breaker opens and closes; the rounds fall back with a scripted
  round.
* **Command line** (`test/test_cli.sh`): `GET` from the manifest without weights, discovery; fast and
  free sinks preferred, a corrupt copy replaced from another sink, `lxr_restore --sources`,
  `--dry-run`, roles, two S3 sinks in parallel;
  delete, truncate and damage a chunk in an FS sink and expect `lxr_audit` to report `missing`,
  `wrong-size`, `corrupt` (with `--full 1`); `lxr_probe` rejects a key with `..`; the same audit
  against a minimal S3 server (Python, skipped without it) for `HEAD` and ranged `GET`. It checks no
  signatures: that needs the conformance tests below.
* **Sink conformance** (`test/test_sinks.sh`, one script for every sink): put/get roundtrip, second put,
  every copy healthy in full and by segment, a range that differs from its hash, removing (twice),
  a missing, a truncated and a corrupt object found by the audit, a corrupt one found by its tag without
  a record (`GET`, and the audit of a discovered record), `GET` with damaged copies, repair from a
  second sink, no partial object after a transfer killed at three moments (with its process group).
  The sink is damaged behind the back of the tools by `test/sinkctl.ml`. Two runs:
  * `dune test` (`test/servers/run_standins.sh`): FS; S3, WebDAV and IMAP against small Python servers
    (`test/servers/`); SFTP against a user mode `sshd` (also: an unknown host key is refused); rclone with
    its local backend. A sink whose program is missing is skipped with a message.
  * `docker/sinks/run.sh`: the real servers (Apache `mod_dav`, OpenSSH, Dovecot, the Versity S3 gateway
    which checks signatures; rclone through the gateway) from `docker/sinks/compose.yaml`; the CI job
    `Sinks` (`.github/workflows/sinks.yaml`, mirrored in `.forgejo`). It found that the signing region of
    S3 requests was taken from the host name (fixed).
* **Challenges** (`test/test_cli.sh`, `test/testUtils.ml`): one sink with a local `lxr_respond`;
  lost and damaged copies are found and repaired, challenges run out, are discarded and made anew.
* **Hedging** (`test/test_cli.sh`): a sink that turns slow after it was measured; the GET does not wait
  for it and says which transfers were given up. `race` in `test/testUtils.ml`.

---

## 12. Phases

| phase | content | done when |
|---|---|---|
| **1 manifest** (done) | `relchunks`, unique sink names, `GET` without weights | restore of chunks with only database, identifier and `sinks.json` |
| **2 check** (done) | `size` / `hash_range`, discovery, `lxr_probe`, `lxr_audit`, check results in `relmetrics` | a lost or damaged copy is reported |
| **3 sourcing** (done) | transfer measurements, cost in the score, selection in Coq, `lxr_restore --sources`, parallel transfers | faster and cheaper sources measurably preferred |
| **4 more** (done) | WebDAV, SFTP, rclone, IMAP (SMB and NFS: not done, use a mount); `lxr_audit --repair`; p95 and hedging; sourcing inside `Assembly.recall` | each sink passes the conformance tests |
| **5 tags** (done) | HMAC-SHA3-256, tags next to the chunks (§7.3) | a damaged copy is found without a record |
| **6 challenges** (done) | remote program `lxr_respond`, expected answers in `relchunks` (§7.4) | a copy is checked without downloading it |

---

## 13. Decisions and open questions

| question | decision |
|---|---|
| erasure coding | no; copies on several sinks through the weights (§5.1) |
| manifest | relation `relchunks` in the meta data database (§5.2) |
| measurements | relation `relmetrics` in its own repository (§6.2); latency and bandwidth, p95 only with hedging |
| parallel transfers | one OCaml domain per sink (§5.3) |
| SFTP | libcurl with libssh2, not the `sftp` program: ranged reads, one transport with IMAP |
| SMB, NFS | not implemented: a mount and the FS sink (licences: [13](13_License_Audit.md)) |
| repair | replaces in place: the bad object is removed, then written again; only with a verified local chunk |
| costs | per sink in `sinks.json`, part of the score of a source (§6.3, §9) |
| checking the sinks | `lxr_audit`, which uses `lxr_probe` (§7) |
| authenticated checks | HMAC-SHA3-256 with keys derived from the `aid`, per chunk (§7.3, §7.4) |
| remote challenges | `lxr_respond` run by the command `respond` of a sink (ssh); 16 unused challenges of the whole chunk per chunk (§7.4) |
| showing the `aid` | the first 8 characters in logs and reports; `-a -` for stdin |
| where the logic lives | in Coq, as today (§2) |

Open:

* An encrypted copy of `relchunks` on the sinks, for a restore on a new machine without the database
  backup? Today the database backup is needed anyway, it holds the keys.
* When to squash the history of `relmetrics`.
* Entries found by discovery have no hashes: they are checked against the tags, and `--repair` leaves
  them. A `PUT -D` with the chunks adds the hashes. Should `lxr_audit` be able to take them from a
  chunk directory, or repair by the tags?
* HMAC-SHA3-256 is `Elykseer_crypto.Hmac.Sha3_256.string`; its `buffer` variant computes HMAC-SHA-256
  before `elykseer_crypto` 3.0.3 and is not used.
* Challenges: with the chunk at hand (after a repair) a random key would do, without counter and
  expected answers; not implemented. Is a program for storage without a file system (cloud function)
  worth it?
