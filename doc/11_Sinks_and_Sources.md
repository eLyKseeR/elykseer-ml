[Content](00_Content.md)

# Sinks and sources — plan

Status: **phase 1 (§12) is implemented**, the rest is a proposal. This document plans (1) a record of which sink holds which chunk, (2) checking
that the sinks still hold what they should, and (3) **sourcing** chunks from several places, with
access latency, transfer speed and cost, so that faster and cheaper sources get priority. It also
lists further sinks (WebDAV, SFTP, IMAP, NFS, SMB, …).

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

Today:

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

To add, for probing and discovery (`lookup A` = found a value, missing, or unreachable with a code):

```coq
    Parameter size : K -> Sink -> (Sink * lookup N).
    Parameter get_range : K -> N (* offset *) -> N (* length *) -> Sink -> (Sink * lookup buffer).
```

| sink | `size` | `get_range` |
|---|---|---|
| FS | `file_exists`, `file_size` | `fseek`, `fread` (`theories/Cstdio.v`) |
| S3 | `HEAD` | `GET` with a `Range` header; expects 206 |

### 3.3 Adding a sink

A new kind of sink is:

1. a Coq module implementing `SINK`, with its decisions and theorems as for `FSSink` / `S3Sink`,
2. a few low-level axioms and their OCaml implementation,
3. a constructor in `sink_type` and the matching branches (`copy_chunk`, `sink_policy`),
4. a parser in `sinkconfig.ml`.

Rules every sink follows:

* `get` leaves either a chunk of exactly 262 144 bytes or nothing.
* `put` is atomic where the protocol allows it (temp name + rename), otherwise the size is checked
  afterwards.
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
| **WebDAV** | curl: `PUT`, `GET`, `HEAD`, `MKCOL`, `PROPFIND` | `<url>/<key>` | Nextcloud/ownCloud, Apache mod_dav; create collections on demand | 4 |
| **SFTP** | curl `sftp://` (libssh2) | `<path>/<key>` | key-based auth; `known_hosts` required unless `--insecure`; rename for atomicity | 4 |
| **rclone** | subprocess `rclone rcat` / `rclone cat` / `rclone lsf` | `<remote>:<path>/<key>` | covers ~70 providers (Azure, Drive, Dropbox, …); one process per transfer | 4 |
| **IMAP** | curl `imaps://`: `APPEND`, `UID SEARCH SUBJECT`, `UID FETCH` | one message per chunk, subject = key, chunk as base64 attachment (≈ 350 KiB) | slow, but replicated by mail providers; mailbox quotas | 4 |
| **SMB** | mount + FS; libsmb2 only dynamically linked | `\\share\path\key` | curl's SMB is SMBv1 only; libsmb2 is LGPL-2.1, so dynamic linking only ([13](13_License_Audit.md#5-consequences-for-the-plans-in-docs-1012)) | 4 |
| **NFS** | mount + FS; libnfs only dynamically linked | `<export>/<key>` | the mount route needs no code; libnfs is LGPL-2.1 | 4 |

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

* Different sink entries need not be different storage, and sink names are not checked for
  uniqueness.
* `FSSink.put` reports `Present` when a file of the right size exists, and `S3Sink.put` always
  overwrites. A corrupt FS copy of the right size must be deleted before it can be replaced.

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
* A copy reported as `Present` is recorded too: an FS sink only compares the size (§5.1), checking
  the content is phase 2.
* The history of the distribution is the git log of the database.
* The entry only changes when the placement changes. Check results go to `relmetrics` (§6.2), so
  audits do not grow the database that holds the keys.
* Hashes are computed from the local encrypted chunk. They allow **per-chunk verification** of
  anything fetched from a source (problem 3), and the segment hashes allow checking a part of a
  chunk without downloading it (§7).
* The manifest stays local. The `aid` in it never reaches a sink.
* Limit: no writing while `lxr_backup` writes to the same database.

### 5.3 Execution

The Coq scheduler stays as it is. For parallel transfers, run one `run` per sink in its own thread;
the theorems hold per sink plan. This needs the client table in `s3access.ml` to be per thread, and
a check that the runtime lock is released during transfers.

---

## 6. Sourcing (GET)

### 6.1 Which sources hold which chunk

1. **Manifest** (`relchunks`) — used by `-d GET -D <db>` without weights: `plan_get`, with
   `plan_get_only_holders` and `plan_get_covers`.
2. **Weights replay** — with the old `-d GET <weights>` arguments, compute the same placement as
   before (backward compatibility).
3. **Discovery** (phase 2) — otherwise ask the sinks with `size`, and record the answers in the
   manifest.

The local chunk directory is itself a source: a chunk that is already there is `Present`.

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
  "updated": "2026-12-05T17:00:00Z",
  "get": { "lat_us": "52000", "bw_bytes_s": "48000000", "p95_us": "90000",
           "samples": "412", "ok": "410", "failed": "2", "consecutive_failures": "0" },
  "put": { "lat_us": "61000", "bw_bytes_s": "21000000", "p95_us": "140000",
           "samples": "160", "ok": "160", "failed": "0", "consecutive_failures": "0" }
}
```

```json
{
  "version": { "major": "0", "minor": "11", "build": "0" },
  "copies": [
    { "key": "ab/cd/<cident>.lxr", "sink": "s3_aws", "result": "ok", "mode": "range",
      "checked": "2026-12-05T17:00:00Z", "verified_full": "2026-11-01T09:00:00Z" }
  ]
}
```

One commit per run; the history is the git log, there is no per-run subtree.

| statistic | how | use |
|---|---|---|
| `lat` — time to first byte | EWMA, α = 0.2 | access cost |
| `bw` — bytes / transfer time after first byte | EWMA, α = 0.2 | transfer cost |
| `p95` of total time | streaming quantile (P² algorithm) | hedging threshold |
| success rate, consecutive failures | counters | penalty, circuit breaker |
| sample count, last update | counters | confidence, decay |

* **Priors:** `hints` from the configuration, or defaults per sink kind (e.g. FS 0.1 ms /
  1000 MB/s, remote S3 50 ms / 50 MB/s, SFTP 30 ms / 30 MB/s, IMAP 300 ms / 5 MB/s). A prior counts
  as a few pseudo-samples, so measurements take over quickly.
* **Decay:** samples older than a half-life (default 7 days) weigh less.

### 6.3 Choosing a source per chunk

Time and money of fetching chunk `c` from source `s`:

```
t1(s)    = lat(s) + 262144 / bw(s)
T(s)     = inflight(s) · t1(s) + t1(s)
C(s)     = 262144 / 1e9 · egress-gb(s) + get-per-1000(s) / 1000
score(s) = (T(s) + time-value · C(s)) · (1 + penalty(s))      penalty grows with recent failures
```

`time-value` is the number of seconds one accepts to wait to save one unit of currency (default
3600; `0` ignores cost). A missing `cost` counts as 0. With the illustrative S3 prices of §9, `C`
adds about 0.09 s per chunk, more than the transfer time of a fast remote sink, so a free source
wins unless it is clearly slower. Scores use integer units (µs, millionths of the currency), so that
the selection can be a Coq function.

Storage and upload costs do not change the choice of a source. They are shown by
`lxr_distribute --dry-run` (upload and monthly cost of a plan) and in the audit report. Weights
remain the user's decision. Not modelled: free tiers, minimum storage duration.

Algorithm for one assembly (all `n` chunks needed):

1. For every chunk, candidates = sources holding it, minus open circuit breakers.
2. **Greedy:** assign the chunk with the fewest candidates first, to the source with the smallest
   `score`, taking already assigned work into account. This spreads the load over several good
   sources.
3. **Exploration:** with probability ε (default 5 %), or when a source has < 3 samples, assign a
   chunk to a non-best candidate, so estimates stay fresh.
4. **Verification:** every fetched chunk is checked against the manifest `sha3` (when known); a
   mismatch counts as failure of that source, is logged with sink name and key, and the chunk is
   fetched from another source.
5. **Circuit breaker:** after `k` consecutive failures (default 3) a source is skipped for a
   back-off interval, then tried with one chunk.
6. **Hedging** (later): if a transfer runs longer than `2 · p95(s)`, start the same chunk on the
   next source; the first verified result wins. This needs cancellable, concurrent transfers.

### 6.4 Integration with restore

* `lxr_restore --sources sinks.json` — before restoring a file, compute the `aid`s of its blocks and
  fetch the missing chunks of those assemblies into the chunk directory. No change to the verified
  restore code.
* Later: hook into `Assembly.recall`, so the `AssemblyCache` pulls on demand — together with the
  tiers proposed in [10_GPU_AssemblyCache §3.5](10_GPU_AssemblyCache.md#35-tiers) (T2 local, T3
  remote sinks).

---

## 7. Checking the sinks: `lxr_probe` and `lxr_audit`

`lxr_audit` is the tool to use. It decides what to check and reports; it has `lxr_probe` do the
access to the sinks.

### 7.1 `lxr_probe`

```
lxr_probe -c sinks.json [--insecure]
```

Stateless: it opens no database. It reads one request per line (JSON) from stdin and writes one
result per line to stdout.

```
in:  {"sink":"s3_aws","key":"ab/cd/<cident>.lxr","mode":"range","segment":7,"sha3":"<expected>"}
out: {"sink":"s3_aws","key":"ab/cd/<cident>.lxr","result":"ok","code":206,"lat_us":48000,"us":51000,"bytes":16384}
```

| mode | checks | download |
|---|---|---|
| `exists` | the object is there and has 262 144 bytes | none |
| `range` | one 16 KiB segment against its hash | 16 KiB |
| `full` | the whole chunk against `sha3` | 256 KiB |

* `result` = `ok | missing | wrong-size | corrupt | unreachable`.
* The input is validated: a `key` must have the form `ab/cd/<cident>.lxr` (no path traversal).
* Exit code 0: all `ok`; 1: at least one other result; 2: usage or configuration error.

### 7.2 `lxr_audit`

```
lxr_audit -d <db> -m <metrics> -c sinks.json -i <myid> [-a <aid>] [--sample P] [--full P]
```

1. Read `relchunks` (all assemblies, or one).
2. Select the copies: never checked and longest unchecked first, plus some at random. `--sample` is
   the fraction checked with `range`, `--full` the fraction checked with `full`; all others get
   `exists`.
3. Start one `lxr_probe` per sink (argument vector, no shell), so the sinks are probed in parallel.
   A request without a result line counts as `unreachable`.
4. Write the results to `relmetrics`.
5. Report: results and latency per sink, healthy copies per assembly, **assemblies at risk** (a chunk
   without a healthy copy), monthly storage cost and the cost of this audit.

Exit codes as for `lxr_probe`. Entries without hashes (no local chunk when they were recorded) can
only be checked with `exists`.

What sampling gives:

* With a fraction `p` of the copies checked and `f` bad copies, the chance to detect at least one is
  about `1 − (1 − p)^f`. Taking the longest unchecked first covers every copy within about `1/p`
  runs.
* A lost or overwritten object is found by any probe. A single damaged segment is found by one
  `range` probe with probability 1/16.
* This detects loss and corruption. It is not a proof of storage against a malicious provider.

`--repair` (later) copies a chunk again from a healthy source, deleting a corrupt copy first (§5.1).

---

## 8. Coq side

Changes to `theories/Distribution.v`:

* **Keep** the plan, the scheduler, `SINK`, `sink_type` and their theorems.
* **Add** `size` and `get_range` to `SINK`, for `FSSink` and `S3Sink`, with their axioms.
* **Add** the probe verdict (size, hash and status code → result) and the sample selection as pure
  functions.
* **Add** the source selection of §6.3, with a proof that a chunk is only assigned to a source that
  holds it, and that every chunk with a candidate is assigned.
* Update `Assumptions.expected`. After extraction, check that `lxr.ml` still contains the new I/O
  calls: extraction can drop a call whose result is not used.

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
* `cost`, `hints`, `roles` and `defaults` are optional. The current parser ignores unknown keys, so
  a 1.1 file also works with today's `lxr_distribute`.
* Sink names must be unique: the manifest and the measurements refer to them. Renaming a sink needs
  an update of the manifest.
* `roles` lets a sink be source-only (e.g. a read-only mirror) or sink-only.
* An unknown `type` gets an error that names the known kinds (today: only "invalid sink
  configuration").
* For further sinks, `Sinkcheck.resolve_secret` applies to every credential field (`<field>-env`)
  and `check_protocol` is per scheme (`https`, `sftp`, `imaps`; plain variants only for local hosts
  or with `--insecure`).

---

## 10. Binaries

* **`lxr_distribute`** — new options: `-D <db>` to record the manifest, `-m <metrics>`,
  `--dry-run` (plan and cost, no transfer); `-d GET` without weights uses the manifest. Note that
  `-d` is already the direction here, so the database gets another letter than in the other tools.
* **`lxr_restore`** — `--sources sinks.json`, `-m <metrics>` (§6.4).
* **`lxr_audit`** (new) and **`lxr_probe`** (new) — §7.

[09_Operations](09_Operations.md) gains their exit codes, the audit as a regular task and the advice
on what to back up, once implemented.

---

## 11. Testing

* **QuickChick** (`theories/tests/DistributionQC.v`): the selection only
  picks sources that hold the chunk and leaves no chunk with a candidate unassigned.
* **Scheduler and selection** with a scripted `copy` and clock, as `fake_run` in
  `test/testUtils.ml`: faster and cheaper sources receive more chunks; exploration keeps estimates
  alive; the circuit breaker opens and closes.
* **Command line** (`test/test_cli.sh`): `GET` from the manifest without weights; delete, truncate
  and bit-flip a chunk in an FS sink and expect `lxr_audit` to report `missing`, `wrong-size`,
  `corrupt` (with `--full 1`); `lxr_probe` rejects a key with `..`.
* **Sink conformance**, against every sink: put/get roundtrip, second put, missing object, size,
  range, no partial object after a killed transfer. FS in a temp directory always; S3 against MinIO,
  later WebDAV, SFTP and IMAP against containers (`docker/`), in a separate CI job.

---

## 12. Phases

| phase | content | done when |
|---|---|---|
| **1 manifest** (done) | `relchunks`, unique sink names, `GET` without weights | restore of chunks with only database, identifier and `sinks.json` |
| **2 check** | `size` / `get_range`, `lxr_probe`, `lxr_audit`, check results in `relmetrics` | a lost or damaged copy is reported |
| **3 sourcing** | transfer measurements, cost in the score, selection in Coq, `lxr_restore --sources`, parallel transfers | faster and cheaper sources measurably preferred |
| **4 more** | WebDAV, SFTP, rclone, IMAP, SMB, NFS; `lxr_audit --repair`; hedging; sourcing inside `Assembly.recall` | each sink passes the conformance tests |

---

## 13. Decisions and open questions

| question | decision |
|---|---|
| erasure coding | no; copies on several sinks through the weights (§5.1) |
| manifest | relation `relchunks` in the meta data database (§5.2) |
| measurements | relation `relmetrics` in its own repository (§6.2) |
| costs | per sink in `sinks.json`, part of the score of a source (§6.3, §9) |
| checking the sinks | `lxr_audit`, which uses `lxr_probe` (§7) |
| where the logic lives | in Coq, as today (§2) |

Open:

* An encrypted copy of `relchunks` on the sinks, for a restore on a new machine without the database
  backup? Today the database backup is needed anyway, it holds the keys.
* When to squash the history of `relmetrics`.
* Chunks distributed before `relchunks` exists: record them by replaying the weights, or by
  discovery with `size`.
