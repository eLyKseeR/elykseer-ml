[Content](00_Content.md)

# AssemblyCache in GPU memory — design study

Status: **proposal / discussion**. Nothing in this document is implemented yet. Performance
numbers are *estimates* derived from first principles and typical hardware figures, except those
marked "measured", which come from the first CPU benchmark (§2.4); Phase 0 of the
[roadmap](#11-roadmap) exists to replace the rest with measurements.

---

## 0. Summary

* Every read from and write to a plain assembly is a **byte-level transpose** (see §1). The
  current C++ loop does this one byte at a time with two 64-bit divisions per byte and a
  power-of-two stride of 256 KiB. That is slow (**measured 0.1–0.4 GB/s**, §2.4) — but it is
  slow on the CPU *because of how it is written*, not because the CPU is the wrong device.
* On the **warm path** (assembly already decrypted) an optimised **CPU backend** (tiled
  transpose, multi-threading, parallel SHA3-256 verification) makes a restore **10–20× faster**
  than today (gather measured, SHA3 estimated). A SIMD transpose may add more; not yet measured.
* What a discrete GPU adds on top depends on how far the CPU transpose can be pushed: **1–2×**
  if a SIMD transpose reaches the estimated 6–13 GB/s per core (then PCIe is the limit),
  **5–10×** for `n = 256` against the scalar tiled transpose measured so far. Per single 32 KiB
  request the GPU is **slower** than the CPU unless requests are batched. Phase 0 must settle
  this.
* Where the GPU really pays off:
  1. **Capacity** — VRAM is an extra, otherwise idle memory tier. 16 GB of VRAM keeps ~250
     decrypted 64 MiB assemblies hot, each one saving 25–30 ms (local chunks: ~20 ms read, ~6 ms
     decryption) up to seconds (remote sinks) on every cache miss.
  2. **CPU offload** — SHA3 verification and transposes move off the CPU, which stays free for
     AES-GCM, compression and I/O.
  3. **Apple M\*** — unified memory: no copies at all, the GPU works directly on the buffer.
* VRAM **cannot** be protected the way host memory can (no `mlock`, no page permissions you
  control; on some platforms it gets evicted to host RAM or swap). A **sealed mode** that keeps
  VRAM content encrypted under an ephemeral session key and decrypts inside the read kernel is
  proposed. Hardware-protected VRAM only exists on datacenter GPUs in confidential-computing mode.
* Architecture: a small **C ABI** (`lxr_accel.h`), one **plug-in shared library per backend**
  (CPU, CUDA, HIP, Metal, Vulkan), a loader that probes the hardware at start-up, and user
  overrides for backend, device, memory budget and security mode. Thin bindings for C++, OCaml
  and Rust.
* **Option B, if GPU computation does not pay off:** the CPU does every access, and VRAM is only
  an **elastic second-level cache of encrypted assemblies** that grows and shrinks with the free
  VRAM (§3.6). A hit saves the chunk read (local disk or remote sink) and costs a copy plus a
  CPU decryption (~6 ms per 64 MiB, measured). No plaintext and no keys ever reach the GPU, and
  the backend needs no kernels at all — only allocate, free, copy and a memory query.
* **Recommendation:** build the plug-in architecture and the CPU backend first. Then add Option B
  (small, portable, privacy-neutral). Add GPU *compute* backends only once the Phase 0 benchmarks
  show they beat the CPU on real workloads.

---

## 1. How the code works today

### 1.1 Sizes

| item | value | source |
|---|---|---|
| chunk | 256 × 1024 B = **256 KiB** | `theories/Assembly.v` (`chunkwidth`, `chunklength`) |
| chunks per assembly `n` | 16 … 256 | `theories/Nchunks.v` |
| assembly | `n × 256 KiB` = **4 MiB … 64 MiB** | `Assembly.assemblysize` |
| file block | ≤ 32 KiB | `theories/Processor.v` (`block_sz`) |
| GCM tag | 16 B, last bytes of the last chunk | `theories/Cstdio.v` (`tag_len`) |
| random header | ≤ 128 B at the start | `AssemblyPlainWritable.create` |
| read/write queue length | 12 | `theories/AssemblyCache.v` (`qsize`) |

### 1.2 Striping — why the data is "non-local"

`elykseer-base/assembly.cxx`:

```c++
inline long idx2apos (long idx, long nchunks) {
    long cnum = idx % nchunks;      // which chunk
    long cidx = idx / nchunks;      // offset inside the chunk
    return cnum * clength + cidx;
}
```

Seen as a matrix, the plain assembly buffer is stored **row-major** as `n` rows (chunks) of
262 144 columns, but the logical byte stream runs **column-major**:

```
              offset in chunk (cidx) →
             0      1      2      3    …  262143
chunk 0   [  0  ][  n  ][ 2n  ][ 3n  ] …
chunk 1   [  1  ][ n+1 ][2n+1 ][3n+1 ] …
chunk 2   [  2  ][ n+2 ][2n+2 ][3n+2 ] …
  …
chunk n-1 [ n-1 ][2n-1 ][3n-1 ][4n-1 ] …
             ↑ logical bytes 0…n-1 live in the same column, 256 KiB apart in memory
```

Reading a 32 KiB block at logical position `p` therefore touches `n` rows, each with a short run of
`32768 / n` contiguous bytes (2 KiB for `n=16`, 128 B for `n=256`): a **transpose of a
`n × (len/n)` sub-matrix**.

**What the striping does for security.** The striping is a permutation fixed by `n`. Its effect
depends on where the data is:

* **In memory (the subject of this document): no protection.** A plain assembly buffer is
  `n × 256 KiB` long, so anyone who can read the buffer knows `n` and can undo the striping.
  Linearising in VRAM (§3.2) therefore gives nothing away.
* **At rest: dispersal, and `n` is not visible on the sinks.** `n` is stored only in the key
  record (`keyinformation.localnchunks`, next to key and IV in `relkeys`), and chunk names
  `SHA3(my_id ‖ cid ‖ aid)` do not show which chunks belong together. This has two effects:
  * *Dispersal.* AES-256-GCM encrypts in counter mode (`aes_gcm_openssl.cpp`: 96-bit nonce), so
    with key and IV a single chunk can be decrypted on its own, without the tag check. Because of
    the striping, a chunk holds every `n`-th byte of the assembly, not a contiguous piece of a
    file. An attacker who has the keys but reaches only some of the sinks gets interleaved,
    decimated bytes rather than readable file fragments. That is real defence in depth for
    distribution over several sinks. It is not confidentiality in the cryptographic sense:
    low-entropy content such as text can still leak structure even from every 16th byte.
  * *Hidden `n`.* There are 241 candidates (16…256), about 8 bits. Testing a key guess does
    not need `n` (one 16-byte block of one chunk suffices), so it does not lengthen the search
    over the 256-bit key and the unknown nonce. It adds a factor of at most 241 to reassembling
    data *after* decryption. Whoever obtains the key record also obtains `n`, and `n` can be
    narrowed from what a sink observes (the chunks of an assembly are uploaded together; chunk
    counts per sink).
* **Conclusion:** confidentiality rests on AES-256-GCM and on keeping the keys; striping and the
  hidden `n` add dispersal across sinks, not key strength.

### 1.3 Read path (restore)

```mermaid
flowchart LR
  RQ[read queue<br/>≤12 requests] --> EA{ensure_assembly<br/>aid in acenvs?}
  EA -- hit --> GC[assembly_get_content<br/>byte loop]
  EA -- miss --> RC[Assembly.recall<br/>read n chunk files] --> DE[Assembly.decrypt<br/>AES-256-GCM, whole assembly] --> INS[insert at front of acenvs<br/>drop last if > acsize] --> GC
  GC --> CK[SHA3-256 of block<br/>compare bchecksum] --> OUT[write to file]
```

* `acenvs` is a Coq list of decrypted environments, most recently used first, bounded by
  `acsize` (`theories/AssemblyCache.v`, `ensure_assembly`).
* A miss costs: read `n` chunk files + one AES-GCM decryption over the full assembly
  (all-or-nothing: the tag is only checked at the end).
* Every block is verified with SHA3-256 (`Assembly.restore` → `calc_checksum` →
  `Elykseer_crypto.Sha3_256.buffer`).

### 1.4 Write path (backup)

`EnvironmentWritable.backup` → `Assembly.backup` → `assembly_add_content` scatters the block into
the striped writable buffer. When it is full: `finalise_assembly` → `Assembly.encrypt` (AES-GCM)
→ `Assembly.extract` writes the `n` chunk files.

---

## 2. Speed-up estimate

### 2.1 Assumptions

* Assembly of 64 MiB (`n = 256`), the worst case for locality.
* CPU: current x86-64 or Apple M core, AES-NI/VAES or ARMv8 crypto; local NVMe ~3 GB/s.
* dGPU: PCIe 4.0 x16, ~25 GB/s effective per direction; VRAM bandwidth 300–1000 GB/s.
* Kernel launch + small DMA round trip ≈ 10–20 µs.

### 2.2 Per-stage costs (estimates)

| stage (64 MiB) | today | optimised CPU 1 core | optimised CPU 8 cores | dGPU (PCIe 4) | Apple M (unified) |
|---|---|---|---|---|---|
| recall chunks, local NVMe | ~20 ms | ~20 ms | ~20 ms | ~20 ms | ~20 ms |
| AES-GCM decrypt (single stream) | ~6 ms (measured: 11.8 GB/s, OpenSSL 3, 1 core) | ~6 ms | ~6 ms | CPU | CPU |
| upload to device | – | – | – | ~3 ms (overlapped) | 0 |
| gather / linearise | **450–750 ms** (measured) | 80–130 ms scalar (measured), 5–10 ms with SIMD (estimate) | 24–29 ms on 4 threads, scalar (measured); 1–3 ms with SIMD (estimate) | 0.1–0.3 ms | 0.5–1 ms |
| SHA3-256 verification | **60–130 ms** | 60–130 ms | 10–20 ms | 1–3 ms | 2–5 ms |
| result back to host | – | – | – | ~3 ms | 0 |

Why today's gather is slow: two 64-bit integer divisions per byte (`%` and `/` by a runtime
`nchunks`), and a 256 KiB power-of-two stride that maps all `n` rows onto the same L1/L2 cache
sets and touches `n` pages for every `n` bytes. A tiled transpose (e.g. 16×16 or 32×32 byte tiles
with SIMD shuffles) removes both problems. §2.4 shows that the memory pattern, not the division,
dominates once `n` is large.

### 2.3 What that means

| scenario | today | optimised CPU (4–8 cores) | dGPU | Apple M |
|---|---|---|---|---|
| warm: full assembly from cache | 510–880 ms | 40–60 ms scalar; 12–25 ms with SIMD (estimate) | 5–8 ms | 3–6 ms |
| cold: + recall + decrypt | 540–910 ms | 65–85 ms scalar; 40–50 ms with SIMD | 35–40 ms | 30–35 ms |
| single 32 KiB block, warm (`n = 256`) | 170–300 µs | 40–90 µs scalar; 3–5 µs with SIMD | 15–25 µs | 10–15 µs |

* **vs today:** 10–20× on the warm path with the scalar tiled transpose, more with SIMD.
* **dGPU vs optimised CPU:** 1–2× on bulk data if the SIMD estimate holds, 5–10× against the
  scalar transpose; *slower* for single small requests in the SIMD case → batching is mandatory
  (§6.3).
* **Capacity effect:** if the working set is `W` assemblies and the host cache keeps `acsize` of
  them, every access beyond that is a cold miss. With a VRAM tier of 250 assemblies, a restore that
  revisits assemblies (deduplicated data, many small files spread over many assemblies, repeated
  restore drills) saves 25–30 ms per avoided miss locally and far more for remote sinks. For such
  workloads the end-to-end gain can be **5–20×** over the optimised CPU with a small cache.
* Honest caveat: a large **host-RAM** tier gives the same capacity effect when RAM is plentiful.
  The GPU is worth it when RAM is needed elsewhere, when the CPU is the bottleneck (SHA3 + AES +
  compression), or on unified-memory machines.

### 2.4 First CPU measurements: index arithmetic versus memory pattern

The benchmark is [`qa/bench/gather_bench.cpp`](../qa/bench/gather_bench.cpp). It compares ways of
reading logical bytes out of a striped assembly, and checks every variant byte for byte against
the current code. It was run on a shared 4-vCPU Xeon VM at 2.3 GHz; on that machine results vary
up to 2× between runs, so the table gives ranges over five runs. Absolute numbers on real
hardware will be higher; the ratios are what matters.

| variant | idea | `n = 16` | `n = 64` | `n = 256` |
|---|---|---|---|---|
| V0 | current code: `%` and `/` per byte | 0.34–0.38 | 0.31–0.37 | 0.09–0.19 |
| V1 | full table `idx → apos`, 4 B per logical byte, built once per `n` | 1.1–2.1 | 0.7–1.1 | 0.10–0.17 |
| V2 | table of `n` row pointers + running (row, offset) counters, no division | 0.6–0.9 | 0.3–1.4 | 0.12–0.25 |
| V3 | tiled transpose, tile width `16384 / n` bytes per row, 1 thread | 1.9–2.9 | 1.5–2.5 | 0.35–0.86 |
| V4 | V3 on 4 threads (bulk only) | 4.1–5.9 | 4.1–6.0 | 2.3–2.8 |

GB/s; "blocks" (random 32 KiB reads covering the assembly) and "bulk" (whole assembly in one
call) gave similar numbers and are merged here.

**On precomputing `idx → apos` per `n`** (V1):

* The mapping depends only on `n`, so one table serves all assemblies with the same `n`. It
  removes both divisions and helps at small `n` (up to 5× at `n = 16`).
* It does not help at `n = 256`: there the cost is the memory pattern, not the arithmetic. Each
  logical byte comes from a different chunk, 256 KiB away, and all `n` rows fall into the same
  cache sets. A table also adds traffic: 4 bytes of table per byte of data, and its size grows
  with `n` (16 MiB at `n = 16`, 256 MiB at `n = 256`, 180 ms to build).
* The table is periodic: `apos(idx + n) = apos(idx) + 1`. So `n` entries (one row base per
  chunk) carry the same information as the full table. V2 uses that and needs no division, but
  touches memory in the same bad order, so it is no faster at large `n`.
* What helps at every `n` is changing the **order of the accesses** (V3): read a run of
  contiguous bytes from each chunk, write them with stride `n` into a small window that stays in
  L1. The tile width matters: `T · n ≈ 16 KiB` was best in a sweep over 64–4096 bytes.
* On the GPU the same holds: a full table in VRAM costs bandwidth, and integer division by a
  runtime `n` is emulated in software. A 2D launch (one thread per `(chunk, offset)`, §6.2) needs
  neither table nor division; at most an `n`-entry table of page bases in constant memory.

**Next variants for Phase 0:** ~~V5 a SIMD byte transpose~~ (done, §2.5.1); the same for `add_content` (scatter); SHA3-256 on
1 and N threads; the GPU kernels of §6.2; and every variant on real hardware (desktop x86, Apple
M, a server).

### 2.5 First GPU measurements: Metal on Apple M1 Pro

[`qa/bench/metal_bench.mm`](../qa/bench/metal_bench.mm) implements the kernels of §6.2 in Metal
(compiled at run time, Command Line Tools suffice) and checks every output byte for byte against
the CPU reference. Machine: M1 Pro (8 P + 2 E cores, 16 GB, unified memory, ~200 GB/s). Buffers are
`StorageModeShared`, so there is no upload step. Two runs agreed within a few %. Build line is in
the file header. "wall" = encode + commit + wait for one command buffer, i.e. what a synchronous
library call would see.

**Fixed cost.** An empty kernel costs **~200 µs wall** (8 µs on the GPU itself). The estimate of
10–20 µs in §2.1 is too low for a synchronous round trip through `waitUntilCompleted`; a single
32 KiB request costs 230–300 µs wall, against 3–15 µs on the CPU. Batching is mandatory, and
small requests must stay on the CPU (§6.3).

**Linearise** (whole assembly, striped → linear), GB/s on the same machine's CPU in brackets
(`gather_bench`, V3 1 thread / V4 4 threads):

| n | naive per byte | tiled 32×32 | CPU V3 / V4 |
|---|---|---|---|
| 16 (4 MiB) | 0.60 ms (7 GB/s) | 0.65 ms (6 GB/s) | 2.5 / 8.5 GB/s |
| 64 (16 MiB) | 0.8 ms (21 GB/s) | **0.56 ms (30 GB/s)** | 2.0 / 7.8 GB/s |
| 256 (64 MiB) | 9.7 ms (7 GB/s) | **1.7 ms (39 GB/s)** | 1.2 / 3.7 GB/s |

At `n = 256` the tiled kernel is 5.6× faster than the naive one and ~10× faster than 4 CPU threads
(18 ms → 1.7 ms for 64 MiB; the §2.2 estimate was 0.5–1 ms). At `n = 16` the 200 µs launch cost
and the 4 MiB size dominate: no gain. The CPU is not far behind for small assemblies.

**Batched get** (R random 32 KiB requests → one output buffer), wall time:

| R | `n = 256` striped | `n = 256` linear | `n = 64` striped | `n = 64` linear |
|---|---|---|---|---|
| 1 | 240 µs | 230 µs | 227 µs | 240 µs |
| 16 | 290 µs | 240 µs | 245 µs | 255 µs |
| 256 | 8.8 ms (0.95 GB/s) | 0.30 ms (28 GB/s) | 0.75 ms (11 GB/s) | 0.29 ms (29 GB/s) |
| all (2047 / 511) | 72 ms (0.9 GB/s) | **1.07 ms (62 GB/s)** | 1.3 ms (12 GB/s) | 0.40 ms (42 GB/s) |

* **Layout L wins clearly.** Reading straight from the striped pages (layout S, §3.3) on the GPU
  is *worse than the CPU* at `n = 256` (0.9 GB/s vs 1.2 GB/s for one CPU core's tiled
  transpose): per-byte gather at a 256 KiB stride has no locality, and the GPU has no large
  cache to hide it. Linearise once (1.7 ms), then serve from linear pages (62 GB/s). Layout S
  is **no-go** at large `n`.
* From linear pages a batch of ≥ 64 requests (2 MiB) already runs at 8–28 GB/s wall; the
  break-even against the CPU (3–5 µs per block, ~8 GB/s for a 4-thread transpose) is about 64–256
  requests per call, as expected in §6.3 but with a higher floor.

**SHA3-256** of 32 KiB blocks, one thread per block, naive MSL Keccak:

| R | GPU wall | GPU GB/s | 1 CPU core (scalar) |
|---|---|---|---|
| 1 | 10.8 ms | – | 0.17–0.42 ms |
| 256 | 15.8 ms | 0.53 | 42 ms (0.2 GB/s) |
| 2047 | 20 ms | 3.3 | 340 ms (0.2 GB/s); OpenSSL 1 core 88 ms (0.76 GB/s), 8 cores 11 ms (6 GB/s) |

One thread per block has a ~10 ms latency floor (240 sequential Keccak permutations on one lane)
and is ~17× a *portable scalar C* core at 64 MiB. Against **OpenSSL 4.1 on the same M1 Pro**
(`openssl speed -bytes 32768 -evp sha3-256`, uses the ARMv8 SHA3 instructions) the picture is
different: 0.76 GB/s on 1 core (88 ms per 64 MiB), 3.0 GB/s on 4 processes, 6.0 GB/s on 8. The GPU
kernel (3.3 GB/s, 20 ms) is ~4× one core but **slower than 4–8 cores**; §2.2 assumed 2–5 ms. Not yet a result for or against:
the kernel is unoptimised (state in thread memory, no subgroup parallelism; the CPU numbers are
portable scalar C, not the ARMv8 SHA3 instructions or OpenSSL). Parallelising *within* a block
is not possible (sequential sponge), so the gain only comes with many blocks per call.

### 2.5.1 V5: SIMD transpose on the CPU (same M1 Pro)

V5 in `gather_bench.cpp` is V3 with the inner loop replaced by a 16×16 byte transpose (4 perfect
shuffles with `zip1/zip2` on NEON; `unpacklo/hi` on SSE2, checked byte for byte under Rosetta, speed
not measured on x86). Bulk, whole assembly, GB/s, two runs:

| n | V3 scalar 1 thr | **V5 SIMD 1 thr** | V5 4 thr | V5 8 thr | Metal tiled (wall) |
|---|---|---|---|---|---|
| 16 | 2.5 | **13–15** | 26–29 | 27–29 | 6 (4 MiB) |
| 64 | 1.6–1.8 | **7** | 20 | 37–38 | 30 |
| 256 | 0.9–1.4 | **5–6** | 14–17 | 25–29 | 39 (1.7 ms) |

* SIMD gives 4–5× over scalar per core, in line with the §2.2 estimate for a single core.
* 64 MiB at `n = 256`: **13 ms on 1 core, 2.3–2.7 ms on 8 cores, versus 1.7 ms on the GPU**. The
  GPU is ~1.5× faster than all P cores together, ~8× faster than one core. At `n = 16`/`64` the
  8-core CPU is as fast as or faster than the GPU.
* Single 32 KiB block (`n = 256`): 3.9–4.4 GB/s ≈ **8 µs** on one core, against ~230 µs for a
  GPU round trip.
* **Consequence:** the GPU transpose is not a reason to build a GPU backend. A CPU backend with
  the SIMD transpose gets within ~1.5× of it using the otherwise idle cores. What a GPU can still
  add is capacity (VRAM tier on a discrete GPU) and freeing CPU cores.

### 2.5.2 ChaCha20 sealing of the linear slot (Metal, same M1 Pro)

`metal_bench.mm` now also implements the `sealed` mode of §4.3/§6.2: ChaCha20 (RFC 8439, 256-bit
key, 96-bit nonce, block counter = logical index / 64), checked against a CPU reference that
passes the RFC test vector. Two kernels: a **seal pass** over the whole slot (one thread per 64-byte
block; also unseals) and a **batched get that unseals on the fly** (one keystream block per thread,
16-byte vector loads/stores for interior blocks). The key is passed as a 48-byte constant; the
benchmark uses one key and nonce per slot.

| 64 MiB, `n = 256` | wall | GB/s |
|---|---|---|
| linearise (tiled), plaintext | 1.7 ms | 39 |
| seal pass (linear → sealed) | 2.3 ms | 29 |
| **linearise + seal, one command buffer** | **3.7–4.7 ms** | 14–18 |
| CPU reference: OpenSSL ChaCha20, 1 core / 8 processes | 32 ms / 4 ms | 2.1 / 16.7 |
| CPU reference: OpenSSL AES-256-CTR, 1 core | 8 ms | 7.9 |

Batched get of 32 KiB requests, wall time, `n = 256`:

| R | linear, plaintext | linear, **sealed** |
|---|---|---|
| 1 | 265 µs | 245 µs |
| 16 | 258 µs | 254 µs |
| 64 | 276 µs (7.6 GB/s) | 277 µs (7.6 GB/s) |
| 256 | 300 µs (28 GB/s) | 368 µs (23 GB/s) |
| 2047 | 1.06 ms (63 GB/s) | **1.97 ms (34 GB/s)** |

(`n = 64`: 256 requests 0.31 ms plain, 0.37 ms sealed; 511 requests 0.42 vs 0.50 ms.)

* **Sealing costs ~2× on bulk reads, nothing on small batches.** Up to ~64 requests the 200 µs
  dispatch floor dominates; at R ≥ 256 the unseal makes the kernel ALU-bound (ChaCha20 ≈ 30–35
  GB/s on this GPU) instead of bandwidth-bound. Still ~2× above 8 CPU cores of ChaCha20 (16.7 GB/s) and ~16× above one core.
* **Load path doubles** (linearise 1.7 ms → 3.7–4.7 ms with a separate seal pass). A fused kernel
  (keystream XORed while writing the transposed tile) would save one read + one write of the slot
  but needs the keystream by logical index inside the tile; not tried.
* The numbers are cheap enough that sealing does not change the architecture: it is a ~2× tax on
  the GPU-resident path; the sealed get is still ~2× faster than ChaCha20 alone on all 8 CPU cores. If a hardware
  protection mode is available (§4.2), software sealing can be switched off.
* **Not measured:** where the key lives (a host-resident key means sealing only protects against
  VRAM remnants and other processes, not a compromised host, §4.3), key/nonce rotation per slot,
  and the unaligned head/tail handling of the real kernel (the prototype requires 4-byte
  alignment and takes the vector path only for 16-byte aligned requests).

### 2.5.3 CPU sealing gate: fused linearise+seal versus sealed striped (same M1 Pro)

`gather_bench` (built with `-DWITH_OPENSSL`) seals with OpenSSL EVP (`chacha20`, `aes-256-ctr`),
random access by byte offset. **Layout L**: tiled SIMD transpose, then XOR of the 16 KiB window
while it is still in L1 (fused), keystream by logical index. **Layout S**: striped buffer sealed in
place by physical index; a read unseals the run of bytes it needs from each of the `n` rows, then
scatters. All outputs verified byte for byte. `adopt` = cost per assembly load (64 MiB at
`n = 256`), `get` = one 32 KiB read, single thread. Break-even = reads per assembly at which L's
dearer adopt (8 threads) is paid back by its cheaper reads, out of the number of 32 KiB blocks.

| n | cipher | L adopt 1 thr / 8 thr | L get | S adopt 1 thr / 8 thr | S get | break-even |
|---|---|---|---|---|---|---|
| 16 | ChaCha20 | 2.3 / 0.40 ms | 15.6 µs | 1.9 / 0.32 ms | 36 µs | 4 of 128 |
| 16 | AES-256-CTR | 0.8 / 0.22 ms | 4.2 µs | 0.5 / 0.16 ms | 19 µs | 4 of 128 |
| 64 | ChaCha20 | 9.9 / 1.5 ms | 15.7 µs | 8.0 / 1.2 ms | 60 µs | 6 of 512 |
| 64 | AES-256-CTR | 3.9 / 0.79 ms | 4.2 µs | 2.1 / 0.49 ms | 24 µs | 15 of 512 |
| 256 | ChaCha20 | 46 / 6.9 ms | 15.6 µs | 32 / 4.4 ms | 115 µs | 25 of 2048 |
| 256 | AES-256-CTR | 23 / 4.1 ms | 4.2 µs | 9.1 / 1.8 ms | 50 µs | 50 of 2048 |

* **Layout L is confirmed for the CPU.** A sealed read from a linear slot is 2.3–7× cheaper than
  from a sealed striped slot (the striped read pays one keystream restart per row), and the dearer
  load is repaid after 4–50 reads, i.e. 1–3 % of an assembly's blocks.
* **The cipher dominates the read cost.** Sealed L read: 15.6 µs (ChaCha20) vs 4.2 µs (AES-CTR),
  against ~1 µs for the copy alone; the 64 MiB load at `n = 256` takes 6.9 ms vs 4.1 ms on 8
  threads. AES-CTR is 3.7× faster on CPUs with AES instructions (M1, x86 with AES-NI); ChaCha20
  stays the choice where there are none, and for constant-time behaviour independent of hardware.
* Today's unsealed striped read is 170–300 µs per 32 KiB block; every row of the table is faster.

**Verdict (Apple M-series, P0).**

| item | result | go/no-go |
|---|---|---|
| linearise on load, layout L | 1.7 ms per 64 MiB; vs scalar CPU ~10×, vs SIMD CPU 8 cores only ~1.5× (§2.5.1) | layout L: **go**; GPU for this step alone: **no-go** (CPU SIMD suffices) |
| layout S (gather from striped) | 0.9 GB/s at `n = 256`, worse than CPU | **no-go** |
| batched get from layout L | 28–62 GB/s for ≥ 256 requests | go, only batched |
| single small request | ~230 µs vs 3–15 µs CPU | route to CPU |
| SHA3 batch | 3.3 GB/s at R = 2047, 10 ms floor; OpenSSL 8 cores = 6 GB/s | **no-go as is** on M-series; only an optimised kernel could change that |
| sealed mode (ChaCha20) | +2× on bulk get (63 → 34 GB/s), load 1.7 → 3.7–4.7 ms; no cost for small batches | affordable (§2.5.2) |
| dispatch floor | ~200 µs wall | design for async submission; consider `MTLSharedEvent`/completion handlers instead of blocking waits |

Still open for Phase 0: the write path (scatter for `add_content`, the inverse SIMD transpose),
a fused linearise+seal kernel, and the CUDA prototype (the only place PCIe cost versus recall can be
measured). AES-GCM stays on the CPU in the plan, so the cold path is unchanged.

---

## 3. Data layout

### 3.1 Device memory: a slab of chunk-sized pages

At start-up the backend allocates **one** region of the user's budget and splits it into pages of
**256 KiB** — exactly one chunk. Every assembly size is a whole number of pages, so assemblies with
different `n` (the per-key `localnchunks` may differ from the configured value) share the pool
without fragmentation.

```
VRAM budget
┌────┬────┬────┬────┬────┬────┬────┬────┬─────────────┐
│ p0 │ p1 │ p2 │ p3 │ p4 │ p5 │ p6 │ p7 │ …  free list │
└────┴────┴────┴────┴────┴────┴────┴────┴─────────────┘
slot table (device + host mirror):
  slot 3: aid=…a91f  n=16   pages=[p0,p5,p2,…]  layout=L  state=READY  lru=…
  slot 7: aid=…07c2  n=256  pages=[p1,p3,…]     layout=L  state=LOADING
```

* Slot table entry: `aid` (32 B), `n`, page list (≤ 256 × u32), layout, state
  (`FREE/LOADING/READY/WRITABLE/EVICTING`), LRU stamp, cost class (local / remote), pin count.
* Optional per-slot nonce for sealed mode (§4.3).
* Staging: a few pinned host buffers (2 × 64 MiB) for double-buffered uploads/downloads, and one
  device scratch assembly for out-of-place transposes.

### 3.2 Layout L — linearise on load (recommended)

Upload the striped plaintext into scratch, run one transpose kernel into the slot's pages so that
page `k` holds logical bytes `[k·256 KiB, (k+1)·256 KiB)`.

* Cost: one in-VRAM transpose per load (0.1–0.3 ms for 64 MiB).
* Reads: a 32 KiB block spans at most 2 pages → 1–2 contiguous copies, or one batched gather
  kernel into a pinned output buffer followed by **one** DMA.
* No security cost: the striping is public (§1.2).

### 3.3 Layout S — keep the striping (alternative)

Pages hold chunks as on disk; every read runs a tiled transpose:
each work-group loads an `n × T` tile with coalesced row reads into shared/threadgroup memory and
writes it out column-wise. Useful if loads dominate reads (e.g. scanning many assemblies once).
The backend can expose both; Phase 0 decides the default.

### 3.4 Write path layout

The writable assembly lives as a **linear** staging buffer (host pinned, or a device slot):
`add_content` becomes an append (`memcpy`). At `finalise`, one bulk *stripe* transpose (inverse of
§3.2) produces the on-disk order, which is downloaded (dGPU) and encrypted on the CPU. The archive
format does not change. Optionally the plaintext stays in T0 as a warm slot for a
verify-after-backup pass.

### 3.5 Tiers

| tier | content | eviction | notes |
|---|---|---|---|
| T0 VRAM | decrypted assemblies, layout L | cost-aware LRU, user budget | sealed mode optional |
| T1 host RAM (a) | **ciphertext** assemblies | LRU | safe to keep: skips disk/network, still needs decryption |
| T1 host RAM (b) | small plaintext set: writable assembly, staging, `acenvs` handles | fixed | `mlock`, `MADV_DONTDUMP`, zeroed on release |
| T2 local disk | chunk files under `path_chunks` | – | existing |
| T3 remote sinks | `lxr_distribute` targets | – | most expensive miss |

* **Cost-aware LRU:** evict the slot with the lowest `reload_cost / age`; assemblies from T3
  weigh more than from T2.
* **Prefetch:** the Processor knows every block of a file before restoring it
  (`Processor.v`); it can hand the sorted list of `aid`s to the cache, which runs
  `recall → decrypt → upload → linearise` asynchronously on separate streams/queues while earlier
  blocks are served.
* **Request grouping:** sort pending reads by `aid` so each assembly is loaded once.

### 3.6 Option B — VRAM as an elastic cache of encrypted assemblies

If the GPU does not speed up the computation enough (§2.4, Phase 0), the GPU can still be useful
as **memory**: the CPU does all accesses, and VRAM holds *encrypted* data that would otherwise be
read again from disk or a remote sink.

| level | where | content | size | hit cost (64 MiB) |
|---|---|---|---|---|
| L1 | host RAM | decrypted assemblies (`acenvs`, as today) | small, `acsize` | gather only |
| **L2** | **VRAM** | **encrypted chunks**, exactly as on disk | **elastic**, follows free VRAM | copy to host ~3 ms (PCIe 4) + decrypt ~6 ms + gather |
| L3 | local disk | chunk files in `path_chunks` (plus the OS page cache) | disk | read ~20 ms if not in page cache + decrypt ~6 ms + gather |
| L4 | remote sinks | chunks ([11](11_Sinks_and_Sources.md)) | – | 100 ms … seconds + decrypt + gather |

**When it pays off:**

* **Remote sinks:** an L2 hit replaces a network fetch, the biggest saving.
* **RAM is scarce or busy:** with plenty of free RAM, the OS page cache already keeps recently
  read chunk files, and L2 adds little for local chunks.
* **Working sets larger than RAM** on machines with an otherwise idle GPU (workstations, servers
  with 8–80 GB of VRAM).
* **Not on Apple M\*:** VRAM there *is* host RAM; keep encrypted chunks in a RAM cache instead.

**Privacy.** L2 only ever holds ciphertext, the same bytes that already sit on untrusted sinks:

* keys and plaintext never reach the GPU; residual VRAM, GPU crash dumps or eviction to host
  memory reveal nothing;
* tampering with VRAM content is detected, because AES-GCM authenticates the whole assembly on
  decryption;
* no sealed mode is needed; scrubbing on release stays good practice, but is not required.

This is strictly better for privacy than holding decrypted assemblies in VRAM (§4).

**Elastic sizing.** The cache holds only clean copies, so dropping an entry never loses data:

* query the budget: `cuMemGetInfo` (CUDA), `hipMemGetInfo` (HIP), `VK_EXT_memory_budget`
  (Vulkan), `IDXGIAdapter3::QueryVideoMemoryInfo` plus budget-change notifications (Windows),
  Level Zero Sysman memory state (Intel);
* allocate in fixed **slabs** (e.g. 64 MiB, holding 256 KiB chunk pages) only while free VRAM
  stays above a high watermark (e.g. 20 % of the device plus one slab);
* when free VRAM falls below a low watermark (e.g. 10 %), because a game, a desktop compositor or
  an ML job wants memory, release the least recently used slabs at once;
* check every few seconds and on every allocation failure; an allocation failure is just a miss;
* the user's `--accel-mem` becomes the **upper limit**, not a fixed reservation.

**Granularity: chunks, not whole assemblies.** Caching 256 KiB chunks under their chunk key
([11 §3.1](11_Sinks_and_Sources.md#31-keys)) fits the sourcing plan: chunks of one assembly may
come from different sinks, and an assembly is served from L2 once all `n` chunks are present.
On a hit the chunks are copied into a pinned host buffer and fed to `Assembly.decrypt` as if they
had been read from disk, so the verified code path does not change.

**Backend.** Only six operations: `probe`, `mem_info`, `slab_alloc`, `slab_free`, `upload`,
`download`. No kernels, so one **Vulkan** backend covers NVIDIA, AMD and Intel on Linux and
Windows; CUDA/HIP are optional. This is a small fraction of the effort of the compute backends,
and the slab allocator, chunk index and budget logic are reused if GPU compute (T0, plaintext)
is added later.

**Cost to weigh.** Every L2 hit pays the decryption again (~6 ms per 64 MiB on one core,
measured; several assemblies can decrypt in parallel on several cores). That is cheap compared
with a disk or network read, and it is the price of keeping VRAM free of plaintext.

---

## 4. Security

### 4.1 Threat model

| threat | host RAM today | VRAM (plain) | mitigation |
|---|---|---|---|
| residual data after free / reuse by next process | GC'd buffers not zeroed | real: drivers differ; local/shared memory leaks (LeftoverLocals, CVE-2023-4969) | scrub every slot on release, scrub all on shutdown, `atexit` + signal handlers; sealed mode |
| swap / paging to disk | possible | WDDM (Windows) may evict VRAM to system RAM/pagefile; Apple unified memory is ordinary RAM (swap, compression) | `mlock` staging; on Windows/Apple prefer sealed mode |
| core / crash dumps | included | GPU dumps (e.g. NVIDIA coredump) may include VRAM | `MADV_DONTDUMP`, disable GPU coredumps, sealed mode |
| other local process with GPU access | needs ptrace/root | driver bugs, debugger APIs (cuda-gdb, Metal capture) | dedicated context, refuse to run when debuggers attached (best effort) |
| physical: PCIe/DMA snooping, cold boot | DMA attacks possible | same | IOMMU; confidential computing on datacenter GPUs |
| malicious backend plug-in | – | full access to plaintext | load only from trusted paths, optional signature/hash pinning of plug-ins |

The current host-RAM cache is not protected either, so plain VRAM mode is **not a regression**
in principle — but it is a *different* attack surface that is less under the OS's control.

### 4.2 Hardware protection

* NVIDIA H100/H200/Blackwell **Confidential Computing** mode: VRAM inside a protected region,
  PCIe traffic encrypted through bounce buffers; requires a confidential VM (AMD SEV-SNP or Intel
  TDX). Datacenter only; transfers become slower.
* AMD Instinct / Intel datacenter GPUs: confidential-computing support is emerging; consumer GPUs
  (GeForce, Radeon, Arc) and Apple M\* offer **no** VRAM encryption to applications.
* The backend reports `cc_mode` in its device info; the loader can require it
  (`--accel-secure=require-cc`).

### 4.3 Sealed mode (software)

* At start-up generate a random 256-bit session key `K` (never written to disk).
* Each slot stores `plain XOR ChaCha20(K, nonce_slot, counter = offset/64)`.
  ChaCha20 is a stream cipher with random access by counter, constant-time (no table lookups, so
  no cache-timing leaks on GPUs, unlike T-table AES), and runs at 100+ GB/s on GPUs.
* The upload/linearise kernel seals, the gather kernel unseals directly into the output buffer;
  plaintext exists in VRAM only in registers.
* No MAC needed for confidentiality: every block is verified with SHA3-256 against
  `bchecksum` on restore anyway.
* `K` still has to be in GPU constant memory while kernels run — sealed mode protects against
  residual data, dumps, eviction to swap, and passive reads of VRAM, not against an attacker who
  can run code in the same GPU context.
* Expected cost: < 5 % on the dGPU path (PCIe-bound anyway).

### 4.4 Host-side hygiene (all modes)

* Staging buffers pinned and `mlock`ed, `MADV_DONTDUMP`, zeroed after each use
  (`explicit_bzero`).
* The host plaintext buffer from `Assembly.decrypt` is zeroed immediately after upload.
* Keys (`keyinformation`) never go to the device.

---

## 5. Frameworks and architectures

| framework | NVIDIA | AMD | Intel | Apple M\* | verdict |
|---|---|---|---|---|---|
| **CUDA** (driver API, fatbin + PTX JIT) | ✔ best | – | – | – | backend `cuda` |
| **HIP / ROCm** | (✔ via HIP-on-CUDA) | ✔ Linux ROCm (supported GPU list is limited), HIP SDK on Windows | – | – | backend `hip`, same kernel source as CUDA via a thin macro header |
| **Metal** (metal-cpp, MSL) | – | – | – | ✔ unified memory, `MTLStorageModeShared/Private` | backend `metal` |
| **Vulkan compute** (SPIR-V) | ✔ | ✔ incl. consumer & Windows | ✔ Arc + iGPU | ✔ via MoltenVK | backend `vulkan`, the portable fallback |
| OpenCL | ✔ | ✔ | ✔ | deprecated | not first choice: uneven drivers, no future on macOS |
| SYCL / oneAPI, AdaptiveCpp | via plugins | via plugins | ✔ best | ✗ | possible later backend for Intel datacenter GPUs |
| WebGPU (wgpu, Dawn) | ✔ | ✔ | ✔ | ✔ | easy portability, little control over pinned memory, streams, scrubbing |
| Kokkos / RAJA | ✔ | ✔ | ✔ | ✗ | heavy dependency for six tiny kernels |
| **CPU** (C++20, SIMD, OpenMP/threads) | – | – | – | – | backend `cpu`: mandatory reference + fallback |

The kernels are small (transpose, gather, scatter/stripe, scrub, SHA3-256 batch, ChaCha20), so
writing them per backend is cheap. One shared set of **test vectors** (generated by the CPU
reference) keeps them consistent.

Native OCaml GPU programming (SPOC/Sarek) is unmaintained; OCaml talks to the C ABI.

---

## 6. Access functions

### 6.1 Operations

| operation | direction | replaces / extends |
|---|---|---|
| `lookup(aid) → slot?` | – | new: lets `try_restore_assembly` skip recall/decrypt |
| `adopt_striped(aid, n, host_buf) → slot` | H→D | `id_assembly_plain_buffer_t_from_buf` after `decrypt` |
| `get_content(slot, pos, len, dst)` | D→H | `cpp_get_content` |
| `get_content_batch(reqs[], dst_pinned)` | D→H | new: a whole read queue in one launch + one DMA |
| `verify_batch(reqs[], expected_sha3[]) → ok[]` | – | `calc_checksum` comparisons in `Assembly.restore` |
| `writable_create(n) → slot` | – | `AssemblyPlainWritable.create` |
| `add_content(slot, src, len, pos)` | H→D | `cpp_add_content` |
| `add_content_batch(slot, reqs[])` | H→D | new |
| `finalise_striped(slot, host_buf)` | D→H | before `Assembly.encrypt` |
| `release(slot)` / `evict(aid)` | – | scrubs pages |
| `prefetch(aids[])` | – | hint from the Processor |
| `stats()` | – | hits, misses, bytes moved, evictions |
| `scrub_all()` | – | shutdown / signal |

Return codes keep the meaning of `assembly.cxx` (`-1` source too small, `-2` target too small,
`-3` size < 1, `-4` negative position, `-5` size not a multiple of the chunk size) and add device
errors from `-100` on.

### 6.2 Kernels (pseudo-code, layout L)

```c
// linearise: striped scratch → linear slot pages (tiled transpose, TILE = 32)
kernel linearise(src_striped, n, slot_pages[], key, nonce):
  shared tile[TILE][TILE+1]                         // +1 avoids bank conflicts
  r0 = group.y * TILE; c0 = group.x * TILE           // rows = chunks, cols = cidx
  tile[ty][tx] = src_striped[(r0+ty) * CHUNK + c0 + tx]          // coalesced row read
  barrier()
  i = (c0 + ty) * n + (r0 + tx)                      // logical index
  v = tile[tx][ty]
  if sealed: v ^= chacha20_byte(key, nonce, i)
  page(slot_pages, i / CHUNK)[i % CHUNK] = v                      // coalesced write

// batched gather: many (slot, pos, len) → one contiguous output
kernel get_batch(reqs[], out):
  r = reqs[group.id]
  for i in thread.id .. r.len step group.size:
      li = r.pos + i
      v  = page(r.slot_pages, li / CHUNK)[li % CHUNK]
      if sealed: v ^= chacha20_byte(key, r.nonce, li)
      out[r.out_off + i] = v

// SHA3-256 of many blocks: one thread (or one subgroup) per block
kernel sha3_batch(reqs[], digests[]): keccak over out[r.out_off .. +r.len]
```

(Real implementations process 4–16 bytes per thread and compute ChaCha20 per 64-byte block,
not per byte.)

### 6.3 Batching

A single 32 KiB request costs 15–25 µs on a dGPU versus 3–5 µs on an optimised CPU. To win:

* raise `qsize` (12 → 256 or more) or let the read queue be drained per `aid`;
* the backend's `get_content_batch` should accept ≥ 1 MiB of requests per call;
* the loader may route **small** requests to the CPU path even when a GPU backend is active
  (threshold configurable, default from a start-up micro-benchmark).

---

## 7. Plug-in interface and hardware probing

### 7.1 Components

```mermaid
flowchart TB
  subgraph App[elykseer process]
    OC[OCaml: lxr_backup / lxr_restore<br/>extracted Coq code] --> ST[OCaml stubs<br/>Elykseer_accel]
    CPP[C++ apps] --> HPP[lxr_accel.hpp]
    RS[Rust apps] --> RSC[elykseer-accel crate]
    ST --> CORE
    HPP --> CORE
    RSC --> CORE
    CORE[liblxr_accel core<br/>loader · policy · slot table · tiers · prefetch]
  end
  CORE -- dlopen --> P1[liblxr_accel_cpu]
  CORE -- dlopen --> P2[liblxr_accel_cuda]
  CORE -- dlopen --> P3[liblxr_accel_hip]
  CORE -- dlopen --> P4[liblxr_accel_metal]
  CORE -- dlopen --> P5[liblxr_accel_vulkan]
```

The core owns policy (tiers, LRU, prefetch, sealing keys); plug-ins only own devices, memory and
kernels. Plug-ins can be written in C++ or Rust (`cdylib`) as long as they export the C ABI.

### 7.2 Start-up sequence

1. Build the candidate list: user-given path, else `$LXR_ACCEL_PATH`, else the install directory
   (`<prefix>/lib/elykseer/accel/`). Only these directories are searched; optional SHA-256
   pinning of plug-in files.
2. For each plug-in: `dlopen`/`LoadLibrary`, resolve `lxr_accel_get_api`, check ABI version,
   call `probe()` — cheap, must not create heavy contexts; it returns the device list.
3. Score devices: `cc_mode` (if required) → free memory → unified memory → measured
   bandwidth/latency (optional quick benchmark) → backend preference
   `cuda > hip > metal > vulkan > cpu`.
4. Apply overrides (§7.4), `open(device, budget, security)`; on any failure fall back to `cpu`
   and log the reason via the existing tracer.

### 7.3 C ABI (sketch) — `lxr_accel.h`

```c
#define LXR_ACCEL_ABI_VERSION 1

typedef struct {
    char     backend[16];      /* "cuda", "hip", "metal", "vulkan", "cpu" */
    char     name[128];
    char     uuid[37];
    uint32_t vendor_id;
    uint64_t mem_total, mem_free;
    uint32_t unified_memory;   /* 1 on Apple M*, iGPUs */
    uint32_t cc_mode;          /* confidential computing active */
    uint32_t pcie_gen, pcie_lanes;
} lxr_accel_device_info;

typedef struct {
    uint32_t device_index;
    uint64_t mem_budget;       /* bytes reserved for the cache */
    uint32_t security;         /* 0 plain, 1 sealed, 2 require-cc */
    uint32_t layout;           /* 0 linear (L), 1 striped (S) */
    uint32_t streams;          /* concurrent copy/compute queues */
} lxr_accel_open_params;

typedef struct { uint32_t slot; uint64_t pos, len, out_off; } lxr_accel_req;

typedef struct lxr_accel_ctx lxr_accel_ctx;

typedef struct {
    uint32_t abi_version;
    const char *backend;
    int  (*probe)(lxr_accel_device_info *out, uint32_t max, uint32_t *count);
    int  (*open)(const lxr_accel_open_params *p, lxr_accel_ctx **ctx);
    void (*close)(lxr_accel_ctx *ctx);                 /* scrubs everything */

    int  (*slot_alloc)(lxr_accel_ctx *, uint32_t nchunks, uint32_t *slot);
    int  (*slot_release)(lxr_accel_ctx *, uint32_t slot);   /* scrubs */

    int  (*upload_striped)(lxr_accel_ctx *, uint32_t slot, const uint8_t *src, uint64_t len);
    int  (*get_content)(lxr_accel_ctx *, uint32_t slot, uint64_t pos, uint64_t len, uint8_t *dst);
    int  (*get_content_batch)(lxr_accel_ctx *, const lxr_accel_req *r, uint32_t n, uint8_t *dst);
    int  (*sha3_256_batch)(lxr_accel_ctx *, const lxr_accel_req *r, uint32_t n, uint8_t (*dig)[32]);

    int  (*add_content)(lxr_accel_ctx *, uint32_t slot, const uint8_t *src, uint64_t len, uint64_t pos);
    int  (*download_striped)(lxr_accel_ctx *, uint32_t slot, uint8_t *dst, uint64_t len);

    int  (*set_seal_key)(lxr_accel_ctx *, const uint8_t key[32]);
    int  (*sync)(lxr_accel_ctx *);
    int  (*stats)(lxr_accel_ctx *, char *json, uint64_t cap);
} lxr_accel_backend_v1;

/* the only exported symbol of a plug-in */
const lxr_accel_backend_v1 *lxr_accel_get_api(uint32_t abi_version);
```

The **core** library adds the aid-keyed API on top (`lxr_cache_open`, `lxr_cache_lookup`,
`lxr_cache_adopt`, `lxr_cache_get`, `lxr_cache_get_batch`, `lxr_cache_verify_batch`,
`lxr_cache_writable_*`, `lxr_cache_prefetch`, `lxr_cache_evict`, `lxr_cache_close`).

### 7.4 User overrides

| CLI option (`elykseer-utils/cli.ml`) | env variable | values | default |
|---|---|---|---|
| `--accel` | `LXR_ACCEL` | `auto`, `none`, `cpu`, `cuda`, `hip`, `metal`, `vulkan`, or a path to a plug-in | `auto` |
| `--accel-device` | `LXR_ACCEL_DEVICE` | index, UUID, or name substring | best score |
| `--accel-mem` | `LXR_ACCEL_MEM` | bytes with suffix (`8G`) or percent of free (`50%`) | `25%` |
| `--accel-secure` | `LXR_ACCEL_SECURE` | `plain`, `sealed`, `require-cc` | `sealed` |
| `--accel-layout` | `LXR_ACCEL_LAYOUT` | `linear`, `striped` | `linear` |
| `--accel-ram-tier` | `LXR_ACCEL_RAM` | size of the ciphertext RAM tier | `1G` |
| `--accel-list` | – | print probed backends and devices, then exit | – |

Multi-GPU: one device per process in v1; striping slots across several devices is a later
extension (the slot table already holds a device id).

---

## 8. Language bindings

### 8.1 C++

```c++
namespace lxr::accel {
struct Options { std::string backend = "auto"; std::string device; std::string mem = "25%";
                 Security security = Security::Sealed; Layout layout = Layout::Linear; };
class Cache {
public:
    static std::expected<Cache, Error> open(const Options&);
    static std::vector<DeviceInfo> probe();
    std::optional<Slot> lookup(std::string_view aid);
    std::expected<Slot, Error> adopt(std::string_view aid, uint32_t nchunks, std::span<uint8_t> striped); // zeroes input
    std::expected<size_t, Error> get(Slot, uint64_t pos, std::span<uint8_t> dst);
    std::expected<void, Error> get_batch(std::span<const Request>, std::span<uint8_t> dst);
    std::vector<bool> verify(std::span<const Request>, std::span<const Digest>);
    // writable side
    std::expected<Slot, Error> writable(uint32_t nchunks);
    std::expected<size_t, Error> add(Slot, uint64_t pos, std::span<const uint8_t> src);
    std::expected<void, Error> finalise(Slot, std::span<uint8_t> striped_out);
    Stats stats() const;
    ~Cache();                                    // scrub_all
};
}
```

### 8.2 OCaml

C stubs in the style of `elykseer-base/assembly.cxx` (custom blocks with finalizers,
`CAMLparam`/`CAMLreturn`, `caml_enter_blocking_section` / `caml_leave_blocking_section` around
long operations so other OCaml 5 domains keep running), interoperating with
`Mlcpp_cstdio.Cstdio.File.Buffer.ta`.

```ocaml
(* elykseer-accel/elykseer_accel.mli *)
type t
type slot
type b = Mlcpp_cstdio.Cstdio.File.Buffer.ta

type security = Plain | Sealed | Require_cc
type options = { backend : string; device : string option; mem : string;
                 security : security; layout : [ `Linear | `Striped ] }

exception Accel_error of string

val probe     : unit -> device_info list
val open_     : options -> t                     (* falls back to cpu *)
val close     : t -> unit                        (* scrubs *)
val lookup    : t -> aid:string -> slot option
val adopt     : t -> aid:string -> nchunks:int -> b -> slot   (* zeroes b *)
val get_content       : t -> slot -> sz:int -> pos:int -> tgt:b -> int
val get_content_batch : t -> (slot * int * int) array -> tgt:b -> unit
val verify_batch      : t -> (slot * int * int) array -> string array -> bool array
val writable          : t -> nchunks:int -> slot
val add_content       : t -> slot -> src:b -> sz:int -> pos:int -> int
val finalise          : t -> slot -> tgt:b -> unit
val prefetch          : t -> string list -> unit
```

`get_content` / `add_content` keep the signatures of `Elykseer_base.Assembly` so the extraction
in `theories/MakeML.v` changes only the target function.

### 8.3 Rust

* `elykseer-accel-sys`: `bindgen` over `lxr_accel.h`, links `liblxr_accel`.
* `elykseer-accel`: safe wrapper — `Cache` (`Drop` scrubs), `Slot` with lifetimes tied to the
  cache, `&[u8]` / `&mut [u8]` APIs, errors as `thiserror` enums, `Send` but not `Sync` per
  stream.
* A backend may itself be written in Rust (e.g. on `cudarc`, `metal-rs`, `ash`) and built as a
  `cdylib` exporting `lxr_accel_get_api`.

---

## 9. Integration with the verified core

The Coq model stays the source of truth; changes are additive axioms with specifications, listed
in `theories/Assumptions.expected`.

1. **Lookup before restore** — in `AssemblyCache.try_restore_assembly`, ask the tier first:

   ```coq
   Axiom cached_lookup : configuration -> aid_t -> option AssemblyPlainFull.B.
   Axiom cached_lookup_spec : forall c aid b,
     cached_lookup c aid = Some b ->
     AssemblyPlainFull.buffer_len b = assemblysize (config_nchunks c).
   ```

   `acenvs` / `acsize` remain the small host-side handle list; the VRAM tier is larger and keeps
   assemblies that `ensure_assembly` has already dropped.
2. **Adopt after decrypt** — extract `id_assembly_plain_buffer_t_from_buf` to "adopt into tier"
   (existing spec `id_plain_buffer_from_buf_spec` — length preserved — still holds).
3. **Content access** — `assembly_get_content` / `assembly_add_content` extract to the accel
   calls; `get_content_spec` / `add_content_spec` unchanged.
4. **Batch reads** — raise `qsize`, add `run_read_requests_batch` that groups by `aid`; the
   existing per-request path remains the reference.
5. **Release** — handle lifetime must not depend on the OCaml GC alone: the core's LRU owns
   slots, OCaml handles are pinned while in `acenvs`, finalizers only decrement pin counts.
6. Accelerator options are process-level (CLI / env), **not** part of `configuration`, so proofs
   over `configuration` are untouched.

---

## 10. Risks and open questions

* **GCM is all-or-nothing:** a partial assembly cannot be authenticated; load latency per miss
  stays ≥ recall + full decryption. A future format with per-chunk AEAD would allow streaming —
  out of scope here.
* **Per-key `localnchunks`** can differ from `config_nchunks`; the page-based slab handles it,
  but `recall` currently uses the configured value — verify before relying on mixed sizes.
* **VRAM shared with other applications** (desktop, ML jobs): budget must be re-checked; on
  allocation failure shrink the tier, never fail the restore.
* **Driver variance:** scrubbing and zero-on-allocate behaviour differ between vendors and OS;
  always scrub ourselves.
* **Small requests** dominate some workloads (many tiny files) — the CPU routing threshold
  (§6.3) is essential.
* **Testing on CI** without GPUs: CPU backend runs everywhere; GPU backends need self-hosted
  runners or are tested against recorded test vectors.
* **Maintenance cost** of four GPU backends for one project — Vulkan alone may be enough for
  everything except Apple (Metal) if CUDA/HIP show no measurable gain over it.

---

## 11. Roadmap

| phase | content | exit criterion |
|---|---|---|
| **P0** benchmarks | extend `qa/bench/gather_bench.cpp` (V0–V4 exist, §2.4): SIMD transpose, scatter for `add_content`, SHA3 1/N threads, CUDA/Metal prototypes of linearise + batched gather; measure on 16 / 64 / 256 chunks on real hardware | numbers replace §2 estimates; go/no-go per backend |
| **P1** foundation | `lxr_accel.h`, core library (loader, slot table, tiers, LRU), **CPU backend**, OCaml stubs, CLI options, Coq axioms + extraction | restore/backup tests green with `--accel=cpu`; speed-up over today measured |
| **P1b** encrypted L2 | Option B (§3.6): Vulkan backend with slab allocator, elastic budget, chunk index; RAM variant for Apple M\* | fewer disk/sink reads in restore benchmarks; VRAM released under pressure |
| **P2** NVIDIA/AMD | CUDA backend, HIP from the same source (only if P0 shows a compute gain) | beats CPU backend on batched restore |
| **P3** Apple | Metal backend (unified memory, zero copy) | idem on M\* |
| **P4** portable | Vulkan backend (Intel, AMD consumer, Windows) | idem |
| **P5** hardening & speed | sealed mode, prefetch from Processor, batched SHA3 verification, ciphertext RAM tier, plug-in pinning | security review; end-to-end restore benchmark |

Testing throughout: property-based tests (`qcheck`, already a test dependency) comparing every
backend byte-for-byte with the `idx2apos` reference for random `n`, positions and lengths,
including the header and GCM-tag edges; fault injection for allocation failure and device loss.
