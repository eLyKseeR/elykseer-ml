[Content](00_Content.md)

# Sealed, linearised cache slots

Decrypted assemblies in the [AssemblyCache](05_AssemblyCache.md) are held as **slots**
(`elykseer-base/slot_core.cpp`, OCaml `Slot`), not as the striped plaintext buffer that
`Aes256gcm.decrypt` returns.

## Why

A decrypted assembly is *striped*: logical byte `i` lives in chunk `i mod n` at offset `i / n`, so a
read of a 32 KiB block touches `n` chunks 256 KiB apart. The byte-wise gather that did this cost
170-300 us per block at `n = 256`.

## What

* **Linearise on load.** `adopt` transposes the assembly once into a linear buffer (logical byte `i`
  at offset `i`): a tiled 16x16 byte transpose (NEON, SSE2; scalar fallback), 64 MiB split over the
  performance cores. A read is then a copy; there is no index arithmetic.
* **Seal.** The slot is XORed with an AES-256-CTR (or ChaCha20) keystream indexed by logical byte
  offset (`lxr::StreamCipher` of `elykseer-crypto` >= 2.2.0), under a random 256-bit key per
  process that is never written to disk, and a random 96-bit nonce per slot. The key is not
  `mlock`ed: `elykseer-crypto` offers no way to lock or wipe it, so it can reach swap.
  The XOR happens while the freshly transposed 16 KiB window is still in the L1 cache. `get` unseals
  only the requested bytes. Swapped or dumped slot pages are ciphertext.
* **Hygiene.** `adopt` overwrites the striped plaintext it was given; releasing a slot wipes it
  (`memset_s` / `explicit_bzero`). Slots are not `mlock`ed (see the cost below), and are
  `MADV_DONTDUMP` where available.
* **Sealing protects against** residual data, memory dumps, swap and passive reads of cache memory.
  It does **not** protect against an attacker who can read the key from the running process; the
  decrypted *output* of a read is plaintext, as before.

## Numbers (Apple M1 Pro, 8 performance cores)

| 64 MiB assembly, `n = 256` | time |
|---|---|
| load (transpose + seal), AES-256-CTR, 8 threads | 4.7 ms (1 thread: 21 ms) |
| load, ChaCha20, 8 threads | 7.1 ms |
| read of 32 KiB, AES-256-CTR / ChaCha20 | 3.9 us / 14 us |
| read of 32 KiB before (striped gather) | 170-300 us |
| `lxr_restore` of a 200 MB file (3 assemblies) | 3.4-4.1 s before, 1.95 s now |

AES-CTR is the default because it is 3.7x faster than ChaCha20 on CPUs with AES instructions;
use `--cipher chacha20` on CPUs without them. Locking a 64 MiB slot into memory cost ~4 ms per load,
nearly half of it, which is why slots are not locked.

The design study with the measurements behind these choices, including the rejected GPU variants,
is in `10_GPU_AssemblyCache.md`.

## Options

`lxr_restore`: `--no-seal` (debugging, measurements), `--cipher chacha20|aes256ctr`, `--threads n`.
Environment: `LXR_SEAL=0`, `LXR_CIPHER`, `LXR_THREADS`. A change applies to slots loaded afterwards.

## In the verified core

`decrypt` ends with `adopt_sealed : BufferPlain.buffer_t -> option AssemblyPlainSealed.B` (length
preserved, fails for sizes that are not a whole number of chunks); `AssemblyPlainSealed.B` is an
opaque type (`sealed_slot`), and `assembly_get_content`/`restore` read from it with the same
specifications as before. The writer side (`add_content`, `finish`, `encrypt`) still works on the
striped plain buffer. That a slot returns the same bytes as the striped model is checked by tests
(`test/testSlot.ml`, `qa/bench/slot_test.cpp`), not proved.
