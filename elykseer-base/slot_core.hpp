// Sealed, linearised cache slots for decrypted assemblies (pure C++, no OCaml headers).
//
// An assembly is `n` chunks of 256 KiB. Decrypted it is *striped*: logical byte i lives in chunk
// (i % n) at offset (i / n). `adopt` transposes it once into a linear slot (logical byte i at
// offset i) and seals it with a stream cipher keyed by a per-process ephemeral key, so a read is a
// copy plus an XOR and plaintext never rests in the cache.
#pragma once
#include <cstddef>
#include <cstdint>

namespace lxr::slot {

constexpr long CHUNK = 256L * 1024L;          // assembly.cxx: cwidth * cheight

enum class Cipher { chacha20, aes256ctr };

struct Config {
    bool seal = true;
    Cipher cipher = Cipher::aes256ctr;        // 3.7x faster than ChaCha20 where the CPU has AES instructions
    int threads = 0;                          // adopt: 0 = automatic (performance cores, max 8)
};
void configure(const Config &c);              // applies to slots adopted afterwards
Config config();

class Slot;
// Takes the striped plaintext `src` (len = n * CHUNK, 16 <= n <= 256 is not enforced here) and
// returns a new slot, or nullptr with err = -5 (len not a multiple of CHUNK or 0), -100 (memory),
// -101 (cipher).
// `src` is left untouched; the caller wipes it.
Slot *adopt(const uint8_t *src, size_t len, int &err);
void release(Slot *s);                         // wipes, unlocks, frees

size_t length(const Slot *s);
unsigned chunks(const Slot *s);

// Copy sz bytes at logical position pos into dst (dstlen bytes). Returns sz or the error codes of
// assembly.cxx cpp_get_content: -3 size < 1, -4 negative position, -1 slot too small,
// -2 target too small, checked in that order of assembly.cxx; -101 cipher failure.
long get(const Slot *s, long pos, long sz, uint8_t *dst, size_t dstlen);

// test hooks
void raw(const Slot *s, long pos, long sz, uint8_t *dst);   // copy of the stored (sealed) bytes
void secure_wipe(void *p, size_t n);

} // namespace lxr::slot
