#define __STDC_WANT_LIB_EXT1__ 1   // memset_s on macOS
#include "slot_core.hpp"

#include <algorithm>
#include <atomic>
#include <cstdlib>
#include <string.h>
#include <cstring>
#include <mutex>
#include <new>
#include <system_error>
#include <thread>
#include <vector>

#include <sys/mman.h>
#include <unistd.h>
#if defined(__APPLE__)
#include <sys/sysctl.h>
#include <stdlib.h>
#endif
#if defined(__ARM_NEON)
#include <arm_neon.h>
#elif defined(__SSE2__)
#include <emmintrin.h>
#endif

// C binding of elykseer-crypto (modules lxr_key96, lxr_key256, lxr_stream), declared by hand
// because the library ships C++ modules
extern "C" {
struct CKey96;
struct CKey256;
struct CStreamCipher;
CKey96 *mk_Key96();                            // random
void release_Key96(CKey96 *);
CKey256 *mk_Key256();                          // random
CStreamCipher *mk_StreamCipher(int kind, CKey256 *, CKey96 *);   // 0 = ChaCha20, 1 = AES-256-CTR
void release_StreamCipher(CStreamCipher *);
bool xor_at_StreamCipher(CStreamCipher *, unsigned long long offset, const unsigned char *in, unsigned char *out, unsigned long len);
}

namespace lxr::slot {

// ---- memory hygiene ------------------------------------------------------------------------
void secure_wipe(void *p, size_t n) {
#if defined(__APPLE__)
    memset_s(p, n, 0, n);
#elif defined(__GLIBC__) || defined(__FreeBSD__) || defined(__OpenBSD__)
    explicit_bzero(p, n);
#else
    volatile unsigned char *v = static_cast<volatile unsigned char *>(p);
    while (n--) *v++ = 0;
#endif
}

// ---- process state: configuration, seal key -----------------------------------------------------
namespace {

Config g_cfg;

// shortcut: Key256 offers neither mlock nor wiping; add both in elykseer-crypto if the key must not reach swap
CKey256 *seal_key() {
    static CKey256 *k = mk_Key256();          // lives as long as the process
    if (!k) std::abort();                     // never seal with a weak key
    return k;
}

CStreamCipher *new_cipher(Cipher c, CKey96 *nonce) {
    return mk_StreamCipher(c == Cipher::chacha20 ? 0 : 1, seal_key(), nonce);
}

// ---- transpose ---------------------------------------------------------------------------------
// 16x16 byte transpose: a perfect shuffle of the 256 bytes done 4 times swaps the nibbles of the index.
#if defined(__ARM_NEON)
using v16 = uint8x16_t;
inline v16 ld16(const uint8_t *p) { return vld1q_u8(p); }
inline void st16(uint8_t *p, v16 v) { vst1q_u8(p, v); }
inline v16 zlo(v16 a, v16 b) { return vzip1q_u8(a, b); }
inline v16 zhi(v16 a, v16 b) { return vzip2q_u8(a, b); }
#define LXR_SIMD 1
#elif defined(__SSE2__)
using v16 = __m128i;
inline v16 ld16(const uint8_t *p) { return _mm_loadu_si128(reinterpret_cast<const __m128i *>(p)); }
inline void st16(uint8_t *p, v16 v) { _mm_storeu_si128(reinterpret_cast<__m128i *>(p), v); }
inline v16 zlo(v16 a, v16 b) { return _mm_unpacklo_epi8(a, b); }
inline v16 zhi(v16 a, v16 b) { return _mm_unpackhi_epi8(a, b); }
#define LXR_SIMD 1
#else
#define LXR_SIMD 0
#endif

// t columns starting at column `off` of all n rows (row c at src + c * CHUNK) -> d[k * n + c]
void tile(const uint8_t *src, long n, long off, long t, uint8_t *d) {
    long c = 0;
#if LXR_SIMD
    for (; c + 16 <= n; c += 16) {
        long k = 0;
        for (; k + 16 <= t; k += 16) {
            v16 a[16], b[16];
            for (int j = 0; j < 16; j++) a[j] = ld16(src + (c + j) * CHUNK + off + k);
            for (int r = 0; r < 2; r++) {
                for (int i = 0; i < 8; i++) { b[2*i] = zlo(a[i], a[i+8]); b[2*i+1] = zhi(a[i], a[i+8]); }
                for (int i = 0; i < 8; i++) { a[2*i] = zlo(b[i], b[i+8]); a[2*i+1] = zhi(b[i], b[i+8]); }
            }
            for (int j = 0; j < 16; j++) st16(d + (k + j) * n + c, a[j]);
        }
        for (; k < t; k++) for (int j = 0; j < 16; j++) d[k * n + c + j] = src[(c + j) * CHUNK + off + k];
    }
#endif
    for (; c < n; c++) {
        const uint8_t *s = src + c * CHUNK + off;
        for (long k = 0; k < t; k++) d[k * n + c] = s[k];
    }
}

int default_threads() {
    static const int n = [] {
        int p = 0;
#if defined(__APPLE__)
        int v = 0; size_t sz = sizeof v;
        if (sysctlbyname("hw.perflevel0.logicalcpu", &v, &sz, nullptr, 0) == 0 && v > 0) p = v;
#endif
        if (p == 0) p = static_cast<int>(std::thread::hardware_concurrency());
        return std::clamp(p, 1, 8);
    }();
    return n;
}

} // namespace

// ---- Slot ----------------------------------------------------------------------------------------
class Slot {
public:
    uint8_t *data = nullptr;
    size_t len = 0;
    unsigned n = 0;
    bool sealed = false;
    bool locked = false;
    CStreamCipher *cipher = nullptr;          // for get(); bound to this slot's random nonce
    mutable std::mutex mtx;                   // a StreamCipher is not thread-safe
};

void configure(const Config &c) { g_cfg = c; }
Config config() { return g_cfg; }

Slot *adopt(const uint8_t *src, size_t len, int &err) {
    err = 0;
    if (len == 0 || len % CHUNK != 0) { err = -5; return nullptr; }
    void *mem = nullptr;
    if (posix_memalign(&mem, 4096, len) != 0) { err = -100; return nullptr; }
    Slot *s = new (std::nothrow) Slot;
    if (!s) { free(mem); err = -100; return nullptr; }
    s->data = static_cast<uint8_t *>(mem);
    s->len = len;
    s->n = static_cast<unsigned>(len / CHUNK);
    // No mlock of the slot: when sealed, swapped pages are ciphertext under a key that never leaves
    // RAM (the key is mlocked), and wiring 64 MiB costs ~4 ms per adopt (measured). Unsealed slots
    // (seal off, for debugging) are locked best-effort.
    s->locked = !g_cfg.seal && mlock(s->data, len) == 0;
#ifdef MADV_DONTDUMP
    madvise(s->data, len, MADV_DONTDUMP);
#endif
    const Config cfg = g_cfg;
    s->sealed = cfg.seal;
    CKey96 *nonce = nullptr;
    if (s->sealed) {
        nonce = mk_Key96();
        if (nonce) s->cipher = new_cipher(cfg.cipher, nonce);
        if (!s->cipher) { if (nonce) release_Key96(nonce); release(s); err = -101; return nullptr; }
    }

    const long n = s->n;
    const long T = std::max(64L, 16384L / n);          // T*n ~ 16 KiB output window, contiguous in logical order
    const long ntiles = (CHUNK + T - 1) / T;
    const bool seal = s->sealed;
    std::atomic<bool> failed{false};
    auto work = [&](int th, int nt) {
        CStreamCipher *c = seal ? new_cipher(cfg.cipher, nonce) : nullptr;   // one per thread
        if (seal && !c) { failed = true; return; }
        for (long ti = th; ti < ntiles; ti += nt) {
            const long cb = ti * T, t = std::min(T, CHUNK - cb);
            uint8_t *d = s->data + cb * n;
            tile(src, n, cb, t, d);
            if (seal && !xor_at_StreamCipher(c, static_cast<uint64_t>(cb) * n, d, d, static_cast<size_t>(t * n))) failed = true;
        }
        release_StreamCipher(c);
    };
    int nt = cfg.threads > 0 ? cfg.threads : default_threads();
    if (len < (8u << 20)) nt = 1;                      // thread start-up outweighs the gain
    nt = static_cast<int>(std::min<long>(nt, ntiles));
    std::vector<std::thread> th;
    // thread 0 is the calling thread; a failed spawn only costs parallelism, never correctness:
    // tiles are interleaved by index, so unspawned workers' tiles are done by the caller afterwards.
    std::vector<int> missing;
    for (int t = 1; t < nt; t++) {
        try { th.emplace_back(work, t, nt); } catch (const std::system_error &) { missing.push_back(t); }
    }
    work(0, nt);
    for (int t : missing) work(t, nt);
    for (auto &x : th) x.join();
    if (nonce) release_Key96(nonce);
    if (failed) { release(s); err = -101; return nullptr; }   // may still hold plaintext: release wipes
    return s;
}

void release(Slot *s) {
    if (!s) return;
    release_StreamCipher(s->cipher);
    if (s->data) {
        secure_wipe(s->data, s->len);
        if (s->locked) munlock(s->data, s->len);
        free(s->data);
    }
    delete s;
}

size_t length(const Slot *s) { return s->len; }
unsigned chunks(const Slot *s) { return s->n; }

long get(const Slot *s, long pos, long sz, uint8_t *dst, size_t dstlen) {
    if (sz < 1) return -3;
    if (pos < 0) return -4;
    if (s->len < static_cast<size_t>(sz) + static_cast<size_t>(pos)) return -1;
    if (dstlen < static_cast<size_t>(sz)) return -2;
    if (s->sealed) {
        std::lock_guard<std::mutex> lock(s->mtx);
        if (!xor_at_StreamCipher(s->cipher, static_cast<uint64_t>(pos), s->data + pos, dst, static_cast<size_t>(sz))) return -101;
    } else memcpy(dst, s->data + pos, static_cast<size_t>(sz));
    return sz;
}

void raw(const Slot *s, long pos, long sz, uint8_t *dst) { memcpy(dst, s->data + pos, static_cast<size_t>(sz)); }

} // namespace lxr::slot
