// Standalone test + benchmark of elykseer-base/slot_core (no OCaml).
// Build: L=$(opam var lib)/elykseer_crypto; clang++ -O3 -std=c++20 -pthread -Ielykseer-base \
//          qa/bench/slot_test.cpp elykseer-base/slot_core.cpp $L/libelykseer-crypto_cpp.a -o /tmp/slot_test
// Run: /tmp/slot_test            (tests, then timings)
#include "slot_core.hpp"
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <random>
#include <vector>

using namespace lxr::slot;
using clk = std::chrono::steady_clock;
static int failures = 0;
#define CHECK(c, ...) do { if (!(c)) { std::printf("FAIL %s:%d: ", __FILE__, __LINE__); std::printf(__VA_ARGS__); std::printf("\n"); failures++; } } while (0)

// reference: logical byte i of a striped assembly (same as testPBT.ml `phys`)
static inline uint8_t logical(const std::vector<uint8_t> &striped, long n, long i) { return striped[(i % n) * CHUNK + i / n]; }

static std::vector<uint8_t> random_striped(long n, std::mt19937_64 &rng) {
    std::vector<uint8_t> v(static_cast<size_t>(n * CHUNK));
    for (size_t i = 0; i + 8 <= v.size(); i += 8) { uint64_t w = rng(); memcpy(&v[i], &w, 8); }
    return v;
}

static void test_roundtrip(long n, bool seal, Cipher ci, int threads, std::mt19937_64 &rng) {
    Config c; c.seal = seal; c.cipher = ci; c.threads = threads; configure(c);
    auto src = random_striped(n, rng);
    int err = 1;
    Slot *s = adopt(src.data(), src.size(), err);
    CHECK(s && err == 0, "adopt n=%ld err=%d", n, err);
    if (!s) return;
    CHECK(length(s) == src.size() && chunks(s) == (unsigned)n, "length/chunks");
    const long total = n * CHUNK;
    std::vector<uint8_t> out(1 << 17), ref(1 << 17);
    auto check_range = [&](long pos, long len) {
        long r = get(s, pos, len, out.data(), out.size());
        CHECK(r == len, "get n=%ld pos=%ld len=%ld -> %ld", n, pos, len, r);
        for (long i = 0; i < len; i++) if (out[i] != logical(src, n, pos + i)) { CHECK(false, "content n=%ld seal=%d cipher=%d thr=%d pos=%ld len=%ld at %ld", n, seal, (int)ci, threads, pos, len, i); return; }
    };
    check_range(0, 1);
    check_range(0, 128);                         // header
    check_range(total - 1, 1);
    check_range(total - 16, 16);                 // GCM tag
    check_range(total - 100000, 100000);
    check_range(63, 130);                        // across 64-byte keystream blocks, unaligned
    check_range(CHUNK - 5, 10);                  // across a chunk-size boundary
    check_range(15, 17); check_range(16, 15);    // AES block edges
    for (int k = 0; k < 40; k++) {
        long len = 1 + (long)(rng() % 100000), pos = (long)(rng() % (uint64_t)(total - len + 1));
        check_range(pos, len);
    }
    if (seal) {                                  // stored bytes must not be the plaintext
        std::vector<uint8_t> raws(4096);
        raw(s, 4096, 4096, raws.data());
        long same = 0;
        for (long i = 0; i < 4096; i++) same += raws[i] == logical(src, n, 4096 + i);
        CHECK(same < 64, "sealed slot looks like plaintext (%ld of 4096 equal)", same);
    } else {
        std::vector<uint8_t> raws(4096);
        raw(s, 4096, 4096, raws.data());
        for (long i = 0; i < 4096; i++) if (raws[i] != logical(src, n, 4096 + i)) { CHECK(false, "unsealed raw mismatch"); break; }
    }
    release(s);
}

int main() {
    std::mt19937_64 rng(1234);
    // roundtrip over the critical n of testPBT.ml (cheap ones with all modes, large ones with the default)
    for (long n : {16L, 17L, 31L, 32L, 63L, 64L, 65L, 127L, 128L, 129L, 144L, 145L, 256L}) {
        test_roundtrip(n, true, Cipher::chacha20, 0, rng);
        if (n <= 65 || n == 256) {
            test_roundtrip(n, true, Cipher::aes256ctr, 4, rng);
            test_roundtrip(n, false, Cipher::chacha20, 1, rng);
        }
    }

    // error codes (order of assembly.cxx cpp_get_content)
    {
        Config c; configure(c);
        std::vector<uint8_t> src(16 * CHUNK, 7);
        int err = 0;
        Slot *s = adopt(src.data(), src.size(), err);
        uint8_t buf[64];
        CHECK(get(s, 0, 0, buf, 64) == -3, "size 0");
        CHECK(get(s, -1, 4, buf, 64) == -4, "negative pos");
        CHECK(get(s, 16 * CHUNK - 3, 4, buf, 64) == -1, "beyond slot");
        CHECK(get(s, 0, 65, buf, 64) == -2, "target too small");
        CHECK(get(s, 0, 0, buf, 0) == -3, "size check first");
        release(s);
        CHECK(adopt(src.data(), CHUNK + 1, err) == nullptr && err == -5, "len not a multiple of CHUNK");
        CHECK(adopt(src.data(), 0, err) == nullptr && err == -5, "len 0");
    }

    // two slots of the same plaintext never share a nonce: sealed bytes differ
    {
        Config c; configure(c);
        std::vector<uint8_t> src(16 * CHUNK, 0);
        int err;
        Slot *a = adopt(src.data(), src.size(), err), *b = adopt(src.data(), src.size(), err);
        std::vector<uint8_t> ra(1024), rb(1024);
        raw(a, 0, 1024, ra.data()); raw(b, 0, 1024, rb.data());
        CHECK(memcmp(ra.data(), rb.data(), 1024) != 0, "nonce reused");
        release(a); release(b);
    }

    // wipe
    { std::vector<uint8_t> v(1000, 0xAA); secure_wipe(v.data(), v.size()); bool z = true; for (auto x : v) z &= x == 0; CHECK(z, "secure_wipe"); }

    std::printf("%s (%d failures)\n", failures ? "TESTS FAILED" : "tests ok", failures);
    if (failures) return 1;

    // ---- timings -----------------------------------------------------------------------------------
    std::printf("\n%-5s %-9s %-4s | %-11s %-9s | %-11s\n", "n", "cipher", "thr", "adopt ms", "GB/s", "get 32K us");
    for (long n : {16L, 64L, 256L}) {
        auto src = random_striped(n, rng);
        for (Cipher ci : {Cipher::chacha20, Cipher::aes256ctr}) for (int thr : {1, 8}) {
            Config c; c.cipher = ci; c.threads = thr; configure(c);
            int err; Slot *s = nullptr;
            auto t0 = clk::now();
            const int reps = 5;
            for (int r = 0; r < reps; r++) { release(s); s = adopt(src.data(), src.size(), err); }
            double ta = std::chrono::duration<double>(clk::now() - t0).count() / reps;
            std::vector<uint8_t> out(32768);
            const long total = n * CHUNK;
            t0 = clk::now();
            const int g = 2000;
            for (int r = 0; r < g; r++) get(s, 128 + (long)((r * 7919L * 32768) % (total - 40000)), 32768, out.data(), out.size());
            double tg = std::chrono::duration<double>(clk::now() - t0).count() / g;
            std::printf("%-5ld %-9s %-4d | %-11.2f %-9.1f | %-11.1f\n", n, ci == Cipher::chacha20 ? "chacha20" : "aes-ctr", thr, ta * 1e3, total / ta / 1e9, tg * 1e6);
            release(s);
        }
    }
    return 0;
}
