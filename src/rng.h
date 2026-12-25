// rng.h --- random number generation for worker threads
//
// Adapted from warp_rng.h in tidylda (same author, MIT). Two rules:
//
//   1. R's RNG is only touched from the main thread, to draw a master seed.
//   2. Streams belong to the DOCUMENT, not the thread: seed = f(master, d).
//      Results therefore do not depend on the number of threads.
//
// Seeds are hashed because xorshift-family generators give correlated streams
// when seeded with nearby integers.
//
// No R or Rcpp headers may be included here.

#pragma once

#include <cstdint>

namespace tms {

// splitmix64. Public domain, Sebastiano Vigna.
inline uint64_t splitmix64(uint64_t x) {
  x += 0x9E3779B97F4A7C15ULL;
  x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9ULL;
  x = (x ^ (x >> 27)) * 0x94D049BB133111EBULL;
  return x ^ (x >> 31);
}

// xoshiro256++ 1.0. Public domain, Blackman and Vigna.
class Xoshiro256pp {
public:
  explicit Xoshiro256pp(uint64_t seed) {
    for (int i = 0; i < 4; i++) {
      seed = splitmix64(seed);
      s_[i] = seed;
    }
  }

  uint64_t next() {
    const uint64_t result = rotl(s_[0] + s_[3], 23) + s_[0];
    const uint64_t t = s_[1] << 17;
    s_[2] ^= s_[0];
    s_[3] ^= s_[1];
    s_[1] ^= s_[2];
    s_[0] ^= s_[3];
    s_[2] ^= t;
    s_[3] = rotl(s_[3], 45);
    return result;
  }

  // Uniform on [0, 1) with 53 significant bits. The divisor is 2^53.
  double unif() {
    return static_cast<double>(next() >> 11) / 9007199254740992.0;
  }

private:
  static uint64_t rotl(const uint64_t x, int k) {
    return (x << k) | (x >> (64 - k));
  }
  uint64_t s_[4];
};

// The generator for document d.
inline Xoshiro256pp document_rng(uint64_t master, uint64_t d) {
  return Xoshiro256pp(splitmix64(splitmix64(master) ^ splitmix64(d)));
}

}  // namespace tms
