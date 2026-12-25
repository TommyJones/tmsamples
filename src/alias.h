// alias.h --- Vose alias table for O(1) categorical sampling
//
// Adapted from warp_alias.h in tidylda (same author, MIT). Building a table
// costs O(K); each draw is then one load and one comparison. The table holds no
// generator: uniforms are passed in.
//
// No R or Rcpp headers may be included here.

#pragma once

#include <cstddef>
#include <vector>

namespace tms {

class AliasTable {
public:
  // Build from k unnormalized weights read at w[0], w[stride], w[2 * stride]...
  // The stride lets a row of a column-major matrix be read in place. Weights
  // must be finite, non-negative and not all zero; the caller checks this.
  void setup(const double* w, std::size_t k, std::size_t stride) {
    prob_.resize(k);
    alias_.resize(k);
    small_.clear();
    large_.clear();

    double sum = 0.0;
    for (std::size_t i = 0; i < k; i++) sum += w[i * stride];

    for (std::size_t i = 0; i < k; i++) {
      // Divide before multiplying: k / sum can overflow for a tiny sum.
      prob_[i] = w[i * stride] / sum * static_cast<double>(k);
      alias_[i] = i;
      (prob_[i] < 1.0 ? small_ : large_).push_back(i);
    }

    // Pair a light entry with a heavy one until each is a two-way mixture.
    while (!small_.empty() && !large_.empty()) {
      const std::size_t s = small_.back(); small_.pop_back();
      const std::size_t l = large_.back(); large_.pop_back();

      alias_[s] = l;
      prob_[l] = (prob_[l] + prob_[s]) - 1.0;

      (prob_[l] < 1.0 ? small_ : large_).push_back(l);
    }

    // Leftovers equal 1 up to rounding error.
    for (std::size_t i : large_) prob_[i] = 1.0;
    for (std::size_t i : small_) prob_[i] = 1.0;
  }

  // Draw one index. u1 picks the entry, u2 picks within it. Both on [0, 1).
  std::size_t sample(double u1, double u2) const {
    const std::size_t k = prob_.size();
    std::size_t i = static_cast<std::size_t>(u1 * static_cast<double>(k));
    if (i >= k) i = k - 1;
    return u2 < prob_[i] ? i : alias_[i];
  }

private:
  std::vector<double>      prob_;
  std::vector<std::size_t> alias_;
  std::vector<std::size_t> small_;  // scratch, kept to avoid reallocation
  std::vector<std::size_t> large_;
};

}  // namespace tms
