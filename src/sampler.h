// sampler.h --- sample the tokens of one document
//
// This is all that worker threads run. It must never include R or Rcpp headers:
// that keeps the R API, which is not thread safe, out of reach of the workers.

#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <vector>

#include "alias.h"
#include "rng.h"

namespace tms {

// The distinct words of one document, ascending, and how often each occurs.
struct DocumentCounts {
  std::vector<int> word;
  std::vector<int> count;
};

// Sample document d. Reads shared inputs and writes only to `out`, so calls for
// different documents can run concurrently.
//
// theta is column-major with n_docs rows and one column per topic.
//
// overdispersion is an intraclass correlation, rho, in [0, 1). When positive,
// counts are Dirichlet-multinomial with concentration s = (1 - rho) / rho around
// the document's LDA word probabilities. This is a Polya urn: a token with n
// before it copies one of them, chosen uniformly, with probability n / (s + n),
// and is otherwise a new LDA draw. No extra uniforms are used when rho is 0, so
// plain LDA corpora do not depend on this feature.
inline void sample_document(
    std::size_t                    d,
    const double*                  theta,
    std::size_t                    n_docs,
    const std::vector<AliasTable>& topic_words,
    int                            doc_length,
    uint64_t                       master_seed,
    double                         overdispersion,
    DocumentCounts&                out
) {
  if (doc_length <= 0) return;

  Xoshiro256pp rng = document_rng(master_seed, d);

  AliasTable topics;
  topics.setup(theta + d, topic_words.size(), n_docs);

  std::vector<int> tokens(static_cast<std::size_t>(doc_length));

  const bool bursty = overdispersion > 0.0;
  const double s = bursty ? (1.0 - overdispersion) / overdispersion : 0.0;

  for (std::size_t n = 0; n < tokens.size(); n++) {
    if (bursty && n > 0) {
      const double before = static_cast<double>(n);
      if (rng.unif() * (s + before) < before) {
        const std::size_t j = static_cast<std::size_t>(rng.unif() * before);
        tokens[n] = tokens[std::min(j, n - 1)];
        continue;
      }
    }

    // Separate statements fix the order in which uniforms are consumed.
    const double u1 = rng.unif();
    const double u2 = rng.unif();
    const std::size_t z = topics.sample(u1, u2);

    const double u3 = rng.unif();
    const double u4 = rng.unif();
    tokens[n] = static_cast<int>(topic_words[z].sample(u3, u4));
  }

  std::sort(tokens.begin(), tokens.end());

  for (const int w : tokens) {
    if (out.word.empty() || out.word.back() != w) {
      out.word.push_back(w);
      out.count.push_back(1);
    } else {
      out.count.back()++;
    }
  }
}

}  // namespace tms
