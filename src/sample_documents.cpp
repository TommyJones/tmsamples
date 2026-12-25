// Export this as a header for use in other packages
// [[Rcpp::interfaces(r, cpp)]]

#include <Rcpp.h>
#include <RcppThread.h>

#include <algorithm>
#include <climits>
#include <cstdint>
#include <memory>
#include <vector>

#include "sampler.h"

using namespace Rcpp;

namespace {

// Draw a 64-bit seed from R's stream, on the main thread, so that set.seed()
// governs the result. Workers never touch R's RNG.
uint64_t draw_master_seed() {
  const uint64_t hi = static_cast<uint64_t>(R::unif_rand() * 4294967296.0);
  const uint64_t lo = static_cast<uint64_t>(R::unif_rand() * 4294967296.0);
  return (hi << 32) ^ lo;
}

// Every row must be usable as an unnormalized probability distribution.
void check_rows(const NumericMatrix& x, const char* name) {
  std::vector<double> sums(x.nrow(), 0.0);

  for (int j = 0; j < x.ncol(); j++) {
    for (int i = 0; i < x.nrow(); i++) {
      if (!R_finite(x(i, j))) stop("%s contains NA or Inf values", name);
      if (x(i, j) < 0.0) stop("%s contains negative values", name);
      sums[i] += x(i, j);
    }
  }

  for (std::size_t i = 0; i < sums.size(); i++) {
    if (!(sums[i] > 0.0) || !R_finite(sums[i]))
      stop("row %i of %s must have a positive, finite sum",
           static_cast<int>(i) + 1, name);
  }
}

}  // namespace


//' Sample a DTM or TCM based on hierarchical multinomial parameters
//' @keywords internal
//' @description
//'   Sample a sparse DTM or TCM based on hierarchical multinomial parameters.
//'   The random seed is drawn from R's random number generator.
//' @param theta Matrix where each row is a document, each column is a topic and
//'   the i,j entries represent the probability of sampling topic j from doc i.
//' @param beta Matrix where each row is a topic and each column is a token. The
//'   i,j entries represent the probability of sampling token j from topic i.
//' @param doc_lengths Integer vector of document lengths. Must be the same length
//'   as rows of \code{theta}.
//' @param verbose Boolean; do you want to print a simple progress counter to the console?
//' @param threads Integer number of parallel threads, defaults to 1.
//' @param overdispersion Added intraclass correlation of tokens within a
//'   document, at least 0 and less than 1. Zero is plain LDA.
//' @return Returns a \code{dgCMatrix} whose rows represent documents, columns
//'   represent tokens and i,j entries are the count of token j in document i.
// [[Rcpp::export]]
Rcpp::S4 sample_documents_c(
    const Rcpp::NumericMatrix theta,
    const Rcpp::NumericMatrix beta,
    const Rcpp::IntegerVector doc_lengths,
    const bool verbose = true,
    const int threads = 1,
    const double overdispersion = 0.0
) {

  const int Nd = theta.nrow();
  const int Nk = beta.nrow();
  const int Nv = beta.ncol();

  if (theta.ncol() != Nk)
    stop("ncol(theta) must equal nrow(beta)");

  if (doc_lengths.size() != Nd)
    stop("nrow(theta) must equal length(doc_lengths)");

  if (threads < 1)
    stop("threads must be 1 or greater");

  if (!(overdispersion >= 0.0 && overdispersion < 1.0))
    stop("overdispersion must be at least 0 and less than 1");

  for (int d = 0; d < Nd; d++) {
    // NA_INTEGER is negative, so this catches it too
    if (doc_lengths[d] < 0) stop("doc_lengths must not be negative or NA");
  }

  check_rows(theta, "theta");
  check_rows(beta, "beta");

  const uint64_t master_seed = draw_master_seed();

  std::vector<tms::AliasTable> topic_words(Nk);
  for (int k = 0; k < Nk; k++) {
    topic_words[k].setup(beta.begin() + k, Nv, Nk);
  }

  // Workers see plain C++ data only, never an Rcpp object.
  const double* theta_ptr = theta.begin();
  const std::vector<int> lengths(doc_lengths.begin(), doc_lengths.end());
  std::vector<tms::DocumentCounts> docs(Nd);

  auto sample_range = [&](int begin, int end) {
    for (int d = begin; d < end; d++) {
      tms::sample_document(
        d, theta_ptr, Nd, topic_words, lengths[d], master_seed, overdispersion,
        docs[d]
      );
    }
  };

  // Documents are handed out in batches. Between batches no worker is running,
  // and the main thread prints progress and checks for interrupts. Batches are
  // also capped by tokens, so that long documents do not delay an interrupt.
  const int n_threads = std::min(threads, std::max(Nd, 1));
  const int batch = std::max(Nd / 100 + 1, n_threads * 16);
  const double batch_tokens = 1e6 * n_threads;

  std::unique_ptr<RcppThread::ThreadPool> pool;
  if (n_threads > 1) pool.reset(new RcppThread::ThreadPool(n_threads));

  for (int begin = 0; begin < Nd; ) {
    int end = begin;
    double tokens = 0.0;
    while (end < Nd && end - begin < batch && tokens < batch_tokens) {
      tokens += lengths[end];
      end++;
    }
    const int chunk = std::max((end - begin) / (n_threads * 4), 1);

    if (pool) {
      for (int b = begin; b < end; ) {
        const int e = b + std::min(chunk, end - b);
        pool->push([&sample_range, b, e] { sample_range(b, e); });
        b = e;
      }
      pool->wait();
    } else {
      sample_range(begin, end);
    }

    begin = end;

    RcppThread::checkUserInterrupt();
    if (verbose)
      RcppThread::Rcout << static_cast<int>(100.0 * begin / Nd) << "%\r";
  }

  if (pool) pool->join();
  if (verbose) RcppThread::Rcout << "\n";

  // Assemble a documents x words compressed sparse column matrix. Visiting
  // documents in order leaves the row indices of each column sorted.
  std::vector<double> col_sizes(Nv, 0.0);
  double nnz = 0.0;
  for (const auto& doc : docs) {
    for (const int w : doc.word) col_sizes[w]++;
    nnz += static_cast<double>(doc.word.size());
  }
  if (nnz > INT_MAX)
    stop("result has too many non-zero entries for a sparse Matrix");

  IntegerVector p(Nv + 1);
  for (int w = 0; w < Nv; w++) p[w + 1] = p[w] + static_cast<int>(col_sizes[w]);

  IntegerVector i(static_cast<R_xlen_t>(nnz));
  NumericVector x(static_cast<R_xlen_t>(nnz));
  std::vector<int> next(p.begin(), p.end());

  for (int d = 0; d < Nd; d++) {
    for (std::size_t n = 0; n < docs[d].word.size(); n++) {
      const int pos = next[docs[d].word[n]]++;
      i[pos] = d;
      x[pos] = docs[d].count[n];
    }
  }

  S4 out("dgCMatrix");
  out.slot("i") = i;
  out.slot("p") = p;
  out.slot("x") = x;
  out.slot("Dim") = IntegerVector::create(Nd, Nv);

  return out;
}
