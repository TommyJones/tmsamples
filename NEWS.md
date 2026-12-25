# tmsamples 0.1.0

* Fixed a data race in `sample_documents()` with `threads > 1`. Threads updated
  one shared sparse matrix, which could silently drop tokens, so that some rows
  summed to less than `doc_lengths`, and is undefined behavior that could crash
  R. Now each document has its own storage and the matrix is assembled
  afterwards.
* `set.seed()` now fully determines the result of `sample_documents()`, at any
  number of threads. **A given seed gives a different corpus than in 0.0.1.**
  Install the `v0.0.1` tag to get the old behavior.
* `sample_documents()` no longer fails in a fresh session where no random number
  has been drawn.
* `sample_documents()` is much faster: drawing a token no longer sorts the whole
  vocabulary.
* `sample_documents()` now rejects negative values and all-zero rows in `theta`
  and `phi`, and negative document lengths.
* `sample_parameters()` no longer returns `NaN` rows when `alpha` or `beta` is
  very small. Its seeded draws also differ from 0.0.1.
* Dropped the BH, dqrng, gtools, RcppArmadillo and sitmo dependencies.
