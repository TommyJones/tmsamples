make_pars <- function(Nd = 200, Nk = 5, Nv = 300, seed = 42) {
  set.seed(seed)
  sample_parameters(rep(0.2, Nk), generate_zipf(Nv, 50), Nd)
}

draw <- function(pars, len, threads = 1, seed = NULL) {
  if (! is.null(seed)) set.seed(seed)
  sample_documents(pars$theta, pars$beta, len, verbose = FALSE, threads = threads)
}

test_that("results depend on the seed and not on the number of threads", {
  pars <- make_pars()
  len <- rpois(200, 60)

  one <- draw(pars, len, threads = 1, seed = 1)

  expect_identical(draw(pars, len, threads = 1, seed = 1), one)
  expect_identical(draw(pars, len, threads = 2, seed = 1), one)
  expect_identical(draw(pars, len, threads = 8, seed = 1), one)

  # consecutive calls and different seeds give different documents
  expect_false(identical(draw(pars, len), one))
  expect_false(identical(draw(pars, len, seed = 2), one))
})

test_that("sampling works when R's RNG has not been used yet", {
  pars <- make_pars()

  old <- get(".Random.seed", envir = globalenv())
  on.exit(assign(".Random.seed", old, envir = globalenv()))
  rm(".Random.seed", envir = globalenv())

  expect_equal(sum(draw(pars, rep(10, 200))), 2000)
})

test_that("the result is a valid matrix with the requested document lengths", {
  pars <- make_pars()
  len <- rep(c(0, 1, 75, 500), 50)

  dtm <- draw(pars, len, threads = 4)

  expect_s4_class(dtm, "dgCMatrix")
  expect_true(validObject(dtm))
  expect_equal(dim(dtm), c(200, 300))
  expect_equal(unname(Matrix::rowSums(dtm)), len)
  expect_equal(rownames(dtm), rownames(pars$theta))
  expect_equal(colnames(dtm), colnames(pars$beta))
})

test_that("edge case dimensions work", {
  one <- sample_documents(matrix(1), matrix(1), 7, verbose = FALSE)
  expect_equal(as.matrix(one), matrix(7))

  empty <- sample_documents(matrix(1, 3, 1), matrix(1, 1, 4), rep(0, 3),
                            verbose = FALSE)
  expect_equal(dim(empty), c(3, 4))
  expect_equal(sum(empty), 0)
})

test_that("words with zero probability are never sampled", {
  # each document has one topic, and topics have disjoint vocabularies
  theta <- rbind(c(1, 0), c(0, 1))
  beta <- rbind(c(0.7, 0, 0.3, 0, 0), c(0, 0.5, 0, 0.5, 0))

  set.seed(3)
  dtm <- as.matrix(sample_documents(theta, beta, c(1e5, 1e5), verbose = FALSE))

  expect_equal(dtm[1, c(2, 4, 5)], c(0, 0, 0))
  expect_equal(dtm[2, c(1, 3, 5)], c(0, 0, 0))
})

test_that("counts follow theta %*% beta", {
  Nd <- 20
  pars <- make_pars(Nd = Nd, Nk = 4, Nv = 30)
  len <- rep(20000, Nd)

  # unnormalized rows are allowed
  set.seed(4)
  dtm <- sample_documents(pars$theta * 3, pars$beta * 0.5, len,
                          verbose = FALSE, threads = 2)

  expected <- pars$theta %*% pars$beta * 20000
  keep <- expected > 5

  stat <- sum(((as.matrix(dtm) - expected)^2 / expected)[keep])

  # pooling the small cells would add a little; this is slightly conservative
  expect_gt(pchisq(stat, sum(keep) - Nd, lower.tail = FALSE), 1e-4)
  expect_gt(pchisq(stat, sum(keep), lower.tail = TRUE), 1e-4)
})

test_that("documents are independent of each other", {
  # identical theta: correlation between neighboring documents should vanish
  Nd <- 2000
  theta <- matrix(0.5, Nd, 2)
  beta <- rbind(c(0.9, 0.1), c(0.1, 0.9))

  set.seed(5)
  x <- as.matrix(sample_documents(theta, beta, rep(100, Nd), verbose = FALSE))[, 1]

  expect_lt(abs(cor(x[-1], x[-Nd])), 4 / sqrt(Nd))
  expect_equal(mean(x), 50, tolerance = 0.02)
  expect_equal(var(x), 25, tolerance = 0.15)
})

test_that("invalid inputs raise errors", {
  theta <- matrix(0.5, 3, 2)
  beta <- matrix(0.25, 2, 4)
  f <- function(theta. = theta, beta. = beta, len = rep(5, 3), ...) {
    sample_documents(theta., beta., len, verbose = FALSE, ...)
  }

  bad <- function(x, value) { x[1, 1] <- value; x }
  zero_row <- function(x) { x[1, ] <- 0; x }

  expect_error(f(bad(theta, -1)), "theta contains negative")
  expect_error(f(beta. = bad(beta, -1)), "beta contains negative")
  expect_error(f(bad(theta, NA)), "theta contains NA")
  expect_error(f(beta. = bad(beta, Inf)), "beta contains NA or Inf")
  expect_error(f(zero_row(theta)), "row 1 of theta")
  expect_error(f(beta. = zero_row(beta)), "row 1 of beta")
  expect_error(f(beta. = beta[c(1, 1, 2), ]), "ncol\\(theta\\)")
  expect_error(f(len = c(5, -1, 5)), "negative")
  expect_error(f(len = c(5, NA, 5)), "NA or Inf")
  expect_error(f(len = 5), "doc_lengths")
  expect_error(f(threads = 0), "threads")
  expect_error(f(threads = NA_real_), "threads")
})

test_that("argument handling matches the documentation", {
  theta <- matrix(0.5, 3, 2)
  beta <- matrix(0.25, 2, 4)

  expect_error(sample_documents(as.data.frame(theta), beta, rep(5, 3)), "theta must be a matrix")
  expect_error(sample_documents(theta, as.data.frame(beta), rep(5, 3)), "beta must be a matrix")
  expect_error(sample_documents(theta, beta, rep(5, 3), verbose = "yes"), "verbose")
  expect_error(sample_documents(theta, beta, rep(5, 3), verbose = NA), "verbose")
  expect_error(sample_documents(theta, beta, rep(5, 3), threads = "2"), "threads")

  expect_message(
    dtm <- sample_documents(theta, beta, rep(5, 3), verbose = FALSE, threads = 10),
    "more threads than objects"
  )
  expect_equal(sum(dtm), 15)

  # lengths are rounded
  dtm <- sample_documents(theta, beta, c(4.6, 5.2, 5), verbose = FALSE)
  expect_equal(Matrix::rowSums(dtm), c(5, 5, 5))
})

test_that("verbose controls progress output", {
  theta <- matrix(0.5, 3, 2)
  beta <- matrix(0.25, 2, 4)

  expect_output(sample_documents(theta, beta, rep(5, 3), verbose = TRUE), "100%")
  expect_silent(sample_documents(theta, beta, rep(5, 3), verbose = FALSE))
})

test_that("a fixed seed gives the same corpus across versions and platforms", {
  # If this fails, the random stream changed: say so in NEWS.md, because
  # corpora generated from a seed will no longer be reproducible.
  theta <- rbind(c(0.75, 0.25), c(0.25, 0.75))
  beta <- rbind(c(0.5, 0.25, 0.25, 0), c(0, 0.25, 0.25, 0.5))

  dtm <- draw(list(theta = theta, beta = beta), c(100, 100), seed = 1)

  expect_equal(as.matrix(dtm), rbind(c(37, 32, 22, 9), c(17, 20, 29, 34)))
})
