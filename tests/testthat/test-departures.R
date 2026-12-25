# Tests for departures from the LDA data generating process

make_corpus <- function(Nd = 100, Nk = 4, Nv = 200, len = 150, seed = 10) {
  set.seed(seed)
  pars <- sample_parameters(rep(0.2, Nk), generate_zipf(Nv, 50), Nd)
  pars$dtm <- sample_documents(pars$theta, pars$beta, rep(len, Nd), verbose = FALSE)
  pars
}

test_that("0.1.0 argument names are rejected", {
  expect_error(sample_parameters(c(1, 1), beta = c(1, 1), 3), "unused argument")
  expect_error(
    sample_documents(matrix(1), phi = matrix(1), doc_lengths = 1),
    "unused argument"
  )
  expect_named(sample_parameters(c(1, 1), c(1, 1), 3), c("theta", "beta"))
})

# logistic-normal topics -------------------------------------------------------

test_that("logistic-normal log ratios have the requested mean and covariance", {
  mu <- c(1, 0, -1)
  Sigma <- matrix(c(1, 0.6, 0, 0.6, 2, -0.3, 0, -0.3, 0.5), 3)

  set.seed(1)
  theta <- sample_theta_logistic_normal(mu, Sigma, 50000)

  expect_equal(dim(theta), c(50000, 3))
  expect_equal(unname(rowSums(theta)), rep(1, 50000))
  expect_equal(rownames(theta)[1:2], c("d_1", "d_2"))
  expect_equal(colnames(theta), c("t_1", "t_2", "t_3"))

  # log(theta_k / theta_3) is normal with contrast A
  A <- rbind(c(1, 0, -1), c(0, 1, -1))
  log_ratio <- unname(log(theta[, 1:2] / theta[, 3]))

  expect_equal(colMeans(log_ratio), as.vector(A %*% mu), tolerance = 0.02)
  expect_equal(cov(log_ratio), A %*% Sigma %*% t(A), tolerance = 0.03)
})

test_that("logistic-normal topics can be positively correlated", {
  Sigma <- diag(6)
  Sigma[1, 2] <- Sigma[2, 1] <- 0.9

  set.seed(2)
  theta <- sample_theta_logistic_normal(rep(0, 6), Sigma, 20000)

  expect_gt(cor(theta)[1, 2], 0.3)
  expect_lt(cor(theta)[1, 3], 0)
})

test_that("logistic-normal edge cases work", {
  set.seed(3)
  extreme <- sample_theta_logistic_normal(rep(0, 5), diag(1e6, 5), 1000)
  expect_true(all(is.finite(extreme)))
  expect_equal(unname(rowSums(extreme)), rep(1, 1000))

  expect_equal(dim(sample_theta_logistic_normal(c(0, 0), diag(2), 1)), c(1, 2))

  # zero variance gives the softmax of mu
  fixed <- sample_theta_logistic_normal(log(c(1, 3)), matrix(0, 2, 2), 2)
  expect_equal(unname(fixed), rbind(c(0.25, 0.75), c(0.25, 0.75)))

  expect_error(sample_theta_logistic_normal(c(0, NA), diag(2), 5), "mu")
  expect_error(sample_theta_logistic_normal(c(0, 0), diag(3), 5), "Sigma")
  expect_error(
    sample_theta_logistic_normal(c(0, 0), matrix(c(1, 0, 0.5, 1), 2), 5),
    "symmetric"
  )
  expect_error(
    sample_theta_logistic_normal(c(0, 0), matrix(c(1, 2, 2, 1), 2), 5),
    "positive definite"
  )
})

# overdispersion ---------------------------------------------------------------

test_that("overdispersed counts have Dirichlet-multinomial moments", {
  Nd <- 40000
  n <- 50
  theta <- matrix(c(0.7, 0.3), Nd, 2, byrow = TRUE)
  beta <- rbind(c(0.5, 0.3, 0.2, 0), c(0.1, 0.1, 0.3, 0.5))
  p <- as.vector(c(0.7, 0.3) %*% beta)

  for (rho in c(0.02, 0.3)) {
    set.seed(4)
    x <- as.matrix(sample_documents(theta, beta, rep(n, Nd), verbose = FALSE,
                                    threads = 2, overdispersion = rho))

    expect_equal(colMeans(x), n * p, tolerance = 0.02)
    expect_equal(apply(x, 2, var), n * p * (1 - p) * (1 + (n - 1) * rho),
                 tolerance = 0.04)
  }
})

test_that("overdispersion adds to LDA's intraclass correlation as documented", {
  # Two tokens per document: they match with probability set by the correlation.
  # With one-word topics, LDA's own correlation is 1 / (alpha_0 + 1).
  Nd <- 200000
  rho <- 0.2
  phi <- 1 / 3

  set.seed(5)
  theta <- sample_parameters(c(1, 1), c(1, 1), Nd)$theta
  x <- as.matrix(sample_documents(theta, diag(2), rep(2, Nd), verbose = FALSE,
                                  overdispersion = rho))

  total <- phi + rho * (1 - phi)
  expect_equal(mean(x[, 1] != 1), 0.5 + 0.5 * total, tolerance = 0.01)
})

test_that("overdispersion keeps lengths, seeds and thread independence", {
  pars <- make_corpus()
  len <- rep(c(0, 1, 2, 300), 25)
  f <- function(threads, ...) {
    set.seed(6)
    sample_documents(pars$theta, pars$beta, len, FALSE, threads, ...)
  }

  one <- f(1, overdispersion = 0.1)
  expect_equal(unname(Matrix::rowSums(one)), len)
  expect_identical(f(2, overdispersion = 0.1), one)
  expect_identical(f(8, overdispersion = 0.1), one)

  expect_identical(f(1, overdispersion = 0), f(1))
  expect_false(identical(f(1), one))

  # near 1, each document is almost a single repeated word
  expect_lt(length(f(1, overdispersion = 0.9999)@x), 100)
})

test_that("a fixed seed gives the same overdispersed corpus across versions", {
  # See the matching test in test-sample-documents.R
  theta <- rbind(c(0.75, 0.25), c(0.25, 0.75))
  beta <- rbind(c(0.5, 0.25, 0.25, 0), c(0, 0.25, 0.25, 0.5))

  set.seed(1)
  dtm <- sample_documents(theta, beta, c(100, 100), verbose = FALSE,
                          overdispersion = 0.25)

  expect_equal(as.matrix(dtm), rbind(c(21, 49, 20, 10), c(7, 32, 4, 57)))
})

test_that("invalid overdispersion raises an error", {
  for (bad in list(-0.1, 1, NA_real_, "a", c(0.1, 0.2))) {
    expect_error(
      sample_documents(matrix(1), matrix(1), 5, FALSE, overdispersion = bad),
      "overdispersion"
    )
  }
})

# near-duplicates --------------------------------------------------------------

test_that("near-duplicates keep the originals, lengths and truth", {
  pars <- make_corpus()
  source <- c(3, 7, 3)

  out <- add_near_duplicates(pars$dtm, pars$theta, pars$beta, source, threads = 8)

  expect_s4_class(out$dtm, "dgCMatrix")
  expect_true(validObject(out$dtm))
  expect_identical(out$dtm[1:100, ], pars$dtm)
  expect_equal(unname(Matrix::rowSums(out$dtm)), rep(150, 103))
  expect_equal(out$source, c(rep(NA, 100), 3L, 7L, 3L))
  expect_equal(unname(out$theta), unname(pars$theta[c(1:100, source), ]))
  expect_equal(rownames(out$dtm)[101:103], c("d_3_dup1", "d_7_dup1", "d_3_dup2"))
  expect_equal(rownames(out$theta), rownames(out$dtm))
  expect_equal(colnames(out$dtm), colnames(pars$dtm))

  # copies of the same document differ from each other
  expect_false(identical(out$dtm[101, ], out$dtm[103, ]))
})

test_that("keep controls similarity to the source", {
  pars <- make_corpus(len = 1000)
  overlap <- function(keep) {
    out <- add_near_duplicates(pars$dtm, pars$theta, pars$beta, 1:100, keep = keep)
    sum(pmin(as.matrix(out$dtm[1:100, ]), as.matrix(out$dtm[101:200, ])))
  }

  exact <- add_near_duplicates(pars$dtm, pars$theta, pars$beta, 1:100, keep = 1)
  expect_equal(unname(as.matrix(exact$dtm[101:200, ])), unname(as.matrix(pars$dtm)))

  set.seed(7)
  o <- vapply(c(0, 0.5, 0.9), overlap, 0)
  expect_true(all(diff(o) > 0))
})

test_that("near-duplicates handle no sources, no names and repeated calls", {
  pars <- make_corpus(Nd = 5)

  none <- add_near_duplicates(pars$dtm, pars$theta, pars$beta, integer(0))
  expect_identical(none$dtm, pars$dtm)

  bare <- sample_documents(unname(pars$theta), unname(pars$beta), rep(9, 5), FALSE)
  out <- add_near_duplicates(bare, unname(pars$theta), unname(pars$beta), 2)
  expect_null(rownames(out$dtm))
  expect_equal(dim(out$dtm), c(6, 200))

  a <- add_near_duplicates(pars$dtm, pars$theta, pars$beta, 2)
  b <- add_near_duplicates(a$dtm, a$theta, pars$beta, 2)
  expect_equal(rownames(b$dtm)[6:7], c("d_2_dup1", "d_2_dup2"))
})

test_that("invalid near-duplicate arguments raise errors", {
  pars <- make_corpus(Nd = 5)
  f <- function(source = 1, ...) {
    add_near_duplicates(pars$dtm, pars$theta, pars$beta, source, ...)
  }

  expect_error(f(0), "source")
  expect_error(f(6), "source")
  expect_error(f(NA), "source")
  expect_error(f(keep = 1.1), "keep")
  expect_error(add_near_duplicates(as.matrix(pars$dtm), pars$theta, pars$beta, 1), "dgCMatrix")
  expect_error(add_near_duplicates(pars$dtm, pars$theta[1:2, ], pars$beta, 1), "theta")
  expect_error(add_near_duplicates(pars$dtm, pars$theta, pars$beta[, 1:3], 1), "beta")
})

# document lengths -------------------------------------------------------------

test_that("document lengths depend on topics as documented", {
  theta <- rbind(c(1, 0), c(0.5, 0.5), c(0, 1))[rep(1:3, each = 20000), ]
  group <- rep(1:3, each = 20000)

  set.seed(8)
  len <- sample_doc_lengths(theta, c(50, 200))

  expect_equal(as.vector(tapply(len, group, mean)), c(50, 125, 200), tolerance = 0.01)
  expect_equal(as.vector(tapply(len, group, var)), c(50, 125, 200), tolerance = 0.05)

  # equal topic lengths give ordinary Poisson lengths
  set.seed(9)
  flat <- sample_doc_lengths(theta, c(80, 80))
  set.seed(9)
  expect_equal(flat, rpois(60000, 80))

  expect_error(sample_doc_lengths(theta, 1), "topic_lengths")
  expect_error(sample_doc_lengths(theta, c(1, -1)), "topic_lengths")
  expect_error(sample_doc_lengths(1:3, c(1, 1)), "theta")
})

# vocabulary shape -------------------------------------------------------------

test_that("generate_zipf defaults are a pure power law", {
  z <- 1 / (1:500) ^ 1.07
  expect_equal(unname(generate_zipf(500, 20)), z / sum(z) * 20)
  expect_equal(generate_zipf(500, 20, 1.07, tail_start = 100), generate_zipf(500, 20))
})

test_that("generate_zipf can bend the head and the tail", {
  z <- unname(generate_zipf(1000, 30, 1.2, shift = 4, tail_start = 100, tail_par = 2))
  expect_equal(sum(z), 30)
  expect_true(all(diff(z) < 0))

  slope <- function(i, j) -log(z[j] / z[i]) / log((j + 4) / (i + 4))
  expect_equal(slope(1, 50), 1.2)
  expect_equal(slope(100, 1000), 2)   # the tail passes through the word at the break
  expect_equal(slope(50, 100), 1.2)

  expect_error(generate_zipf(10, 1, shift = -1), "shift")
  expect_error(generate_zipf(10, 1, tail_start = 0), "tail_start")
})
