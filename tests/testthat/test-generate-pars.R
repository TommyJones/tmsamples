
Nk <- 4
Nd <- 50
Nv <- 1000

alpha <- rgamma(Nk, 0.5)

test_that("generate zipf works", {
  beta <- generate_zipf(vocab_size = Nv, magnitude = 500, zipf_par = 1.1)

  expect_equal(length(beta), Nv)

})

beta <- generate_zipf(vocab_size = Nv, magnitude = 500, zipf_par = 1.1)

test_that("sampling parameters works", {
  pars <- sample_parameters(alpha, beta, Nd)

  expect_equal(nrow(pars$theta), Nd)

  expect_equal(ncol(pars$theta), Nk)

  expect_equal(nrow(pars$phi), Nk)

  expect_equal(ncol(pars$phi), Nv)

  # below ensures rows sum to 1
  expect_equal(sum(rowSums(pars$theta)), Nd)

  expect_equal(sum(rowSums(pars$phi)), Nk)

})

pars <- sample_parameters(alpha, beta, Nd)

doc_lengths <- rpois(Nd, 50)

test_that("sampling documents works", {
  dtm <- sample_documents(
    theta = pars$theta,
    phi = pars$phi,
    doc_lengths = doc_lengths,
    threads = 1
  )

  expect_equal(sum(dim(dtm)), Nd + Nv)
})


test_that("parallel sampling documents works", {
  dtm <- sample_documents(
    theta = pars$theta,
    phi = pars$phi,
    doc_lengths = doc_lengths,
    threads = 2
  )

  expect_equal(sum(dim(dtm)), Nd + Nv)
})

test_that("small Dirichlet parameters do not give NaN", {
  set.seed(1)
  pars <- sample_parameters(rep(1e-4, 10), rep(1e-4, 20), 2000)

  expect_true(all(is.finite(pars$theta)))
  expect_true(all(is.finite(pars$phi)))
  expect_equal(unname(rowSums(pars$theta)), rep(1, 2000))

  # every topic is equally likely to dominate
  expect_gt(chisq.test(tabulate(max.col(pars$theta), 10))$p.value, 1e-4)
})

test_that("parameters have Dirichlet mean and variance", {
  set.seed(2)
  alpha <- c(0.1, 0.5, 2, 0)
  a0 <- sum(alpha)
  theta <- unname(sample_parameters(alpha, rep(1, 5), 1e5)$theta)

  m <- alpha / a0

  expect_equal(colMeans(theta), m, tolerance = 0.02)
  expect_equal(apply(theta, 2, var), m * (1 - m) / (a0 + 1), tolerance = 0.03)
  expect_true(all(theta[, 4] == 0))
})

test_that("invalid Dirichlet parameters raise errors", {
  expect_error(sample_parameters(c(-1, 1), rep(1, 5), 3), "alpha")
  expect_error(sample_parameters(c(0, 0), rep(1, 5), 3), "alpha")
  expect_error(sample_parameters(c(1, 1), c(1, NA), 3), "beta")
})
