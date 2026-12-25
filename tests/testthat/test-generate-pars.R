
Nk <- 4
Nd <- 50
Nv <- 1000

alpha <- rgamma(Nk, 0.5)

test_that("generate zipf works", {
  eta <- generate_zipf(vocab_size = Nv, magnitude = 500, zipf_par = 1.1)

  expect_equal(length(eta), Nv)

})

eta <- generate_zipf(vocab_size = Nv, magnitude = 500, zipf_par = 1.1)

test_that("sampling parameters works", {
  pars <- sample_parameters(alpha, eta, Nd)

  expect_equal(nrow(pars$theta), Nd)

  expect_equal(ncol(pars$theta), Nk)

  expect_equal(nrow(pars$beta), Nk)

  expect_equal(ncol(pars$beta), Nv)

  # below ensures rows sum to 1
  expect_equal(sum(rowSums(pars$theta)), Nd)

  expect_equal(sum(rowSums(pars$beta)), Nk)

})

pars <- sample_parameters(alpha, eta, Nd)

doc_lengths <- rpois(Nd, 50)

test_that("sampling documents works", {
  dtm <- sample_documents(
    theta = pars$theta,
    beta = pars$beta,
    doc_lengths = doc_lengths,
    threads = 1
  )

  expect_equal(sum(dim(dtm)), Nd + Nv)
})


test_that("parallel sampling documents works", {
  dtm <- sample_documents(
    theta = pars$theta,
    beta = pars$beta,
    doc_lengths = doc_lengths,
    threads = 2
  )

  expect_equal(sum(dim(dtm)), Nd + Nv)
})

test_that("small Dirichlet parameters do not give NaN", {
  set.seed(1)
  pars <- sample_parameters(rep(1e-4, 10), rep(1e-4, 20), 2000)

  expect_true(all(is.finite(pars$theta)))
  expect_true(all(is.finite(pars$beta)))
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
  expect_error(sample_parameters(c(1, 1), c(1, NA), 3), "eta")
})

test_that("generate_zipf follows a power law with the requested total", {
  z <- generate_zipf(vocab_size = 1000, magnitude = 500, zipf_par = 1.3)

  expect_equal(sum(z), 500)
  expect_equal(unname(z[1] / z[10]), 10 ^ 1.3)
  expect_equal(names(z)[c(1, 1000)], c("w_1", "w_1000"))
})

test_that("sample_parameters names topics, words and documents", {
  named <- sample_parameters(c(1, 1), c(cat = 1, dog = 1, emu = 1), 4)

  expect_equal(rownames(named$beta), c("t_1", "t_2"))
  expect_equal(colnames(named$beta), c("cat", "dog", "emu"))
  expect_equal(colnames(named$theta), rownames(named$beta))
  expect_equal(rownames(named$theta), paste0("d_", 1:4))

  unnamed <- sample_parameters(c(1, 1), c(1, 1, 1), 4)
  expect_equal(colnames(unnamed$beta), paste0("w_", 1:3))
})

test_that("sample_parameters is reproducible and rejects a matrix eta", {
  set.seed(1)
  a <- sample_parameters(c(1, 2), rep(1, 5), 10)
  set.seed(1)
  b <- sample_parameters(c(1, 2), rep(1, 5), 10)
  expect_identical(a, b)

  expect_error(sample_parameters(c(1, 1), matrix(1, 2, 5), 3), "not yet supported")
})
