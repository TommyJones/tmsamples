
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tmsamples

<!-- badges: start -->

[![R-CMD-check](https://github.com/TommyJones/tmsamples/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/TommyJones/tmsamples/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The goal of tmsamples is to simulate term frequency matrices (DTMs or
TCMs) based on parameters from real or simulated probabilistic topic
models.

This corpus simulation is a core part of my dissertation research. The
basic idea is: if you can simulate a corpus using the functional form of
a topic model, and that corpus retains the gross statistical properties
of human language, then we can use simulated corpora to derive rules and
metrics to fit well specified topic models. Conversely, we can avoid
pathologically misspecified models.

## Installation

You can install the GitHub version of tmsamples with:

``` r
library(remotes)
remotes::install_github("tommyjones/tmsamples")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(tmsamples)
#> Loading required package: Matrix


Nk <- 4
Nd <- 50
Nv <- 1000

alpha <- rgamma(Nk, 0.5)

eta <- generate_zipf(vocab_size = Nv, magnitude = 500, zipf_par = 1.1)

pars <- sample_parameters(alpha, eta, Nd)

doc_lengths <- rpois(Nd, 50)

dtm <- sample_documents(
  theta = pars$theta,
  beta = pars$beta,
  doc_lengths = doc_lengths,
  verbose = FALSE, ## verbose controls printing of progress
  threads = 2 ## threads controls parallel computation
)
```

## Departures from LDA

Real corpora break LDA’s assumptions. Each of these is off by default,
and they can be combined.

``` r
# Correlated topics: topics 1 and 2 tend to appear together
Sigma <- diag(Nk)
Sigma[1, 2] <- Sigma[2, 1] <- 0.8

theta <- sample_theta_logistic_normal(mu = rep(0, Nk), Sigma = Sigma, num_documents = Nd)

# A vocabulary that is not a pure power law: flatter head, steeper tail
eta <- generate_zipf(Nv, 500, 1.1, shift = 3, tail_start = 200, tail_par = 2)

beta <- sample_parameters(alpha, eta, Nd)$beta

# Length that depends on topic: documents about topic 4 are longest
doc_lengths <- sample_doc_lengths(theta, topic_lengths = c(50, 50, 50, 200))

# Bursty words: a word used once is more likely to be used again
dtm <- sample_documents(theta, beta, doc_lengths, verbose = FALSE, overdispersion = 0.05)

# Near-duplicates: add copies of 5 random documents, keeping about 90% of their tokens
corpus <- add_near_duplicates(dtm, theta, beta, source = sample(Nd, 5), keep = 0.9)

dim(corpus$dtm)
#> [1]   55 1000
```
