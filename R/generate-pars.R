#' Generate a Vector Following Zipf's Law.
#' @description Generate a vector following Zipf's law. Can be used as a
#'   parameter for a Dirichlet distribution downstream. Optional arguments bend
#'   the head or the tail of the distribution away from a pure power law.
#' @param vocab_size Length of the returned vector.
#' @param magnitude Magnitude, sum total of the returned vector.
#' @param zipf_par Zipf's law parameter as described
#'   \href{https://en.wikipedia.org/wiki/Zipf\%27s_law}{here}.
#' @param shift Added to each rank before applying the power law, giving the
#'   Zipf-Mandelbrot law. Positive values flatten the head. Must be greater than
#'   -1. The default, 0, is Zipf's law.
#' @param tail_start Words with a rank above this follow \code{tail_par} instead
#'   of \code{zipf_par}. The two parts meet at \code{tail_start}. The default,
#'   \code{Inf}, uses \code{zipf_par} for all words.
#' @param tail_par Zipf's law parameter for the tail.
#' @return Returns a numeric vector of length \code{vocab_size} whose entries
#'   have the shape described by Zipf's law and sum to \code{magnitude}.
#' @examples 
#' z <- generate_zipf(
#'        10000,
#'        100,
#'        1.07
#'      )
#' plot(log10(seq_along(z)), log10(z))
#' 
#' # a flatter head and a steeper tail
#' z2 <- generate_zipf(10000, 100, 1.07, shift = 3, tail_start = 2000, tail_par = 2)
#' lines(log10(seq_along(z2)), log10(z2))
#' @export
generate_zipf <- function(
  vocab_size,
  magnitude,
  zipf_par = 1.07, # approximate empirical zipf distribution https://en.wikipedia.org/wiki/Zipf%27s_law
  shift = 0,
  tail_start = Inf,
  tail_par = zipf_par
) {
  
  if (! is.numeric(shift) || length(shift) != 1 || ! is.finite(shift) || shift <= -1) {
    stop("shift must be a single number greater than -1")
  }
  
  if (! is.numeric(tail_start) || length(tail_start) != 1 || is.na(tail_start) ||
      tail_start < 1) {
    stop("tail_start must be a single number that is 1 or greater")
  }
  
  # make an eta that follows zipf's law
  rank <- seq_len(vocab_size) + shift
  
  zipf_law <- 1 / rank ^ zipf_par
  
  tail <- seq_len(vocab_size) > tail_start
  
  if (any(tail)) {
    # scaled so that both power laws agree at tail_start
    knot <- tail_start + shift
    
    zipf_law[tail] <- (1 / knot ^ zipf_par) * (knot / rank[tail]) ^ tail_par
  }

  # normalize to sum to one (rounding error makes this slightly larger than one)
  zipf_law <- zipf_law / sum(zipf_law)

  out <- zipf_law * magnitude

  names(out) <- paste0("w_", seq_along(out))

  out
}

#' Sample LDA Topic Model Parameters
#' @description Sample parameters simulating a topic model from Dirichlet
#'   distributions.
#' @param alpha Numeric vector of prior parameter for topics over documents. 
#' @param eta Numeric vector of prior parameter for words over topics
#' @param num_documents Number of documents to generate parameters for
#' @return Returns a list with theta and beta matrices. Theta represents
#'   probabilities of topics over documents. Beta represents probabilities of
#'   words over topics.
#' @note Number of topics is inferred from the length of \code{alpha}.
#' @export
sample_parameters <- function(
  alpha,
  eta,
  num_documents
) {
  # check inputs
  check_dirichlet_par(alpha, "alpha")

  # initialize some variables
  Nk <- length(alpha)

  # generate beta
  if (inherits(eta, "matrix")) {
    stop("matrix eta not yet supported. Please pass a numeric vector for eta")
  } else {
    check_dirichlet_par(eta, "eta")
    
    beta <- rdirichlet(n = Nk, alpha = eta)
  }

  rownames(beta) <- paste("t", 1:Nk, sep="_")

  if (is.null(names(eta))){
    colnames(beta) <- paste("w", seq_len(ncol(beta)), sep = "_")
  } else {
    colnames(beta) <- names(eta)
  }

  # generate theta
  theta <- rdirichlet(n = num_documents, alpha = alpha)

  # theta <- t(theta)
  rownames(theta) <- paste("d", 1:num_documents, sep="_")
  colnames(theta) <- rownames(beta)

  # return the output
  return(list(theta = theta, beta = beta))

}

#' Sample Correlated Topic Mixtures
#' @description Sample documents' topic mixtures from a logistic-normal
#'   distribution, as in the correlated topic model of Blei and Lafferty (2007).
#'   Unlike under a Dirichlet, topics can be positively correlated.
#' @param mu Numeric vector of means, one per topic, on the log scale.
#' @param Sigma Covariance matrix with one row and column per topic. Must be
#'   symmetric and positive semi-definite.
#' @param num_documents Number of documents to generate mixtures for
#' @return Returns a matrix whose rows are documents and columns are topics. Use it
#'   in place of the \code{theta} returned by \code{\link{sample_parameters}}.
#' @details Each row is \code{exp(x) / sum(exp(x))}, where \code{x} is multivariate
#'   normal with mean \code{mu} and covariance \code{Sigma}.
#' @note There is no equivalent \code{alpha}. In particular, matching \code{mu} and
#'   \code{Sigma} to the log-scale moments of a Dirichlet (\code{digamma(alpha)} and
#'   \code{trigamma(alpha)}) gives much more concentrated mixtures than that
#'   Dirichlet when \code{alpha} is small.
#' @examples
#' # topics 1 and 2 tend to appear together
#' Sigma <- diag(4)
#' Sigma[1, 2] <- Sigma[2, 1] <- 0.8
#' 
#' pars <- sample_parameters(rep(0.1, 4), generate_zipf(1000, 500), 50)
#' pars$theta <- sample_theta_logistic_normal(rep(0, 4), Sigma, 50)
#' @export
sample_theta_logistic_normal <- function(mu, Sigma, num_documents) {
  if (! is.numeric(mu) || length(mu) == 0 || any(! is.finite(mu))) {
    stop("mu must be a numeric vector without NA or Inf values")
  }
  
  if (! is.matrix(Sigma) || ! is.numeric(Sigma) || any(! is.finite(Sigma)) ||
      any(dim(Sigma) != length(mu))) {
    stop("Sigma must be a finite numeric matrix with length(mu) rows and columns")
  }
  
  if (! isSymmetric(unname(Sigma))) {
    stop("Sigma must be symmetric")
  }
  
  # mvrnorm stops if Sigma is not positive semi-definite. It returns a vector for
  # one document.
  theta <- softmax_rows(
    matrix(MASS::mvrnorm(num_documents, mu, Sigma), ncol = length(mu))
  )
  
  rownames(theta) <- paste("d", seq_len(num_documents), sep = "_")
  colnames(theta) <- paste("t", seq_along(mu), sep = "_")
  
  theta
}

#' Sample Document Lengths That Depend on Topics
#' @description Sample document lengths from a Poisson distribution whose mean
#'   depends on each document's topic mixture. LDA assumes that length and topics
#'   are independent.
#' @param theta Matrix where each row is a document, each column is a topic and
#'   rows sum to 1.
#' @param topic_lengths Numeric vector with one entry per topic: the mean length of
#'   a document that is entirely about that topic.
#' @return Returns an integer vector of document lengths. Document \code{d} has mean
#'   \code{sum(theta[d, ] * topic_lengths)}.
#' @note If all entries of \code{topic_lengths} are equal, lengths do not depend on
#'   topics.
#' @examples
#' pars <- sample_parameters(rep(0.1, 3), generate_zipf(1000, 500), 50)
#' 
#' doc_lengths <- sample_doc_lengths(pars$theta, c(50, 100, 400))
#' @export
sample_doc_lengths <- function(theta, topic_lengths) {
  if (! is.matrix(theta)) {
    stop("theta must be a matrix")
  }
  
  if (! is.numeric(topic_lengths) || length(topic_lengths) != ncol(theta) ||
      any(! is.finite(topic_lengths)) || any(topic_lengths < 0)) {
    stop("topic_lengths must have one non-negative number for each column of theta")
  }
  
  stats::rpois(nrow(theta), as.vector(theta %*% topic_lengths))
}

# Stop unless x can be used as the parameter of a Dirichlet distribution
check_dirichlet_par <- function(x, name) {
  if (! is.numeric(x) || length(x) == 0 || any(! is.finite(x))) {
    stop(name, " must be a numeric vector without NA or Inf values")
  }
  
  if (any(x < 0) || all(x == 0)) {
    stop(name, " must be non-negative with at least one positive value")
  }
}

# Sample n rows from a Dirichlet distribution
#
# Dividing gamma variates by their sum gives NaN when the parameters are so
# small that every variate underflows to zero. Working with logs avoids that,
# using the identity Gamma(a) = Gamma(a + 1) * U ^ (1 / a) in distribution.
# Entries of alpha equal to zero always get probability zero.
rdirichlet <- function(n, alpha) {
  k <- length(alpha)
  
  a <- rep(alpha, each = n)
  
  log_x <- matrix(
    log(stats::rgamma(n * k, shape = a + 1)) + log(stats::runif(n * k)) / a,
    nrow = n,
    ncol = k
  )
  
  softmax_rows(log_x)
}

# Exponentiate and normalize each row. Subtracting the row maximum first makes the
# largest entry 1, so a row can neither overflow nor underflow to all zeros.
softmax_rows <- function(log_x) {
  row_max <- log_x[cbind(seq_len(nrow(log_x)), max.col(log_x, ties.method = "first"))]
  
  x <- exp(log_x - row_max)
  
  x / rowSums(x)
}
