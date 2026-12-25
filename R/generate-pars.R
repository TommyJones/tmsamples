#' Generate a Vector Following Zipf's Law.
#' @description Generate a vector following Zipf's law. Can be used as a
#'   parameter for a Dirichlet distribution downstream.
#' @param vocab_size Length of the returned vector.
#' @param magnitude Magnitude, sum total of the returned vector.
#' @param zipf_par Zipf's law parameter as described
#'   \href{https://en.wikipedia.org/wiki/Zipf\%27s_law}{here}.
#' @return Returns a numeric vector of length \code{vocab_size} whose entries
#'   have the shape described by Zipf's law and sum to \code{magnitude}.
#' @examples 
#' z <- generate_zipf(
#'        10000,
#'        100,
#'        1.07
#'      )
#' plot(log10(seq_along(z)), log10(z))
#' @export
generate_zipf <- function(
  vocab_size,
  magnitude,
  zipf_par = 1.07 # approximate empirical zipf distribution https://en.wikipedia.org/wiki/Zipf%27s_law
) {

  # make a beta that follows zipf's law

  zipf_fun <- function(v, zipf_par) 1/((1:v) ^ zipf_par)

  zipf_law <- zipf_fun(
    v = vocab_size,
    zipf_par = zipf_par
  )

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
#' @param beta Numeric vector of prior parameter for words over topics
#' @param num_documents Number of documents to generate parameters for
#' @return Returns a list with theta and phi matrices. Theta represents
#'   probabilities of topics over documents. Phi represents probabilities of 
#'   words over topics.
#' @note Number of topics is inferred from the length of \code{alpha}.
#' @export
sample_parameters <- function(
  alpha,
  beta,
  num_documents
) {
  # check inputs
  check_dirichlet_par(alpha, "alpha")

  # initialize some variables
  Nk <- length(alpha)

  # generate phi
  if (inherits(beta, "matrix")) {
    stop("matrix beta not yet supported. Please pass a numeric vector for beta")
  } else {
    check_dirichlet_par(beta, "beta")
    
    phi <- rdirichlet(n = Nk, alpha = beta)
  }

  rownames(phi) <- paste("t", 1:Nk, sep="_")

  if (is.null(names(beta))){
    colnames(phi) <- paste("w", seq_len(ncol(phi)), sep = "_")
  } else {
    colnames(phi) <- names(beta)
  }

  # generate theta
  theta <- rdirichlet(n = num_documents, alpha = alpha)

  # theta <- t(theta)
  rownames(theta) <- paste("d", 1:num_documents, sep="_")
  colnames(theta) <- rownames(phi)

  # return the output
  return(list(theta = theta, phi = phi))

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
  
  # subtract row maximums so that the largest entry of each row becomes 1
  row_max <- log_x[cbind(seq_len(n), max.col(log_x, ties.method = "first"))]
  
  x <- exp(log_x - row_max)
  
  x / rowSums(x)
}
