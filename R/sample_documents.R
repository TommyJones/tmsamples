#' Sample a DTM or TCM based on hierarchical multinomial parameters
#' @description
#'   Sample a sparse DTM or TCM based on hierarchical multinomial parameters.
#' @param theta Matrix where each row is a document, each column is a topic and
#'   the i,j entries represent the probability of sampling topic j from doc i.
#' @param beta Matrix where each row is a topic and each column is a token. The
#'   i,j entries represent the probability of sampling token j from topic i.
#' @param doc_lengths Integer vector of document lengths. Must be the same length
#'   as rows of \code{theta}.
#' @param threads Integer number of parallel threads, defaults to 1.
#' @param verbose Boolean; do you want to print a simple progress counter to the console?
#' @param overdispersion Added intraclass correlation of tokens within a document,
#'   at least 0 and less than 1. The default, 0, is plain LDA. See details.
#' @details
#'   When \code{overdispersion} is positive, words are bursty: one that has
#'   appeared in a document is more likely to appear there again. Counts follow a
#'   Dirichlet-multinomial distribution around the document's LDA word
#'   probabilities, \code{p = theta[d, ] \%*\% beta}. For a document of length
#'   \code{n}, the count of word \code{v} still has mean \code{n * p[v]}, and its
#'   variance is \code{n * p[v] * (1 - p[v]) * (1 + (n - 1) * overdispersion)}.
#'
#'   Repeated words keep the topic they came from, so the topic shares of a
#'   document's tokens also vary more around \code{theta} than under LDA.
#' @return Returns a sparse matrix whose rows represent documents, columns
#'   represent tokens and i,j entries are the count of token j in document i.
#' @note Results are reproducible with \code{\link{set.seed}} and do not depend
#'   on \code{threads}: the same seed gives the same matrix at any thread count.
#'   Rows of \code{theta} and \code{beta} are normalized to sum to 1.
#' @examples 
#' library(tmsamples)
#' 
#' Nk <- 4
#' Nd <- 50
#' Nv <- 1000
#' 
#' alpha <- rgamma(Nk, 0.5)
#' 
#' eta <- generate_zipf(vocab_size = Nv, magnitude = 500, zipf_par = 1.1)
#' 
#' pars <- sample_parameters(alpha, eta, Nd)
#' 
#' doc_lengths <- rpois(Nd, 50)
#' 
#' dtm <- sample_documents(
#'   theta = pars$theta,
#'   beta = pars$beta,
#'   doc_lengths = doc_lengths,
#'   verbose = TRUE, # verbose controls console output of progress
#'   threads = 1 # threads controls parallel computation
#' )
#' @export
sample_documents <- function(
  theta,
  beta,
  doc_lengths,
  verbose = TRUE,
  threads = 1,
  overdispersion = 0
) {
  
  # check inputs for validity
  if (! inherits(theta, "matrix")) {
    stop("theta must be a matrix")
  }
  
  if (! inherits(beta, "matrix")) {
    stop("beta must be a matrix")
  }
  
  if (ncol(theta) != nrow(beta)) {
    stop("ncol(theta) must equal nrow(beta)")
  }
  
  if (! is.numeric(doc_lengths) || length(doc_lengths) != nrow(theta)) {
    stop("doc_lengths must be a numeric vector whose length is equal to nrow(theta)")
  }
  
  if (any(is.na(doc_lengths) | any(is.infinite(doc_lengths)))) {
    bad_values <- which(is.na(doc_lengths) | is.infinite(doc_lengths))
    
    stop("doc_lengths must not contain NA or Inf values. Check entries ",
         paste(bad_values, collapse = ", "), ".")
  }
  
  if (any(doc_lengths < 0)) {
    stop("doc_lengths must not contain negative values")
  }
  
  # sample_documents_c checks the entries and row sums of theta and beta
  
  if (! is.numeric(threads)) {
    stop("threads must be numeric")
  }
  
  if (length(threads) == 0 || is.na(threads[1]) || threads[1] <= 0) {
    stop("threads must be 1 or greater")
  }
  
  if (threads[1] > nrow(theta)) {
    message("threads > nrow(theta). This is more threads than objects. Setting threads = nrow(theta)")
    
    threads <- nrow(theta)
  }
  
  if (! is.logical(verbose)) {
    stop("verbose must be TRUE or FALSE")
  }
  
  if (length(verbose) == 0 || is.na(verbose[1])) {
    stop("verbose must be TRUE or FALSE")
  }
  
  if (length(verbose) > 1) {
    verbose <- verbose[1]
  }
  
  if (! is.numeric(overdispersion) || length(overdispersion) != 1) {
    stop("overdispersion must be a single number")
  }
  
  # clean up user passed values in case of any weirdness that may arise
  threads <- max(round(threads[1]), 1) # in case someone passes a decimal or vector
  
  doc_lengths <- round(doc_lengths)
  
  result <- sample_documents_c(
    theta = theta,
    beta = beta,
    doc_lengths = doc_lengths,
    verbose = verbose,
    threads = threads,
    overdispersion = overdispersion
  )
  
  # format output DTM
  colnames(result) <- colnames(beta)
  rownames(result) <- rownames(theta)
  
  # return result
  result
}

