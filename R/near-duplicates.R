#' Add Near-Duplicate Documents to a Corpus
#' @description Append near copies of existing documents, such as resubmissions or
#'   lightly edited templates. Under LDA, documents are independent given the
#'   topics, so near-duplicates violate the model.
#' @param dtm Sparse document term matrix from \code{\link{sample_documents}}.
#' @param theta,beta Matrices used to sample \code{dtm}.
#' @param source Row numbers of the documents to copy, one for each near-duplicate
#'   to add. Repeat a number to add several copies of the same document.
#' @param keep Probability that each token of the source document is kept. The rest
#'   are replaced by new draws from the source document's topic mixture.
#' @param overdispersion,threads Passed to \code{\link{sample_documents}} when
#'   drawing replacement tokens.
#' @return Returns a list with
#'   \describe{
#'     \item{dtm}{\code{dtm} with the near-duplicates added as extra rows.}
#'     \item{theta}{\code{theta} with matching extra rows.}
#'     \item{source}{Integer vector with one entry per row of the new \code{dtm}:
#'       the row it was copied from, or \code{NA} for the original documents.}
#'   }
#' @details Each near-duplicate has the same length and the same true topic mixture
#'   as its source. Replacement tokens can repeat words of the source, so the share
#'   of words in common is usually higher than \code{keep}.
#' @examples
#' pars <- sample_parameters(rep(0.1, 4), generate_zipf(1000, 500), 50)
#' 
#' dtm <- sample_documents(pars$theta, pars$beta, rpois(50, 100), verbose = FALSE)
#' 
#' # one copy each of five random documents
#' corpus <- add_near_duplicates(dtm, pars$theta, pars$beta, sample(50, 5))
#' 
#' dim(corpus$dtm)
#' @export
add_near_duplicates <- function(
  dtm,
  theta,
  beta,
  source,
  keep = 0.9,
  overdispersion = 0,
  threads = 1
) {
  
  if (! inherits(dtm, "dgCMatrix")) {
    stop("dtm must be a dgCMatrix, as returned by sample_documents")
  }
  
  if (! is.matrix(theta) || nrow(theta) != nrow(dtm)) {
    stop("theta must be a matrix with one row for each row of dtm")
  }
  
  if (! is.matrix(beta) || ncol(beta) != ncol(dtm)) {
    stop("beta must be a matrix with one column for each column of dtm")
  }
  
  if (length(source) > 0 &&
      (! is.numeric(source) || ! all(source %in% seq_len(nrow(dtm))))) {
    stop("source must contain row numbers of dtm")
  }
  
  if (! is.numeric(keep) || length(keep) != 1 || is.na(keep) || keep < 0 || keep > 1) {
    stop("keep must be a single number between 0 and 1")
  }
  
  origin <- c(rep(NA_integer_, nrow(dtm)), as.integer(source))
  
  if (length(source) == 0) {
    return(list(dtm = dtm, theta = theta, source = origin))
  }
  
  # keeping each token independently is a binomial draw for each count
  copies <- dtm[source, , drop = FALSE]
  
  lengths <- Matrix::rowSums(copies)
  
  copies@x <- as.numeric(stats::rbinom(length(copies@x), copies@x, keep))
  
  copies <- Matrix::drop0(copies)
  
  new_theta <- theta[source, , drop = FALSE]
  
  replacements <- sample_documents(
    theta = new_theta,
    beta = beta,
    doc_lengths = lengths - Matrix::rowSums(copies),
    verbose = FALSE,
    threads = min(threads, length(source)),
    overdispersion = overdispersion
  )
  
  out_dtm <- rbind(dtm, copies + replacements)
  
  out_theta <- rbind(theta, new_theta)
  
  if (! is.null(rownames(dtm))) {
    # a copy of d_5 is called d_5_dup1
    ids <- make.unique(c(rownames(dtm), rownames(dtm)[source]), sep = "_dup")
    
    rownames(out_dtm) <- c(rownames(dtm), ids[-seq_len(nrow(dtm))])
    
    rownames(out_theta) <- rownames(out_dtm)
  }
  
  list(dtm = out_dtm, theta = out_theta, source = origin)
}
