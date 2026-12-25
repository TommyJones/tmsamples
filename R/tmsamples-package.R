## usethis namespace: start
#' @import Matrix
#' @import Rcpp
#' @importFrom methods setLoadAction
#' @importFrom Rcpp sourceCpp
#' @useDynLib tmsamples, .registration = TRUE
#' @importFrom Rcpp sourceCpp
## usethis namespace: end
NULL

#' Simulate a Term Frequency Matrix From a Topic Model
#' @description
#'   Generate synthetic corpora from the parameters of a probabilistic topic
#'   model. Used for Tommy Jones's dissertation research. Unlikely to ever be
#'   put in a package repository.
#' @name tmsamples-package
#' @keywords internal
"_PACKAGE"
