#' fastlmRcpp: Fast Linear Regression via Rcpp
#'
#' The fastlmRcpp package provides a small, focused implementation of ordinary
#' least squares linear regression using a C++ backend for the normal equations.
#' The main user-facing function is [fastlm()], which mirrors the interface of
#' [stats::lm()] for simple continuous-outcome regression.
#'
#' @docType package
#' @name fastlmRcpp
#' @useDynLib fastlmRcpp, .registration = TRUE
#' @importFrom Rcpp sourceCpp
#' @importFrom stats model.frame model.response model.matrix rnorm
NULL
