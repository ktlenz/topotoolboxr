#' Arithmetic mean
#'
#' Computes the arithmetic mean of the `z` matrix of a \code{GRIDobj}
#'
#' @param x A \code{GRIDobj} object.
#'
#' @param trim numeric
#'
#' Fraction of values to trim before computing the mean
#'
#' @param na.rm logical
#'
#' If \code{TRUE} any \code{NA} or \code{NA}s are excluded before computing the
#' mean
#'
#' @param ... Additional arguments
#'
#' @return numeric
#'
#' Arithmetic mean
#'
#' @seealso [base::mean()]
#'
#' @include generics.R
#' @export
setMethod(
  "mean",
  signature =  c(x = "GRIDobj"),
  definition = function(x, trim = 0, na.rm = FALSE, ...) {
    base::mean(x@z, trim = trim, na.rm = na.rm, ...)
  }
)

#' Standard deviation
#'
#' Computes the standard deviation of the `z` matrix of a \code{GRIDobj}
#'
#' @param x A \code{GRIDobj} object.
#'
#' @param na.rm logical
#'
#' If \code{TRUE}, all \code{NA} and \code{NaN}s are dropped before the
#' statistics are computed.
#'
#' @return Numeric
#'
#' Standard deviation
#'
#' @seealso [stats::sd()]
#'
#' @include generics.R
#' @export
setMethod(
  "sd",
  signature = "GRIDobj",
  definition = function(x, na.rm = FALSE) {
    stats::sd(x@z, na.rm)
  }
)

#' Turkey Five-Number Summaries
#'
#' Computes the standard deviation of the `z` matrix of a \code{GRIDobj}
#'
#' @param x A \code{GRIDobj} object.
#'
#' @param na.rm logical
#'
#' If \code{TRUE}, all \code{NA} and \code{NaN}s are dropped before the
#' statistics are computed.
#'
#' @return Numeric vector of length 5 containing the summary information.
#'
#' @seealso [stats::fivenum()]
#'
#' @include generics.R
#' @export
setMethod(
  "fivenum",
  signature = "GRIDobj",
  definition = function(x, na.rm = TRUE) {
    stats::fivenum(x@z, na.rm)
  }
)