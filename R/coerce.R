#' Coerce GRIDobj to vector
#'
#' Returns the `z` matrix as a vector in row-major order.
#'
#' @param x A \code{GRIDobj} object.
#'
#' @return Numeric vector in row-major order.
#'
#' @note The row-major order is required for libtopotoolbox.
#'
#' @export
setMethod(
  "as.vector",
  signature = "GRIDobj",
  definition = function(x) {
    c(t(x@z))
  }
)

#' Coerce GRIDobj to vector
#'
#' The function \code{as.data.frame}
#'
#' @param x A \code{GRIDobj} object.
#'
#' @param ... Additional arguments
#'
#' @return \code{data.frame}
#'
#' A data.frame containing z values and x and y coordinate combinations for each
#' grid cell.
#'
#' @seealso [data.frame()]
#'
#' @exportS3Method
#setMethod(
#  "as.data.frame",
#  signature = "GRIDobj",
#  definition = function(x, ...) {
as.data.frame.GRIDobj <- function(x, ...) {
    shape <- dim(x)
    # x centers from left to right
    xs <- x@extent["xmin"] + (seq_len(shape[2]) - 0.5) * x@cellsize
    # y centers from top to bottom
    ys <- x@extent["ymax"] - (seq_len(shape[1]) - 0.5) * x@cellsize

    # Repeat coordinate values for row-major order
    (xs <- rep(xs, times = shape[1]))
    (ys <- rep(ys, each = shape[2]))

    # Return data.frame
    data.frame(
      x = xs,
      y = ys,
      z = as.vector(x),
      ...
    )
}