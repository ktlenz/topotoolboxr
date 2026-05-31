#' @rdname gwdt
#' @exportMethod gwdt
setMethod(
  "gwdt",
  signature = "GRIDobj",
  definition = function(flats, costs) {
    # Input validation and extraction
    if (!validatealignment(flats, costs)) {
      stop("'flats' and 'costs' do not align.")
    }
    shape <- dim_cr(flats)
    fl <- as.vector(flats)
    co <- as.vector(costs)

    # Compute costs using libtopotoolbox
    outputs <- single(length(co))
    result <- .C(
      "wrap_gwdt",
      distR = as.single(outputs), # float
      costsR = as.single(co), # float
      flatsR = as.integer(fl), # int32_t
      dimsR = as.integer(shape), # ptrdiff_t
      NAOK = TRUE
    )$distR

    # Return results
    GRIDobj(flats, matrix(result, nrow(flats), ncol(flats), byrow = TRUE))
  }
)