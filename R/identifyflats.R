#' @rdname identifyflats
#' @exportMethod identifyflats
setMethod(
  "identifyflats",
  signature = "GRIDobj",
  definition = function(dem) {
    d <- as.vector(dem)

    # Handle NaN values
    log_nans <- is.na(d)
    d[log_nans] <- min(d, na.rm = T) - 999

    # Compute flats using libtopotoolbox
    output <- integer(length(d))
    result <- .C(
      "wrap_identifyflats",
      outputR = as.integer(output),
      as.single(d),
      as.integer(dim_cr(dem))
    )$outputR
    result[log_nans] <- 0

    # Write results into SpatRaster or optionally GRIDobj
    GRIDobj(dem, matrix(result, nrow(dem), ncol(dem), byrow = TRUE))
  }
)