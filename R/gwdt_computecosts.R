#' @rdname identifyflats
#' @exportMethod identifyflats
setMethod(
  "gwdt_computecosts",
  signature(
    flats = "GRIDobj",
    original_dem = "GRIDobj",
    filled_dem = "GRIDobj"
  ),
  definition = function(flats, original_dem, filled_dem) {
    if (!validatealignment(flats, original_dem, filled_dem)) {
      stop("All inputs must have the same dimensions.")
    }
    if (!all(unique(flats@z) %in% c(0, 1, 2, 5))){
      stop("'flats' contains invalid values.")
    }

    fl <- as.vector(flats)
    dr <- as.vector(original_dem)
    df <- as.vector(filled_dem)

    # Compute costs using libtopotoolbox
    outputs <- single(length(fl))
    result <- .C("wrap_gwdt_computecosts",
                 costsR = as.single(outputs), # float
                 flatsR = as.integer(fl),
                 original_demR = as.single(dr),
                 filled_demR = as.single(df),
                 dimsR = as.integer(dim_cr(flats)),
                 NAOK = TRUE)$costsR

    # Return results
    GRIDobj(flats, matrix(result, nrow(flats), ncol(flats), byrow = TRUE))
  }
)