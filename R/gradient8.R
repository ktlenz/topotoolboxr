#' @rdname gradient8
#' @exportMethod gradient8
setMethod(
  "gradient8",
  signature = "GRIDobj",
  definition = function(dem, unit = "tangent", use_mp = FALSE) {
    # Prepare variables for libtt
    z_tt <- as.vector(dem)
    output <- single(length(z_tt))

    # Compute gradient8 using libtopotoolbox
    result <- .C(
      "wrap_gradient8",
      outputR = as.single(output),
      demR = as.single(z_tt),
      cellsizeR = as.single(dem@cellsize),
      use_mpR = as.integer(use_mp),
      dimsR = as.integer(dim_cr(dem)),
      NAOK = TRUE
    )$outputR
    result[is.na(z_tt)] <- NA

    # Unit conversion
    if (unit == "degree") {
      result <- atan(result) * 180 / pi
    } else if (unit == "radian") {
      result <- atan(result)
    } else if (unit == "sine") {
      result <- sin(atan(result))
    } else if (unit == "percent") {
      result <- result * 100
    }

    # Return results as GRIDobj
    GRIDobj(dem, matrix(result, nrow(dem), ncol(dem), byrow = TRUE))
  }
)
