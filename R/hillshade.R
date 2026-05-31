#' @rdname hillshade
#' @exportMethod hillshade
setMethod(
  "hillshade",
  signature = "GRIDobj",
  definition = function(
      dem,
      azimuth = 315.0,
      altitude = 60.0,
      exaggerate = 1.0,
      fused = TRUE) {
    # Input validation
    if (!is.numeric(azimuth) || azimuth < 0 || azimuth > 360) {
      stop("'azimuth' must be numeric and between 0 and 360 degrees.")
    }
    if (!is.numeric(altitude) || altitude < 0 || altitude > 360) {
      stop("'alitude' must be numeric and between 0 and 360 degrees.")
    }
    if (!is.numeric(exaggerate) || exaggerate < 0) {
      stop("'exaggerate' must be numeric and positive.")
    }
    if (!is.logical(fused)) {
      stop("'fused' must be logical.")
    }
    shape <- dim_cr(dem)
    d <- as.vector(dem)

    # Exaggerating elevations
    if (exaggerate != 1) {
      d <- d * exaggerate
    }

    # Conversion to radians for libtopotoolbox
    azimuth <- (-90 + azimuth) * pi / 180 # azimuth is measured anticlockwise
    altitude <- altitude * pi / 180

    # Computation of hillshades using libtopottolbox
    output <- single(length(d))
    if (!fused) {
      result <- .C(
        "wrap_hillshade",
        outputR = as.single(output), # float
        dxR = as.single(output), # float
        dyR = as.single(output), # float
        demR = as.single(d), # float
        azimuthR = as.single(azimuth), # float
        altitudeR = as.single(altitude), # float
        cellsizeR = as.single(dem@cellsize), # float
        dimsR = as.integer(shape), # ptrdiff_t
        NAOK = TRUE
      )$outputR
    } else {
      result <- .C(
        "wrap_hillshade_fused",
        outputR = as.single(output), # float
        demR = as.single(d), # float
        azimuthR = as.single(azimuth), # float
        altitudeR = as.single(altitude), # float
        cellsizeR = as.single(dem@cellsize), # float
        dimsR = as.integer(shape), # ptrdiff_t
        NAOK = TRUE
      )$outputR
    }

    # Return result
    GRIDobj(dem, matrix(result, nrow(dem), ncol(dem), byrow = TRUE))
  }
)
