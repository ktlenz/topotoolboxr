#' @include generics.R
#' @keywords internal
#' @rdname dim_cr
setMethod(
  "dim_cr",
  signature = "matrix",
  definition = function(x) {
    c(ncol(x), nrow(x))
  }
)

#' @include generics.R
#' @rdname validatealignment
#' @exportMethod validatealignment
setMethod(
  "validatealignment",
  signature = "matrix",
  definition = function(x, ...) {
    args <- list(...)
    if (length(args) < 1) stop("Less than two objects provided.")

    # Matrix reference: only shape matters
    ref_shape <- dim(x)

    # Check all other objects
    for (i in seq_along(args)) {
      obj <- args[[i]]
      if (inherits(obj, "GRIDobj")) {
        if (!identical(dim(obj), ref_shape)) return(FALSE)
      } else if (is.matrix(obj)) {
        if (!identical(dim(obj), ref_shape)) return(FALSE)
      } else {
        stop("Only 'matrices', 'GRIDobj' and 'FLOWobj' supported")
      }
    }
    TRUE
  }
)

#' Checks a SpatRaster for GRIDobj requirements
#'
#' @description
#' `validateraster` checks whether a provided raster fulfills the requirements
#' of a TopoToolbox GRIDobj.
#'
#' @param raster character | SpatRaster
#'
#' The input can be either a path to a file containing the raster or a
#' SpatRaster from terra
#'
#' @return logical
#'
#' Returns TRUE if the raster fulfills the requirements
validateraster <- function(raster) {
  if (inherits(raster, "character")) {
    # Check path validity
    if (!file.exists(raster)) {
      stop("File does not exist: '", raster, "'", call. = FALSE)
    }
    # Read the file as a SpatRaster
    r <- terra::rast(raster)
  } else if (inherits(raster, "SpatRaster")) {
    r <- raster
  } else {
    stop("Input must be a file path (character) or SpatRaster object. ",
         "Got class: '", paste(class(raster), collapse = "', '"), "'",
         call. = FALSE)
  }

  # Raster checks
  if (terra::nlyr(r) > 1) {
    stop("Input must be single-layer SpatRaster. Found: ", terra::nlyr(r),
         " layers", call. = FALSE)
  }
  if (!identical(terra::xres(r), terra::yres(r))) {
    stop(sprintf("X/Y resolutions must be identical. Found: xres=%.3f,
                  yres=%.3f", terra::xres(r), terra::yres(r)), call. = FALSE)
  }
  if (!identical(terra::crs(r), "")) {
    if (terra::is.lonlat(r)) {
      stop("Input must use projected CRS (not lon/lat).", call. = FALSE)
    }
  }
  TRUE
}