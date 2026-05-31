#' @rdname fillsinks
#' @exportMethod fillsinks
setMethod(
  "fillsinks",
  signature = "GRIDobj",
  definition = function(dem,
                        bc = NULL,
                        hybrid = TRUE) {
    # Input validation
    z_tt <- as.vector(dem)
    shape_tt <- dim_cr(dem)

    # Check requirements for bc provided by user
    if (!is.null(bc)) {
      if (is.matrix(bc) && !all(bc %in% c(0, 1))) {
        # Check if bc is (matrix OR array) AND all values either 0 or 1
        stop("Input 'bc' must be NULL, a numeric matrix of 0s and 1s or logical
        matrix.",
             "Found class: '", paste(class(bc), collapse = "', '"), "'",
             call. = FALSE)
      }
      if (!validatealignment(dem, bc)) {
        stop("'dem' and 'bc' dimensions do not match.")
      }
    } else { # If the user does not provide bcs they are manually created
      bc <- matrix(0, shape_tt[1], shape_tt[2])
      # Missing data and borders are fixed to their original value
      bc[is.na(z_tt)] <- 1
      bc[1, ] <- 1
      bc[, 1] <- 1
      bc[nrow(bc), ] <- 1
      bc[, ncol(bc)] <- 1
    }
    if (!is.logical(hybrid)) {
      stop("'hybrid' must be logical.")
    }

    # Handling missing data
    fill_value <- min(z_tt, na.rm = TRUE) - 999
    nans <- is.na(z_tt)
    z_tt[nans] <- fill_value

    # Fill sinks using libtopotoolbox
    output <- single(length(z_tt))
    if (hybrid) {
      result <- .C(
        "wrap_fillsinks_hybrid",
        outputR = as.single(output), # float
        as.single(z_tt), # float
        as.integer(bc), # uint8_t
        as.integer(shape_tt) # ptrdiff_t
      )$outputR
    } else {
      result <- .C(
        "wrap_fillsinks",
        outputR = as.single(output), # float
        as.single(z_tt), # float
        as.integer(bc), # uint8_t
        as.integer(shape_tt) # ptrdiff_t
      )$outputR
    }

    # Reintroducing missing data
    result[nans] <- NaN

    # Overwrite DEM with filled values and optionally transform to GRIDobj
    GRIDobj(dem, matrix(result, nrow(dem), ncol(dem), byrow = TRUE))
  }
)