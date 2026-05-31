#' @rdname GRIDobj
#' @method GRIDobj NULL
#' @exportMethod GRIDobj
setMethod(
  "GRIDobj",
  signature = "NULL",
  definition = function(z, crs = "") {
    extent <- c(0, 1, 0, 1)
    names(extent) <- c("xmin", "xmax", "ymin", "ymax")
    new("GRIDobj",
        z = matrix(0),
        cellsize = 1,
        extent = extent,
        crs = crs)
  }
)

#' @rdname GRIDobj
#' @method GRIDobj SpatRaster
#' @exportMethod GRIDobj
setMethod(
  "GRIDobj",
  signature = "SpatRaster",
  definition = function(z) {
    # Input validation
    if (!validateraster(z)) {
      stop("The provided raster does not meet the requirements for use with
           topotoolboxr.", call. = FALSE)
    } else {
      new("GRIDobj",
          z = matrix(terra::values(z),
                     nrow = nrow(z),
                     ncol = ncol(z),
                     byrow = TRUE),
          cellsize = terra::xres(z),
          extent = as.vector(terra::ext(z)),
          crs = terra::crs(z))
    }
  }
)

#' @rdname GRIDobj
#' @method GRIDobj PackedSpatRaster
#' @exportMethod GRIDobj
setMethod(
  "GRIDobj",
  signature = "PackedSpatRaster",
  definition = function(z) {
    z <- terra::unwrap(z)
    GRIDobj(z)
  }
)

#' @rdname GRIDobj
#' @method GRIDobj matrix
#' @exportMethod GRIDobj
setMethod(
  "GRIDobj",
  signature = "matrix",
  definition = function(z, ..., crs = "") { # Case 1: GRIDobj(Z, cs)
    args <- list(...)
    if ("cs" %in% names(args) || # (Z, cs = cs)
          (length(args) == 1 &&
             is.numeric(args[[1]]))) { # (Z, cs)
      # Retrieve arguments and required info
      if ("cs" %in% names(args)) {
        cs <- args$cs
      } else {
        cs <- args[[1]]
      }
      extent <- c(0, ncol(z) * cs, 0, nrow(z) * cs)
      names(extent) <- c("xmin", "xmax", "ymin", "ymax")

    } else if (all(c("x", "y") %in% names(args)) || # Case 2: (Z, x, y)
                 (length(args) == 2 &&
                    is.numeric(args[[1]]) &&
                    is.numeric(args[[2]]))) {
      # Retrieve coordinates and required info
      if (all(c("x", "y") %in% names(args))) { # (Z, x = x, y = y)
        x_coords <- args$x
        y_coords <- args$y
      } else { # (Z, x, y)
        x_coords <- args[[1]]
        y_coords <- args[[2]]
      }

      # Check alignment of coordinates and data
      if (!identical(dim(z), c(length(y_coords), length(x_coords)))) {
        stop("Dimensions of 'z' and of 'x' and 'y' do not match.")
      }

      # Determine cellsize
      dx <- unique(diff(x_coords))
      dy <- unique(diff(y_coords))
      if (length(dx) != 1 || length(dy) != 1 || !identical(dx, dy)) {
        stop("TopoToolbox requires identical resolution in x and y direction.")
      }
      cs <- dx
      extent <- c(min(x_coords - cs / 2),
                  max(x_coords + cs / 2),
                  min(y_coords - cs / 2),
                  max(y_coords + cs / 2))
      names(extent) <- c("xmin", "xmax", "ymin", "ymax")

    } else if (length(args) == 0) { # Case 3: GRIDobj(Z)
      cs <- 1
      extent <- c(0, ncol(z), 0, nrow(z))
      names(extent) <- c("xmin", "xmax", "ymin", "ymax")
    }

    # Create GRIDobj
    new("GRIDobj",
        z = z,
        cellsize = cs,
        extent = extent,
        crs = crs)
  }
)

#' @rdname GRIDobj
#' @method GRIDobj GRIDobj
#' @exportMethod GRIDobj
setMethod(
  "GRIDobj",
  signature = "GRIDobj",
  definition = function(z, ...) {
    # Extract input arguments and attibutes
    cs <- z@cellsize
    extent <- z@extent
    crs <- z@crs
    shape <- dim(z)
    args <- list(...)

    # Determine whether class was specified
    if (length(args) == 0 ||
          "cl" %in% names(args) ||
          is.character(args[[1]])) {
      if (length(args) == 0) {
        cl <- "double" # No class provided, set to double
      } else if ("cl" %in% names(args)) {
        cl <- args$cl
      } else if (is.character(args[[1]])) {
        cl <- args[[1]]
        # Input validation
        if (!(cl %in% c("double", "integer", "int",
                        "logical", "boolean", "bool"))) {
          stop("Invalid class character provided.")
        }
      }

      # Processing the class string
      if (cl %in% c("integer", "int")) {
        z_new <- matrix(integer(prod(shape)), shape[1], shape[2])
      } else if (cl == "double") {
        z_new <- matrix(double(prod(shape)), shape[1], shape[2])
      } else if (cl %in% c("logical", "boolean", "bool")) {
        z_new <- matrix(logical(prod(shape)), shape[1], shape[2])
      }
    } else if ("Z" %in% names(args) ||
                 is.matrix(args[[1]])) {
      if ("Z" %in% names(args)) {
        z_new <- args$Z
      } else if (is.matrix(args[[1]])) {
        z_new <- args[[1]]
      }
      # Input validation
      if (!validatealignment(z, z_new)) {
        stop("Shapes of TopoToolbox object and input matrix do not match.")
      }
    } else {
      stop("Second input must be either a character string, a vector, a matrix
      or an array.")
    }

    # Create GRIDobj
    new("GRIDobj",
        z = z_new,
        cellsize = cs,
        extent = extent,
        crs = crs)
  }
)


#' Number of rows of a GRIDobj
#'
#' @description
#' Retrieve the number of rows of a \code{GRIDobj}.
#'
#' @param x A \code{GRIDobj} object.
#'
#' @return An integer giving the number of rows.
#'
#' @export
setMethod(
  "nrow",
  signature = "GRIDobj",
  definition = function(x) {
    nrow(x@z)
  }
)

#' Number of columns of a GRIDobj
#'
#' @description
#' Retrieve the number of columns of a \code{GRIDobj}.
#'
#' @param x A \code{GRIDobj} object.
#'
#' @return An integer giving the number of columns.
#'
#' @export
setMethod(
  "ncol",
  signature = "GRIDobj",
  definition = function(x) {
    ncol(x@z)
  }
)

#' Dimensions of a GRIDobj
#'
#' @description
#' Retrieve the dimensions of a \code{GRIDobj}.
#'
#' @param x A \code{GRIDobj} object.
#'
#' @return A numeric vector of length 2: \code{c(nrow, ncol)}.
#'
#' @export
setMethod(
  "dim",
  signature = "GRIDobj",
  definition = function(x) {
    dim(x@z)
  }
)

#' Dimensions of an Object (cols, rows)
#'
#' @description
#' Retrieve the dimensions of an Object in \code{(ncol, nrow)} order.
#' This format is required for libtopotoolbox.
#'
#' @param x an object, for example a matrix or GRIDobj.
#'
#' @return An integer vector of length 2: \code{c(ncol, nrow)}.
#'
#' @seealso [dim()]
#'
#' @keywords internal
#' @rdname dim_cr
setMethod(
  "dim_cr",
  signature = "GRIDobj",
  definition = function(x) {
    rev(dim(x))
  }
)

#' @rdname writeGRIDobj
#' @exportMethod writeGRIDobj
setMethod(
  "writeGRIDobj",
  signature = "GRIDobj",
  definition = function(grid, path, overwrite = FALSE) {
    r <- terra::rast(
      xmin = grid@extent[1], xmax = grid@extent[2],
      ymin = grid@extent[3], ymax = grid@extent[4],
      vals = grid@z,
      crs = grid@crs,
      resolution = c(grid@cellsize, grid@cellsize)
    )
    terra::writeRaster(r, path, overwrite = overwrite)
  }
)

#' Test if GRIDobj contains any TRUE value
#'
#' The function checks if there is any TRUE value in the grid
#' values and returns a logical value on the result.
#'
#' @param grid A \code{GRIDobj}
#'
#' @param ... Additional objects of class \code{GRIDobj}
#'
#' @param na.rm logical
#'
#' If TRUE \code{NA} values are removed before the result is computed
#'
#' @return \code{Logcial} value of the test result
#'
#' @examples
#'
#' ## load example data set
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#'
#' ## test if any FALSE values are contained
#' any(DEM)
#'
#' @author Michael Dietze, Wolfgang Schwanghart
#'
#' @exportS3Method base::any
any.GRIDobj <- function(grid, ..., na.rm = FALSE) {
  val <- base::any(grid@z, na.rm = na.rm)
  args <- list(...)
  if (length(args) != 0) {
    for (obj in args) {
      if (inherits(obj, "GRIDobj")) {
        val <- val + base::any(obj@z, na.rm = na.rm)
      } else {
        stop("Additional arguments listed must be of class GRIDobj.")
      }
    }
  }
  as.logical(val)
}

#' Perform logical AND operation with GRIDobjs
#'
#' The function performs a logical AND operation with all values of the two
#' input data sets, which must be GRIDobj objects.
#'
#' @param grid A \code{GRIDobj}
#' @param ... Additional \code{GRIDobj}s
#'
#' @return \code{GRIDobj} with logical values
#'
#' @examples
#'
#' ## Load example data set
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#'
#' ## Test which values of both DEMs are TRUE
#' DEM_and <- and(DEM > 0, DEM - 500 > 0)
#' plot(DEM_and)
#'
#' ## Perform operation on three data sets
#' DEM_and <- and(DEM > 0, DEM - 500 > 0, DEM - 1000 > 0)
#' plot(DEM_and)
#'
#' @author Michael Dietze, Wolfgang Schwanghart
#'
#' @rdname and
#' @exportMethod and
setMethod(
  "and",
  signature = "GRIDobj",
  definition = function(grid, ...) {
    args <- list(...)

    if (length(args) == 0) {
      stop("Atleast one additional GRIDobj must be provided.")
    }
    for (obj in args) {
      if (inherits(obj, "GRIDobj") && validatealignment(grid, obj)) {
        grid <- grid & obj
      } else {
        stop("Additional inputs besides 'grid' must align with 'grid' and be of
        class be of class GRIDobj.")
      }
    }
    grid
  }
)

#' Check whether multiple objects are aligned
#'
#' Checks that objects have identical 'shape', 'extent', and 'crs'.
#'
#' @param x an object to be tested.
#' @param ... One or more \code{GRIDobj}, \code{FLOWobj}, or \code{STREAMobj}
#' objects.
#'
#' @return \code{TRUE} if all objects are aligned, \code{FALSE} otherwise.
#'
#' @rdname validatealignment
#' @exportMethod validatealignment
setMethod(
  "validatealignment",
  signature = "GRIDobj",
  definition = function(x, ...) {
    args <- list(...)
    if (length(args) < 1) stop("Less than two objects provided.")

    ref_shape <- dim(x)
    ref_extent <- x@extent
    ref_crs <- x@crs

    for (i in seq_along(args)) {
      obj <- args[[i]]

      if (inherits(obj, "GRIDobj")) {
        # Full comparison for GRIDobj
        if (!all.equal(dim(obj), ref_shape) ||
              !all.equal(obj@extent, ref_extent) ||
              obj@crs != ref_crs) {
          return(FALSE)
        }
      } else if (is.matrix(obj)) {
        # Shape only for matrices
        if (!all.equal(dim(obj), ref_shape)) return(FALSE)
      } else {
        stop("Only 'matrices', 'GRIDobj' and 'FLOWobj' supported")
      }
    }
    TRUE
  }
)

#' Print key variables and statistics of the GRIDobj
#'
#' @description
#' `info` retrieves metadata of the GRIDobj and computes key statistics, e.g.
#' mean, standard deviation, ...
#'
#' @param grid A \code{GRIDobj} object
#'
#' @param na.rm \code{logical}. If \code{TRUE} \code{NA} values are removed
#' before the result is computed. Default: \code{FALSE}.
#'
#' @param show.crs \code{logical}. If \code{TRUE} the coordinate reference
#' system is displayed. Default: \code{FALSE}.
#'
#' @param ... Additional inputs
#'
#' @include generics.R statistics.R
#' @rdname info
#' @exportMethod info
setMethod(
  "info",
  signature = "GRIDobj",
  definition = function(grid, na.rm = FALSE, show.crs = FALSE, ...) {
    cat("Rows:", dim(grid)[1], "\n")
    cat("Cols:", dim(grid)[2], "\n")
    cat("Cellsize:", grid@cellsize, "\n")
    cat("Extent:", paste(grid@extent, collapse = " "),
        "(xmin, xmax, ymin, ymax)\n")
    cat("Z values:\n")
    q <- fivenum(grid, na.rm = na.rm)
    cat("- Mean:", mean(grid, na.rm = na.rm, ...), "\n")
    cat("- Sd:", sd(grid, na.rm = na.rm), "\n")
    cat("- Minimum:", q[1], "\n")
    cat("- 1st Qu.:", q[2], "\n")
    cat("- Median:", q[3], "\n")
    cat("- 3rd Qu.:", q[4], "\n")
    cat("- Maximum:", q[5], "\n")
    if (show.crs) cat("CRS:", grid@crs, "\n")
  }
)

#' @export
setMethod(
  "plot",
  signature = c(x = "GRIDobj", y = "missing"),
  definition = function(x, y, interactive = FALSE, ...) {

    # Extract extra arguments
    dots <- list(...)

    # Check/set number of colours n
    if ("n" %in% names(dots)) {
      exa <- dots$n
    } else {
      n <- 256
    }

    # Check/set colour scale
    if ("col" %in% names(dots)) {
      col <- dots$col
    } else {
      col <- "terrain"
    }

    ## create plot colour palette
    col_plt <- colorspace::sequential_hcl(n = n, palette = col)

    ## check/set exa
    if ("exa" %in% names(dots)) {
      exa <- dots$exa
    } else {
      exa <- 1
    }

    ## check/set xlim
    if ("xlim" %in% names(dots)) {
      xlim <- dots$xlim
    } else {
      xlim <- x@extent[1:2]
    }

    ## check/set ylim
    if ("ylim" %in% names(dots)) {
      ylim <- dots$ylim
    } else {
      ylim <- x@extent[3:4]
    }

    ## check/set zlim
    if ("zlim" %in% names(dots)) {
      zlim <- dots$zlim
    } else {
      zlim <- range(as.vector(x), na.rm = TRUE)
    }

    ## check/set axes option
    if ("axes" %in% names(dots)) {
      axes <- dots$axes
    } else {
      axes <- TRUE
    }

    ## check/set xlab option
    if ("xlab" %in% names(dots)) {
      xlab <- dots$xlab
    } else {
      xlab <- ""
    }

    ## check/set ylab option
    if ("xlab" %in% names(dots)) {
      ylab <- dots$ylab
    } else {
      ylab <- ""
    }

    ## check/set ylab option
    if ("ann" %in% names(dots)) {
      ann <- dots$ann
    } else {
      ann <- TRUE
    }

    ## check/set add option
    if ("add" %in% names(dots)) {
      add <- dots$add
    } else {
      add <- FALSE
    }

    ## set z values out of range to max/min values
    x@z[x@z < zlim[1]] <- zlim[1]
    x@z[x@z > zlim[2]] <- zlim[2]
    df <- as.data.frame(x)

    ## check plot type
    if (interactive == FALSE) {

      #graphics::image(
      fields::image.plot(
        x = sort(unique(df$x)),
        y = sort(unique(df$y)),
        z = t(x@z)[, rev(seq_len(ncol(t(x@z))))],
        xlim = xlim,
        ylim = ylim,
        zlim = zlim,
        col = col_plt,
        axes = axes,
        ann = ann,
        xlab = xlab,
        ylab = ylab,
        add = add#,
        #asp = 1
      )

    } else {

      ## check if package plotly is installed
      if (!requireNamespace("plotly", quietly = TRUE)) {
        stop("Package plotly is not installed!")
      }

      ## optionally exaggerate vertically
      if ("exa" %in% names(dots)) {
        r <- r * exa
      }

      ## normalise extents for scaling
      rng_x <- abs(x@extent[2] - x@extent[1])
      rng_y <- abs(x@extent[4] - x@extent[3])
      rng_z <- abs(max(x@z * exa, na.rm = TRUE) -
                     min(x@z * exa, na.rm = TRUE))
      rng_max <- max(rng_x, rng_y, rng_z)

      ## plot terra raster via plotly
      fig <- plotly::plot_ly(x = unique(as.data.frame.GRIDobj(x)$x),
                             y = unique(as.data.frame.GRIDobj(x)$y),
                             z = x@z,
                             colors = col_plt)
      fig <- plotly::add_surface(fig)
      plotly::layout(fig,
                     scene = list(aspectmode = "manual",
                                  xaxis = list(range = xlim),
                                  yaxis = list(range = ylim),
                                  zaxis = list(range = zlim * exa),
                                  aspectratio = list(x = rng_x / rng_max,
                                                     y = rng_y / rng_max,
                                                     z = rng_z / rng_max),
                                  camera = list(eye = list(x = 0,
                                                           y = 0,
                                                           z = 1.5),
                                                center = list(x = 0,
                                                              y = 0,
                                                              z = 0))))
    }
  }
)

#' Arithmetic, logic and compare operations
#'
#' @description
#' Supports `+`, `-`, `*`, `/`, `==`, `>`, `<`, etc. on \code{GRIDobj} objects.
#' Operations work on the `z` slot and preserve all other GRIDobj properties.
#'
#' @param e1 \code{GRIDobj} or numeric/scalar
#' @param e2 \code{GRIDobj} or numeric/scalar
#'
#' @return \code{GRIDobj} with operated `z` slot
#'
#' @name GRIDobj-Ops
#' @rdname GRIDobj-Ops
#' @exportMethod Ops
NULL

# GRIDobj op scalar/ANY
setMethod("Ops",
          signature(e1 = "GRIDobj", e2 = "ANY"),
          function(e1, e2) {
            z_result <- callGeneric(e1@z, e2)  # Apply op to z slot
            new(class(e1),
                z = as.matrix(z_result),
                cellsize = e1@cellsize,
                extent = e1@extent,
                crs = e1@crs)
          })

# scalar/ANY op GRIDobj
setMethod("Ops",
          signature(e1 = "ANY", e2 = "GRIDobj"),
          function(e1, e2) {
            z_result <- callGeneric(e1, e2@z)  # Apply op to z slot
            new(class(e2),
                z = as.matrix(z_result),
                cellsize = e2@cellsize,
                extent = e2@extent,
                crs = e2@crs)
          })

# GRIDobj op GRIDobj (dem1 + dem2)
setMethod("Ops",
          signature(e1 = "GRIDobj", e2 = "GRIDobj"),
          function(e1, e2) {
            if (!validatealignment(e1, e2)) {
              stop("GRIDobj objects must have identical dimensions and extent")
            }
            z_result <- callGeneric(e1@z, e2@z)
            new(class(e1),
                z = as.matrix(z_result),
                cellsize = e1@cellsize,
                extent = e1@extent,
                crs = e1@crs)
          })

#' @rdname GRIDobj-Ops
setMethod("Ops",
          signature(e1 = "GRIDobj", e2 = "missing"),
          function(e1) {
            z_result <- callGeneric(e1@z)
            new(class(e1),
                z = as.matrix(z_result),
                cellsize = e1@cellsize,
                extent = e1@extent,
                crs = e1@crs)
          })
