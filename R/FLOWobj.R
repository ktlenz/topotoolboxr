#' @include GRIDobj.R
#' @rdname FLOWobj
#' @method FLOWobj GRIDobj
#' @exportMethod FLOWobj
setMethod(
  "FLOWobj",
  signature = "GRIDobj",
  definition = function(
      dem,
      bc = NULL,
      hybrid = TRUE) {

    dem_filled <- fillsinks(dem = dem, bc = bc, hybrid = hybrid)
    flats <- identifyflats(dem_filled)

    d <- as.vector(dem)
    output <- single(length(d)) # Preallocate output for all computations

    # flow_routing_d8_edgelist
    results <- .C(
      "wrap_flow_object",
      edge_countR = integer(1),
      sourceR = as.integer(output), # ptrdiff_t
      targetR = as.integer(output), # ptrdiff_t
      flatsR = as.integer(as.vector(flats)), # uint32?
      filled_demR = as.single(as.vector(dem_filled)), # float
      original_demR = as.single(d), # float
      dimsR = as.integer(dim_cr(dem)), # ptrdiff_t
      NAOK = TRUE
    )

    # Create FLOWobj
    new("FLOWobj",
        source = results$sourceR[1:results$edge_countR],
        target = results$targetR[1:results$edge_countR],
        cellsize = dem@cellsize,
        extent = dem@extent,
        crs = dem@crs)
  }
)

#' Dimensions of a FLOWobj
#'
#' @description
#' Retrieve the dimensions of a \code{FLOWobj}.
#'
#' @param x A \code{FLOWobj} object.
#'
#' @return A numeric vector of length 2: \code{c(nrow, ncol)}.
#'
#' @export
setMethod(
  "dim",
  signature = "FLOWobj",
  definition = function(x) {
    unname(
      c(
        (dem@extent[4] - dem@extent[3])/dem@cellsize,
        (dem@extent[2] - dem@extent[1])/dem@cellsize)
      )
  }
)

#' Dimensions of a FLOWobj (cols, rows)
#'
#' @description
#' Retrieve the dimensions of a \code{FLOWobj} in \code{(ncol, nrow)} order.
#' This format is required for libtopotoolbox.
#'
#' @param x A \code{FLOWobj} object
#'
#' @return An integer vector of length 2: \code{c(ncol, nrow)}.
#'
#' @seealso [dim()]
#'
#' @keywords internal
#' @rdname dim_cr
setMethod(
  "dim_cr",
  signature = "FLOWobj",
  definition = function(x) {
    rev(dim(x))
  }
)

#' Unravel indices of a \code{FLOWobj}
#'
#' @description
#' `unravel_index` unravels the provided linear indices so they can be
#' used to index grids.
#'
#' @param ttobj FLOWobj
#'
#' FLOWobj for which to compute the grid indices
#'
#' @param idxs vector or matrix or array
#'
#' Flat indices to convert to grid indices
#'
#' @return n x 2 matrix
#'
#' Row indices and column indices of the provided flat indices
#'
#' @export
setMethod(
  "unravel_index",
  signature = "FLOWobj",
  definition = function(ttobj, idxs) {
    # Input checks
    if (!(is.vector(idxs) ||
          is.matrix(idxs) ||
          (is.array(idxs) && length(dim(idxs)) == 1))) {
      stop("Input 'idxs' must be a one-dimensional vector, a matrix, or an
    array.")
    }
    dims <- dim_cr(ttobj)
    
    # Calculate the strides for each dimension (row-major)
    strides <- c(1, cumprod(dims[-length(dims)]))
    
    # Use outer division and modulo vectorized for each dimension
    grid_indices <- sapply(rev(strides), function(s) {
      (idxs %/% s) %% dims[length(strides) - which(rev(strides) == s) + 1]
    })
    grid_indices
  }
)

#' Unravel source indices
#'
#' @description
#' `source_indices` computes row and column indices of the sources of
#' each edge in the flow network.
#'
#' @param ttobj FLOWobj
#'
#' FLOWobj for which to compute the grid indices of the source pixels
#'
#' @return matrix
#'
#' Row indices and column indices of the source pixels
#'
#' @export
setMethod(
  "source_indices",
  signature = "FLOWobj",
  definition = function(ttobj) {
    unravel_index(ttobj, ttobj@source)
  }
)

#' Unravel target indices
#'
#' @description
#' `target_indices.FLOWobj` computes row and column indices of the targets of
#' each edge in the flow network.
#'
#' @param ttobj FLOWobj
#'
#' FLOWobj for which to compute the grid indices of the target pixels
#'
#' @return n x 2 matrix
#'
#' Row indices and column indices of the target pixels
#'
#' @export
setMethod(
  "target_indices",
  signature = "FLOWobj",
  definition = function(ttobj) {
    unravel_index(ttobj, ttobj@target)
  }
)

#' FLOWobj node attribute list
#'
#' @description
#' Retrieve a node attribute list
#'
#' @param ttobj FLOWobj
#' The FLOWobj for which to retrieve the node attribute list
#'
#' @param k GridObject or matrix or array or scalar
#'
#' The object from which node values will be extracted. If
#' `k` is a `GridObject` or an `ndarray` with the same shape
#' as this `FlowObject`, then a copy is returned. If it is a
#' scalar, an `ndarray` with the appropriate shape, filled
#' with `k`, is returned.
#'
#' @return GRIDobj or array
#'
#' @export
setMethod(
  "ezgetnal",
  signature = "FLOWobj",
  definition = function(ttobj, k) {
    if (is.atomic(k) && length(k) == 1) {
      return(array(k, dim = length(get_grid_data(ttobj$stream)$z)))
    }
    k
  }
)
