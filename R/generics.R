#' Create instance of a GRIDobj
#'
#' @description
#' GRIDobj creates an instance of the GRIDobj class.
#'
#' Coordinate reference systems must be provided in PROJ-string nomenclature.
#' See the official PROJ website for further information, examples and an
#' introduction: https://proj.org/en/stable/usage/quickstart.html.
#'
#' The function will stop if the resolution of the imported data set in x
#' and y direction is not identical. In that case, consider manual import of
#' the data set via \code{terra::rast()} and resampling to identical
#' resolution (cf. \code{terra::resample()}).
#'
#' DEM = GRIDobj(SpatRaster) and GRIDobj(PackedSpatRaster) creates a GRIDobj
#' from a provided SpatRaster object.
#'
#' DEM = GRIDobj(Z) creates a GRIDobj of a numeric matrix \code{Z} and a
#' default resolution of \code{1} m.
#'
#' DEM = GRIDobj(Z, cs) creates a GRIDobj from the elevations stored in
#' the matrix \code{Z} and \code{cellsize} is a positive value defining the
#' spatial resolution.
#'
#' DEM = GRIDobj(Z, cs, crs) is similar to GRIDobj(Z, cs) but it
#' sets the coordinate reference system.
#'
#' DEM = GRIDobj(Z, x, y) creates a GRIDobj from the coordinate matrices
#' or vectors X and Y and the matrix Z. The elements of Z refer to the
#' elevation of each pixel.
#'
#' DEM = GRIDobj(Z, x, y, crs) is similar to GRIDobj(Z, x, y) but it sets
#' a coordinate reference system.
#'
#' DEM = GRIDobj(GRIDobj or FLOWobj or STREAMobj, class) creates an
#' instance of GRIDobj with all common properties (e.g., spatial
#' referencing) inherited from another instance of a FLOWobj, GRIDobj
#' or STREAMobj class. DEM.Z is set to all zeros where type can be
#' integer or double or logical. By default, class is double.
#'
#' DEM = GRIDobj(GRIDobj or FLOWobj or STREAMobj, Z) creates an
#' instance of GRIDobj with all common properties (e.g., spatial
#' referencing) inherited from another instance of a FLOWobj, GRIDobj
#' or STREAMobj class. The second input argument Z is written to DEM.Z.
#'
#' DEM = GRIDobj(NULL) creates an empty instance of GRIDobj. The MATLAB
#' equivalent is \code{GRIDobj([])}.
#'
#' @param z character | SpatRaster | matrix | array | GRIDobj | FLOWobj | NULL
#'
#' character: Path to a file containing a raster to read as a GRIDobj
#'
#' SpatRaster: A SpatRaster object from terra to transform into a GRIDobj
#'
#' matrix | array: A numeric or logical matrix to transform into a GRIDobj
#'
#' GRIDobj | FLOWobj: A TTobj for which to copy common properties into a GRIDobj
#'
#' @param \dots Further arguments, either:
#'
#' crs: character string describing a coordinate reference system for
#' GRIDobj(Z, cs, crs) and GRIDobj(Z, x, y, crs)
#'
#' cs: float or integer scalar representing the cellsize of the grid for
#' GRIDobj(Z, cs)
#'
#' x: integer or float vector representing x coordinates for GRIDobj(Z, x, y)
#'
#' y: integer or float vector representing y coordinates for GRIDobj(Z, x, y)
#'
#' @returns GRIDobj
#'
#' Returns a GRIDobj containing the SpatRaster object.
#'
#' @note
#' Note that while throughout this help text GRIDobj is associated with
#' gridded digital elevation models, instances of GRIDobj can contain
#' other gridded, single band, datasets such as flow accumulation grids,
#' gradient grids etc.
#'
#' @examples
#'
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#' plot(DEM)
#'
#' @export
setGeneric("GRIDobj", function(z, ...) standardGeneric("GRIDobj"))

#' @keywords internal
setGeneric(
  "dim_cr",
  function(x) {
    standardGeneric("dim_cr")
  }
)

#' @export
setGeneric(
  "mean",
  function(x, ...) standardGeneric("mean")
)

#' @export
setGeneric(
  "sd",
  function(x, na.rm = FALSE) standardGeneric("sd")
)

#' @export
setGeneric(
  "fivenum",
  function(x, na.rm = TRUE) standardGeneric("fivenum")
)

#' @export
setGeneric(
  "and",
  function(grid, ...) {
    standardGeneric("and")
  }
)

#' @export
setGeneric("info",
           function(grid, na.rm = FALSE, show.crs = FALSE, ...) {
             standardGeneric("info")
           })

#' @export
setGeneric("validatealignment",
           function(x, ...) standardGeneric("validatealignment"))

#' @export
setGeneric("writeGRIDobj",
           function(grid, path, ...) standardGeneric("writeGRIDobj"))

#' 8-directional Gradient
#'
#' Computes the 8-direction gradient of a digital elevation model (DEM).
#'
#' @param dem \code{GRIDobj}. Digital elevation model.
#' @param unit \code{character}. Unit of gradient values: "tangent",
#'   "radian", "degree", "sine", "percent". Default: "tangent".
#' @param use_mp \code{logical}. Use parallel processing (future feature).
#'
#' @return \code{GRIDobj} with gradient values.
#'
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#' G <- gradient8(DEM)
#'
#' @export
setGeneric("gradient8",
           function(dem, unit = "tangent", use_mp = FALSE) {
             standardGeneric("gradient8")
           })

#' Hillshade
#'
#' Compute a hillshade of the supplied digital elevation model
#'
#' @param dem \code{GRIDobj}
#'
#' Digital elevation model
#'
#' @param azimuth \code{float}
#'
#' The azimuth angle of the light source measured in degrees clockwise from
#' north. Defaults to 315 degrees.
#'
#' @param altitude \code{float}
#'
#' The altitude angle of the light source measured in degrees above the horizon.
#' Defaults to 60 degrees.
#'
#' @param exaggerate \code{float}
#'
#' The amount of vertical exaggeration. Increase to emphasize elevation
#' differences in flat terrain. Defaults to 1.0.
#'
#' @param fused \code{logical}
#'
#' If TRUE use the fused hillshade computation in libtopotoolbox, which requires
#' less memory but can be slightly slower. If you have a small DEM, and are
#' repeatedly creating hillshades consider setting to FALSE for increased
#' performance. Defaults to TRUE.
#'
#' @return \code{GRIDobj}
#'
#' Hillshade
#'
#' @examples
#'
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#' HS <- hillshade(DEM)
#'
#' @export
setGeneric(
  "hillshade",
  function(
    dem,
    azimuth = 315.0,
    altitude = 60.0,
    exaggerate = 1.0,
    fused = TRUE) {
      standardGeneric("hillshade")}
)

#' Sink filling
#'
#' Fill sinks of a digital elevation model (DEM).
#'
#' @param dem \code{GRIDobj}.
#'
#' Digital elevation model.
#'
#' @param bc \code{numeric or logical matrix}. Optional.
#'
#' Boundary conditions for sink filling. `bc` should match the shape of the DEM.
#' Values of 1 indicate pixels that should be fixed to their values in the
#' original DEM and values of 0 indicate pixels that should be filled. Default
#' is NULL.
#'
#' @param hybrid \code{logical}. Optional.
#'
#' Should hybrid reconstruction algorithm be used to fill sinks? Defaults to
#' True. Hybrid reconstruction is faster but requires additional memory be
#' allocated for a queue.
#'
#' Default is \code{TRUE}.
#'
#' @return \code{GRIDobj} with filled sinks.
#'
#' @examples
#'
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#' DEM <- fillsinks(DEM)
#'
#' @seealso [identifyflats()], [gwdt_computecosts()]
#'
#' @export
setGeneric("fillsinks",
           function(dem, bc = NULL, hybrid = TRUE) {
             standardGeneric("fillsinks")
           })

#' Identify flats
#'
#' Identifies flat pixels in a digital elevation model.
#'
#' @param dem \code{GRIDobj}
#'
#' Digital elevation model
#'
#' @return GRIDobj
#'
#' Identified flats, sills and presills
#'
#' @seealso [fillsinks()], [gwdt()]
#'
#' @export
setGeneric("identifyflats",
           function(dem) {
             standardGeneric("identifyflats")
           })

#' gwdt_computecosts
#'
#' Compute the cost array used in the gradient-weighted distance
#' transform (GWDT) algorithm.
#'
#' @param flats GRIDobj
#'
#' Flat pixels as returned by identifyflats()
#'
#' @param original_dem GRIDobj
#'
#' Raw digital elevation model
#'
#' @param filled_dem GRIDobj
#'
#' Processed digital elevation model
#'
#' @return GRIDobj
#'
#' Costs corresponding to each grid cell in the DEM
#'
#' @seealso [fillsinks()], [identifyflats()], [gwdt()]
setGeneric(
  "gwdt_computecosts",
  function(flats, original_dem, filled_dem) {
    standardGeneric("gwdt_computecosts")
  }
)

#' gwdt
#'
#' Perform the grey-weighted distance transform (GWDT) on the DEM.
#'
#' @param flats \code{GRIDobj}
#'
#' Flat pixels as returned by \code{identifyflats}
#'
#' @param costs \code{GRIDobj}
#'
#' Costs corresponding to each grid cell in the DEM
#'
#' @return GRIDobj
#'
#' GWDT distances for each grid cell.
#'
#' @seealso [identifyflats()], [gwdt_computecosts()]
setGeneric(
  "gwdt",
  function(flats, costs) {
    standardGeneric("gwdt")
  }
)

#' flow_routing_d8_carve
#'
#' Compute the flow routing using the D8 algorithm with carving for flat areas.
#'
#' @param filled_dem \code{GRIDobj}
#'
#' Filled digital elevation model
#'
#' @param flats \code{GRIDobj}
#'
#' Identified flats, sills and presills
#'
#' @param dist \code{GRIDobj}
#'
#' GWDT distances for each grid cell.
#'
#' @return list
#'
#' A list containing two \code{GRIDobj} representing the source cells for
#' flow routing (source) and the flow direction for each grid cell (direction).
#'
#' @seealso [fillsinks()], [identifyflats()], [gwdt()]
#' @seealso [flow_routing_d8_edgelist()]
setGeneric(
  "flow_routing_d8_carve",
  function(filled_dem, flats, dists) {
    standardGeneric("flow_routing_d8_carve")
  }
)

#' flow_routing_d8_edgelist
#'
#' Compute downstream pixel indices from flow directions.
#'
#' @param node \code{GRIDobj}
#'
#' The source cells for flow routing
#'
#' @param direction \code{GRIDobj}
#'
#' The flow direction for each grid cell
#'
#' @return A list containing vectors of source and target pixels for each edge.
#'
#' @seealso [flow_routing_d8_carve()]
setGeneric(
  "flow_routing_d8_edgelist",
  function(node, direction) {
    standardGeneric("flow_routing_d8_edgelist")
  }
)

#' Create instance of a FLOWobj
#'
#' @description
#' `FLOWobj`is the constructor for the FLOWobj. It takes a GRIDobj from
#' topotoolboxr as input, computes flow direction information and saves them
#' as an FLOWobj.
#'
#' @param dem GRIDobj
#'
#' The GRIDobj that will be the basis of the computation.
#'
#' @param bc numeric array or matrix, optional
#'
#' Boundary conditions for sink filling. `bc` should match the shape of the DEM.
#' Values of 1 indicate pixels that should be fixed to their values in the
#' original DEM and values of 0 indicate pixels that should be filled.
#'
#' @param hybrid logical, optional
#'
#' Should hybrid reconstruction algorithm be used to fill sinks? Defaults to
#' True. Hybrid reconstruction is faster but requires additional memory be
#' allocated for a queue.
#'
#' @return FLOWobj
#'
#' An object containing vectors of source and target pixels for each edge and
#' an empty SpatRaster storing the spatial information of the original DEM.
#'
#' @details
#' Large intermediate arrays are created during the initialization process,
#' which could lead to issues when using very large DEMs.
#'
#' @examples
#'
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#' FD <- FLOWobj(DEM)
#'
#' @export
setGeneric("FLOWobj", function(dem, bc = NULL, hybrid = TRUE) {
  standardGeneric("FLOWobj")
})

#' Generic function for unravel_index
#'
#' @description
#' `unravel_index` converts flat indices into a grid grid indices.
#'
#' @param ttobj FLOWobj or STREAMobj
#'
#' Object from which the array dimensions are computed
#'
#' @param idxs vector or matrix or array
#'
#' One-dimensional indices to convert into grid indices
#'
#' @return n x 2 matrix
#'
#' Row and column indices of each pixel in the corresponding array
#'
#' @note
#' `unravel_index` currently only supports the FLOWobj.
#'
#' @export
unravel_index <- function(ttobj, idxs) {
  UseMethod("unravel_index")
}

#' Generic function for source_indices
#'
#' @description
#' `source_indices` uses `unravel_index` to compute the grid indices of
#' source pixels of a TopoToolbox object.
#'
#' @param ttobj FLOWobj or STREAMobj
#' TopoToolbox object containing the one-dimensional source indices
#'
#' @return n x 2 matrix
#'
#' Row and column indices of each source pixel in the grid.
#'
#' @note
#' `source_indices` currently only supports the FLOWobj.
#'
#' @export
source_indices <- function(ttobj) {
  UseMethod("source_indices")
}

#' Generic function for target_indices
#'
#' @description
#' `target_indices` uses `unravel_index` to compute the grid indices of target
#' pixels of a TopoToolbox object.
#'
#' @param ttobj FLOWobj or STREAMobj
#' TopoToolbox object containing the one-dimensional target indices
#'
#' @return n x 2 matrix
#'
#' Row and column indices of each target pixel in the grid
#'
#' @note
#' `target_indices` currently only supports the FLOWobj.
#'
#' @export
target_indices <- function(ttobj) {
  UseMethod("target_indices")
}

#' Generic function for ezgetnal
#'
#' @description
#' `ezgetnal` retrieves a node attribute list for a TopoToolbox object.
#'
#' @param ttobj FLOWobj or STREAMobj
#'
#' The TopoToolbox object for which to extract the node attribute list.
#'
#' @param k GRIDobj | matrix | array | float
#'
#' The object from which node values will be extracted. If `k` is a `GridObject`
#'  or a `matrix` or an `array` with the same shape as the underlying DEM of
#'  this `TTobj`, the node values will be extracted from the grid by indexing.
#'  If `k` is an array with the same shape as the node attribute list,
#'  `ezgetnal` returns a copy of `k`. If `k` is a scalar value, `ezgetnal`
#'  returns an array of the right shape filled with `k`.
#'
#' @export
ezgetnal <- function(ttobj, k) {
  UseMethod("ezgetnal")
}
