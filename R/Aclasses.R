#' Grid Object
#'
#' A class containing all information of a Digital Elevation Model (DEM).
#'
#' @slot z numeric or logical matrix; grid values (nrow x ncol)
#' @slot cellsize numeric scalar; grid cell resolution
#' @slot extent numeric vector of length 4; (xmin, xmax, ymin, ymax)
#' @slot crs character; coordinate reference system (PROJ4 or EPSG string)
#'
#' @examples
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#'
#' @exportClass GRIDobj
setClass(
  Class = "GRIDobj",
  slots = list(
    z = "matrix",
    cellsize = "numeric",
    extent = "numeric",
    crs = "character"
  )
)

#' Flow Object
#'
#' A class containing information regarding the flow routing for a digital
#' elevation model.
#'
#' @slot source integer;
#' @slot target integer;
#' @slot cellsize numeric scalar; grid cell resolution
#' @slot extent numeric vector of length 4; (xmin, xmax, ymin, ymax)
#' @slot crs character; coordinate reference system (PROJ4 or EPSG string)
#'
#' @examples
#' data(srtm_bigtujunga30m_utm11)
#' DEM <- GRIDobj(srtm_bigtujunga30m_utm11)
#'
#' @exportClass FLOWobj
setClass(
  Class = "FLOWobj",
  slots = list(
    source = "integer",
    target = "integer",
    cellsize = "numeric",
    extent = "numeric",
    crs = "character"
  )
)