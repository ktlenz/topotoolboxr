#' @rdname flow_routing_d8_carve
#' @exportMethod flow_routing_d8_carve
setMethod(
  "flow_routing_d8_carve",
  signature = "GRIDobj",
  definition = function(filled_dem,
                        flats,
                        dists) {
    # Input validation and extraction
    if (!validatealignment(filled_dem, flats, dists)) {
      stop("'filled_dem', 'flats' and 'dists' do not align.")
    }
    shape <- dim_cr(filled_dem)
    df <- as.vector(filled_dem)
    di <- as.vector(dists)
    fl <- as.vector(flats)

    # Compute flow routing using libtopotoolbox
    outputs <- single(length(df))
    results <- .C(
      "wrap_flow_routing_d8_carve",
      sourceR = as.integer(outputs), # ptrdiff_t
      directionR = as.integer(outputs), # uint8_t
      demR = as.single(df), # float
      distR = as.single(di), # float
      flatsR = as.integer(fl), # uint32_t
      dimsR = as.integer(shape), # ptrdiff_t
      NAOK = TRUE
    )

    # Return results
    source <- GRIDobj(filled_dem, matrix(results$sourceR,
                                         nrow(flats),
                                         ncol(flats),
                                         byrow = TRUE))
    direction <- GRIDobj(filled_dem, matrix(results$directionR,
                                            nrow(flats),
                                            ncol(flats),
                                            byrow = TRUE))
    list("source" = source, "direction" = direction)
  }
)