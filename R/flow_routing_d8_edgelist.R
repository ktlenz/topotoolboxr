#' @rdname flow_routing_d8_edgelist
#' @exportMethod flow_routing_d8_edgelist
setMethod(
  "flow_routing_d8_edgelist",
  signature = "GRIDobj",
  definition = function(node,
                        direction) {
    # Input validation and value extraction
    # Input validation and extraction
    if (!validatealignment(node, direction)) {
      stop("'node' and 'direction' do not align.")
    }
    shape <- dim_cr(node)
    nodes <- as.vector(node)
    directions <- as.vector(direction)

    # Compute flow routing using libtopotoolbox
    outputs <- single(length(nodes))
    results <- .C(
      "wrap_flow_routing_d8_edgelist",
      edge_countR = integer(1),
      sourceR = as.integer(outputs), # ptrdiff_t
      targetR = as.integer(outputs), # ptrdiff_t
      nodeR = as.integer(nodes), # ptrdiff_t
      directionR = as.integer(directions), # uint8_t
      dimsR = as.integer(shape), # ptrdiff_t
      NAOK = TRUE
    )

    # Return results
    list("source" = results$sourceR[1:results$edge_countR],
         "target" = results$targetR[1:results$edge_countR])
  }
)