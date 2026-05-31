test_that("Tests flow_routing_d8_carve on a synthetic DEM.", {
  # Funnel shape test
  demm <- t(matrix(1, nrow = 5, ncol = 5) * c(3, 2, 1, 2, 3)) * c(3, 2, 1, 2, 3)
  demr <- GRIDobj(demm)
  demf <- fillsinks(demr)
  flats <- identifyflats(demf)
  costs <- gwdt_computecosts(flats, demr, demf)
  dists <- gwdt(flats, costs)
  # GRIDobj handling
  expect_silent(sou_dir <- flow_routing_d8_carve(demf, flats, dists))
  expect_true(inherits(sou_dir$source, "GRIDobj"))
  expect_true(inherits(sou_dir$direction, "GRIDobj"))
  # Return check
  expect_equal(as.vector(table(as.vector(sou_dir$direction))),
               c(4, 6, 1, 4, 1, 4, 1, 3, 1))
  # Missing value handling
  demm[2, 4] <- NA
  demr <- GRIDobj(demm)
  demf <- fillsinks(demr)
  flats <- identifyflats(demf)
  costs <- gwdt_computecosts(flats, demr, demf)
  dists <- gwdt(flats, costs)
  expect_silent(flow_routing_d8_carve(demf, flats, dists))
})
