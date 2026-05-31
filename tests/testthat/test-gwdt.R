test_that("test-gwdt.R creates reference dem and computes known distances.", {
  dem <- matrix(1, nrow = 7, ncol = 5) * 1:7
  dem[2:6, c(2, 4)] <- 1
  dem[7, 3] <- NA
  demr <- GRIDobj(dem)
  dem <- fillsinks(demr)
  flats <- identifyflats(dem)
  costs <- gwdt_computecosts(flats, demr, dem)
  expect_silent(dist <- gwdt(flats, costs))
  expect_true(inherits(dist, "GRIDobj"))
  expect_equal(round(as.vector(unique(as.vector(dist))), 1),
               c(0, 1.0, 1.1))
})