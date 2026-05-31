test_that("Tests fillsinks missing data handling against reference.", {
  # Tests on functioning
  dem <- terra::rast(system.file("ex/elev.tif", package = "terra"))
  dem <- terra::project(dem, "EPSG:32632", res = 90.0)
  dem <- GRIDobj(dem)
  expect_silent(fd <- fillsinks(dem))
  expect_true(inherits(fd, "GRIDobj"))
  #expect_silent(fd <- fillsinks(dem))
  #expect_true(inherits(fd, "SpatRaster"))
  expect_equal(fillsinks(dem, hybrid = TRUE)@z,
               fillsinks(dem, hybrid = FALSE)@z)
  vals <- fd@z
  expect_equal(c(min(vals, na.rm = TRUE),
                 mean(vals, na.rm = TRUE),
                 max(vals, na.rm = TRUE)),
               c(141.0609, 349.0915, 546.6021),
               tolerance = 1e-6)
})