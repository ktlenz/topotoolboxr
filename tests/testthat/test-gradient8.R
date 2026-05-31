test_that("Tests gradient8 against known reference outputs.", {
  # Plain test
  r <- terra::rast(system.file("ex/elev.tif", package = "terra"))
  r <- terra::project(r, "EPSG:32632", res = 90.0)
  expect_silent(g <- gradient8(GRIDobj(r)))
  expect_true(inherits(g, "GRIDobj"))
  expect_equal(sum(g@z, na.rm = TRUE), 11937.3066)

  # Transposition
  m <- t(matrix(1, nrow = 5, ncol = 5) * c(5, 2, 1, 3, 4)) * c(4, 3, 2, 1, 3)
  dem <- GRIDobj(m)
  g <- gradient8(dem)
  expect_identical(
    g@z,
    t(gradient8(GRIDobj(t(m)))@z)
  )

  # Unit conversion
  expect_identical(
    round(g@z, 8),
    round(tan(gradient8(dem, "degree")@z * pi / 180), 8)
  )
  expect_identical(
    round(g@z, 8),
    round(tan(asin(gradient8(dem, "sine")@z)), 8)
  )

  # Missing data
  m[2, 2] <- NaN
  dem <- GRIDobj(m)
  g <- expect_silent(gradient8(dem))
  expect_true(is.na(sum(g@z)))
  expect_equal(sum(g@z, na.rm = TRUE), 103.091884)

  # Output
  expect_visible(gradient8(dem))
})