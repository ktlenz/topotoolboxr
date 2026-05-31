test_that("Checks if data path loads correctly", {
  srtm_bigtujunga30m_utm11 <- system.file("extdata",
                                          "srtm_bigtujunga30m_utm11.tif",
                                          package = "topotoolboxr")
  r <- terra::rast(srtm_bigtujunga30m_utm11)
  dem <- GRIDobj(r)
  expect_s4_class(dem, "GRIDobj")
})