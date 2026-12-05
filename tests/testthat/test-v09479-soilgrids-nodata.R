# v0.9.479: SoilGrids no-data pixels (-32768) come back as NA, not as
# -3276.8 after the 0.1 scale factor.

test_that("no-data pixels become NA before scaling", {
  v <- soilKey:::.soilgrids_values(c(250, -32768, NA, 0), "clay")
  expect_equal(v, c(25, NA, NA, 0))
  expect_equal(soilKey:::.soilgrids_values(c(55, -32768), "phh2o"),
               c(5.5, NA))
  expect_equal(soilKey:::.soilgrids_values(c(120, -32768), "bdod"),
               c(1.2, NA))
})

test_that("raw = TRUE keeps the integers but drops the no-data code", {
  expect_equal(soilKey:::.soilgrids_values(c(250, -32768), "clay",
                                           raw = TRUE),
               c(250, NA))
})

test_that("a raster that carries -32768 without a NA flag reads as NA", {
  testthat::skip_if_not_installed("terra")
  r <- tryCatch(suppressWarnings(
    terra::rast(nrows = 1, ncols = 2, ext = terra::ext(0, 2, 0, 1),
                crs = "EPSG:4326")), error = function(e) NULL)
  if (is.null(r)) testthat::skip("PROJ database not available")
  terra::values(r) <- c(310, -32768)
  pts <- terra::vect(cbind(c(0.5, 1.5), c(0.5, 0.5)), crs = "EPSG:4326")
  raw <- as.numeric(terra::extract(r, pts)[[2]])
  expect_equal(raw, c(310, -32768))
  expect_equal(soilKey:::.soilgrids_values(raw, "clay"), c(31, NA))
})
