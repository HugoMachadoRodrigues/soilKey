# v0.9.478: SoilGrids class codes and the organic carbon of the depth prior.
#
# The SoilGrids 2.0 "MostProbable" WRB layer stores codes 0 to 29 with a
# category table of WRB 2006 names. soilKey now reads those names; a raster
# without a table goes through soilgrids_wrb_lut(), which follows the same
# legend. apply_soilgrids_depth_prior() writes the organic carbon in percent.

isric_wrb_names <- c(
  "Acrisols", "Albeluvisols", "Alisols", "Andosols", "Arenosols",
  "Calcisols", "Cambisols", "Chernozems", "Cryosols", "Durisols",
  "Ferralsols", "Fluvisols", "Gleysols", "Gypsisols", "Histosols",
  "Kastanozems", "Leptosols", "Lixisols", "Luvisols", "Nitisols",
  "Phaeozems", "Planosols", "Plinthosols", "Podzols", "Regosols",
  "Solonchaks", "Solonetz", "Stagnosols", "Umbrisols", "Vertisols")

# A 10 x 10 raster around (lon, lat): every cell `dominant` except the first
# `n_other` cells, which hold `other`. With `levels`, the raster carries that
# category table.
class_raster <- function(dominant, other, n_other = 30L, levels = NULL,
                         lon = -1.5, lat = 12.0) {
  testthat::skip_if_not_installed("terra")
  size <- 0.0025
  r <- terra::rast(nrows = 10, ncols = 10, crs = "EPSG:4326",
                   ext = terra::ext(lon - 5 * size, lon + 5 * size,
                                    lat - 5 * size, lat + 5 * size))
  vals <- rep(as.integer(dominant), 100L)
  vals[seq_len(n_other)] <- as.integer(other)
  terra::values(r) <- vals
  if (!is.null(levels)) levels(r) <- levels
  path <- tempfile(fileext = ".tif")
  terra::writeRaster(r, path, overwrite = TRUE, datatype = "INT1U")
  path
}

site_at <- function(lon = -1.5, lat = 12.0) {
  PedonRecord$new(site = list(id = "s", lat = lat, lon = lon, crs = 4326))
}

test_that("the category table of a SoilGrids raster names the classes", {
  skip_on_cran()
  path <- class_raster(22L, 1L,
                       levels = data.frame(value = 0:29, RSG = isric_wrb_names))
  on.exit(unlink(path), add = TRUE)
  prior <- spatial_prior_soilgrids(site_at(), buffer_m = 2000,
                                   source_url = path, n_classes_top = Inf)
  # 22 is Plinthosols and 1 Albeluvisols, read as Retisols.
  expect_setequal(prior$rsg_code, c("PT", "RT"))
  expect_identical(prior$rsg_code[1], "PT")
  expect_equal(sum(prior$probability), 1, tolerance = 1e-9)
})

test_that("the names, not the order of the codes, decide the class", {
  skip_on_cran()
  path <- class_raster(5L, 9L, levels = data.frame(
    value = c(5L, 9L), label = c("Ferralsols", "Gleysols")))
  on.exit(unlink(path), add = TRUE)
  prior <- spatial_prior_soilgrids(site_at(), buffer_m = 2000,
                                   source_url = path, n_classes_top = Inf)
  expect_setequal(prior$rsg_code, c("FR", "GL"))
})

test_that("a category table may give soilKey codes", {
  skip_on_cran()
  path <- class_raster(3L, 4L, levels = data.frame(
    value = c(3L, 4L), code = c("NT", "LX")))
  on.exit(unlink(path), add = TRUE)
  prior <- spatial_prior_soilgrids(site_at(), buffer_m = 2000,
                                   source_url = path, n_classes_top = Inf)
  expect_setequal(prior$rsg_code, c("NT", "LX"))
})

test_that("a raster without a table follows the ISRIC legend", {
  skip_on_cran()
  path <- class_raster(0L, 29L)
  on.exit(unlink(path), add = TRUE)
  prior <- spatial_prior_soilgrids(site_at(), buffer_m = 2000,
                                   source_url = path, n_classes_top = Inf)
  # 0 is Acrisols and 29 Vertisols; up to v0.9.477 code 0 was dropped and
  # 29 read as Technosols.
  expect_setequal(prior$rsg_code, c("AC", "VR"))
  lut <- soilgrids_wrb_lut()
  expect_identical(unname(lut[c("0", "1", "22", "25", "29")]),
                   c("AC", "RT", "PT", "SC", "VR"))
})

test_that("soil_classes_at_location reads the category table", {
  skip_on_cran()
  path <- class_raster(22L, 1L,
                       levels = data.frame(value = 0:29, RSG = isric_wrb_names))
  on.exit(unlink(path), add = TRUE)
  res <- soil_classes_at_location(lat = 12.0, lon = -1.5,
                                  buffer_m = 2000, source_url = path,
                                  verbose = FALSE)
  expect_identical(res$distribution$rsg_code[1], "PT")
})

test_that("the depth prior writes organic carbon in percent", {
  skip_on_cran()
  # Stand-in for the COG read: lookup_soilgrids() returns conventional
  # units, so organic carbon in g/kg.
  local_mocked_bindings(lookup_soilgrids = function(coords, property, depth,
                                                    ...) {
    switch(property, soc = 15, clay = 25, NA_real_)
  })
  p <- PedonRecord$new(
    site = list(id = "s", lat = 12.0, lon = -1.5, crs = 4326),
    horizons = data.frame(top_cm = c(0, 20), bottom_cm = c(20, 50),
                          clay_pct = NA_real_, oc_pct = NA_real_))
  p <- apply_soilgrids_depth_prior(p, attrs = c("clay_pct", "oc_pct"))
  expect_equal(p$horizons$oc_pct, c(1.5, 1.5))
  expect_equal(p$horizons$clay_pct, c(25, 25))
  prov <- p$provenance
  expect_true(all(prov$source[prov$attribute == "oc_pct"] == "inferred_prior"))
})
