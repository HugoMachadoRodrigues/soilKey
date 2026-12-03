# v0.9.475: download_ossl_subset() builds the subset from the OSSL v1.2
# files (site, lab, Vis-NIR), and spectral predictions are clipped to
# physical limits. Offline: tiny fake files served through file://.

.v12_fake_ossl <- function() {
  dir <- tempfile("ossl_v12_src_")
  dir.create(dir)
  key <- data.frame(
    dataset.code_ascii_txt = c("KSSL.SSL", "LUCAS.SSL", "ICRAF.ISRIC",
                               "ICRAF.ISRIC", "KSSL.SSL"),
    id.layer_uuid_txt = c("a", "b", "c", "d", "e"))
  site <- cbind(key,
    longitude.point_wgs84_dd = c(-100, 10, -50, -50, NA),
    latitude.point_wgs84_dd  = c(40, 48, -10, -10, NA),
    layer.upper.depth_usda_cm = c(0, 0, 10, 0, 0),
    layer.lower.depth_usda_cm = c(20, 20, 30, 10, 15),
    id.dataset.site_ascii_txt = c("s1", "s2", "BR 1", "BR 1", "s5"),
    dataset.license.title_ascii_txt = c("CC-BY", "JRC License Agreement",
                                        "CC-BY", "CC-BY", "CC-BY"))
  lab <- cbind(key,
    clay.tot_usda.a334_w.pct = c(30, 20, 60, 55, 10),
    oc_usda.c729_w.pct = c(1.2, 2, 0.8, 1, 0.5),
    cec_usda.a723_cmolc.kg = c(20, 15, 5, 6, 8),
    ca.ext_usda.a722_cmolc.kg = c(5, 4, 1, 1, 30),
    mg.ext_usda.a724_cmolc.kg = c(3, 2, 0.5, 0.5, 1),
    k.ext_usda.a725_cmolc.kg = c(1, 1, 0.2, 0.2, 1),
    na.ext_usda.a726_cmolc.kg = c(1, 0, 0.1, 0.1, 1),
    other.column = 1:5)
  vis <- cbind(key,
    scan_visnir.350_ref = c(0.1, 0.2, 0.3, NA, 0.5),
    scan_visnir.400_ref = c(0.3, 0.4, 0.5, NA, 0.7),
    scan_visnir.450_ref = c(0.5, 0.6, 0.7, NA, 0.9))
  w <- function(df, name) {
    con <- gzfile(file.path(dir, name), "w")
    utils::write.csv(df, con, row.names = FALSE)
    close(con)
  }
  w(site, "ossl_soilsite_L0_v1.2.csv.gz")
  w(lab, "ossl_soillab_L1_v1.2.csv.gz")
  w(vis, "ossl_visnir_L0_v1.2.csv.gz")
  paste0("file://", dir, "/")
}

.v12_get <- function(region, base_url, cache, ...) {
  withr::with_options(list(soilKey.ossl_endpoint = NULL),
    download_ossl_subset(region = region, base_url = base_url,
                         cache_dir = cache, wavelengths = c(350, 375, 400, 450),
                         verbose = FALSE, ...))
}

test_that("download_ossl_subset builds a library from the v1.2 files", {
  skip_on_cran()
  skip_if_not_installed("withr")
  base <- .v12_fake_ossl()
  cache <- tempfile("ossl_v12_cache_")
  lib <- .v12_get("global", base, cache)
  # d has no spectrum; b is under the JRC licence.
  expect_identical(rownames(lib$Xr), c("a", "c", "e"))
  expect_equal(lib$Yr$clay_pct, c(30, 60, 10))
  # base saturation = bases / CEC, capped at 100
  expect_equal(lib$Yr$bs_pct, c(50, 36, 100))
  expect_true(all(c("lat", "lon", "dataset", "site_id", "top_cm",
                    "bottom_cm") %in% names(lib$Yr)))
  expect_equal(lib$Yr$site_id[2], "BR 1")
  # interpolation onto the requested grid
  expect_equal(unname(lib$Xr[, "375"]), c(0.2, 0.4, 0.6))
  expect_identical(lib$metadata$ossl_version, "1.2")
  expect_true(file.exists(file.path(cache, "ossl_global.rds")))
  expect_true(file.exists(file.path(cache, "ossl_v1.2",
                                    "ossl_visnir_L0_v1.2.csv.gz")))
})

test_that("download_ossl_subset filters by region and licence", {
  skip_on_cran()
  skip_if_not_installed("withr")
  base <- .v12_fake_ossl()
  cache <- tempfile("ossl_v12_cache_")
  sa <- .v12_get("south_america", base, cache)
  expect_identical(rownames(sa$Xr), "c")
  expect_error(.v12_get("europe", base, cache), "no rows for region 'europe'")
  eu <- .v12_get("europe", base, cache, open_licence_only = FALSE)
  expect_identical(rownames(eu$Xr), "b")
  expect_true(file.exists(file.path(cache, "ossl_europe_all.rds")))
  # the downloaded files are reused: a dead base_url still works
  na <- .v12_get("north_america", "file:///soilKey_nonexistent_dir/", cache)
  expect_identical(rownames(na$Xr), "a")
})

test_that("download_ossl_subset reports an unreachable OSSL base_url", {
  skip_on_cran()
  skip_if_not_installed("withr")
  expect_error(.v12_get("global", "file:///soilKey_nonexistent_dir/",
                        tempfile("ossl_v12_cache_")),
               "Could not obtain the OSSL file")
})

test_that(".ossl_continent reads the continental boxes", {
  ct <- soilKey:::.ossl_continent(
    lat = c(-15, 40, 48, 0, 30, -25, NA),
    lon = c(-47, -100, 10, 20, 100, 135, 10))
  expect_identical(ct, c("south_america", "north_america", "europe",
                         "africa", "asia", "oceania", NA))
})

test_that("spectral predictions are clipped to physical limits", {
  out <- data.table::data.table(
    property = c("clay_pct", "clay_pct", "ph_h2o", "cec_cmol", "unknown"),
    value = c(-4.1, 104, 15, -2, -9),
    pi95_low = c(-10, 90, 13, -5, -9),
    pi95_high = c(3, 120, 16, 1, -9))
  got <- soilKey:::.clip_spectral_predictions(data.table::copy(out))
  expect_equal(got$value, c(0, 100, 14, 0, -9))
  expect_equal(got$pi95_low, c(0, 90, 13, 0, -9))
  expect_equal(got$pi95_high, c(3, 100, 14, 1, -9))
})
