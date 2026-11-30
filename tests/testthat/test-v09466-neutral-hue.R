# v0.9.466: a neutral Munsell hue (N) has chroma 0, and a value written with
# the hue ("N2/", "N3,5") is the value of the horizon.

test_that("a neutral hue with no chroma gets chroma 0, and its value from the hue", {
  skip_on_cran()
  h <- ensure_horizon_schema(data.frame(
    munsell_hue_moist    = c("N", "N 2/", "N3,5/", "N21", "10YR", "N4"),
    munsell_value_moist  = c(2, NA, NA, NA, 4, 5),
    munsell_chroma_moist = c(NA, NA, NA, NA, NA, 1),
    munsell_hue_dry      = c("N7", NA, NA, NA, NA, NA)))
  expect_equal(h$munsell_chroma_moist, c(0, 0, 0, 0, NA, 1))
  # the value of the hue is read only where the value column is empty and
  # it lies between 0 and 10; a recorded value or chroma is kept
  expect_equal(h$munsell_value_moist, c(2, 2, 3.5, NA, 4, 5))
  expect_equal(h$munsell_chroma_dry[1], 0)
  expect_equal(h$munsell_value_dry[1], 7)
})

test_that("words that begin with N are not neutral hues", {
  skip_on_cran()
  h <- ensure_horizon_schema(data.frame(
    munsell_hue_moist = c("NA", "ND", "n/d"),
    munsell_chroma_moist = c(NA_real_, NA_real_, NA_real_)))
  expect_true(all(is.na(h$munsell_chroma_moist)))
})

test_that("a PedonRecord reads N 2/ as chroma 0 in the Neossolos Quartzarenicos Hidromorficos (item d1)", {
  skip_on_cran()
  p <- PedonRecord$new(
    site = list(id = "hueN", country = "BR",
                drainage_class = "imperfeitamente drenado"),
    horizons = data.frame(designation = c("A", "C"), top_cm = c(0, 20),
                          bottom_cm = c(20, 160),
                          munsell_hue_moist = c("N", "10YR"),
                          munsell_value_moist = c(2, 5),
                          munsell_chroma_moist = c(NA, 4),
                          clay_pct = c(4, 4), silt_pct = c(4, 4),
                          sand_pct = c(92, 92)))
  expect_equal(p$horizons$munsell_chroma_moist[1], 0)
  r <- soilKey:::carater_hidromorfico_rq(p)
  expect_true(r$passed)
  expect_equal(r$evidence$colour_layers, 1L)
})
