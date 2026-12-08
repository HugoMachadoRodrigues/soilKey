# v0.9.493: the clay increase of the argic horizon (WRB 2022 Ch 3.1.3, p. 36)
# in three values. A clay not recorded in a layer, or in a mineral layer above
# that could be the coarser one, leaves it undecided instead of failed. Hard
# rock is never compared, organic layers above are no coarser layer, and the
# Calcisols, Gypsisols and Sodic gates look only at layers that could start
# where the argic or natric horizon would matter. Made-up profiles.

.v09493_lv <- function(clay = c(18, 15, 35, 33, 20),
                       designation = c("Ap", "E", "Bt1", "Bt2", "C")) {
  PedonRecord$new(
    site = list(id = "made-up", country = "CH", lat = 47.1, lon = 8.4),
    horizons = data.frame(
      designation = designation,
      top_cm = c(0, 18, 35, 60, 105), bottom_cm = c(18, 35, 60, 105, 150),
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "7.5YR", "10YR"),
      munsell_value_moist = c(3, 5, 4, 4, 5),
      munsell_chroma_moist = c(3, 3, 4, 4, 4),
      sand_pct = 45, silt_pct = 35, clay_pct = clay,
      oc_pct = c(1.4, 0.5, 0.4, 0.3, 0.1), ph_h2o = 6.5,
      cec_cmol = c(14, 9, 22, 20, 12), bs_pct = 80,
      clay_films_amount = "none", stringsAsFactors = FALSE))
}

test_that("argic: the clay of the Bt or of the E not recorded leaves it undecided", {
  skip_on_cran()
  expect_true(isTRUE(argic(.v09493_lv())$passed))
  bt <- argic(.v09493_lv(clay = c(18, 15, NA, NA, 20)))
  expect_true(is.na(bt$passed))
  expect_true("clay_pct" %in% bt$missing)
  # the E could be coarser than the Ap: the Bt is undecided
  e <- argic(.v09493_lv(clay = c(28, NA, 35, 33, 20)))
  expect_true(is.na(e$passed))
  tt <- key_trace_table(classify_wrb2022(.v09493_lv(clay = c(18, 15, NA, NA, 20)),
                                         on_missing = "silent"))
  expect_equal(as.character(tt$status[tt$code == "LV"]), "undecided")
  # every clay recorded and no increase: still failed
  expect_false(argic(.v09493_lv(clay = c(20, 20, 21, 21, 20)))$passed)
})

test_that("argic: hard rock is no argic horizon, organic layers above no coarser layer", {
  skip_on_cran()
  r <- .v09493_lv(clay = c(18, 18, 18, 18, 35), designation = c("A", "AB", "Bw1", "Bw2", "R"))
  expect_false(argic(r)$passed)
  o <- .v09493_lv(clay = c(NA, 15, 15, 16, 15), designation = c("Oa", "A", "Bw1", "Bw2", "C"))
  o$horizons$oc_pct[1] <- 30
  expect_false(argic(o)$passed)
})

test_that("Calcisols: an undecided argic horizon below the calcic one does not hold them", {
  skip_on_cran()
  p <- .v09493_lv(clay = c(20, 20, 21, 21, NA), designation = c("Ak", "Bk1", "Bk2", "Bk3", "Bk4"))
  p$horizons$caco3_pct <- c(25, 25, 22, 20, 15)
  p$horizons$secondary_carbonates_pct <- 10
  expect_true(is.na(argic(p)$passed))
  # the calcic horizon starts at the surface: no argic horizon can lie above it
  expect_true(isTRUE(calcic(p)$passed))
  expect_equal(min(p$horizons$top_cm[calcic(p)$layers]), 0)
  expect_true(isTRUE(calcisol(p)$passed))
})
