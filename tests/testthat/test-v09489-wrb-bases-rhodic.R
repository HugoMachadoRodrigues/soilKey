# v0.9.489: a base not recorded is not a zero in the WRB base status, and a
# colour not recorded leaves Rhodic and Chromic undecided.

test_that("a missing base does not move the Ferralsol to the Al side", {
  f <- make_ferralsol_canonical()
  f$horizons$ca_cmol <- NA_real_
  f$horizons$al_sat_pct <- NA_real_
  f$horizons$ph_h2o <- NA_real_
  f$horizons$ph_kcl <- NA_real_
  st <- soilKey:::.wrb_acidity_fracs(f, 20, 100, factor = 1, material = "mineral")
  expect_equal(st$dystric, 0)
  name <- classify_wrb2022(f, on_missing = "silent")$name
  expect_false(grepl("Dystric", name))
})

test_that("the known bases still show the bases side", {
  f <- make_ferralsol_canonical()
  h <- f$horizons
  h$al_cmol <- 0.1
  h$na_cmol <- NA_real_
  f$horizons <- h
  st <- soilKey:::.wrb_acidity_fracs(f, 20, 100, factor = 1, material = "mineral")
  expect_gt(st$eutric, 0)
  expect_equal(st$dystric, 0)
})

test_that("Rhodic is undecided with a dry or moist value not recorded", {
  d <- make_ferralsol_canonical()
  d$horizons$munsell_value_dry[3] <- NA_real_
  r <- soilKey:::qual_rhodic(d)
  expect_true(is.na(r$passed))
  expect_true("munsell_value_dry" %in% r$missing)

  m <- make_ferralsol_canonical()
  m$horizons$munsell_value_moist[3] <- NA_real_
  r <- soilKey:::qual_rhodic(m)
  expect_true(is.na(r$passed))
  expect_true("munsell_value_moist" %in% r$missing)

  expect_true(isTRUE(soilKey:::qual_rhodic(make_ferralsol_canonical())$passed))
})

test_that("a recorded colour that is not red still fails Rhodic", {
  f <- make_ferralsol_canonical()
  f$horizons$munsell_hue_moist <- "10YR"
  f$horizons$munsell_value_dry[3] <- NA_real_
  expect_false(soilKey:::qual_rhodic(f)$passed)
})

test_that("Chromic is undecided while Rhodic is", {
  f <- make_ferralsol_canonical()
  f$horizons$munsell_value_dry <- NA_real_
  f$horizons$munsell_chroma_moist <- 6
  expect_true(is.na(soilKey:::qual_rhodic(f)$passed))
  ch <- soilKey:::qual_chromic(f)
  expect_true(is.na(ch$passed))
  expect_true("Rhodic" %in% ch$missing)
})
