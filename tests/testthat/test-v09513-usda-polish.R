# v0.9.513 (Hugo, 2026-12-14, item 12): USDA on the Polish examples.

test_that("free carbonates in the 25-75 cm band read as base saturation for Eutrudepts", {
  p <- make_sgp6_example("czarnoziemne")
  r <- eutric_inceptisol_usda(p)
  expect_true(isTRUE(r$passed))
  expect_match(r$evidence$inference, "free carbonates")
  u <- classify_usda(p, on_missing = "silent")
  expect_match(u$name, "Eutrudepts$")
  expect_false(grepl("Dystr", u$name))
  expect_true(any(grepl("read as 100 % from free carbonates", u$warnings, fixed = TRUE)))
  expect_equal(u$evidence_grade, "C")
})

test_that("a measured base saturation is not overridden by the carbonate reading", {
  p <- make_sgp6_example("czarnoziemne")
  p$horizons$bs_pct <- c(70, 70, 70, 70)
  r <- eutric_inceptisol_usda(p)
  expect_true(isTRUE(r$passed))
  expect_null(r$evidence$inference)
})

test_that("no carbonates and no base saturation stay undecided", {
  p <- make_sgp6_example("czarnoziemne")
  p$horizons$caco3_pct <- 0
  expect_true(is.na(eutric_inceptisol_usda(p)$passed))
})

test_that("the Polish rusty Bv is not plinthite", {
  p <- make_sgp6_example("rdzawe")
  expect_false(soilKey:::.usda_v_is_plinthite(p))
  expect_false(isTRUE(sg_incept_plinthite_usda(p, min_pct = 5, max_cm = 100)$passed))
  u <- classify_usda(p, on_missing = "silent")
  expect_false(grepl("Plinthic", u$name))
})

test_that("the suffix v keeps its plinthite meaning in FAO and USDA notations", {
  p <- make_sgp6_example("rdzawe")
  p$site$designation_system <- "usda"
  expect_true(soilKey:::.usda_v_is_plinthite(p))
  expect_true(isTRUE(sg_incept_plinthite_usda(p, min_pct = 5, max_cm = 100)$passed))
  p$site$designation_system <- NULL
  expect_true(soilKey:::.usda_v_is_plinthite(p))
  p$site$designation_system <- "ka5"
  expect_false(soilKey:::.usda_v_is_plinthite(p))
  p$site$designation_system <- "some local notation"
  expect_true(is.na(soilKey:::.usda_v_is_plinthite(p)))
  expect_true(is.na(sg_incept_plinthite_usda(p, min_pct = 5, max_cm = 100)$passed))
})
