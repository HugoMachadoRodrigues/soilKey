# Audit of the Canadian key: Podzolic, Luvisolic and Brunisolic great groups
# (R4, R5, R41, R42, D4, D5, D17).

.br <- function(d, top, bottom, ph = NA, ...) PedonRecord$new(
  site = list(id = "x", country = "CA", designation_system = "cssc"),
  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(
    designation = d, top_cm = top, bottom_cm = bottom, ph_cacl2 = ph, ...))))
.gg <- function(p) { r <- classify_cssc3(p, on_missing = "silent")
  v <- r$levels$name[r$levels$level == "great_groups"]; if (length(v)) v else NA_character_ }

test_that("R4: the Melanic and Sombric Ap needs no colour, R42: Ap and Ah add", {
  skip_on_cran()
  p <- function(des, b, value, ph) .br(c(des, "Bm", "C"), c(0, b, 50), c(b, 50, 100), ph,
                                      munsell_value_moist = value, clay_pct = 14)
  expect_identical(.gg(p("Ap", 15, 5, 6)), "Melanic Brunisol")
  expect_identical(.gg(p("Ap", 15, NA, 5)), "Sombric Brunisol")
  expect_identical(.gg(p("Ap", 8, 3, 6)), "Eutric Brunisol")
  two <- .br(c("Ap", "Ah", "Bm", "C"), c(0, 7, 13, 50), c(7, 13, 50, 100), 6, clay_pct = 14)
  expect_identical(.gg(two), "Melanic Brunisol")
})

test_that("R5: k, ca or CaCO3 is a high pH where none is recorded", {
  skip_on_cran()
  h <- function(d, ...) .gg(.br(c("Ah", d, "C"), c(0, 5, 40), c(5, 40, 100), clay_pct = 14, ...))
  expect_identical(h("Bmk"), "Eutric Brunisol")
  expect_true(is.na(h("Bm")))
  expect_identical(h("Bm", caco3_pct = c(NA, 2, 5)), "Eutric Brunisol")
  expect_identical(.gg(.br(c("Ah", "Bmk", "C"), c(0, 5, 40), c(5, 40, 100), c(NA, 5, 5), clay_pct = 14)),
                   "Dystric Brunisol")
})

test_that("D4, D5: the pH window keeps the deepest horizon and leaves rock out", {
  skip_on_cran()
  expect_identical(.gg(.br(c("Ah", "Bm", "Ck"), c(0, 12, 30), c(12, 30, NA), c(5, 5, 7.5), clay_pct = 14)),
                   "Melanic Brunisol")
  expect_identical(.gg(.br(c("Ah", "Bm", "R"), c(0, 15, 25), c(15, 25, 60), c(4.8, 4.8, NA), clay_pct = c(14, 14, NA))),
                   "Sombric Brunisol")
})

test_that("R41: a distinct F or H layer is not over a mull", {
  skip_on_cran()
  g <- function(top) soilKey:::gray_brown_luvisol_cssc(PedonRecord$new(
    site = list(id = "x", country = "CA", designation_system = "cssc", mean_annual_soil_temp_C = 10),
    horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(
      designation = c(top, "Ah", "Bt"), top_cm = c(0, 4, 14), bottom_cm = c(4, 14, 50))))))$passed
  expect_false(g("F")); expect_false(g("H")); expect_true(g("LFH")); expect_true(g("LF"))
})

test_that("D17: mottle_contrast none is no mottles", {
  x <- soilKey:::.cssc_horizons(.br(c("Ah", "Cgj"), c(0, 10), c(10, 60), mottle_contrast = c(NA, "none")))
  expect_false(soilKey:::.cssc_mottles(x, c("faint", "distinct"), 0, 50)$passed)
})
