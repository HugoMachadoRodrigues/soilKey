# Audit of the Canadian key: Organic, Cryosolic and Gleysolic soils (A20, A27,
# B9, C3, C7, C11, C12, C15, R18, R19, R20, R22, R23, R27).

.or <- function(d, top, bottom, oc = NA, ...) PedonRecord$new(
  site = list(id = "x", country = "CA", designation_system = "cssc"),
  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(
    designation = d, top_cm = top, bottom_cm = bottom, oc_pct = oc, ...))))
.od <- function(p) soilKey:::organic_soil_cssc(p)$passed

test_that("A20, R27: a mineral cover is every mineral horizon down to the peat", {
  skip_on_cran()
  expect_true(.od(.or(c("Ap", "Cg", "Om"), c(0, 10, 20), c(10, 20, 120), c(5, 3, 40))))
  expect_true(.od(.or(c("C", "Om", "C", "Om"), c(0, 10, 35, 40), c(10, 35, 40, 65), c(1, 40, 1, 40))))
  # an exact 40 cm of peat below it is enough
  expect_true(.od(.or(c("Ap", "Om"), c(0, 10), c(10, 50), c(5, 40))))
  expect_false(.od(.or(c("Ap", "Om"), c(0, 10), c(10, 45), c(5, 40))))
})

test_that("B9: a mineral layer at 40 cm is within 40 cm", {
  skip_on_cran()
  # 40 cm of organic, then mineral: option 2b reads more than 40 cm of 80
  p <- .or(c("Of", "C", "Of"), c(0, 40, 50), c(40, 50, 80), c(40, 1, 40))
  expect_true(.od(p))
})

test_that("R18: a mineral base that begins above 160 cm is terric", {
  skip_on_cran()
  t <- function(b, top2 = 100) soilKey:::terric_layer_cssc(.or(c("Om", "C"), c(0, top2), c(top2, b), c(40, 1)))$passed
  expect_true(t(110)); expect_true(t(130)); expect_true(t(170, 140))
  expect_false(t(200, 170))
  # 10 cm of mineral with peat below it is not
  expect_false(soilKey:::terric_layer_cssc(.or(c("Om", "C", "Om"), c(0, 60, 70), c(60, 70, 200), c(40, 1, 40)))$passed)
})

test_that("R19: loose litter over an O is left out of the tiers", {
  skip_on_cran()
  x <- soilKey:::.cssc_peat_column(.or(c("LFH", "Of", "Om"), c(0, 15, 60), c(15, 60, 160), c(40, 40, 40)))
  expect_equal(x$top0, 15)
  y <- soilKey:::.cssc_peat_column(.or(c("Of", "Om"), c(0, 60), c(60, 160), c(40, 40)))
  expect_equal(y$top0, 0)
})

test_that("R20: a peat column that ends at the frost table is open", {
  skip_on_cran()
  p <- .or(c("Of", "Ofz"), c(0, 30), c(30, 36), c(40, 40), permafrost_temp_C = c(NA, -1))
  expect_true(is.na(soilKey:::organic_cryosol_cssc(p)$passed))
  q <- .or(c("Of", "Ofz", "Cz"), c(0, 30, 36), c(30, 36, 90), c(40, 40, 1), permafrost_temp_C = c(NA, -1, -1))
  expect_false(soilKey:::organic_cryosol_cssc(q)$passed)
})

test_that("R22: a Bmy is not the Bm of the Brunisolic Cryosols", {
  skip_on_cran()
  b <- function(d) soilKey:::bm_horizon_cssc(.or(c("Ah", d, "C"), c(0, 5, 30), c(5, 30, 90)))$passed
  expect_true(b("Bm")); expect_false(b("Bmy"))
})

test_that("R23: the organic C of the qualifying Ah or Ap", {
  skip_on_cran()
  h <- function(d, b, oc) soilKey:::humic_gleysol_cssc(.or(d, c(0, b[1], b[2]), c(b[1], b[2], 90), oc))$passed
  expect_true(h(c("Ap", "Ah", "Bg"), c(18, 26), c(2, 1, .5)))
  expect_true(h(c("Ah", "Bg", "C"), c(12, 40), c(3, 1, .5)))
  # a row with no organic C is undecided
  expect_true(is.na(h(c("Ahk", "Ahk", "Bg"), c(6, 14), c(NA, 1.7, .5))))
})

test_that("C15: LH and LHF are F or H material", {
  skip_on_cran()
  f <- function(m) soilKey:::histic_folisol_cssc(.or(c(m, "Oh"), c(0, 45), c(45, 70), c(40, 40)))$passed
  expect_true(f("LH")); expect_true(f("LHF"))
})
