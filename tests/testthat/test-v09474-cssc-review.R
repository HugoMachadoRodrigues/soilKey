# Review of the audit corrections of the Canadian key: depth gaps, the
# deepest horizon, undecided Ae, buried litter, bedrock, lamellae recorded
# twice, an unknown cover and Roman discontinuities in another notation.

.rv <- function(d, top, bottom, ..., site = list(designation_system = "cssc")) PedonRecord$new(
  site = c(list(id = "x", country = "CA"), site),
  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(
    designation = d, top_cm = top, bottom_cm = bottom, ...))))
.fn <- function(f, p) getFromNamespace(f, "soilKey")(p)

test_that("Ae horizons apart in depth are not added up", {
  skip_on_cran()
  p <- .rv(c("Ah", "Ae", "Ae", "Bnt"), c(0, 8, 12, 13), c(8, 9, 13, 40))
  expect_false(.fn("solodized_solonetz_cssc", p)$passed)
})

test_that("the deepest horizon is the one with the deepest top", {
  skip_on_cran()
  p <- .rv(c("Of", "Ofz", "Cz"), c(0, 30, 36), c(30, 36, NA), oc_pct = c(40, 40, 1),
           permafrost_temp_C = c(NA, -1, -1))
  expect_false(.fn("organic_cryosol_cssc", p)$passed)
})

test_that("an undesignated horizon that may be the Ae leaves the Solod open", {
  skip_on_cran()
  p <- .rv(c("Ah", NA, "AB", "Bnt"), c(0, 8, 14, 18), c(8, 14, 18, 40))
  expect_true(is.na(.fn("solod_cssc", p)$passed))
})

test_that("a buried F below the Bt does not rule out the mull", {
  skip_on_cran()
  p <- .rv(c("Ah", "Bt", "Fb"), c(0, 10, 40), c(10, 40, 50),
           site = list(designation_system = "cssc", mean_annual_soil_temp_C = 10))
  expect_true(.fn("gray_brown_luvisol_cssc", p)$passed)
})

test_that("bedrock does not make a Regosol cumulic", {
  skip_on_cran()
  p <- .rv(c("Ah", "C", "R"), c(0, 20, 60), c(20, 60, 80),
           munsell_value_moist = c(3, 5, NA), oc_pct = c(2, 0.5, NA))
  expect_false(.fn("cumulic_regosol_cssc", p)$passed)
})

test_that("a lamella recorded twice is counted once", {
  skip_on_cran()
  d <- c("Ae", "Bt", "BC", "Bt", "Bt", "BC", "Bt", "BC")
  p <- .rv(d, c(0, 40, 43, 53, 53, 56, 66, 69), c(40, 43, 53, 56, 56, 66, 69, 80),
           sand_pct = 90, clay_pct = c(3, 8, 3, 8, 8, 3, 8, 3))
  x <- soilKey:::.cssc_horizons(p)
  expect_null(soilKey:::.cssc_lamellae(x, d == "Bt"))
})

test_that("an unknown layer under a mineral surface may extend the cover", {
  skip_on_cran()
  p <- .rv(c("C", NA, "Om"), c(0, 10, 50), c(10, 50, 90), oc_pct = c(1, NA, 40))
  expect_true(is.na(.fn("organic_soil_cssc", p)$passed))
})

test_that("a IIC in another notation is not the parent material", {
  skip_on_cran()
  p <- .rv(c("Ah", "Bw", "C", "IIC"), c(0, 20, 40, 60), c(20, 40, 60, 100),
           munsell_value_moist = c(2, 4, 5, 2), site = list())
  ev <- .fn("chernozemic_a_cssc", p)$evidence
  expect_true(isTRUE(ev$darker_than_parent))
})
