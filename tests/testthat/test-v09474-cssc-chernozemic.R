# Audit of the Canadian key: Chernozemic, Solonetzic and Regosolic soils
# (A17, A18, E1 to E6, E12, E13, R28 to R31, R33 to R35, R37, R39, R40).

.cz <- function(d, top, bottom, ..., site = list()) PedonRecord$new(
  site = c(list(id = "x", country = "CA", designation_system = "cssc"), site),
  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(
    designation = d, top_cm = top, bottom_cm = bottom, ...))))
.f <- function(f, p) getFromNamespace(f, "soilKey")(p)

test_that("R28, R29, R30: the chernozemic A without its parent, Ca or Mg, or part of the dry colour", {
  skip_on_cran()
  p <- make_cssc3_example("chernozemic")
  st <- function(q) .f("chernozemic_a_cssc", q)$evidence
  q <- p$clone(deep = TRUE); q$horizons$munsell_value_moist[3] <- NA_real_
  expect_true(is.na(st(q)$darker_than_parent))
  q <- p$clone(deep = TRUE); q$horizons$mg_cmol <- NA_real_
  expect_true(is.na(st(q)$base_saturation))
  q <- p$clone(deep = TRUE); q$horizons$k_cmol <- NA_real_
  expect_true(st(q)$base_saturation)
})

test_that("A17, A18: buried A and an Ae of unknown thickness", {
  skip_on_cran()
  b <- .cz(c("Ah", "Ahb", "C"), c(0, 8, 20), c(8, 20, 60), munsell_value_moist = 3)
  expect_identical(length(.f("chernozemic_a_cssc", b)$layers), 1L)
  a <- .cz(c("Ah", "Ae", "Bt"), c(0, 10, 18), c(10, 18, NA))
  a$horizons$bottom_cm[2] <- NA_real_
  expect_true(is.na(.f("chernozemic_ae_cssc", a)$passed))
})

test_that("R31: the upper part of Dark Gray", {
  skip_on_cran()
  dg <- function(v, chroma, e = "Ahe") {
    p <- make_cssc3_example("chernozemic")
    p$horizons$designation[1] <- e; p$horizons$munsell_value_dry[1] <- v
    p$horizons$munsell_chroma_dry[1] <- chroma
    c(brown = .f("brown_chernozem_cssc", p)$passed, dark_gray = .f("dark_gray_chernozem_cssc", p)$passed)
  }
  expect_identical(unname(dg(4.5, 1.5)), c(FALSE, TRUE))
  expect_identical(unname(dg(4.5, 2)), c(TRUE, FALSE))
})

test_that("R33, R34: the Calcareous Chernozem", {
  skip_on_cran()
  cb <- function(d, ...) .f("calcareous_b_cssc", .cz(d, seq(0, by = 20, length.out = length(d)),
                                                    seq(20, by = 20, length.out = length(d)), ...))$passed
  expect_true(cb(c("Ah", "Bmk", "Ck")))
  # a carbonate-free Bm of 5 cm above it makes it Orthic
  expect_false(cb(c("Ah", "Bm", "Bmk", "Ck")))
  # v0.9.495 (Hugo, 2026-12-08): a measured CaCO3 wins over the letter (until
  # then no k was no carbonate, whatever the CaCO3 said)
  expect_true(cb(c("Ah", "Bm", "Ck"), caco3_pct = c(0, 1, 10)))
  expect_false(cb(c("Ah", "Bmk", "Ck"), caco3_pct = c(0, 0, 10)))
})

test_that("R35: an ABe is eluvial for the Chernozems", {
  skip_on_cran()
  expect_true(.f("eluvial_horizon_cssc", .cz(c("Ah", "ABe", "Bm"), c(0, 10, 20), c(10, 20, 50)))$passed)
})

test_that("R37, E4 to E6: the Cumulic Regosols", {
  skip_on_cran()
  cu <- function(d, v, oc = NA, b = length(d)) .f("cumulic_regosol_cssc",
    .cz(d, seq(0, by = 20, length.out = b), seq(20, by = 20, length.out = b),
        munsell_value_moist = v, oc_pct = oc))$passed
  # a gradual change of colour is not cumulic; a darker layer below is
  expect_false(cu(c("Ah", "AC", "C", "C"), c(3, 4, 5, 6), c(3, 1, .5, .2)))
  expect_true(cu(c("Ah", "C", "C", "C"), c(3, 6, 4, 6), c(3, 1, .5, .2)))
  # an unrecorded colour or organic C is undecided
  expect_true(is.na(cu(c("Ah", "C", "C", "C"), c(3, NA, NA, NA))))
  # a buried A is enough; organic C over a gap
  expect_true(cu(c("Ah", "C", "Ahb", "C"), NA))
  expect_true(cu(c("Ah", "C", "C", "C"), c(3, 5, 5, 5), c(3, .2, NA, 1)))
})

test_that("E12, E13, R39: Solod and Solodized Solonetz", {
  skip_on_cran()
  ss <- function(d, t, b) .f("solodized_solonetz_cssc", .cz(d, t, b))$passed
  expect_true(ss(c("Ah", "Ae", "Bnt"), c(0, 8, 12), c(8, 12, 40)))
  # two thin Ae that do not touch
  expect_false(ss(c("Ah", "Ae", "AB", "Ae", "Bnt"), c(0, 8, 9, 12, 13), c(8, 9, 12, 13, 40)))
  # an undesignated horizon may be the Ae
  expect_true(is.na(ss(c("Ah", NA, "Bnt"), c(0, 8, 14), c(8, 14, 40))))
  so <- function(d, t, b) .f("solod_cssc", .cz(d, t, b))$passed
  expect_true(so(c("Ah", "Ae", "AB", "Bnt"), c(0, 8, 12, 18), c(8, 12, 18, 40)))
  expect_false(so(c("AB", "Ae", "Bnt"), c(0, 8, 14), c(8, 14, 40)))
})

test_that("R40: pH in CaCl2 rules out the alkaline A", {
  skip_on_cran()
  al <- function(...) .f("alkaline_a_cssc", .cz(c("Ah", "Bnt"), c(0, 10), c(10, 40), ...))$passed
  expect_false(al(ph_cacl2 = 7)); expect_true(is.na(al(ph_cacl2 = 8)))
  expect_true(al(ph_h2o = 9))
})

test_that("a Chernozem read on the surface horizon alone is grade C", {
  skip_on_cran()
  p <- make_cssc3_example("chernozemic")
  p$horizons <- data.table::rbindlist(list(p$horizons[1, ], p$horizons[1, ], p$horizons[2:3, ]), fill = TRUE)
  p$horizons$top_cm <- c(0, 9, 18, 40); p$horizons$bottom_cm <- c(9, 18, 40, 90)
  p$horizons$munsell_value_dry[2] <- NA_real_
  expect_true(.f(".cssc_chernozemic_colour", p)$partial)
})

test_that("npdb: calcite and dolomite, and the scenario on wet soils", {
  skip_on_cran()
  x <- soilKey:::.npdb_e_rows(.cz(c("Ah", "Ae", "Ahe", "Bm"), c(0, 10, 15, 20), c(10, 15, 20, 40)))
  expect_identical(x, c(2L, 3L))
})
