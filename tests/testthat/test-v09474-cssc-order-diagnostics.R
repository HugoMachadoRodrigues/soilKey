# Audit of the Canadian key: the diagnostics of the orders (R1, G3, R2, R3,
# R7 to R12, R38, A1, A2, A8).

.pd <- function(h, site = list()) PedonRecord$new(site = c(list(id = "x", country = "CA",
  designation_system = "cssc"), site), horizons = ensure_horizon_schema(data.table::as.data.table(h)))
.cs <- function(h, site = list()) classify_cssc3(.pd(h, site), on_missing = "silent")
.hz <- function(d, top, bottom, ...) data.frame(designation = d, top_cm = top, bottom_cm = bottom, ...)
.n <- function(f, p) getFromNamespace(f, "soilKey")(p)

test_that("R1: a matrix colour that fails leaves a strong g to decide", {
  skip_on_cran()
  h <- .hz(c("Ah", "Bg", "Cg"), c(0, 10, 40), c(10, 40, 90), munsell_hue_moist = "10YR",
           munsell_value_moist = c(3, 5, 5), munsell_chroma_moist = c(2, 4, 4), redoximorphic_features_pct = 0)
  expect_identical(.cs(h)$rsg_or_order, "Gleysolic")
  h$designation <- c("Ah", "Bgj", "Cgj")
  expect_false(identical(.cs(h)$rsg_or_order, "Gleysolic"))
})

test_that("G3: a refused strong suffix is its weak form", {
  skip_on_cran()
  # pedon X of p. 22: a Bt that misses the clay increase
  x <- .hz(c("Ah", "Ae", "Bt", "C"), c(0, 5, 15, 45), c(5, 15, 45, 90),
           clay_pct = c(20, 20, 21, 20), oc_pct = c(3, 1, .5, .2), ph_cacl2 = 5)
  expect_identical(.cs(x)$rsg_or_order, "Brunisolic")
  # a Bf refused by its chemistry
  f <- .hz(c("Ae", "Bf", "C"), c(0, 8, 35), c(8, 35, 90), clay_pct = 8, sand_pct = 60, oc_pct = c(1, .8, .2),
           fe_pyro_pct = c(.05, .1, .05), al_pyro_pct = c(.05, .1, .05), ph_cacl2 = 5,
           munsell_hue_moist = "7.5YR", munsell_value_moist = 4, munsell_chroma_moist = 5)
  expect_identical(.cs(f)$rsg_or_order, "Brunisolic")
  # a Bg too deep to make the soil Gleysolic
  g <- .hz(c("Ah", "C", "Bg"), c(0, 5, 60), c(5, 60, 90), clay_pct = 10)
  expect_true(.n("brunisolic_b_cssc", .pd(g))$passed)
  # a Bn refused by Ca/Na is an nj
  n <- .hz(c("Ah", "Bnt", "C"), c(0, 15, 50), c(15, 50, 90), ca_cmol = 30, na_cmol = 1)
  expect_true(.n("weak_solonetzic_b_cssc", .pd(n))$passed)
  # a plain B stays Regosolic, with a warning
  b <- .cs(.hz(c("Ah", "B", "C"), c(0, 5, 30), c(5, 30, 90), clay_pct = 10))
  expect_identical(b$rsg_or_order, "Regosolic")
  expect_true(any(grepl("none of the B horizons of", b$warnings)))
})

test_that("R2, R3, A8, R11: podzolic B colour, chemistry and sands", {
  skip_on_cran()
  base <- function(...) { h <- .hz(c("Ae", "Bf", "C"), c(0, 8, 35), c(8, 35, 90), munsell_hue_moist = "2.5Y",
                                   munsell_value_moist = 5, munsell_chroma_moist = 3, clay_pct = 8)
    a <- list(...); for (k in names(a)) h[[k]] <- a[[k]]; h }
  # the colour fails and the chemistry is unknown: the Bf stands
  expect_true(.n("podzolic_b_cssc", .pd(base()))$passed)
  # with the chemistry known, the colour rules it out
  expect_false(.n("podzolic_b_cssc", .pd(base(oc_pct = 2, fe_pyro_pct = .5, al_pyro_pct = .4, sand_pct = 60)))$passed)
  warm <- function(...) base(munsell_hue_moist = "7.5YR", munsell_value_moist = 4, munsell_chroma_moist = 5, ...)
  # an organic C that fails alone leaves the letter; pyrophosphate that fails decides
  expect_true(.n("podzolic_b_cssc", .pd(warm(oc_pct = .3)))$passed)
  expect_false(.n("podzolic_b_cssc", .pd(warm(fe_pyro_pct = .1, al_pyro_pct = .1)))$passed)
  # Al + Fe of 0.5 %: the limit depends on the sand
  chem <- list(oc_pct = 2, fe_pyro_pct = .3, al_pyro_pct = .2)
  pod <- function(...) .n("podzolic_b_cssc", .pd(do.call(warm, c(chem, list(...)))))$evidence$by_properties
  expect_true(pod(sand_pct = 90)); expect_false(pod(sand_pct = 60)); expect_true(is.na(pod()))
  expect_false(pod(clay_pct = 20))
  # the third choice of Ch 10: chroma above 3
  r <- .pd(warm(oc_pct = 4.9, fe_pyro_pct = .2, al_pyro_pct = .6, sand_pct = 60))
  expect_true(.n("podzolic_b_cssc", r)$evidence$by_properties)
})

test_that("R7: a thin Bhf and a Bhfj count for the Brunisolic order, a Bh does not", {
  skip_on_cran()
  b <- function(d, to) .n("brunisolic_b_cssc", .pd(.hz(c("Ae", d, "C"), c(0, 8, to), c(8, to, 90))))$passed
  expect_true(b("Bhf", 14)); expect_true(b("Bhfj", 20)); expect_false(b("Bh", 14))
})

test_that("R8: buried B horizons, and the truncated profile", {
  skip_on_cran()
  h <- .hz(c("Ah", "C", "Bmb", "C"), c(0, 8, 40, 60), c(8, 40, 60, 100), clay_pct = 10)
  expect_false(.n("brunisolic_b_cssc", .pd(h))$passed)
  t <- .hz(c("Ahb", "Bmb", "C"), c(0, 8, 40), c(8, 40, 100), clay_pct = 10)
  expect_true(.n("brunisolic_b_cssc", .pd(t))$passed)
  b <- .hz(c("Ah", "C", "Bgb"), c(0, 10, 40), c(10, 40, 60))
  expect_true(.n("no_thick_b_cssc", .pd(b))$passed)
})

test_that("R9: lamellae of a sandy soil", {
  skip_on_cran()
  lam <- function(sand, thick = 3) {
    d <- c("Ae", rep(c("Bt", "BC"), 4)); th <- c(40, rep(c(thick, 10), 4)); b <- cumsum(th)
    .n("bt_horizon_cssc", .pd(.hz(d, b - th, b, sand_pct = sand, clay_pct = c(3, rep(c(8, 3), 4)))))$passed
  }
  expect_true(lam(90)); expect_false(lam(90, 2)); expect_false(lam(50)); expect_true(is.na(lam(NA_real_)))
})

test_that("R10, R12: xj, Bgfj, carbonates in a duric horizon", {
  skip_on_cran()
  x <- soilKey:::.cssc_horizons(.pd(.hz(c("Ae", "Bx", "BCxj"), c(0, 10, 30), c(10, 30, 60))))
  expect_identical(soilKey:::.cssc_fragic_rows(x), c(FALSE, TRUE, FALSE))
  y <- soilKey:::.cssc_horizons(.pd(.hz(c("Ah", "Bgf", "Bgfj"), c(0, 10, 30), c(10, 30, 60))))
  expect_identical(soilKey:::.cssc_bgf_rows(y)[2:3], c(TRUE, FALSE))
  d <- function(l) .n("duric_cssc", .pd(.hz(c("Ah", "Bm", l), c(0, 10, 40), c(10, 40, 60))))$passed
  expect_true(d("BCc")); expect_false(d("BCck"))
})

test_that("R38: a strong g in a soil that is not Gleysolic is gleyed", {
  skip_on_cran()
  h <- .hz(c("Ah", "C", "Cg"), c(0, 5, 45), c(5, 45, 90), clay_pct = 10)
  x <- soilKey:::.cssc_horizons(.pd(h))
  expect_true(soilKey:::.cssc_mottles(x, c("faint", "distinct"), 0, 50)$passed)
  h$mottle_contrast <- c(NA, NA, "prominent"); x <- soilKey:::.cssc_horizons(.pd(h))
  expect_false(soilKey:::.cssc_mottles(x, c("faint", "distinct"), 0, 50)$passed)
})

test_that("A1, A2: the solonetzic B is decided horizon by horizon", {
  skip_on_cran()
  s <- function(h, site = list()) .n("solonetzic_b_cssc", .pd(h, site))$passed
  # a Bnt that fails Ca/Na is not saved by a Bm without data
  h <- .hz(c("Ah", "Bnt", "Bm", "C"), c(0, 10, 30, 50), c(10, 30, 50, 90), ca_cmol = c(NA, 20, NA, NA), na_cmol = c(NA, 1, NA, NA))
  expect_false(s(h))
  expect_true(s(.hz(c("Ah", "Bnt", "C"), c(0, 10, 30), c(10, 30, 90))))
  # an A or a C is not a B in another notation; a moist word says nothing
  u <- .hz(c("Ap", "Bw", "C"), c(0, 20, 50), c(20, 50, 90), ca_cmol = c(5, NA, NA), na_cmol = c(2, NA, NA),
           structure_type = c("prismatic", NA, NA), rupture_resistance = c("hard", NA, NA))
  expect_false(isTRUE(s(u, list(designation_system = "usda"))))
  m <- .hz(c("Ah", "Bnt", "C"), c(0, 10, 30), c(10, 30, 90), rupture_resistance = c(NA, "firm", NA))
  expect_true(s(m))
  # an undesignated B with no data stays open
  expect_true(is.na(s(.hz(c("Ah", NA, "C"), c(0, 10, 30), c(10, 30, 90)))))
})
