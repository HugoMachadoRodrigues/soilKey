# Audit of the Canadian key: notation (A10 to A12, A29, R16, R17).

.pn <- function(d, site, ...) PedonRecord$new(site = c(list(id = "x"), site),
  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(
    designation = d, top_cm = c(0, 15, 45, 80)[seq_along(d)],
    bottom_cm = c(15, 45, 80, 120)[seq_along(d)], ...))))
.cn <- function(d, site = list(country = "BR", designation_system = "fao2006"), ...)
  classify_cssc3(.pn(d, site, ...), on_missing = "silent")

test_that("A10: an FAO Roman numeral is a discontinuity, not ice", {
  f <- soilKey:::.cssc_fao_component
  expect_identical(f("IIC")$canadian, "IIC"); expect_identical(f("2C")$canadian, "IIC")
  expect_identical(f("IIIBt")$canadian, "IIIBt"); expect_identical(f("I")$canadian, "Wz")
  expect_identical(soilKey:::.cssc_other_case(c("IIC", "IIBT", "BHS")), c("IIC", "IIBt", "Bhs"))
  skip_on_cran()
  expect_false(identical(.cn(c("Ah", "Bw", "IIC"))$rsg_or_order, "Cryosolic"))
})

test_that("A11, A12: Bgs is Bgf, A/C is AC", {
  f <- soilKey:::.cssc_from_fao
  expect_identical(f("Bgs")$comps[[1]][[1]]$suffixes, "gf")
  expect_identical(f("Bs")$comps[[1]][[1]]$suffixes, "f")
  ac <- f("A/C")$comps[[1]]
  expect_length(ac, 1L); expect_identical(ac[[1]]$master, "AC")
  expect_length(f("A/B")$comps[[1]], 2L)
})

test_that("A29: parser corners", {
  p <- soilKey:::.parse_designation_cssc
  expect_length(p("Ae & Bt")[[1]], 2L); expect_length(p("A&B")[[1]], 2L)
  expect_identical(p("Ccca")[[1]][[1]]$suffixes, c("c", "ca"))
  expect_false("hf" %in% p("Ofh")[[1]][[1]]$suffixes)
  expect_identical(p("Bfh")[[1]][[1]]$suffixes, "hf")
})

test_that("R16: a bare A, B or O is a sign of another notation", {
  n <- function(d, site = list()) soilKey:::.cssc_notation(d, site)$ok
  expect_false(n(c("A", "Bm", "C"))); expect_false(n(c("Ah", "B2", "C")))
  expect_false(n(c("O", "Cg"), list(country = "CA")))
  expect_true(n(c("Ah", "Bm", "C"))); expect_true(n(c("Ah", "Ae & Bt", "C")))
  expect_true(n(c("Bt", "BC", "C"), list(country = "CA")))
})

test_that("R17: an undeclared foreign Bw is a Bm, and Bn a Bn", {
  skip_on_cran()
  site <- list(country = "BR")
  r <- .cn(c("A", "Bw", "C"), site, clay_pct = 20, ph_cacl2 = 5, oc_pct = c(2, .5, .2))
  expect_identical(r$rsg_or_order, "Brunisolic")
  x <- soilKey:::.cssc_horizons(.pn(c("A", "Bw", "C"), site))
  expect_identical(soilKey:::.cssc_bm_cm(x)$lo, 30)
  expect_true(soilKey:::solonetzic_b_cssc(.pn(c("A", "Btn", "C"), site))$passed)
  expect_false(soilKey:::solonetzic_b_cssc(.pn(c("A", "Bt", "C"), site))$passed %in% TRUE)
})
