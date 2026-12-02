# Audit of the Canadian key, G1 and G2: undecided tests, grade, candidates.

.cs <- function(h, site = list()) {
  classify_cssc3(PedonRecord$new(site = c(list(id = "x", country = "CA"), site),
                                 horizons = ensure_horizon_schema(data.table::as.data.table(h))),
                 on_missing = "silent")
}
.lv <- function(r, l) { v <- r$levels$name[r$levels$level == l]; if (length(v)) v else NA_character_ }
.amb <- function(r, l) vapply(Filter(function(a) identical(a$level, l), r$ambiguities),
                              function(a) a$rsg_code, "")
# an A of `a` cm over a Bm; the pH in CaCl2 of the B
.bru <- function(a = 5, ph = 5, des = "Ah", value = 3) .cs(data.frame(
  designation = c(des, "Bm", "C"), top_cm = c(0, a, 40), bottom_cm = c(a, 40, 100),
  munsell_hue_moist = "10YR", munsell_value_moist = c(value, 4, 5),
  munsell_chroma_moist = c(3, 4, 3), clay_pct = 14, oc_pct = c(3, 0.8, 0.3),
  ph_cacl2 = c(ph, ph, ph)))

test_that("the Brunisolic great groups are each tested by their own words", {
  skip_on_cran()
  expect_identical(.lv(.bru(12, 6), "great_groups"), "Melanic Brunisol")
  expect_identical(.lv(.bru(5, 6), "great_groups"), "Eutric Brunisol")
  expect_identical(.lv(.bru(12, 5), "great_groups"), "Sombric Brunisol")
  expect_identical(.lv(.bru(5, 5), "great_groups"), "Dystric Brunisol")
})

test_that("without pH the name stops at the order, with its two candidates", {
  skip_on_cran()
  thin <- .bru(5, NA_real_)
  expect_identical(thin$name, "Brunisolic")
  expect_identical(.amb(thin, "great_groups"), c("IB", "ID"))
  thick <- .bru(12, NA_real_)
  expect_identical(.amb(thick, "great_groups"), c("IA", "IC"))
  expect_true("ph_cacl2" %in% thin$missing_data)
  expect_true(any(grepl("Great group undecided: no class passed and Eutric Brunisol \\(IB\\), Dystric Brunisol \\(ID\\)",
                        thin$warnings)))
  expect_false(any(grepl("^Provisional", thin$warnings)))
})

test_that("an A whose thickness is open leaves Melanic and Eutric as candidates", {
  skip_on_cran()
  # the Ap needs no colour (v0.9.474); its bottom is not recorded
  h <- data.frame(designation = c("Ap", "Bm", "C"), top_cm = c(0, NA, 60),
                  bottom_cm = c(NA, 60, 100), munsell_hue_moist = "10YR",
                  munsell_value_moist = c(3, 4, 5), munsell_chroma_moist = c(3, 4, 3),
                  clay_pct = 14, oc_pct = c(3, 0.8, 0.3), ph_cacl2 = 6)
  x <- soilKey:::.cssc_horizons(PedonRecord$new(site = list(id = "x", country = "CA"),
         horizons = ensure_horizon_schema(data.table::as.data.table(h))))
  expect_true(is.na(soilKey:::.cssc_thick_dark_a(x)) || isTRUE(soilKey:::.cssc_thick_dark_a(x)))
  expect_false("munsell_value_moist" %in% .bru(5, NA_real_)$missing_data)
  expect_identical(.lv(.bru(15, 6, des = "Ap", value = NA_real_), "great_groups"), "Melanic Brunisol")
})

test_that("the Humic Vertisol is undecided when the Vertisol is", {
  skip_on_cran()
  p <- make_cssc3_example("vertisolic")
  expect_identical(.lv(classify_cssc3(p, on_missing = "silent"), "great_groups"), "Vertisol")
  q <- p$clone(deep = TRUE); q$horizons$munsell_value_dry <- NA_real_
  r <- classify_cssc3(q, on_missing = "silent")
  expect_identical(r$name, "Vertisolic")
  expect_identical(.amb(r, "great_groups"), c("CA", "CB"))
  q$horizons$munsell_value_dry <- 3
  expect_identical(.lv(classify_cssc3(q, on_missing = "silent"), "great_groups"), "Humic Vertisol")
})

test_that("the Static Cryosol is mineral, not cryoturbated, with permafrost in 1 m", {
  skip_on_cran()
  mk <- function(d, oc) .cs(data.frame(designation = d, top_cm = c(0, 20, 50),
    bottom_cm = c(20, 50, 120), oc_pct = oc, ph_cacl2 = c(5, 5, 5),
    permafrost_temp_C = c(NA, -1, -1)))
  expect_identical(.lv(mk(c("Ah", "Cz", "Cz"), c(3, 1, 1)), "great_groups"), "Static Cryosol")
  # an upper layer that may be organic could make it an Organic Cryosol
  r <- mk(c(NA, NA, "Cz"), c(NA, NA, 0.5))
  expect_identical(r$rsg_or_order, "Cryosolic")
  expect_false("Static Cryosol" %in% r$levels$name)
})

test_that("a Cryosol with a B is never a Regosolic Cryosol", {
  skip_on_cran()
  mk <- function(d, ph) .cs(data.frame(designation = d, top_cm = c(0, 5, 35),
    bottom_cm = c(5, 35, 100), oc_pct = c(3, 1, 0.5), clay_pct = 18, ph_h2o = ph,
    permafrost_temp_C = c(NA, NA, -1.5)))
  r <- mk(c("Ahy", "Bmy", "Cz"), 6)
  expect_identical(r$name, "Turbic Cryosol")
  # a Bmy is a B but not the Bm of the Brunisolic subgroups (v0.9.474)
  expect_setequal(.amb(r, "subgroups"), c("ABG", "ABH"))
  expect_identical(mk(c("Ahy", "Cy", "Cz"), 6)$name, "Regosolic Turbic Cryosol")
})

test_that("a name past an undecided test is grade C, with the test in $ambiguities", {
  skip_on_cran()
  # a chernozemic profile with no soil climate: the order key is undecided at G
  p <- make_cssc3_example("chernozemic")
  p$site$mean_annual_soil_temp_C <- NULL; p$site$soil_moisture_subclass <- NULL
  r <- classify_cssc3(p, on_missing = "silent")
  expect_identical(r$evidence_grade, "C")
  expect_true("G" %in% .amb(r, "orders"))
  expect_true(any(grepl("inferred by elimination", r$warnings)))
  # the book's "other soils" keep the name (G2), at grade C
  g <- make_cssc3_example("gleysolic"); g$horizons$oc_pct <- NA_real_
  r <- classify_cssc3(g, on_missing = "silent")
  expect_identical(.lv(r, "great_groups"), "Gleysol")
  expect_identical(r$evidence_grade, "C")
  expect_true("EB" %in% .amb(r, "great_groups"))
})

test_that("the ten examples are firm, grade A, with no ambiguities", {
  skip_on_cran()
  for (o in c("cryosolic", "organic", "vertisolic", "podzolic", "gleysolic",
              "solonetzic", "chernozemic", "luvisolic", "brunisolic", "regosolic")) {
    r <- classify_cssc3(make_cssc3_example(o), on_missing = "silent")
    expect_identical(r$evidence_grade, "A", info = o)
    expect_length(r$ambiguities, 0L)
    expect_true(all(r$missing_data %in% "permafrost_temp_C"), info = o)
  }
})

test_that("records of designations only, and of organic layers only, say so", {
  skip_on_cran()
  r <- .cs(data.frame(designation = c("Ae", "Bf", "C"), top_cm = c(0, 8, 40),
                      bottom_cm = c(8, 40, 100)))
  expect_true(is.na(r$evidence_grade))
  expect_true(any(grepl("rests on the surveyor's designations", r$warnings)))
  expect_false(any(grepl("with nothing in it verified", r$warnings)))
  o <- .cs(data.frame(designation = "LFH", top_cm = 0, bottom_cm = 12, oc_pct = 35))
  expect_identical(o$rsg_or_order, "Regosolic")
  expect_true(any(grepl("No mineral horizon is recorded", o$warnings)))
})

test_that("on_missing reads the attributes of the undecided tests", {
  skip_on_cran()
  p <- make_cssc3_example("brunisolic"); p$horizons$ph_cacl2 <- NA_real_
  expect_error(classify_cssc3(p, on_missing = "error"), "undecided tests")
  expect_true(any(grepl("see \\$missing_data", classify_cssc3(p)$warnings)))
})
