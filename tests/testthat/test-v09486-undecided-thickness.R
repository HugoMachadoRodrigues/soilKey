# v0.9.486: a horizon whose minimum thickness can be reached only with layers
# left undecided for want of data is undecided, not absent.

test_that("ferralic: no CEC in the subsoil leaves the horizon undecided", {
  p <- make_ferralsol_canonical()
  sub <- which(p$horizons$designation %in% c("BA", "Bw1", "Bw2"))
  p$horizons$cec_cmol[sub] <- NA
  f <- ferralic(p)
  expect_true(is.na(f$passed))
  expect_true("cec_cmol" %in% f$missing)
})

test_that("ferralic: the decided layers alone still decide", {
  p <- make_ferralsol_canonical()
  expect_true(isTRUE(ferralic(p)$passed))
  p$horizons$cec_cmol[nrow(p$horizons)] <- NA   # Bw2 only; BA + Bw1 reach 30 cm
  expect_true(isTRUE(ferralic(p)$passed))
})

test_that("WRB key: Ferralsols undecided, not failed, without the subsoil CEC", {
  p <- make_ferralsol_canonical()
  sub <- which(p$horizons$designation %in% c("BA", "Bw1", "Bw2"))
  p$horizons$cec_cmol[sub] <- NA
  tt <- key_trace_table(classify_wrb2022(p, on_missing = "silent"))
  expect_equal(tt$status[tt$code == "FR"], "undecided")
})

test_that("FAO 1974: no CEC in the subsoil no longer gives a Regosol", {
  p <- make_ferralsol_canonical()
  sub <- which(p$horizons$designation %in% c("BA", "Bw1", "Bw2"))
  p$horizons$cec_cmol[sub] <- NA
  r <- classify_fao1974(p, on_missing = "silent")
  expect_false(identical(r$name, "Dystric Regosols"))
  expect_equal(r$evidence_grade, "C")
})

test_that(".test_minimum_thickness_3v: TRUE, NA and FALSE", {
  h <- data.table::data.table(top_cm = c(0, 20, 40, 70), bottom_cm = c(20, 40, 70, 100))
  th <- soilKey:::.test_minimum_thickness_3v
  expect_true(isTRUE(th(h, 30, strict = 2:3, possible = 2:3)$passed))
  r <- th(h, 30, strict = 2, possible = 2:3, missing = "cec_cmol")
  expect_true(is.na(r$passed)); expect_equal(r$undecided, 3L); expect_true("cec_cmol" %in% r$missing)
  expect_false(th(h, 50, strict = 2, possible = 2)$passed)
})

test_that("aggregate_subtests: a layer undecided in one subtest is a possible one", {
  agg <- soilKey:::aggregate_subtests
  a <- list(passed = TRUE, layers = 1L, missing = character(0))
  b <- list(passed = TRUE, layers = 2L, missing = "oc_pct", undecided = 1L)
  expect_true(is.na(agg(list(a = a, b = b))$passed))
  b$undecided <- integer(0)
  expect_false(agg(list(a = a, b = b))$passed)
})

test_that("gypsic: no gypsum in the By layers is undecided; low gypsum decides", {
  p <- make_gypsisol_canonical()
  by <- which(p$horizons$caso4_pct >= 5)
  q <- p; q$horizons$caso4_pct[by] <- NA
  r <- gypsic(q)
  expect_true(is.na(r$passed)); expect_true("caso4_pct" %in% r$missing)
  q$horizons$caso4_pct[by] <- 1
  expect_false(gypsic(q)$passed)
})

test_that("SiBCS B latossolico: no CEC in the B layers is undecided", {
  p <- make_latossolo_canonical()
  b <- grepl("^B", p$horizons$designation)
  p$horizons$cec_cmol[b] <- NA
  r <- B_latossolico(p)
  expect_true(is.na(r$passed)); expect_true("cec_cmol" %in% r$missing)
})

test_that("USDA calcic: no CaCO3 in the calcic layers is undecided", {
  p <- make_calcisol_canonical()
  p$horizons$caco3_pct[which(p$horizons$caco3_pct >= 15)] <- NA
  r <- soilKey:::.calcic_impl(p)
  expect_true(is.na(r$passed)); expect_true("caco3_pct" %in% r$missing)
})

test_that("hard rock with no CaCO3 recorded does not make the calcic undecided", {
  h <- data.frame(top_cm = c(0, 25, 35), bottom_cm = c(25, 35, 60),
                  designation = c("A", "Ck", "R"), caco3_pct = c(10, 60, NA),
                  clay_pct = c(30, 20, NA), sand_pct = c(30, 30, NA),
                  silt_pct = c(40, 50, NA))
  p <- PedonRecord$new(site = list(id = "rock"), horizons = h)
  expect_false(soilKey:::.calcic_impl(p)$passed)
})
