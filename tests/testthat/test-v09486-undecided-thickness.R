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
