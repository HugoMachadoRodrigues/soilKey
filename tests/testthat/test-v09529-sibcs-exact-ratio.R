# v0.9.529 (Hugo, 2026-12-31): the B/A textural ratio of the SiBCS exactly on
# a printed limit, and the texture of two more example profiles.

# An A (or E) over a Bt with the clays given.
.v529_h <- function(a, b, bound = "abrupt", up = "A") {
  soilKey:::ensure_horizon_schema(data.table::data.table(
    designation = c(up, "Bt", "C"),
    top_cm = c(0, 20, 90), bottom_cm = c(20, 90, 130),
    clay_pct = c(a, b, a), boundary_distinctness = c(bound, "gradual", NA)))
}

test_that("SiBCS: 30.6 % over 18 % is a ratio of 1.7, not over it", {
  rt <- soilKey:::test_ratio_textural_sibcs
  expect_gt(30.6 / 18, 1.7)
  expect_false(rt(.v529_h(18, 30.6))$passed)
  expect_true(rt(.v529_h(18, 30.7))$passed)
  expect_false(rt(.v529_h(18, 30.5))$passed)
})

test_that("SiBCS: no pair of clays exactly on 1.5, 1.7 or 1.8 is read as over it", {
  rt <- soilKey:::test_ratio_textural_sibcs
  misread <- 0L
  for (l in c(1.5, 1.7, 1.8)) {
    a <- switch(as.character(l), "1.5" = 401:600, "1.7" = 150:400, "1.8" = 50:149)
    b <- a * l
    k <- which(abs(b - round(b)) < 1e-9)
    a <- a[k] / 10
    b <- round(b[k]) / 10
    bad <- b / a > l
    misread <- misread + sum(bad)
    for (i in unique(c(utils::head(which(bad), 6), utils::head(which(!bad), 2)))) {
      r <- rt(.v529_h(a[i], b[i]))
      expect_identical(r$details$threshold, l)
      expect_false(r$passed, info = paste(b[i], "/", a[i]))
      expect_true(rt(.v529_h(a[i], b[i] + 0.1))$passed)
    }
  }
  expect_gt(misread, 0L)
})

test_that("SiBCS: the mean clay of the A picks its limit on 15 % and 40 %", {
  h <- function(a) soilKey:::ensure_horizon_schema(data.table::data.table(
    designation = c("A1", "A2", "A3", "Bt"), top_cm = c(0, 5, 10, 20),
    bottom_cm = c(5, 10, 20, 90), clay_pct = c(a, 60)))
  thr <- function(a) soilKey:::test_ratio_textural_sibcs(h(a))$details$threshold
  low <- c(14.7, 15.1, 15.2)
  high <- c(39.9, 40.0, 40.1)
  expect_identical(thr(low), 1.7)
  expect_identical(thr(high), 1.7)
  expect_identical(thr(c(14.7, 15.1, 15.1)), 1.8)
  expect_identical(thr(c(40, 40, 40.1)), 1.5)
})

test_that("SiBCS: the abrupt change and the transition of the B planico keep their limits", {
  ab <- function(a, b) soilKey:::.mudanca_abrupta_a_b(.v529_h(a, b, up = "E"))
  # 20 points more in the B, whatever the stored decimals say
  a <- 200:600 / 10
  b <- round(a * 10 + 200) / 10
  under <- which(b - a < 20)
  expect_gt(length(under), 0L)
  for (i in utils::head(under, 5)) expect_true(ab(a[i], b[i])$passed, info = a[i])
  expect_false(ab(25.3, 45.2)$passed)
  expect_true(ab(10, 20)$passed)
  expect_false(ab(10, 19.9)$passed)
  # the ratio of item (h) beside an abrupt transition
  on <- ab(18, 30.6)
  expect_equal(on$ratio, on$ratio_limit)
  prof <- function(b) PedonRecord$new(
    site = list(id = "v529", country = "BR"),
    horizons = soilKey:::ensure_horizon_schema(data.table::data.table(
      designation = c("A", "E", "Btg", "C"), top_cm = c(0, 15, 40, 90),
      bottom_cm = c(15, 40, 90, 130), clay_pct = c(18, 18, b, 20),
      silt_pct = 30, sand_pct = NA_real_,
      munsell_hue_moist = "10YR", munsell_value_moist = c(3, 6, 5, 6),
      munsell_chroma_moist = c(2, 2, 1, 2), structure_type = c("granular",
      "massive", "columnar", "massive"), structure_size = "medium",
      structure_grade = "strong",
      boundary_distinctness = c("clear", "abrupt", "gradual", NA))))
  expect_false(isTRUE(B_planico(prof(30.6))$passed))
  expect_true(isTRUE(B_planico(prof(30.7))$passed))
})

test_that("SiBCS: a B nitico may have a ratio equal to 1.5", {
  a <- 401:600
  b <- a * 1.5
  k <- which(abs(b - round(b)) < 1e-9)
  a <- a[k] / 10
  b <- round(b[k]) / 10
  bad <- which(b / a > 1.5)
  expect_gt(length(bad), 0L)
  p <- make_nitossolo_canonical()
  dm <- substr(p$horizons$designation, 1, 1)
  ok <- function(a, b) {
    q <- p$clone(deep = TRUE)
    q$horizons$clay_pct[dm == "A"] <- a
    q$horizons$clay_pct[dm == "B"] <- b
    B_nitico(q)$passed
  }
  expect_true(ok(a[bad[1]], b[bad[1]]))
  expect_false(isTRUE(ok(a[bad[1]], b[bad[1]] + 0.1)))
})

test_that("the texture of the KA5 and KTN examples adds up to 100 %", {
  adds <- function(p) {
    s <- with(p$horizons, clay_pct + silt_pct + sand_pct)
    all(abs(s[!is.na(s)] - 100) < 1e-9)
  }
  expect_true(adds(make_ka5_example("MO")))
  expect_true(adds(make_ka5_example("MO", near_miss = TRUE)))
  expect_identical(unique(make_ka5_example("MR")$horizons$sand_pct), 20)
  ktn <- eval(formals(make_id_ktn2014_example)[[1]])
  for (k in ktn) expect_true(adds(make_id_ktn2014_example(k)), info = k)
  expect_identical(make_id_ktn2014_example("andosol")$horizons$sand_pct, c(40, 41, 45))
})
