# v0.9.498 (Hugo, 2026-12-08): the Al follows the Bt. When the data refute
# a written Bt (audit B14, 0.9.495), the eluvial horizon of the notation
# above it (Al, Ael) is read on the data as well, so the profile keys as on
# the data route. The fallback of p. 288 (no class formula of Tab. 51 fits)
# is never grade A: it is provisional, grade C at most.

.k498 <- function(p) suppressWarnings(classify_ka5(p, on_missing = "silent"))
.code498 <- function(r, level) { k <- which(r$levels$level == level); if (length(k)) r$levels$code[k[1L]] else NA_character_ }

test_that("a Bt refuted by the clay takes its Al along: the LL example keys as on the data route", {
  skip_on_cran()
  for (cl in c(15, 17, 19)) {
    p <- make_ka5_example("LL"); p$horizons$clay_pct[3] <- cl
    r <- .k498(p)
    pd <- make_ka5_example("LL", route = "data"); pd$horizons$clay_pct[3] <- cl
    rd <- .k498(pd)
    expect_identical(r$name, rd$name, info = cl)
    expect_identical(r$name, "Normregosol", info = cl)
    expect_false(identical(r$name, "Terrestrische B\u00f6den"), info = cl)
    expect_false(identical(r$evidence_grade, "A"), info = cl)
    fr <- r$trace$horizons
    expect_identical(fr$route[2:3], c("data", "data"), info = cl)
    expect_false(any(fr$code %in% "Al"), info = cl)
    expect_false(any(grepl("the notation's Al is kept", fr$evidence, fixed = TRUE)), info = cl)
    expect_true(any(grepl("the Al follows the Bt", r$warnings, fixed = TRUE)), info = cl)
    expect_true(any(grepl("refutes its clay difference", r$warnings, fixed = TRUE)), info = cl)
  }
})

test_that("the intact LL example is unchanged", {
  skip_on_cran()
  r <- .k498(make_ka5_example("LL"))
  expect_identical(r$name, "Normparabraunerde")
  expect_identical(r$evidence_grade, "A")
  expect_identical(r$trace$horizons$code[2:3], c("Al", "Bt"))
  expect_false(any(grepl("the Al follows the Bt", r$warnings, fixed = TRUE)))
})

test_that("a written Bt the data confirm keeps the Al above it", {
  skip_on_cran()
  # a Bt1 the clay confirms over a Bt2 it refutes: the run still has a Bt,
  # so the Al stays on the notation
  p <- make_ka5_example("LL")
  h <- p$horizons
  h <- h[c(1L, 2L, 3L, 3L, 4L), ]
  h$designation <- c("Ah", "Al", "Bt1", "Bt2", "C")
  h$top_cm <- c(0, 25, 45, 70, 90); h$bottom_cm <- c(25, 45, 70, 90, 130)
  h$clay_pct <- c(15, 15, 24, 15, 18)
  p$horizons <- h
  fr <- soilKey:::.ka5_identify(p)
  expect_identical(fr$code[2L], "Al")
  expect_true(is.na(fr$refuted[2L]))
  expect_false(is.na(fr$refuted[4L]))
  expect_identical(fr$route[2L], "both")
})

test_that("the fallback of p. 288 (no class formula fits) is provisional, grade C at most", {
  skip_on_cran()
  # the A6 profile of 0.9.495: an Al over an Sd, no class fits
  h <- data.frame(designation = c("Ah", "Al", "Sd", "C"), top_cm = c(0, 20, 50, 90), bottom_cm = c(20, 50, 90, 120),
                  clay_pct = 15, stringsAsFactors = FALSE)
  p2 <- PedonRecord$new(site = list(id = "ka5-498", country = "DE", designation_system = "ka5"),
                        horizons = ensure_horizon_schema(data.table::as.data.table(h)))
  r2 <- .k498(p2)
  expect_identical(r2$name, "Terrestrische B\u00f6den")
  expect_true("classes:none" %in% r2$provisional_because)
  expect_identical(r2$evidence_grade, "C")
  expect_true(any(grepl("No class formula of Tab. 51 fits", r2$warnings, fixed = TRUE)))
})
