# v0.9.496 (Hugo, 2026-12-08, za-apedal; text of 1991 not on disk): a red
# hue with a moist chroma of 1 or 2 (not grey) leaves the red apedal B and
# its alternatives undecided, its colour listed as the open reading.

.bv <- function(value = 3, chroma = 6, hue = "2.5YR") {
  p <- make_za1991_example("bainsvlei")
  j <- which(p$horizons$munsell_hue_moist %in% "2.5YR")[1]
  p$horizons$munsell_hue_moist[j] <- hue
  p$horizons$munsell_value_moist[j] <- value
  p$horizons$munsell_chroma_moist[j] <- chroma
  list(p = p, j = j)
}
.red <- function(b) {
  x <- soilKey:::.za_view(b$p)$x
  soilKey:::.za_red(x, b$j)
}

test_that("the threshold and the reading are recorded", {
  th <- yaml::read_yaml(system.file("rules", "za1991", "thresholds.yaml", package = "soilKey"))
  e <- th$thresholds$red_open_chroma %||% th$red_open_chroma
  expect_false(is.null(e))
  expect_identical(as.numeric(e$value), 2)
  expect_match(e$decision, "Hugo, 2026-12-08, text of 1991 not on disk", fixed = TRUE)
  rd <- yaml::read_yaml(system.file("rules", "za1991", "readings.yaml", package = "soilKey"))$readings
  txt <- vapply(rd, function(r) r$reading, "")
  expect_true(any(grepl("Hugo, 2026-12-08, text of 1991 not on disk", txt, fixed = TRUE)))
})

test_that("red: chroma above 2 passes, 1 or 2 undecided, grey fails, chroma missing undecided", {
  expect_true(.red(.bv(3, 6))$passed)
  expect_true(.red(.bv(3, 3))$passed)
  r2 <- .red(.bv(3, 2))
  expect_true(is.na(r2$passed))
  expect_true("open_reading:red_chroma" %in% r2$tag)
  expect_true(any(grepl("2.5YR 3/2 moist", r2$note, fixed = TRUE)))
  expect_true(is.na(.red(.bv(2, 1, "10R"))$passed))
  # grey low chroma (D5) still fails
  expect_false(.red(.bv(4, 2))$passed)
  rn <- .red(.bv(3, NA))
  expect_true(is.na(rn$passed))
  expect_true("munsell_chroma_moist" %in% rn$missing)
  # not a red hue: unchanged
  expect_false(.red(.bv(3, 2, "10YR"))$passed)
})

test_that("the red apedal B is undecided, not passed and not failed", {
  b <- .bv(3, 2)
  x <- soilKey:::.za_view(b$p)$x
  expect_true(is.na(soilKey:::.za_t_RAB(x, b$j)$passed))
  b6 <- .bv(3, 6)
  x6 <- soilKey:::.za_view(b6$p)$x
  expect_true(soilKey:::.za_t_RAB(x6, b6$j)$passed)
})

test_that("Bainsvlei with a 2.5YR 3/2 B: provisional, candidates and the open reading listed", {
  r <- classify_za1991(.bv(3, 2)$p, on_missing = "silent")
  expect_true(is.na(r$levels$code[1]) || !nrow(r$levels))
  expect_true("forms:Bv" %in% r$provisional_because)
  expect_match(r$name, "Bainsvlei (Bv)", fixed = TRUE)
  expect_true(r$evidence_grade %in% c("C", "D"))
  expect_true(any(grepl("Open reading (Hugo, 2026-12-08", r$warnings, fixed = TRUE)))
  expect_true(any(grepl("2.5YR 3/2 moist", r$warnings, fixed = TRUE)))
  # chroma 6: Bainsvlei as before, no open reading
  r6 <- classify_za1991(.bv(3, 6)$p, on_missing = "silent")
  expect_identical(r6$rsg_or_order, "Bainsvlei")
  expect_false(any(grepl("Open reading", r6$warnings, fixed = TRUE)))
  # chroma not recorded: undecided, the chroma listed as missing
  rn <- classify_za1991(.bv(3, NA)$p, on_missing = "silent")
  expect_true("forms:Bv" %in% rn$provisional_because)
  expect_true("munsell_chroma_moist" %in% rn$missing_data)
})

test_that("a grey red-hued B (value 4, chroma 2) keeps the reading D5", {
  r <- classify_za1991(.bv(4, 2)$p, on_missing = "silent")
  expect_false(any(startsWith(r$provisional_because, "forms:")))
  expect_false(identical(r$rsg_or_order, "Bainsvlei"))
})

test_that("the family criteria FC 5 and FC 9 keep the hue reading of red", {
  b <- .bv(3, 2)
  x <- soilKey:::.za_view(b$p)$x
  expect_true(soilKey:::.za_red(x, b$j, open = FALSE)$passed)
  expect_true(is.na(soilKey:::.za_red(x, b$j)$passed))
})
