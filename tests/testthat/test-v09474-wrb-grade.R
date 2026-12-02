# The WRB evidence grade past an undecided reference soil group (v0.9.474).
test_that("a WRB name past an undecided group is grade C, and says which", {
  skip_on_cran()
  r <- classify_wrb2022(make_luvisol_canonical(), on_missing = "silent")
  und <- vapply(r$trace, function(e) length(e$passed) == 1L && is.na(e$passed), NA)
  expect_true(any(und))
  expect_identical(r$evidence_grade, "C")
  expect_true(any(grepl("inferred by elimination", r$warnings)))
  f <- soilKey:::.wrb_undecided_before
  tr <- list(list(code = "HS", passed = FALSE), list(code = "TC", passed = NA),
             list(code = "LV", passed = TRUE), list(code = "CM", passed = NA))
  expect_identical(f(tr, "LV"), "TC")
  expect_length(f(tr, "TC"), 0L)
})
