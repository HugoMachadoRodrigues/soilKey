test_that("PedonRecord$from_aqp() reads a SoilProfileCollection", {
  skip_on_cran(); skip_if_not_installed("aqp")
  p <- make_ferralsol_canonical()
  q <- PedonRecord$new()
  q$from_aqp(p$to_aqp())
  expect_equal(q$horizons$clay_pct, p$horizons$clay_pct)
  expect_identical(classify_wrb2022(q, on_missing = "silent")$name,
                   classify_wrb2022(p, on_missing = "silent")$name)
})
