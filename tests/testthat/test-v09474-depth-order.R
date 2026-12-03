test_that("the WRB name does not depend on the order of the rows", {
  skip_on_cran()
  p <- make_luvisol_canonical(); n <- nrow(p$horizons)
  want <- classify_wrb2022(p, on_missing = "silent")$name
  for (ord in list(rev(seq_len(n)), c(2:n, 1L))) {
    q <- p$clone(deep = TRUE); q$horizons <- q$horizons[ord, ]
    expect_identical(classify_wrb2022(q, on_missing = "silent")$name, want)
    expect_identical(q$horizons$top_cm, p$horizons$top_cm[ord])   # not edited
  }
  # the provenance follows the rows
  q <- p$clone(deep = TRUE); q$horizons <- q$horizons[rev(seq_len(n)), ]
  q$add_measurement(1L, "clay_pct", 30, source = "inferred_prior", overwrite = TRUE)
  r <- soilKey:::.wrb_depth_order(q)
  expect_identical(as.integer(r$provenance$horizon_idx), n)
  expect_identical(r$horizons$clay_pct[n], 30)
})

test_that("harmonised values are inferred, not measured", {
  skip_on_cran(); skip_if_not_installed("mpspline2")
  g <- harmonize_to_gsm(list(make_luvisol_canonical()), verbose = FALSE)[[1]]
  expect_gt(nrow(g$provenance), 0L)
  expect_true(all(g$provenance$source == "inferred_prior"))
  # v0.9.476: inferred_prior grades D
  expect_identical(classify_wrb2022(g, on_missing = "silent")$evidence_grade, "D")
  # the original is untouched
  expect_identical(nrow(make_luvisol_canonical()$provenance), 0L)
})
