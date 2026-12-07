# v0.9.492: a moist colour not recorded leaves open whether the matrix is grey,
# so the Stagnosols (and the Planosols' 50% and the Stagnic qualifier) are
# undecided rather than failed when the mottles alone fall short.

test_that("the Stagnosols are undecided with the moist chroma not recorded", {
  p <- make_stagnosol_canonical()
  expect_true(isTRUE(soilKey:::stagnosol(p)$passed))
  p$horizons$munsell_chroma_moist <- NA_real_
  s <- soilKey:::stagnosol(p)
  expect_true(is.na(s$passed))
  expect_true(all(c("munsell_value_moist", "munsell_chroma_moist") %in% s$missing))
  tt <- key_trace_table(classify_wrb2022(p, on_missing = "silent"))
  expect_identical(tt$status[tt$code == "ST"], "undecided")
})

test_that("a recorded matrix that is not grey still weighs the mottles only", {
  p <- make_stagnosol_canonical()
  p$horizons$munsell_value_moist <- 3
  z <- soilKey:::.wrb_redox_layers(p)
  expect_equal(z$area, z$area_high)
  expect_false(any(is.na(z$grey)))
})

test_that("the area bounds", {
  p <- make_stagnosol_canonical()
  p$horizons$munsell_chroma_moist <- NA_real_
  z <- soilKey:::.wrb_redox_layers(p)
  i <- which(z$oximorphic %in% TRUE)
  expect_true(all(is.na(z$grey[i])))
  expect_true(all(z$area_high[i] == 100))
  expect_true(all(z$area[i] < 100))
})
