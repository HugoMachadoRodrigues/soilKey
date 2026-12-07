# v0.9.490: a profile from Canada with no declared notation is read in the
# Canadian notation for frozen layers: Bf is the podzolic B, z is frozen.

test_that("the Canadian Podzol example is no Cryosol or Gelisol", {
  p <- make_cssc3_example("podzolic")
  expect_null(p$site$designation_system)
  expect_false(grepl("Cryosol", classify_wrb2022(p, on_missing = "silent")$name))
  expect_false(grepl("els$", classify_usda(p, on_missing = "silent")$name))
})

test_that("z still marks a frozen layer in a Canadian profile", {
  p <- make_cssc3_example("cryosolic")
  expect_true(grepl("Cryosol", classify_wrb2022(p, on_missing = "silent")$name))
})

test_that("the pattern follows the country only without a declared notation", {
  pat <- soilKey:::.frozen_designation_pattern
  expect_false(grepl(pat(list(country = "CA")), "Bf"))
  expect_true(grepl(pat(list(country = "CA")), "Cz"))
  expect_true(grepl(pat(list(country = "CA", designation_system = "fao")), "Bf"))
  expect_true(grepl(pat(list(country = "US")), "Bf"))
})
