# v0.9.511: Irish peats are not frozen in WRB; an industrially extracted
# minerotrophic peat has no subgroup code (Irish SIS 2014, item 28).

test_that("Irish peat designations are not read as frozen layers", {
  for (k in c("ombrotrophic", "minerotrophic")) {
    p <- make_ie_sis2014_example(k)
    expect_false(grepl("Cryic|Cryosol", classify_wrb2022(p)$name), info = k)
  }
  expect_identical(soilKey:::.frozen_designation_pattern(list(designation_system = "ie_sis")),
                   "[Pp][Ee][Rr][Mm][Aa]")
  expect_identical(soilKey:::.frozen_designation_pattern(list(country = "IE")),
                   "[Pp][Ee][Rr][Mm][Aa]")
  # other notations unchanged
  expect_true(grepl("f", soilKey:::.frozen_designation_pattern(list()), fixed = TRUE))
})

test_that("industrial extraction stops a minerotrophic peat at the great group", {
  p <- make_ie_sis2014_example("minerotrophic")
  p$site$peat_extraction <- "industrial"
  p$site$artificially_drained <- FALSE
  r <- classify_ie_sis2014(p)
  expect_identical(r$name, "Minerotrophic Peat")
  expect_true(any(grepl("item 28", r$warnings)))
  p$site$artificially_drained <- TRUE
  expect_identical(classify_ie_sis2014(p)$name, "Minerotrophic Peat")
  p$site$peat_extraction <- "none"
  p$site$artificially_drained <- FALSE
  expect_false(identical(classify_ie_sis2014(p)$name, "Minerotrophic Peat"))
})
