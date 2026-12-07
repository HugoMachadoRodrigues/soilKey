# v0.9.488: the frozen suffix f is read with its case. The OF of the
# Referentiel pedologique (a fragmented organic layer) is not a frozen layer.

test_that("an RP OF horizon does not make a Cryosol", {
  p <- make_rp2008_example("podzosols_meubles")
  expect_true("OF" %in% p$horizons$designation)
  r <- classify_wrb2022(p, on_missing = "silent")
  expect_false(grepl("Cryosol", r$name))
  d <- soilKey:::test_designation_pattern(p$horizons,
    soilKey:::.frozen_designation_pattern(p$site), ignore_case = FALSE)
  expect_false(1L %in% d$layers)
})

test_that("a frozen Cf or Of horizon still counts", {
  c1 <- make_cryosol_canonical()
  expect_match(classify_wrb2022(c1, on_missing = "silent")$name, "Cryosol")
  h <- data.table::data.table(designation = c("Of", "OF", "Bwf", "C", "permafrost"))
  d <- soilKey:::test_designation_pattern(h,
    soilKey:::.frozen_designation_pattern(list()), ignore_case = FALSE)
  expect_equal(d$layers, c(1L, 3L, 5L))
})

test_that("in a profile from Brazil, f marks plinthite, not a frozen layer", {
  p <- make_latossolo_canonical()
  p$site$country <- "BR"
  p$horizons$designation[nrow(p$horizons)] <- "Bf"
  d <- soilKey:::test_designation_pattern(p$horizons,
    soilKey:::.frozen_designation_pattern(p$site), ignore_case = FALSE)
  expect_length(d$layers, 0L)
  p$horizons$designation[nrow(p$horizons)] <- "permafrost"
  d <- soilKey:::test_designation_pattern(p$horizons,
    soilKey:::.frozen_designation_pattern(p$site), ignore_case = FALSE)
  expect_length(d$layers, 1L)
})
