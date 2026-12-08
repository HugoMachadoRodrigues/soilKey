# v0.9.491: WRB 2022 Anthrosols, item 2 (Ch 4, p. 96): an anthraquic horizon
# and an underlying hydragric horizon with a combined thickness of >= 50 cm.

.mk491 <- function(des, top, bot) {
  hz <- data.table::data.table(
    top_cm = top, bottom_cm = bot, designation = des,
    munsell_hue_moist = "2.5Y", munsell_value_moist = 4, munsell_chroma_moist = 1,
    clay_pct = 30, silt_pct = 40, sand_pct = 30,
    oc_pct = c(1.5, rep(0.5, length(des) - 1L)), ph_h2o = 6)
  PedonRecord$new(site = list(id = "paddy", lat = 30, lon = 110, country = "CN"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("anthraquic over hydragric for 50 cm or more is an Anthrosol", {
  p <- .mk491(c("Apg", "Bg", "C"), c(0, 22, 60), c(22, 60, 100))
  r <- soilKey:::anthraquic_hydragric_anthrosol(p)
  expect_true(r$passed)
  expect_equal(r$evidence$combined_cm, 60)
  res <- classify_wrb2022(p, on_missing = "silent")
  expect_equal(res$rsg_or_order, "Anthrosols")
  expect_true(grepl("Hydragric", res$name))
})

test_that("a combined thickness under 50 cm is not", {
  p <- .mk491(c("Apg", "Bg", "C"), c(0, 22, 40), c(22, 40, 100))
  expect_false(soilKey:::anthraquic_hydragric_anthrosol(p)$passed)
  expect_false(identical(classify_wrb2022(p, on_missing = "silent")$rsg_or_order,
                         "Anthrosols"))
})

test_that("without an anthraquic horizon the item fails", {
  p <- .mk491(c("Ap", "Bw", "C"), c(0, 22, 60), c(22, 60, 100))
  # v0.9.496 (wrbpaddy): the plough pan is read from its data, so the test
  # records a structure that is no plough pan (granular); with nothing
  # recorded the horizon is undecided, not absent
  p$horizons$structure_type <- "granular"
  expect_false(soilKey:::anthraquic_hydragric_anthrosol(p)$passed)
})
