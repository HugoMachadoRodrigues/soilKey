# v0.9.495: reading decisions taken by Hugo on 2026-12-08 after the book's
# exercises (WRB 2022, USDA, SiBCS, CSSC).

ns <- asNamespace("soilKey")

test_that("WRB mollic/umbric colour not recorded is undecided, never inferred from carbon", {
  h <- data.frame(top_cm = 0, bottom_cm = 30, designation = "Ah", oc_pct = 3,
                  munsell_value_moist = NA_real_, munsell_chroma_moist = NA_real_,
                  munsell_value_dry = NA_real_, clay_pct = 25, sand_pct = 40, silt_pct = 35)
  expect_true(is.na(ns$.wrb_mollic_colour_layers(h)))
  h$munsell_value_moist <- 2; h$munsell_chroma_moist <- NA
  expect_true(is.na(ns$.wrb_mollic_colour_layers(h)))
  h$munsell_chroma_moist <- 2; h$munsell_value_dry <- 4
  expect_true(isTRUE(ns$.wrb_mollic_colour_layers(h)))
})

test_that("WRB calcic: secondary carbonates not recorded leave it undecided unless a k is written", {
  mk <- function(desg) PedonRecord$new(
    site = list(id = "c"),
    horizons = data.frame(top_cm = c(0, 20), bottom_cm = c(20, 60), designation = c("A", desg),
                          caco3_pct = c(2, 20), clay_pct = 25, sand_pct = 40, silt_pct = 35))
  expect_true(is.na(ns$.calcic_wrb2022(mk("C"))$passed))
  expect_true(isTRUE(ns$.calcic_wrb2022(mk("Ck"))$passed))
  p <- mk("Ck"); p$horizons$secondary_carbonates_pct <- c(NA, 0)
  expect_false(isTRUE(ns$.wrb_has_secondary_carbonates(p$horizons, 2)))
})

test_that("WRB andic properties need Alox + 1/2 Feox, bulk density and P retention together", {
  h <- data.frame(top_cm = 0, bottom_cm = 40, al_ox_pct = NA_real_, fe_ox_pct = NA_real_,
                  bulk_density_g_cm3 = NA_real_, phosphate_retention_pct = 90,
                  ph_naf = NA_real_, caco3_pct = NA_real_)
  expect_true(is.na(ns$.andic_layer_status(h)$status))
  h$al_ox_pct <- 2.5; h$fe_ox_pct <- 1; h$bulk_density_g_cm3 <- 0.8
  expect_true(isTRUE(ns$.andic_layer_status(h)$status))
  h$phosphate_retention_pct <- 75
  expect_false(ns$.andic_layer_status(h)$status)
})

test_that("WRB Leptosols: less than 20 % fine earth over 0-75 cm", {
  h <- data.frame(top_cm = c(0, 20), bottom_cm = c(20, 80), coarse_fragments_pct = c(85, 88))
  expect_true(ns$.wrb_fine_earth_mean_below(h, 75)$passed)
  h$coarse_fragments_pct <- c(50, 50)
  expect_false(ns$.wrb_fine_earth_mean_below(h, 75)$passed)
  h$coarse_fragments_pct <- c(85, NA)
  expect_true(is.na(ns$.wrb_fine_earth_mean_below(h, 75)$passed))
})

test_that("WRB Stagnic and Gleyic stay undecided when the water source is not recorded", {
  p <- make_hscs2024_example("meadow")
  r <- classify_wrb2022(p, on_missing = "silent")
  expect_false("Stagnic" %in% r$qualifiers$principal)
  expect_false("Gleyic" %in% r$qualifiers$principal)
})

test_that("USDA umbric: no colour from carbon, no dry value from the moist one above 2", {
  p <- PedonRecord$new(
    site = list(id = "u"),
    horizons = data.frame(top_cm = c(0, 30), bottom_cm = c(30, 80), designation = c("A", "Bw"),
                          munsell_value_moist = c(3, 5), munsell_chroma_moist = c(2, 4),
                          munsell_value_dry = NA_real_, oc_pct = c(2.5, 0.4), bs_pct = c(30, 30),
                          clay_pct = 25, sand_pct = 40, silt_pct = 35,
                          structure_type = "subangular blocky"))
  expect_true(is.na(umbric_epipedon_usda(p)$passed))
  expect_true("munsell_value_dry" %in% umbric_epipedon_usda(p)$missing)
  p$horizons$munsell_value_dry <- c(4, 6)
  expect_true(isTRUE(umbric_epipedon_usda(p)$passed))
  p$horizons$bs_pct <- c(60, 70)
  expect_false(umbric_epipedon_usda(p)$passed)
})

test_that("USDA umbric: 10 cm suffice directly above a lithic contact", {
  p <- PedonRecord$new(
    site = list(id = "l"),
    horizons = data.frame(top_cm = c(0, 12), bottom_cm = c(12, 40), designation = c("A", "R"),
                          munsell_value_moist = c(2, NA), munsell_chroma_moist = c(2, NA),
                          munsell_value_dry = c(4, NA), oc_pct = c(3, NA), bs_pct = c(30, NA),
                          clay_pct = c(25, NA), sand_pct = c(40, NA), silt_pct = c(35, NA),
                          structure_type = c("granular", NA)))
  expect_true(isTRUE(umbric_epipedon_usda(p)$passed))
})

test_that("USDA: undecided orders before the one reached keep the name, grade C, listed as provisional", {
  k <- make_kastanozem_canonical()
  k$horizons$munsell_value_moist[1] <- NA
  r <- classify_usda(k, on_missing = "silent")
  expect_false(grepl("^\\[", r$name))
  expect_false(is.na(r$rsg_or_order))
  expect_true(length(r$provisional_because) > 0L)
  expect_true(r$evidence_grade %in% c("C", "D"))
  expect_true(any(grepl("^Order provisional", r$warnings)))
})

test_that("SiBCS vertico: a crack recorded under 1 cm leaves it undecided, the COLE decides", {
  p <- make_vertisol_canonical()
  h <- p$horizons
  if (!"cracks_width_cm" %in% names(h)) skip("no crack column in the fixture")
  p$horizons$cracks_width_cm <- ifelse(is.na(h$cracks_width_cm), NA, 0.6)
  p$horizons$cole_value <- NA_real_
  v <- horizonte_vertico(p)
  expect_false(isFALSE(v$passed))
  p$horizons$cole_value <- 0.08
  expect_true(isTRUE(horizonte_vertico(p)$passed))
})

test_that("CSSC: a measured CaCO3 decides over the letter k", {
  p <- make_cssc3_example("chernozemic")
  p$horizons$designation[2] <- "Bmk"
  p$horizons$caco3_pct <- c(0, 0, 5)
  expect_false(isTRUE(ns$calcareous_b_cssc(p)$passed))
  p$horizons$designation[2] <- "Bm"
  p$horizons$caco3_pct <- c(0, 2, 5)
  expect_true(isTRUE(ns$calcareous_b_cssc(p)$passed))
})
