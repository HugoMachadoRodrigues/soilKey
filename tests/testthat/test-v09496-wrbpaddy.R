# v0.9.496 (Hugo, 2026-12-08, wrbpaddy): the WRB 2022 anthraquic (Ch 3.1.2,
# p. 35) and hydragric (Ch 3.1.17, pp. 49-50) horizons read from the data the
# text names, the designations standing in only where the data are missing;
# the Anthraquic qualifier asks no hydragric horizon (Ch 5, p. 128).

.mk496 <- function(..., site = list()) {
  hz <- data.table::data.table(...)
  PedonRecord$new(site = c(list(id = "wrbpaddy", lat = 30, lon = 110, country = "CN"), site),
                  horizons = ensure_horizon_schema(hz))
}

# A paddy profile with every criterion recorded: puddled Ap1 (10YR 4/1), a
# platy plough pan 20 % denser with 10 % rust mottles on the voids, and a
# Bg with Fe-dith 1.75 times the puddled layer.
.paddy496 <- function(pan_struct = "platy", pan_bd = 1.45, pan_redox = 10, pan_loc = "voids",
                      pud_hue = "10YR", pud_value = 4, pud_chroma = 1, bg_fe = 2.1,
                      des = c("Ap1", "Ap2", "Bw", "C"), bg_bot = 60) {
  .mk496(designation = des, top_cm = c(0, 12, 20, bg_bot), bottom_cm = c(12, 20, bg_bot, 100),
         clay_pct = 25, silt_pct = 45, sand_pct = 30, oc_pct = c(1.8, 1.2, 0.6, 0.3),
         munsell_hue_moist = c(pud_hue, "10YR", "10YR", "2.5Y"),
         munsell_value_moist = c(pud_value, 4, 5, 6), munsell_chroma_moist = c(pud_chroma, 2, 4, 3),
         mottle_colors = c(NA, "7.5YR 5/6", "7.5YR 5/8", NA),
         redoximorphic_features_pct = c(NA, pan_redox, 0, 0),
         redox_segregations_location = c(NA, pan_loc, NA, NA),
         bulk_density_g_cm3 = c(1.2, pan_bd, 1.45, 1.5), fe_dcb_pct = c(1.2, 1.2, bg_fe, 1.2),
         structure_type = c("granular", pan_struct, "prismatic", "massive"), ph_h2o = 6.2)
}

test_that("the anthraquic horizon reads the puddled layer and the plough pan (p. 35)", {
  a <- anthraquic(.paddy496())
  expect_true(a$passed)
  expect_equal(a$layers, 1:2)
  expect_equal(a$evidence$plough_pan, 2L)
  expect_length(a$evidence$stand_in, 0L)
})

test_that("each anthraquic criterion read from data fails the horizon", {
  expect_false(anthraquic(.paddy496(pud_chroma = 3))$passed)        # 1a: chroma <= 2
  expect_false(anthraquic(.paddy496(pud_hue = "5YR"))$passed)       # 1a: 7.5YR or yellower
  expect_true(anthraquic(.paddy496(pud_hue = "5GY", pud_chroma = 3))$passed)  # 1b: GY, value <= 4
  expect_false(anthraquic(.paddy496(pan_struct = "subangular blocky"))$passed)  # 2a
  expect_true(anthraquic(.paddy496(pan_struct = "massive"))$passed)
  expect_false(anthraquic(.paddy496(pan_bd = 1.30))$passed)         # 2b: 8 % denser
  expect_true(anthraquic(.paddy496(pan_bd = 1.32))$passed)          # 10 % denser
  expect_false(anthraquic(.paddy496(pan_redox = 3))$passed)         # 2c: < 5 %
  expect_false(anthraquic(.paddy496(pan_loc = "within peds"))$passed)  # 2c i
})

test_that("the anthraquic horizon is 15 cm thick, not 20 (criterion 3)", {
  p <- .mk496(designation = c("Ap1", "Ap2", "Bw"), top_cm = c(0, 10, 15), bottom_cm = c(10, 15, 60),
              munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(2, 2, 4),
              mottle_colors = c(NA, "7.5YR 5/6", NA), redoximorphic_features_pct = c(NA, 8, 0),
              redox_segregations_location = c(NA, "voids", NA), bulk_density_g_cm3 = c(1.2, 1.4, 1.4),
              structure_type = c("granular", "platy", "prismatic"), oc_pct = c(1.5, 1, 0.5))
  expect_true(anthraquic(p)$passed)
  p$horizons$bottom_cm[1] <- 9; p$horizons$top_cm[2] <- 9; p$horizons$bottom_cm[2] <- 14
  p$horizons$top_cm[3] <- 14
  expect_false(anthraquic(p)$passed)
})

test_that("an attribute not recorded leaves the anthraquic horizon undecided", {
  p <- .paddy496(pan_bd = NA)
  a <- anthraquic(p)
  expect_true(is.na(a$passed))
  expect_true("bulk_density_g_cm3" %in% a$missing)
  p <- .paddy496(pan_loc = NA)
  expect_true(is.na(anthraquic(p)$passed))
  expect_true("redox_segregations_location" %in% anthraquic(p)$missing)
})

test_that("the designation decides only where the data are missing (Hugo, 2026-12-08)", {
  # Apg with nothing but colours recorded: the letter stands in for the pan
  p <- .mk496(designation = c("Apg", "Bg", "C"), top_cm = c(0, 22, 60), bottom_cm = c(22, 60, 100),
              munsell_hue_moist = "2.5Y", munsell_value_moist = 4, munsell_chroma_moist = 1,
              oc_pct = c(1.5, 0.5, 0.5))
  a <- anthraquic(p)
  expect_true(a$passed)
  expect_equal(a$evidence$stand_in, "designation")
  # a measured colour that contradicts the letter wins
  p$horizons$munsell_chroma_moist[1] <- 4
  expect_false(anthraquic(p)$passed)
  # a plough pan recorded as granular and not denser beats an Apl letter
  q <- .paddy496(des = c("Apg", "Apl", "Bw", "C"), pan_struct = "granular", pan_bd = 1.2)
  expect_false(anthraquic(q)$passed)
  # Ap over a Bw with pan data missing and no letter: undecided, not passed
  r <- .paddy496(pan_struct = NA, pan_bd = NA, pan_redox = NA, pan_loc = NA)
  expect_true(is.na(anthraquic(r)$passed))
})

test_that("a layer recorded as not puddled is no puddled layer", {
  p <- .paddy496()
  p$horizons$puddled <- c(FALSE, NA, NA, NA)
  expect_false(isTRUE(anthraquic(p)$passed))
})

test_that("the hydragric horizon reads items 2a-2d under the anthraquic horizon (pp. 49-50)", {
  h <- hydragric(.paddy496())
  expect_true(h$passed)
  expect_equal(h$layers, 3L)
  expect_true(h$evidence$items[["3"]][["d"]])                       # Fe-dith 1.75 times
  # 10 cm is enough (criterion 3)
  expect_true(hydragric(.paddy496(bg_bot = 30))$passed)
  expect_false(hydragric(.paddy496(bg_bot = 29, des = c("Ap1", "Ap2", "Bw", "R")))$passed)
  # a deeper layer undecided by its data may still make up the 10 cm
  expect_true(is.na(hydragric(.paddy496(bg_bot = 29))$passed))
  # 2b: >= 15 % rust mottles inside the aggregates
  p <- .paddy496(bg_fe = NA)
  p$horizons$redoximorphic_features_pct[3] <- 20
  p$horizons$redox_segregations_location[3] <- "within peds"
  expect_true(hydragric(p)$passed)
  # nothing below an anthraquic horizon: no hydragric horizon
  expect_false(hydragric(.paddy496(pud_chroma = 3))$passed)
  # Fe-dith under 1.5 times and no mottles: undecided (Mn-dith not recorded)
  expect_true(is.na(hydragric(.paddy496(bg_fe = 1.3))$passed))
})

test_that("the Bg letter stands in for hydragric data that are missing", {
  p <- .mk496(designation = c("Apg", "Bg", "C"), top_cm = c(0, 22, 60), bottom_cm = c(22, 60, 100),
              munsell_hue_moist = "2.5Y", munsell_value_moist = 4, munsell_chroma_moist = 1,
              oc_pct = c(1.5, 0.5, 0.5))
  h <- hydragric(p)
  expect_true(h$passed)
  expect_equal(h$evidence$stand_in, "designation")
  # no mottles and the same Fe: undecided by the data (item d, Mn-dith not
  # recorded), so the Bg letter decides; a Bw is left undecided
  p$horizons$redoximorphic_features_pct <- c(NA, 0, 0)
  p$horizons$fe_dcb_pct <- c(1.2, 1.2, 1.2)
  expect_true(hydragric(p)$passed)
  p$horizons$designation[2] <- "Bw"
  expect_true(is.na(hydragric(p)$passed))
  # with the Fe recorded 1.5 times or more, item d decides
  p$horizons$fe_dcb_pct <- c(1.2, 2, 1.2)
  expect_true(hydragric(p)$passed)
})

test_that("Anthrosols item 2 and the Anthraquic / Hydragric qualifiers", {
  p <- .paddy496()
  expect_true(anthraquic_hydragric_anthrosol(p)$passed)
  r <- classify_wrb2022(p, on_missing = "silent")
  expect_equal(r$rsg_or_order, "Anthrosols")
  expect_true(grepl("Hydragric", r$name))
  # anthraquic with no hydragric horizon below: the qualifier, not the RSG
  q <- .paddy496(bg_fe = 1.2)
  q$horizons$mottle_colors[3] <- NA
  q$horizons$redoximorphic_features_pct[3] <- 0
  q$horizons$redoximorphic_features_pct[4] <- 0
  expect_true(anthraquic(q)$passed)
  expect_true(is.na(hydragric(q)$passed))                           # Mn not recorded
  expect_true(is.na(qual_anthraquic(q)$passed))
  expect_false(qual_anthraquic(p)$passed)                           # hydragric below
})

test_that("D1: a recorded paddy site stands in for missing plough-pan items only", {
  # Hugo, 2026-12-08, D1: the CST paddy example B1 (paddy rice, flood
  # irrigated; no mottles recorded on the plough pan) is an Anthrosol
  p <- make_cst2001_example("B1")
  a <- anthraquic(p)
  expect_true(a$passed)
  expect_true("paddy_site" %in% a$evidence$stand_in)
  expect_match(a$notes, "D1")
  expect_true(anthraquic_hydragric_anthrosol(p)$passed)
  # without the paddy-site reading (as the CST key calls it): undecided
  expect_true(is.na(anthraquic(p, paddy_site = FALSE)$passed))
  expect_true(is.na(hydragric(p, paddy_site = FALSE)$passed))
  r <- classify_wrb2022(p, on_missing = "silent")
  expect_equal(r$rsg_or_order, "Anthrosols")
  expect_true(grepl("Hydragric", r$name))
  # a measured value that contradicts wins over the paddy site
  q <- p$clone(deep = TRUE)
  q$horizons$bulk_density_g_cm3[2] <- 1.25                          # 4 % denser
  expect_false(anthraquic(q)$passed)
  q <- p$clone(deep = TRUE)
  q$horizons$structure_type[2] <- "subangular blocky"
  expect_false(anthraquic(q)$passed)
  # the puddled colours are never stood in for by the site
  q <- p$clone(deep = TRUE)
  q$horizons$munsell_chroma_moist[1] <- NA
  expect_true(is.na(anthraquic(q)$passed))
  # the same profile with no paddy recorded: undecided
  q <- .paddy496(pan_loc = NA)
  expect_true(is.na(anthraquic(q)$passed))
  q$site$land_use <- "paddy rice"
  expect_true(anthraquic(q)$passed)
  q$site$land_use <- "upland rice"
  expect_true(is.na(anthraquic(q)$passed))
  q$site$land_use <- NULL; q$site$flood_irrigated <- TRUE
  expect_true(anthraquic(q)$passed)
})
