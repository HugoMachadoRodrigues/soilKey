# v0.9.465: glossic_subgroup_usda() reads the glossic horizon of the KST
# (13th ed., Ch. 3, p. 25): albic materials (15 to 85 % of the layer) that
# tongue into an argillic, kandic or natric horizon, recorded as E/B or B/E
# layers 5 cm or more thick. Until v0.9.464 a pale E over a Bt passed.

.v465_pedon <- function(desg = c("Ap", "E", "Bt1", "Bt2"),
                        top = c(0, 20, 35, 70), bottom = c(20, 35, 70, 150),
                        clay = c(14, 12, 26, 28),
                        films = c(NA, NA, "common", "common"),
                        vm = c(4, 6, 4, 4), cm = c(2, 2, 4, 4),
                        vd = c(6, 7, 6, 6), cd = c(2, 2, 4, 4), ...) {
  hz <- data.table::data.table(top_cm = top, bottom_cm = bottom, designation = desg,
                               clay_pct = clay, silt_pct = 55, sand_pct = 45 - clay,
                               clay_films_amount = films,
                               munsell_hue_moist = "10YR", munsell_value_moist = vm,
                               munsell_chroma_moist = cm, munsell_hue_dry = "10YR",
                               munsell_value_dry = vd, munsell_chroma_dry = cd,
                               bs_pct = 70, cec_cmol = 12, ...)
  PedonRecord$new(site = list(id = "v465", country = "US"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("an albic E over a Bt without tongues has no glossic horizon", {
  skip_on_cran()
  p <- .v465_pedon()
  expect_true(soilKey:::argillic_usda(p)$passed)
  expect_false(soilKey:::glossic_subgroup_usda(p)$passed)
})

test_that("an E/B layer of albic materials tonguing into the Bt is a glossic horizon", {
  skip_on_cran()
  p <- .v465_pedon(desg = c("Ap", "E", "E/B", "Bt"), top = c(0, 20, 35, 50),
                   bottom = c(20, 35, 50, 150), clay = c(14, 12, 18, 28),
                   films = c(NA, NA, "few", "common"),
                   vm = c(4, 6, 5, 4), cm = c(2, 2, 2, 4),
                   vd = c(6, 7, 7, 6), cd = c(2, 2, 2, 4))
  r <- soilKey:::glossic_subgroup_usda(p)
  expect_true(r$passed)
  expect_equal(r$layers, 3L)
  # B/E: the colour recorded is that of the B part; the E above decides
  p$horizons$designation[3] <- "Bt/E"
  p$horizons$munsell_chroma_moist[3] <- 4; p$horizons$munsell_chroma_dry[3] <- 4
  expect_true(soilKey:::glossic_subgroup_usda(p)$passed)
  # the E above is not albic materials (dark): no glossic horizon
  p$horizons$munsell_value_moist[2] <- 3; p$horizons$munsell_value_dry[2] <- 4
  expect_false(soilKey:::glossic_subgroup_usda(p)$passed)
})

test_that("thin tongues and recorded shares follow the KST limits", {
  skip_on_cran()
  base <- list(desg = c("Ap", "E", "E/B", "Bt"), top = c(0, 20, 35, 50),
               bottom = c(20, 35, 50, 150), clay = c(14, 12, 18, 28),
               films = c(NA, NA, "few", "common"))
  # an E/B layer 3 cm thick: less than 5 cm
  q <- do.call(.v465_pedon, modifyList(base, list(top = c(0, 20, 35, 38), bottom = c(20, 35, 38, 150))))
  expect_false(soilKey:::glossic_subgroup_usda(q)$passed)
  # 90 % albic materials is an albic horizon, not a glossic one
  q <- do.call(.v465_pedon, c(base, list(albic_materials_pct = c(NA, NA, 90, NA))))
  expect_false(soilKey:::glossic_subgroup_usda(q)$passed)
  # 40 % albic materials recorded in a Bt with no designation of tongues
  q <- do.call(.v465_pedon, modifyList(base, list(desg = c("Ap", "E", "Bt1", "Bt2"))))
  q$horizons$albic_materials_pct <- c(NA, NA, 40, NA)
  expect_true(soilKey:::glossic_subgroup_usda(q)$passed)
})

test_that("missing designations or colours leave the glossic horizon undecided", {
  skip_on_cran()
  p <- .v465_pedon(desg = c(NA, NA, NA, NA))
  r <- soilKey:::glossic_subgroup_usda(p)
  if (!isFALSE(soilKey:::argillic_usda(p)$passed)) {
    expect_true(is.na(r$passed))
    expect_true("designation" %in% r$missing)
  }
  # an E/B layer with no colour recorded, nor in the E above
  q <- .v465_pedon(desg = c("Ap", "E", "E/B", "Bt"), top = c(0, 20, 35, 50),
                   bottom = c(20, 35, 50, 150), clay = c(14, 12, 18, 28),
                   films = c(NA, NA, "few", "common"),
                   vm = c(4, NA, NA, 4), cm = c(2, NA, NA, 4),
                   vd = c(6, NA, NA, 6), cd = c(2, NA, NA, 4))
  r <- soilKey:::glossic_subgroup_usda(q)
  expect_true(is.na(r$passed))
  expect_true("munsell_value_moist" %in% r$missing)
})
