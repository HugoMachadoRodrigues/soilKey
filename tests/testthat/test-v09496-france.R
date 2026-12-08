# v0.9.496 (Hugo, 2026-12-08): the open items of the French RP 2008 key:
# the RP frozen notation in the shared frozen pattern (France C3), the
# strict ash limit of the H, and the items of the audit read against the
# page (andic horizons, Aca, anthroposols lithiques, F, OX and FS at the
# surface, the F pH, the OXm from the rupture resistance, ferric nodules in
# the intertropical domain).

rp6_ped <- function(h, site = list()) {
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  base <- list(id = "rp496", country = "FR", designation_system = "rp2008")
  PedonRecord$new(site = utils::modifyList(base, site), horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
rp6_set <- function(p, i, col, v) {
  p <- p$clone(deep = TRUE)
  h <- data.table::copy(p$horizons)
  if (!col %in% names(h)) h[[col]] <- NA
  h[[col]][i] <- v
  p$horizons <- h
  p
}
rp6_t <- function(p, f, i) f(.rp_profile(p), as.integer(i))$passed
trop_site <- list(country = "CI", lat = 6.8, lon = -5.3, koppen_climate = "Aw", parent_material = "granite")

test_that("C3: an RP Hf is fibric, not frozen; the RP * and P are", {
  pat <- .frozen_designation_pattern(list(designation_system = "rp2008"))
  expect_false(grepl(pat, "Hf"))
  expect_true(grepl(pat, "H*"))
  expect_true(grepl(pat, "C*"))
  expect_true(grepl(pat, "P"))
  expect_false(grepl(pat, "Sp"))
  expect_true(grepl(.frozen_designation_pattern(list()), "Hf"))
  w <- classify_wrb2022(make_rp2008_example("histosols_fibriques"), on_missing = "silent")
  expect_false(grepl("Cryic", w$name))
  w <- classify_wrb2022(make_rp2008_example("cryosols_mineraux"), on_missing = "silent")
  expect_true(grepl("Cryosol", w$name))
})

test_that("histic H: the ash must be under 50 % (p. 205), strict", {
  p <- rp6_ped(list(designation = c("H", "C"), top_cm = c(0, 60), bottom_cm = c(60, 100),
                    loi_pct = c(50, NA), clay_pct = c(NA, 20)))
  x <- .rp_profile(p)
  expect_false(.rp_organic(x, 1)$passed)
  x <- .rp_profile(rp6_set(p, 1, "loi_pct", 51))
  expect_true(.rp_organic(x, 1)$passed)
})

avi_ped <- function(...) rp6_ped(utils::modifyList(list(
  designation = c("A", "C"), top_cm = c(0, 40), bottom_cm = c(40, 100),
  volcanic_glass_pct = c(40, 50), phosphate_retention_pct = c(40, 20), al_ox_pct = c(0.8, 0.3),
  fe_ox_pct = c(0.6, 0.2), clay_pct = c(8, 5), oc_pct = c(2, 0.3), cec_cmol = c(12, 6)), list(...)),
  site = list(parent_material = "volcanic ash"))

test_that("Avi: oxalate 0.4-2 % with the glass not recorded is undecided, not outside", {
  expect_true(rp6_t(avi_ped(), .rp_t_Avi, 1))
  p <- rp6_set(avi_ped(), 1, "volcanic_glass_pct", NA)
  expect_true(is.na(rp6_t(p, .rp_t_Avi, 1)))
  expect_false(rp6_t(p, .rp_t_And, 1))
  # under 0.4 % it is outside
  p <- rp6_set(rp6_set(p, 1, "al_ox_pct", 0.2), 1, "fe_ox_pct", 0.2)
  expect_false(rp6_t(p, .rp_t_Avi, 1))
})

test_that("Avi: more than 20 % glass and a CEC under 20 (pp. 77, 79)", {
  expect_false(rp6_t(rp6_set(avi_ped(), 1, "volcanic_glass_pct", 15), .rp_t_Avi, 1))
  expect_false(rp6_t(rp6_set(avi_ped(), 1, "cec_cmol", 25), .rp_t_Avi, 1))
  expect_true(is.na(rp6_t(rp6_set(avi_ped(), 1, "cec_cmol", NA), .rp_t_Avi, 1)))
})

test_that("And, Snd: Al3+ under 1 cmol+/kg or 1 % of the CEC; Slu: Siox under 0.6 %", {
  p <- make_rp2008_example("silandosols_dystriques")
  x <- .rp_profile(rp6_set(rp6_set(p, 1, "al_cmol", 0.5), 2, "al_cmol", 0.5))
  expect_true(.rp_al_silandic(x, 1)$passed)
  x <- .rp_profile(rp6_set(p, 1, "al_cmol", 3))
  expect_false(.rp_al_silandic(x, 1)$passed)
  expect_false(.rp_t_And(x, 1)$passed)
  x <- .rp_profile(rp6_set(p, 1, "al_cmol", NA))
  expect_true(is.na(.rp_al_silandic(x, 1)$passed))
  q <- make_rp2008_example("aluandosols_hapliques")
  x <- .rp_profile(rp6_set(q, 2, "si_ox_pct", 0.9))
  expect_false(isTRUE(.rp_t_Slu(x, 2)$passed))
})

test_that("Aca: no redox mottles, S/CEC over 95 % (p. 12)", {
  p <- make_rp2008_example("calcosols")
  # the example records no moist colour: undecided, never failed
  expect_false(isFALSE(rp6_t(p, .rp_t_Aca, 1)))
  expect_false(rp6_t(rp6_set(p, 1, "redoximorphic_features_pct", 10), .rp_t_Aca, 1))
  expect_false(rp6_t(rp6_set(p, 1, "bs_pct", 70), .rp_t_Aca, 1))
})

test_that("anthroposols lithiques: an artificial hard layer counts (p. 95)", {
  p <- rp6_ped(list(designation = c("Z", "II Z"), top_cm = c(0, 30), bottom_cm = c(30, 60),
                    anthropic_material = c("technological", "technological"),
                    technic_hardmaterial_pct = c(NA, 100)))
  expect_true(hard_layer_rp(p, depth = 50)$passed)
  q <- rp6_set(p, 2, "technic_hardmaterial_pct", NA)
  expect_false(isTRUE(hard_layer_rp(q, depth = 50)$passed))
  q <- rp6_set(rp6_set(q, 2, "designation", "concrete"), 2, "anthropic_material", NA)
  expect_true(hard_layer_rp(q, depth = 50)$passed)
})

f_ped <- function(...) rp6_ped(utils::modifyList(list(
  designation = c("F", "C"), top_cm = c(0, 80), bottom_cm = c(80, 150),
  oc_pct = c(0.3, 0.2), clay_pct = c(40, 30), cec_cmol = c(6, 5), ph_h2o = c(5.2, 5.4), ph_kcl = c(4.5, 4.7),
  sio2_sulfuric_pct = c(20, 20), al2o3_sulfuric_pct = c(25, 25),
  munsell_hue_moist = "2.5YR", munsell_value_moist = c(4, 5), munsell_chroma_moist = c(6, 6)), list(...)),
  site = trop_site)

test_that("F at the surface when the layer holds no A material; pH water over pH KCl", {
  expect_true(rp6_t(f_ped(), .rp_t_F, 1))
  expect_false(rp6_t(rp6_set(f_ped(), 1, "oc_pct", 2), .rp_t_F, 1))
  expect_false(rp6_t(rp6_set(f_ped(), 1, "ph_kcl", 5.4), .rp_t_F, 1))
  expect_true(is.na(rp6_t(rp6_set(f_ped(), 1, "ph_kcl", NA), .rp_t_F, 1)))
})

test_that("OXm from the rupture resistance; ferric nodules in the tropics are no Fe", {
  p <- rp6_ped(list(designation = c("A", "B", "C"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 120),
                    oc_pct = c(2, 0.4, 0.2), clay_pct = c(30, 40, 30), ferric_nodules_pct = c(NA, 40, NA),
                    rupture_resistance = c(NA, "extremely hard", NA)), site = trop_site)
  x <- .rp_profile(p)
  r <- .rp_t_OXh(x, 2)
  expect_true(r$passed); expect_identical(r$code, "OXm")
  expect_false(.rp_t_Fe(x, 2)$passed)
  x <- .rp_profile(rp6_set(p, 2, "rupture_resistance", NA))
  expect_true(is.na(.rp_t_OXh(x, 2)$passed))
  # outside the tropics the nodules still make an Fe
  q <- p$clone(deep = TRUE); q$site <- list(id = "rp496", country = "FR", designation_system = "rp2008",
                                            lat = 47, koppen_climate = "Cfb")
  q <- rp6_set(q, 2, "rupture_resistance", "friable")
  expect_true(.rp_t_Fe(.rp_profile(q), 2)$passed)
})

rp6_run <- function(p) suppressWarnings(classify_rp2008(p, on_missing = "silent"))

test_that("decision 1: Ca/Mg 2 to 5 attaches simply, named calcimagnesique", {
  r <- rp6_run(rp6_set(make_rp2008_example("rendisols"), 1, "mg_cmol", 6))
  expect_identical(r$name, "rendisol calcimagn\u00e9sique")
  expect_identical(r$levels$attachment[1], "simple")
  expect_identical(rp6_run(make_rp2008_example("rendisols"))$name, "rendisol")
  p <- make_rp2008_example("calcisols")
  h <- p$horizons; k <- which(!is.na(h$ca_cmol))
  for (i in k) p <- rp6_set(p, i, "mg_cmol", h$ca_cmol[i] / 3)
  expect_identical(rp6_run(p)$name, "calcisol calcimagn\u00e9sique")
})

test_that("decision 2: the S of the brunisols dystriques, pH over 5.0 and Al3+ under 2 cmol+/kg", {
  p <- make_rp2008_example("brunisols_dystriques")
  expect_identical(rp6_run(p)$name, "brunisol dystrique")
  expect_false(identical(rp6_run(rp6_set(p, 2, "ph_h2o", 4.5))$name, "brunisol dystrique"))
  expect_false(identical(rp6_run(rp6_set(p, 2, "al_kcl_cmol", 3))$name, "brunisol dystrique"))
  r <- rp6_run(rp6_set(p, 2, "al_kcl_cmol", NA))
  d <- r$trace$references[[which(vapply(r$trace$references, `[[`, "", "code") == "brunisols_dystriques")]]$degree
  expect_identical(d, "undecided")
})
