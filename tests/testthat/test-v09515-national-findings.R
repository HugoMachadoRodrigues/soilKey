# v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS items 5, 8, 10, 12, 14): the
# national findings of the equations of round 2.
#   * item 8: USDA Mollisols, base saturation to the depth of item I.2
#     (KST 13th ed., p. 70), with the L19 stand-in below a shallower sample;
#   * item 10: FAO 1974 oxic B, CEC 16 me or less per 100 g clay (p. 27);
#   * item 12: CSSC Rego subgroups count only the B horizons the edition
#     names (Bm, Btj, Bt for the Chernozems; Bg, Btjg for the Gleysols);
#   * item 5: SCSJ / CSCJ traces list the layers that satisfy each test;
#   * item 14: SiBCS B latossolico, criteria not recorded read as met and
#     said in the notes; B textural item (d), lamellae.

# ---- item 8: USDA Mollisols -------------------------------------------------

.v515_usda <- function(top, bottom, designation, bs, clay = 25, films = NA,
                       site = list()) {
  n <- length(top)
  rep_n <- function(v) rep_len(v, n)
  hz <- data.table::data.table(
    top_cm = top, bottom_cm = bottom, designation = designation,
    munsell_hue_moist = "10YR",
    munsell_value_moist = c(2, rep(5, n - 1)), munsell_value_dry = c(3, rep(7, n - 1)),
    munsell_chroma_moist = c(2, rep(4, n - 1)),
    oc_pct = c(3, rep(0.3, n - 1)), bs_pct = bs, clay_pct = rep_n(clay),
    sand_pct = 35, silt_pct = 100 - rep_n(clay) - 35,
    structure_type = c("granular", rep("subangular blocky", n - 1)),
    rupture_resistance = "slightly hard", caco3_pct = 0,
    clay_films_amount = rep_n(films))
  PedonRecord$new(site = c(list(id = "v515"), site),
                  horizons = ensure_horizon_schema(hz))
}

test_that("item 8: the Mollisol base saturation zone ends at 180 cm, not 150 cm", {
  testthat::skip_on_cran()
  # a profile described to 200 cm, no argillic horizon, no contact: the
  # zone is 0-180 cm; a base saturation below 50 at 160-200 cm fails it
  p <- .v515_usda(top = c(0, 25, 60, 120, 160), bottom = c(25, 60, 120, 160, 200),
                  designation = c("Ap", "Bw1", "Bw2", "C1", "C2"),
                  bs = c(80, 80, 80, 80, 40))
  bs <- soilKey:::.mollisol_bs_usda(p)
  expect_equal(bs$zone_cm[2], 180)
  expect_identical(bs$limit, "b")
  expect_false(bs$passed)
  # below 50 only under 180 cm: outside the zone, passes without inference
  q <- .v515_usda(top = c(0, 25, 60, 120, 185), bottom = c(25, 60, 120, 185, 200),
                  designation = c("Ap", "Bw1", "Bw2", "C1", "C2"),
                  bs = c(80, 80, 80, 80, 40))
  bq <- soilKey:::.mollisol_bs_usda(q)
  expect_true(bq$passed)
  expect_length(bq$inferences, 0L)
  # a base saturation below 50 between 150 and 180 cm is inside the zone
  # (a reading at 150 cm would have missed it)
  r <- .v515_usda(top = c(0, 25, 60, 150, 180), bottom = c(25, 60, 150, 180, 200),
                  designation = c("Ap", "Bw1", "Bw2", "C1", "C2"),
                  bs = c(80, 80, 80, 45, 80))
  expect_false(soilKey:::.mollisol_bs_usda(r)$passed)
})

test_that("item 8: a lithic contact shallower than 180 cm ends the zone", {
  testthat::skip_on_cran()
  p <- .v515_usda(top = c(0, 25, 60, 90), bottom = c(25, 60, 90, 120),
                  designation = c("Ap", "Bw", "C", "R"), bs = c(80, 80, 80, NA))
  bs <- soilKey:::.mollisol_bs_usda(p)
  expect_identical(bs$limit, "c")
  expect_equal(bs$zone_cm, c(0, 90))
  expect_true(bs$passed)
  # the zone reaches the contact: no stand-in
  expect_length(bs$inferences, 0L)
})

test_that("item 8: profile sampled above the zone, no contact: L19 stand-in, kept", {
  testthat::skip_on_cran()
  p <- .v515_usda(top = c(0, 25, 60, 100), bottom = c(25, 60, 100, 160),
                  designation = c("Ap", "Bw1", "Bw2", "C"), bs = c(80, 80, 80, 80))
  bs <- soilKey:::.mollisol_bs_usda(p)
  expect_true(bs$passed)
  expect_identical(bs$inferences, paste0("base saturation read at 160 cm, the deepest ",
                                         "horizon sampled, as a stand-in for 180 cm"))
})

# ---- item 10: FAO 1974 oxic B ------------------------------------------------

test_that("item 10: FAO 1974 oxic B, CEC 16 me per 100 g clay passes (<=, p. 27)", {
  testthat::skip_on_cran()
  ox <- function(cec) {
    h <- make_empty_horizons(3)
    cols <- list(top_cm = c(0, 20, 80), bottom_cm = c(20, 80, 200),
                 designation = c("A", "Bo", "C"), clay_pct = 40, silt_pct = 10,
                 sand_pct = 50, oc_pct = c(1.5, 0.5, 0.2), cec_cmol = c(8, cec, cec),
                 ca_cmol = 3.9 / 2, mg_cmol = 3.9 / 4, k_cmol = 3.9 / 8, na_cmol = 3.9 / 8,
                 al_kcl_cmol = 0, weatherable_minerals_pct = 1, bs_pct = 50)
    for (k in names(cols)) data.table::set(h, j = k, value = rep_len(cols[[k]], 3))
    suppressWarnings(PedonRecord$new(site = list(id = "ox"), horizons = h))
  }
  # 40 % clay: 6.4 cmol/kg soil is 16.0 me per 100 g clay
  expect_true(oxic_b_fao74(ox(6.4))$passed)
  expect_false(oxic_b_fao74(ox(6.44))$passed)
})

# ---- item 12: CSSC Rego subgroups --------------------------------------------

.v515_cssc <- function(h, site = list()) {
  site <- utils::modifyList(list(id = "t", country = "CA"), site)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
.v515_chern <- function(designation, top_cm = c(0, 18, 40), bottom_cm = c(18, 40, 90)) {
  n <- length(designation)
  list(designation = designation, top_cm = top_cm, bottom_cm = bottom_cm,
       munsell_hue_moist = rep("10YR", n),
       munsell_value_moist = c(2, rep(3, n - 2), 5), munsell_chroma_moist = c(2, rep(3, n - 1)),
       munsell_value_dry = c(4, rep(5, n - 2), 7), munsell_chroma_dry = c(2, rep(3, n - 1)),
       oc_pct = c(3, rep(1, n - 2), 0.4), n_total_pct = c(0.25, rep(0.09, n - 2), NA),
       bs_pct = c(95, rep(98, n - 2), 100), ca_cmol = rep(18, n), mg_cmol = rep(4, n),
       k_cmol = rep(1, n), na_cmol = rep(0.1, n), clay_pct = rep(25, n))
}
.v515_chern_site <- list(mean_annual_soil_temp_C = 4, soil_moisture_subclass = "subhumid")

test_that("item 12: Rego Chernozems count only a Bm, Btj or Bt", {
  testthat::skip_on_cran()
  nm <- function(...) classify_cssc3(.v515_cssc(.v515_chern(...), .v515_chern_site),
                                     on_missing = "silent")$name
  # a Bm or a Btj of 5 cm or more: Orthic, as before
  expect_identical(nm(c("Ah", "Bm", "Cca")), "Orthic Dark Brown Chernozem")
  expect_identical(nm(c("Ah", "Btj", "Cca")), "Orthic Dark Brown Chernozem")
  # a B that is none of them (here a Bk, 22 cm) does not count: Rego
  # (until 0.9.514 any B counted, and this was Orthic)
  expect_identical(nm(c("Ah", "Bk", "Cca")), "Rego Dark Brown Chernozem")
  # 3 cm of Bm over a Bk: the Bm is thinner than 5 cm
  expect_identical(nm(c("Ah", "Bm", "Bk", "Cca"), top_cm = c(0, 18, 21, 40),
                      bottom_cm = c(18, 21, 40, 90)), "Rego Dark Brown Chernozem")
  # the function itself
  p <- .v515_cssc(.v515_chern(c("Ah", "Bk", "Cca")), .v515_chern_site)
  expect_true(soilKey:::no_thick_b_cssc(p, min_cm = 5, kind = "chernozemic")$passed)
  expect_false(soilKey:::no_thick_b_cssc(p, min_cm = 5, kind = "any")$passed)
})

test_that("item 12: Rego Gleysols count only a Bg or Btjg", {
  testthat::skip_on_cran()
  gl <- function(designation) list(designation = designation,
    top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100), munsell_hue_moist = c("10YR", "2.5Y", "5Y"),
    munsell_value_moist = c(2, 5, 5), munsell_chroma_moist = c(1, 1, 2), clay_pct = c(20, 22, 20),
    oc_pct = c(5, 0.8, 0.4))
  nm <- function(d) classify_cssc3(.v515_cssc(gl(d)), on_missing = "silent")$name
  expect_identical(nm(c("Ah", "Bg", "Ckg")), "Orthic Humic Gleysol")
  expect_identical(nm(c("Ah", "Btjg", "Ckg")), "Orthic Humic Gleysol")
  expect_identical(nm(c("Ah", "Cg", "Ckg")), "Rego Humic Gleysol")
  # a B without a strong g is not the B of the Orthic Gleysols
  p <- .v515_cssc(gl(c("Ah", "Bmgj", "Ckg")))
  expect_true(soilKey:::no_thick_b_cssc(p, kind = "gleysolic")$passed)
  expect_false(soilKey:::no_thick_b_cssc(p, kind = "any")$passed)
  q <- .v515_cssc(gl(c("Ah", "Bg", "Ckg")))
  expect_false(soilKey:::no_thick_b_cssc(q, kind = "gleysolic")$passed)
})

test_that("item 12: the rules pass the kind of B to the Rego subgroups", {
  r <- load_rules("cssc3")
  kinds <- character(0)
  walk <- function(x) {
    if (is.list(x)) {
      if (!is.null(x$no_thick_b_cssc)) kinds <<- c(kinds, x$no_thick_b_cssc$kind %||% "any")
      for (y in x) walk(y)
    }
  }
  walk(r$subgroups)
  expect_true(length(kinds) >= 10L)
  expect_setequal(unique(kinds), c("chernozemic", "gleysolic"))
})

# ---- item 5: SCSJ / CSCJ traces ----------------------------------------------

test_that("item 5: the Andosol and humic-surface tests list the layers that satisfy them", {
  testthat::skip_on_cran()
  p <- make_scsj2017_example("andosol")
  # A1 0-20, A2 20-45, Bw 45-80 (kuroboku, top within 50 cm), C 80-110
  # (below 50 cm): the C is not counted
  expect_identical(as.integer(soilKey:::andosols_scsj(p)$layers), 1:3)
  hs <- soilKey:::humic_surface_scsj(p)
  expect_true(hs$passed)
  expect_identical(as.integer(hs$layers), 1:2)
  r <- classify_scsj2017(p)
  ev <- r$trace$great_groups$C$evidence[[1]]
  expect_identical(as.integer(ev$layers), 1:3)
  ev <- r$trace$subgroups$C6HU$evidence[[1]]
  expect_identical(as.integer(ev$layers), 1:2)
  q <- make_cscj2011_example("andosol")
  expect_identical(as.integer(soilKey:::andosols_cscj(q)$layers), 1:3)
})

# ---- item 14: SiBCS B latossolico and B textural -------------------------------

test_that("item 14: B latossolico criteria not recorded are read as met and noted", {
  testthat::skip_on_cran()
  p <- make_latossolo_canonical()
  bl <- B_latossolico(p)
  expect_true(bl$passed)
  # rock structure is not recorded: assumed, said in the notes
  expect_match(bl$notes, "item (c): rock structure not recorded", fixed = TRUE)
  # recorded under 5 %: tested, nothing assumed
  h <- data.table::copy(p$horizons)
  data.table::set(h, j = "rock_structure_pct", value = 0)
  q <- PedonRecord$new(site = p$site, horizons = h)
  bq <- B_latossolico(q)
  expect_true(bq$passed)
  expect_false(isTRUE(grepl("item (c)", bq$notes, fixed = TRUE)))
  # recorded 5 % or more in every B layer: no B latossolico
  data.table::set(h, j = "rock_structure_pct", value = 10)
  r <- PedonRecord$new(site = p$site, horizons = h)
  expect_false(isTRUE(B_latossolico(r)$passed))
  # weatherable minerals recorded at 4 % or more: excluded
  h2 <- data.table::copy(p$horizons)
  data.table::set(h2, j = "weatherable_minerals_pct", value = 6)
  expect_false(isTRUE(B_latossolico(PedonRecord$new(site = p$site, horizons = h2))$passed))
  # structure recorded as angular blocks: excluded
  h3 <- data.table::copy(p$horizons)
  data.table::set(h3, j = "structure_type", value = "angular blocky")
  expect_false(isTRUE(B_latossolico(PedonRecord$new(site = p$site, horizons = h3))$passed))
})

test_that("item 14: B textural item (d), lamellae of 15 cm or more in all", {
  testthat::skip_on_cran()
  hz <- function(lam) {
    h <- data.table::data.table(
      designation = c("A", "Bw", "C"), top_cm = c(0, 30, 120), bottom_cm = c(30, 120, 200),
      clay_pct = c(6, 7, 5), silt_pct = c(4, 4, 3), sand_pct = c(90, 89, 92),
      lamellae_cumulative_cm = c(NA, lam, NA))
    PedonRecord$new(site = list(id = "lam", country = "BR"),
                    horizons = ensure_horizon_schema(h))
  }
  r <- B_textural(hz(16))
  expect_true(r$passed)
  expect_identical(r$layers, 2L)
  expect_equal(r$evidence$item_d_lamellae$lamellae_cm, 16)
  expect_false(isTRUE(B_textural(hz(10))$passed))
})
