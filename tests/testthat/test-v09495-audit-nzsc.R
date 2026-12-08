# v0.9.495 -- the audit of the New Zealand Soil Classification (4th ed.) in
# soilKey 0.9.478 (book audit nzsc.md, 2026-12-06), as Hugo decided it on
# 2026-12-08: class (a) defects fixed, decisions taken at the recommended
# option, and the Gley reading of a Bw with low chroma and a positive Childs'
# test from the book's exercises. Profiles built from the package examples.

.nz_mod <- function(p, ...) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  a <- list(...)
  for (k in names(a)) h[[k]] <- a[[k]]
  q$horizons <- ensure_horizon_schema(h)
  q
}
.nz_rows <- function(site = list(id = "t", country = "NZ", designation_system = "nzsc",
                                 drainage_class = "well drained"), ...) {
  h <- list(...)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
.nz_order <- function(p) classify_nzsc4(p, on_missing = "silent")$rsg_or_order

# ---- the book's exercise: measured colours and Childs' test over the letter ----

test_that("a Bw of low chroma with a positive Childs' test opens the Gley Soils", {
  g <- make_nzsc4_example("gley")
  bw <- .nz_mod(g, designation = c("Ap", "Bw1", "Bw2", "BCg", "Cg"))
  expect_identical(.nz_order(bw), "Gley Soils")
  r <- gley_soils_nzsc(bw)
  expect_true(isTRUE(r$passed))
  expect_identical(r$evidence$reductimorphic_by_measurement, c("Bw1", "Bw2"))
  expect_match(r$notes, "Childs")
  # without Childs' test the letter decides: not reductimorphic
  nc <- .nz_mod(bw, childs_test = NA_character_)
  expect_false(isTRUE(gley_soils_nzsc(nc)$passed))
  expect_false(identical(.nz_order(nc), "Gley Soils"))
  # a negative test does not open it either
  neg <- .nz_mod(bw, childs_test = c(NA, "negative", "negative", NA, NA))
  expect_false(isTRUE(gley_soils_nzsc(neg)$passed))
  # an eluvial horizon's low chroma is left out
  x <- .nzsc_horizons(.nz_mod(bw, designation = c("Ap", "E", "Bw2", "BCg", "Cg")))
  expect_false(.nzsc_reductimorphic_rows(x)[2])
})

# ---- A3: Semiarid 150 cm for sandy-skeletal, by thickness ----

test_that("A3: a predominantly sandy-skeletal profile reads carbonate to 150 cm", {
  p <- .nz_rows(designation = c("Ap", "Bw", "C1", "Ck"), top_cm = c(0, 20, 50, 100),
                bottom_cm = c(20, 50, 100, 140), field_texture = "silt loam",
                clay_pct = 15, silt_pct = 65, sand_pct = 20, coarse_fragments_pct = c(40, 50, 60, 60),
                munsell_hue_moist = c("10YR", "10YR", "2.5Y", "2.5Y"), munsell_value_moist = c(3, 5, 6, 6),
                munsell_chroma_moist = c(2, 4, 3, 3), structure_grade = c("weak", "weak", "structureless", "structureless"),
                structure_type = c("granular", "blocky", "massive", "massive"),
                secondary_carbonates_pct = c(0, 0, 0, 10), effervescence_class = c("none", "none", "none", "strong"),
                ph_h2o = c(6.5, 6.8, 7.0, 8.2), phosphate_retention_pct = c(20, 18, 15, 10), oc_pct = c(2, 0.5, 0.2, 0.1))
  r <- semiarid_soils_nzsc(p)
  expect_true(isTRUE(r$passed))
  expect_true(isTRUE(r$evidence$sandy_or_skeletal))
  # the same with few fragments: 90 cm, no pedogenic carbonate within it
  q <- .nz_mod(p, coarse_fragments_pct = c(5, 5, 5, 5))
  expect_false(isTRUE(semiarid_soils_nzsc(q)$evidence$sandy_or_skeletal))
  expect_false(isTRUE(semiarid_soils_nzsc(q)$passed))
  # predominance is by thickness: a thin sandy row over thick loamy rows is not
  expect_false(.nzsc_predominant(.nzsc_horizons(q), c(TRUE, FALSE, FALSE, FALSE), 0, 150))
})

# ---- A5, C7: coarse fragments not recorded ----

test_that("A5, C7: unrecorded fragments are none, unless a texture word shows them", {
  h <- data.table::data.table(coarse_fragments_pct = c(NA, NA, 10, NA, NA),
                              coarse_fragments_noted = c(NA, "gravelly", NA, NA, NA),
                              weathering_stage = c(NA, NA, NA, "completely weathered", NA),
                              gravel_pct = c(NA, NA, NA, NA, 5))
  expect_identical(.nzsc_coarse_fragments(h), c(0, NA, 10, NA, NA))
  # vitric material: the sand and glass decide when fragments are not recorded
  pu <- .nz_mod(make_nzsc4_example("pumice"), coarse_fragments_pct = NA_real_)
  v <- .nzsc_vitric_rows(.nzsc_horizons(pu))
  expect_false(anyNA(v))
  expect_identical(.nz_order(pu), "Pumice Soils")
  # a gravelly row of unknown amount leaves the coarse-fragment route open
  pg <- .nz_mod(pu, sand_pct = c(55, 70, 30, 30), volcanic_glass_pct = c(45, 60, 10, 10),
                coarse_fragments_noted = c(NA, NA, "gravelly", "gravelly"))
  expect_true(is.na(.nzsc_vitric_rows(.nzsc_horizons(pg))[3]))
})

# ---- A6, A1: weathering of rock fragments; Granular 2(a) ----

test_that("A6: the order key reads the weathering of rock fragments", {
  gr <- make_nzsc4_example("granular")
  cw <- .nz_mod(gr, coarse_fragments_pct = c(0, 10, 10, 10),
                weathering_stage = c(NA, "completely weathered", "completely weathered", "completely weathered"))
  expect_true(isTRUE(granular_soils_nzsc(cw)$passed))
  sw <- .nz_mod(cw, weathering_stage = c(NA, "slightly weathered", "slightly weathered", "slightly weathered"))
  expect_false(isTRUE(granular_soils_nzsc(sw)$passed))
  un <- .nz_mod(cw, weathering_stage = NA_character_)
  expect_true(is.na(granular_soils_nzsc(un)$passed))
  # A1: highly (not very highly) weathered fragments do not pass (printed edition)
  hw <- .nz_mod(cw, weathering_stage = c(NA, "highly weathered", "highly weathered", "highly weathered"))
  expect_false(isTRUE(granular_soils_nzsc(hw)$passed))
  expect_identical(.nzsc_frag_very_weathered(data.table::data.table(
    weathering_stage = c("very highly weathered", "moderately weathered", NA, NA),
    weathered_fragments_pct = c(NA, NA, 0, 50))), c(TRUE, FALSE, FALSE, NA))
  expect_identical(.nzsc_frag_weathered(data.table::data.table(
    weathering_stage = c("fresh", "weathered", NA, NA),
    weathered_fragments_pct = c(NA, NA, 30, NA))), c(FALSE, TRUE, TRUE, NA))
  # Melanic 4(a): very highly weathered fragments do not count
  me <- make_nzsc4_example("melanic")
  x <- .nz_mod(me, munsell_value_moist = c(2, 3, 3, NA), field_texture = c("clay loam", "clay", "clay", NA),
               clay_pct = c(34, 45, 45, NA), weathering_stage = c(NA, "completely weathered", "completely weathered", NA))
  expect_false(isTRUE(melanic_soils_nzsc(x)$evidence$b_part))
  y <- .nz_mod(x, weathering_stage = NA_character_)
  expect_true(isTRUE(melanic_soils_nzsc(y)$evidence$b_part))
})

test_that("A1: Granular 2(a) reads a reductimorphic horizon within 30 cm only", {
  gr <- make_nzsc4_example("granular")
  # coarse peds (no fine polyhedra) and a Bg from 32 cm under an A to 25 cm:
  # within 15 cm of the A base, deeper than 30 cm
  p <- .nz_mod(gr, designation = c("Ah", "Bw(h)1", "Bw(h)g2", "BC"), top_cm = c(0, 25, 32, 95),
               bottom_cm = c(25, 32, 95, 130), ped_size_max_mm = c(5, 60, 60, 60))
  expect_false(isTRUE(granular_soils_nzsc(p)$passed))
  q <- .nz_mod(p, designation = c("Ah", "Bw(h)g1", "Bw(h)g2", "BC"))
  expect_true(isTRUE(granular_soils_nzsc(q)$passed))
})

# ---- A2: Anthropic 2 ----

test_that("A2: manufactured material must lie under more than 30 cm", {
  p <- .nz_rows(designation = c("Ap", "eC1", "eC2"), top_cm = c(0, 30, 60), bottom_cm = c(30, 60, 110),
                field_texture = "loam", artefacts_pct = c(0, 80, 80), layer_origin = c(NA, "fill", "fill"))
  expect_false(isTRUE(anthropic_soils_nzsc(p)$passed))
  q <- .nz_mod(p, top_cm = c(0, 31, 60), bottom_cm = c(31, 60, 110))
  expect_true(isTRUE(anthropic_soils_nzsc(q)$passed))
})

# ---- A4: distinct topsoil in transitional horizons ----

test_that("A4: an AB is judged as a distinct topsoil by colour and thickness", {
  p <- .nz_rows(designation = c("AB", "C"), top_cm = c(0, 15), bottom_cm = c(15, 80),
                munsell_value_moist = c(3, 5), munsell_chroma_moist = c(2, 3))
  expect_identical(.nzsc_distinct_topsoil_rows(.nzsc_horizons(p)), c(TRUE, FALSE))
  q <- .nz_mod(p, munsell_value_moist = c(5, 5), munsell_chroma_moist = c(3, 3))
  expect_identical(.nzsc_distinct_topsoil_rows(.nzsc_horizons(q)), c(FALSE, FALSE))
})

# ---- A7: undecided top row ----

test_that("A7: an undesignated top row is read as organic and as mineral", {
  b <- make_nzsc4_example("brown")
  h <- data.table::copy(b$horizons)
  top <- h[1L, ]; top$designation <- NA_character_; top$top_cm <- 0; top$bottom_cm <- 3
  top$oc_pct <- NA_real_
  h$top_cm <- h$top_cm + 3; h$bottom_cm <- h$bottom_cm + 3
  p <- b$clone(deep = TRUE); p$horizons <- ensure_horizon_schema(rbind(top, h))
  x <- .nzsc_horizons(p)
  expect_true(is.na(x$ms))
  expect_identical(x$ms_opts, c(0, 3))
  r <- brown_soils_nzsc(p)
  expect_true(isTRUE(r$passed))
  expect_identical(r$evidence$mineral_surface_choices_cm, c(0, 3))
  expect_identical(.nz_order(p), "Brown Soils")
  expect_null(.nzsc_state$ms_pick)
})

# ---- A8: Brown part 2 below a discontinuity ----

test_that("A8: Brown part 2 leaves out B horizons below a discontinuity", {
  p <- .nz_rows(designation = c("Ah", "Bw", "2Bw"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 90),
                field_texture = "silt loam", munsell_hue_moist = c("10YR", "2.5Y", "7.5YR"),
                munsell_value_moist = c(3, 5, 5), munsell_chroma_moist = c(2, 3, 6),
                structure_grade = c("moderate", "moderate", "moderate"), structure_type = c("granular", "blocky", "blocky"),
                phosphate_retention_pct = c(30, 20, 20))
  expect_false(isTRUE(brown_soils_nzsc(p)$evidence$colour_or_sandy))
  q <- .nz_mod(p, designation = c("Ah", "Bw1", "Bw2"))
  expect_true(isTRUE(brown_soils_nzsc(q)$evidence$colour_or_sandy))
})

# ---- A9, A10: Melanic ----

test_that("A9: an unrecorded ped size leaves 'less than 60 mm' undecided", {
  me <- .nz_mod(make_nzsc4_example("melanic"), ped_size_max_mm = NA_real_)
  expect_true(is.na(melanic_soils_nzsc(me)$evidence$dark_a))
})

test_that("A10: a rock named only as a minor part leaves the parent material undecided", {
  me <- make_nzsc4_example("melanic")
  f <- function(pm) { q <- me$clone(deep = TRUE); q$site$parent_material <- pm
    q <- .nz_mod(q, rock_origin = NA_character_); .nzsc_melanic_parent(q, .nzsc_horizons(q)) }
  expect_true(is.na(f("schist and minor basic volcanic alluvium")))
  expect_true(is.na(f("andesitic ash with basalt")))
  expect_true(f("basalt"))
  expect_true(f("loess over basalt"))
  expect_false(f("greywacke"))
})

# ---- B1, B2: groups ----

test_that("B1: the Aged-argillic Semiarid colour needs a part 10 cm thick", {
  p <- .nz_rows(designation = c("Ap", "Bt1", "Bt2", "Bt3", "Bk"), top_cm = c(0, 20, 60, 66, 90),
                bottom_cm = c(20, 60, 66, 90, 120), field_texture = "silt loam",
                munsell_hue_moist = c("10YR", "10YR", "7.5YR", "10YR", "2.5Y"), munsell_value_moist = c(3, 5, 5, 5, 6),
                munsell_chroma_moist = c(2, 4, 6, 4, 3))
  expect_false(isTRUE(aged_argillic_semiarid_nzsc(p)$passed))
  q <- .nz_mod(p, top_cm = c(0, 20, 60, 72, 90), bottom_cm = c(20, 60, 72, 90, 120))
  expect_true(isTRUE(aged_argillic_semiarid_nzsc(q)$passed))
})

test_that("B2: measured volcanic glass decides tephric material", {
  p <- .nz_rows(designation = c("Ah", "C1", "C2", "C3"), top_cm = c(0, 20, 50, 80), bottom_cm = c(20, 50, 80, 120),
                layer_origin = c("tephra", "tephra alluvium", "greywacke alluvium", "tephra"),
                volcanic_glass_pct = c(5, 25, 50, NA))
  expect_identical(.nzsc_tephric_rows(p, .nzsc_horizons(p)), c(FALSE, TRUE, TRUE, TRUE))
})

# ---- B3: names of the printed edition ----

test_that("B3: Acidic Organic and Mottled-argillic Fragic Pallic names", {
  r <- load_rules("nzsc4")
  all_sub <- unlist(lapply(r$subgroups, function(g) vapply(g, function(s) paste(s$code, s$name, sep = "="), "")))
  expect_true("OFA=Acidic Fibric Organic Soils" %in% all_sub)
  expect_true("OMA=Acidic Mesic Organic Soils" %in% all_sub)
  expect_true("OHA=Acidic Humic Organic Soils" %in% all_sub)
  expect_true("PXMJ=Mottled-argillic Fragic Pallic Soils" %in% all_sub)
  expect_true(any(grepl("^AMZ=", all_sub)))
})

# ---- B4: withdrawn 3rd-edition codes ----

test_that("B4: BFAC and BFAL are withdrawn, read at order and group only", {
  a <- .nsd_nzsc_reference("BFAC [Acidic Allophanic Firm Brown Soil]")
  expect_identical(c(a$order, a$group, a$subgroup), c("B", "BF", NA))
  b <- .nsd_nzsc_reference("BFAL")
  expect_identical(c(b$code, b$group, b$subgroup), c("BFAL", "BF", NA))
})

# ---- C1, C2, C3: the NSD's older notation ----

test_that("C1, C2, C3: forest floor, Roman prefixes and leftover forms", {
  d <- .nsd_designation(c("L&F", "F", "F2", "LFH", "H", "H", "IIC", "(II)B", "(B)1", "IIuC", "B2g"),
                        rep(NA, 11), poorly = c(NA, NA, NA, NA, FALSE, TRUE, NA, NA, NA, NA, NA))$designation
  expect_identical(d, c("L", "Lm", "Lm", "L", "Lh", "O", "2C", "2B", "Bw1", "2uC", "Bg2"))
  f <- .nsd_designation(c("O", "O", "B2g", "x", "x", "x"), c("H", "H", "B2g", "AG", "BW1", "OH"),
                        poorly = c(FALSE, TRUE, NA, NA, NA, NA))$designation
  expect_identical(f, c("Lh", "O", "Bg2", "Ag", "Bw1", "Oh"))
  # the parser reads the results
  x <- .nzsc_designations(c("Lm", "2C", "2uC", "Bg2"), list(country = "NZ"))
  expect_true(all(x$known))
})

# ---- C9: podzolic-B in an undesignated row ----

test_that("C9: an undesignated row with no E above may be a Bh", {
  p <- .nz_rows(designation = NA_character_, top_cm = c(0, 10, 30), bottom_cm = c(10, 30, 80),
                munsell_value_moist = c(2, 3, 6), munsell_chroma_moist = c(1, 2, 4), oc_pct = c(8, 3, 0.2),
                ph_h2o = 4.5)
  v <- .nzsc_podzolic_b_rows(.nzsc_horizons(p))
  expect_identical(v, c(NA, NA, FALSE))
  expect_true(is.na(podzol_soils_nzsc(p)$passed))
  # pale or carbon-poor rows are ruled out
  q <- .nz_mod(p, oc_pct = c(0.5, 0.5, 0.2))
  expect_identical(.nzsc_podzolic_b_rows(.nzsc_horizons(q)), c(FALSE, FALSE, FALSE))
})

# ---- C10: Band ----

test_that("C10: Band is a B horizon, not a sodic densipan", {
  x <- .nzsc_designations(c("Band", "Bw"), list(country = "NZ"))
  expect_identical(x$role, c("B", "B"))
  expect_false(x$n[1]); expect_false(x$d[1])
})

# ---- C13: which attribute blocks which class ----

test_that("C13: missing_data says which attributes leave which class undecided", {
  r <- classify_nzsc4(make_nzsc4_example("podzol"), on_missing = "silent")
  bc <- attr(r$missing_data, "by_class")
  expect_type(bc, "list")
  expect_true(all(sub(":.*$", "", names(bc)) %in% c("orders", "groups", "subgroups")))
  expect_true(any(r$provisional_because %in% names(bc)))
})

# ---- C6, C7, C8: the NSD reader ----

test_that("C6, C7, C8: stones by weight, stony words and fluvial genesis are read", {
  skip_on_cran()
  dir <- file.path(tempdir(), "nsd_v09495"); dir.create(dir, showWarnings = FALSE)
  w <- function(name, d) utils::write.csv(d, file.path(dir, name), row.names = FALSE, na = "")
  w("dm_surveydataset.csv", data.frame(id = "1", name = "Made-up", code = "MU"))
  w("cl_concept.csv", data.frame(tablename = "sd_soil", columnname = "classifier_nzsc", conceptid = "1",
                                 code = "RFT", name = "Typic Fluvial Recent Soil"))
  w("sa_site.csv", data.frame(id = "1", sa_site_id = "s1", nsdridentifier = "n1", identifier = "SBX"))
  w("sd_soil.csv", data.frame(sa_site_id = "s1", sd_soil_id = "p1", classifier_nzsc = "RFT",
                              profiledrainage = "well"))
  w("sd_horizon.csv", data.frame(sd_soil_id = "p1", sd_horizon_id = c("h1", "h2", "h3"),
                                 designation = c("Ah", "C1", "C2"), horizondepth_minval = c(0, 20, 50),
                                 horizondepth_maxval = c(20, 50, 90), horizondepth_maxop = "<=",
                                 texture_value = "silt loam",
                                 texture_legacy_texturemodifier = c(NA, "gravelly", "stony")))
  w("lc_landscape.csv", data.frame(sa_site_id = "s1", lc_landscape_id = "l1", landform = "terrace",
                                   landformgenesis = "fluvial"))
  w("sa_sample.csv", data.frame(id = "1", sa_site_id = "s1", sa_laboratorysample_id = "x1-lab",
                                sa_sample_id = "x1", field_samplingdepth_minval = 50,
                                field_samplingdepth_maxval = 90, lab_samplingdepth_minval = NA,
                                lab_samplingdepth_maxval = NA, sd_horizon_id_est = "h3"))
  w("ob_observation.csv", data.frame(sa_sample_lab_id = "x1-lab", ob_observation_id = "o1",
                                     method = NA, propertytypename = "stones", result_op = "=",
                                     result_val = "40"))
  p <- read_nsd_pedons(dir)$SBX
  h <- p$horizons
  # 40 % w/w at 1.3 g/cm3: 40 / 2.65 / (40 / 2.65 + 60 / 1.3) = 24.6 % v/v
  expect_equal(h$coarse_fragments_pct[3], 24.6, tolerance = 0.05)
  expect_equal(h$coarse_fragments_wt_pct[3], 40)
  expect_identical(h$coarse_fragments_noted, c(NA, "gravelly", "stony"))
  expect_identical(.nzsc_coarse_fragments(h), c(0, NA, 24.6))
  expect_identical(p$site$landform_genesis, "fluvial")
  x <- .nzsc_horizons(p)
  expect_true(.nzsc_fluvial(p, x, 0))
  g <- p$clone(deep = TRUE); g$site$landform_genesis <- "glacio-fluvial"
  g$horizons$layer_origin <- NA_character_
  expect_false(.nzsc_fluvial(g, .nzsc_horizons(g), 0))
})
