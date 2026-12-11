# =============================================================================
# v0.9.510 (Hugo, 2026-12-09, ie_sis2014) -- the Irish Soil Classification
# (Simo et al. 2014, Irish SIS Final Technical Report 10). Synthetic profiles
# only: the examples key to their subgroups, and the thresholds of the text
# are tested just inside and just outside.
# =============================================================================

ie_pedon <- function(h, site = list()) {
  site <- utils::modifyList(list(id = "ie-test", country = "IE", designation_system = "ie_sis"), site)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
ie_crit <- function(p, name) soilKey:::.ie_analyse_compute(p)[[name]]$value
ie_codes <- function(p) {
  r <- classify_ie_sis2014(p, on_missing = "silent")
  lv <- r$levels
  if (!is.data.frame(lv) || !nrow(lv)) return(character(0))
  lv$code
}
ie_with <- function(group, rows = NULL, ...) {
  p <- make_ie_sis2014_example(group)
  ch <- list(...)
  for (k in names(ch)) {
    if (is.null(rows)) p$horizons[[k]] <- ch[[k]] else data.table::set(p$horizons, rows, k, ch[[k]])
  }
  p
}

test_that("the system is registered with order 23 and its rules validate", {
  s <- soilkey_systems()
  expect_true("ie_sis2014" %in% s$id)
  expect_equal(as.numeric(soilKey:::.system_get("ie_sis2014")$order), 23)
  expect_identical(soilKey:::.system_resolve("irish_sis"), "ie_sis2014")
  rules <- load_rules("ie_sis2014")
  expect_length(rules$great_groups, 11L)
  v <- soilKey:::.validate_rules("ie_sis2014")
  expect_gt(v$n, 0L)
  expect_equal(v$missing, character(0))
})

test_that("Table 2 has 67 subgroup codes under the 11 great groups", {
  y <- yaml::read_yaml(system.file("rules", "ie_sis2014", "subgroups", "ie.yaml", package = "soilKey"))
  codes <- unlist(lapply(y$subgroups, function(l) vapply(l, `[[`, "", "code")))
  expect_length(codes, 67L)
  expect_false(anyDuplicated(codes) > 0)
  expect_true(all(c("01.1.0", "01.9.0", "05.7.2", "08.4.3", "11.5.6") %in% codes))
  expect_false("08.4.0" %in% codes)
  expect_false("02.9.0" %in% codes)
})

test_that("each example keys to its intended subgroup with grade A", {
  want <- c(ombrotrophic = "01.1.0", minerotrophic = "02.7.0", rendzina = "03.6.0",
            lithosol = "04.1.0", alluvial = "05.0.0", groundwater_gley = "06.6.0",
            surface_water_gley = "07.0.0", podzol = "08.6.0", brown_podzolic = "09.0.0",
            luvisol = "10.0.0", brown_earth = "11.0.0")
  for (g in names(want)) {
    r <- classify_ie_sis2014(make_ie_sis2014_example(g), on_missing = "silent")
    expect_identical(r$levels$code[r$levels$level == "subgroups"], want[[g]], info = g)
    expect_identical(r$rsg_or_order, r$levels$name[1], info = g)
    expect_identical(r$evidence_grade, "A", info = g)
    expect_identical(r$system_id, "ie_sis2014", info = g)
  }
})

test_that("pH 4.0 in CaCl2 is minerotrophic, 3.9 ombrotrophic (item 5)", {
  p <- ie_with("ombrotrophic", ph_cacl2 = c(3.3, 3.4, 3.9))
  expect_true(ie_crit(p, "ombrotrophic"))
  p <- ie_with("ombrotrophic", ph_cacl2 = c(3.3, 3.4, 4.0))
  expect_false(ie_crit(p, "ombrotrophic"))
  expect_identical(ie_codes(p)[1], "02")
  # in water the limit is 4.5
  p <- ie_with("ombrotrophic", ph_cacl2 = NA_real_, ph_h2o = c(3.9, 4.0, 4.4))
  expect_true(ie_crit(p, "ombrotrophic"))
  p <- ie_with("ombrotrophic", ph_cacl2 = NA_real_, ph_h2o = c(3.9, 4.0, 4.5))
  expect_false(ie_crit(p, "ombrotrophic"))
})

test_that("40 cm of peat within 80 cm make a peat soil, summed (item 4)", {
  base <- list(designation = c("Oh", "Oh", "Bg", "Oh", "Cg"), top_cm = c(0, 20, 25, 50, 65),
               bottom_cm = c(20, 25, 50, 65, 100), oc_pct = c(40, 40, 1, 40, 0.5),
               clay_pct = c(NA, NA, 20, NA, 20), ph_cacl2 = 5,
               munsell_hue_moist = c("10YR", "10YR", "5Y", "10YR", "5Y"),
               munsell_value_moist = c(2, 2, 5, 2, 5), munsell_chroma_moist = c(1, 1, 1, 1, 1))
  expect_true(ie_crit(ie_pedon(base), "organic"))           # 25 + 15 = 40
  b2 <- base; b2$top_cm[4] <- 51; b2$bottom_cm[3] <- 51
  expect_false(ie_crit(ie_pedon(b2), "organic"))             # 25 + 14
  # loss on ignition: OC 0.5 to 0.58 of LOI, against OC > 20 %
  one <- function(loi) ie_pedon(list(designation = c("O", "C"), top_cm = c(0, 60), bottom_cm = c(60, 100),
                                     loi_pct = c(loi, 2), clay_pct = c(NA, 20)))
  expect_true(ie_crit(one(45), "organic"))
  expect_true(is.na(ie_crit(one(38), "organic")))
  expect_false(ie_crit(one(30), "organic"))
})

test_that("rock at 30 cm is shallow, at 31 cm not (item 6)", {
  sh <- function(r) ie_pedon(list(designation = c("A", "R"), top_cm = c(0, r), bottom_cm = c(r, r + 20),
                                  clay_pct = c(20, NA), oc_pct = c(3, NA), caco3_pct = c(0, NA),
                                  coarse_fragments_pct = c(10, NA)))
  expect_true(ie_crit(sh(30), "shallow"))
  expect_false(ie_crit(sh(31), "shallow"))
})

test_that("CaCO3 2.0 % makes the Rendzina, 1.9 % the Lithosol (item 7)", {
  p <- ie_with("rendzina", caco3_pct = c(2.0, NA), effervescence_class = NA_character_)
  expect_identical(ie_codes(p)[1], "03")
  p <- ie_with("rendzina", caco3_pct = c(1.9, NA), effervescence_class = NA_character_)
  expect_identical(ie_codes(p)[1], "04")
})

test_that("Bw(g) is not gleyed; Bg within 40 cm is (items 9, 23)", {
  be <- make_ie_sis2014_example("brown_earth")
  be$horizons$designation[2] <- "Bw(g)"
  be$horizons$munsell_hue_moist[2] <- "5YR"
  be$horizons$redoximorphic_features_pct[2] <- 5
  expect_false(ie_crit(be, "gley40"))
  be$horizons$designation[2] <- "Bg"
  expect_true(ie_crit(be, "gley40"))
  # 10YR needs chroma 2 or less
  p <- ie_with("brown_earth", designation = c("Ap", "Bg", "C"), munsell_chroma_moist = c(3, 3, 4))
  expect_false(ie_crit(p, "gley40"))
  p <- ie_with("brown_earth", designation = c("Ap", "Bg", "C"), munsell_chroma_moist = c(3, 2, 4))
  expect_true(ie_crit(p, "gley40"))
})

test_that("the Bg colours of p. 23: pale matrix with common prominent mottles (item 9)", {
  bg <- function(hue, val, chroma, pct, contrast)
    ie_with("brown_earth", designation = c("Ap", "B", "C"), munsell_hue_moist = c("10YR", hue, "10YR"),
            munsell_value_moist = c(3, val, 5), munsell_chroma_moist = c(3, chroma, 4),
            redoximorphic_features_pct = c(0, pct, 0), mottle_contrast = c(NA, contrast, NA))
  expect_true(ie_crit(bg("10YR", 6, 4, 10, "prominent"), "gley40"))
  expect_false(ie_crit(bg("10YR", 6, 4, 10, "distinct"), "gley40"))
  expect_false(ie_crit(bg("10YR", 6, 4, 3, "prominent"), "gley40"))   # few mottles
  expect_false(ie_crit(bg("7.5YR", 4, 4, 25, "prominent"), "gley40")) # ochreous matrix
  expect_true(ie_crit(bg("7.5YR", 4, 2, 5, "distinct"), "gley40"))    # chroma 2, distinct
  expect_false(ie_crit(bg("7.5YR", 4, 2, 5, NA), "gley40"))           # contrast not recorded
  expect_true(ie_crit(bg("5YR", 4, 4, 10, "distinct"), "gley40"))     # reddish parent material
})

test_that("no CaCO3 and no reaction recorded is not calcareous, with a note (item 21)", {
  p <- ie_with("brown_earth", caco3_pct = NA_real_)
  expect_false(ie_crit(p, "calcareous"))
  r <- classify_ie_sis2014(p, on_missing = "silent")
  expect_identical(r$levels$code[2], "11.0.0")
  expect_true(any(grepl("item 21", r$warnings)))
})

test_that("groundwater and slowly permeable layers part the gleys (items 8, 11)", {
  p <- make_ie_sis2014_example("groundwater_gley")
  expect_identical(ie_codes(p)[1], "06")
  p$site$groundwater_kind <- "none observed"
  p$site$groundwater_depth_cm <- NULL
  expect_true(is.na(ie_crit(p, "slowly_permeable")) || isTRUE(ie_crit(p, "slowly_permeable")))
  p$horizons$designation[2] <- "Btg"
  p$horizons$packing_degree <- c(NA, "high", "high")
  expect_identical(ie_codes(p)[1], "07")
  # river alluvium decides before the gley groups
  expect_identical(ie_codes(make_ie_sis2014_example("alluvial"))[1], "05")
})

test_that("an albic E parts Podzols from Brown Podzolics: value 5 yes, 4 no (item 13)", {
  p <- make_ie_sis2014_example("podzol")
  expect_true(ie_crit(p, "albic_e"))
  p$horizons$munsell_value_moist[2] <- 4
  expect_false(ie_crit(p, "albic_e"))
  expect_identical(ie_codes(p)[1], "09")
})

test_that("the clay increase of the Luvisol: ratio 1.2 and 3 points (item 14)", {
  lv <- function(e, b) ie_with("luvisol", clay_pct = c(e, e, b, 20), clay_films_amount = NA_character_)
  expect_true(ie_crit(lv(15, 18), "clay_increase"))    # 18 / 15 = 1.2
  expect_false(ie_crit(lv(15, 17.9), "clay_increase"))
  expect_true(ie_crit(lv(14, 17), "clay_increase"))    # + 3 points under 15 %
  expect_false(ie_crit(lv(14, 16.9), "clay_increase"))
  expect_identical(ie_codes(lv(15, 17.9))[1], "11")
})

test_that("pyrophosphate decides the Bs; oxalate and designation cap at C (item 12)", {
  p <- make_ie_sis2014_example("brown_podzolic")
  expect_true(ie_crit(p, "fe_al"))
  p$horizons$fe_pyro_pct <- NA_real_; p$horizons$al_pyro_pct <- NA_real_
  p$horizons$fe_ox_pct <- c(0.2, 1.2, 0.4, 0.2); p$horizons$al_ox_pct <- c(0.1, 0.6, 0.2, 0.1)
  r <- classify_ie_sis2014(p, on_missing = "silent")
  expect_identical(r$levels$code[1], "09")
  expect_identical(r$evidence_grade, "C")
  expect_true(any(grepl("Provisional readings", r$warnings)))
  p$horizons$fe_ox_pct <- NA_real_; p$horizons$al_ox_pct <- NA_real_
  r <- classify_ie_sis2014(p, on_missing = "silent")
  expect_identical(r$levels$code[1], "09")
  expect_identical(r$evidence_grade, "C")
})

test_that("the humose line of Annex III: at 20 % clay 4.5 % OC (item 20)", {
  hu <- function(oc) ie_with("brown_earth", designation = c("Ah", "Bw", "C"), top_cm = c(0, 20, 60),
                             bottom_cm = c(20, 60, 100), oc_pct = c(oc, 0.8, 0.3),
                             clay_pct = c(20, 23, 20), munsell_value_moist = c(2, 4, 5),
                             munsell_chroma_moist = c(2, 4, 4))
  expect_true(ie_crit(hu(4.5), "humic"))
  expect_false(ie_crit(hu(4.49), "humic"))
  expect_identical(ie_codes(hu(4.5))[2], "11.6.0")
})

test_that("histic: 7.5 cm of surface peat yes, 7 no; 40 cm is a peat soil (item 19)", {
  hi <- function(t) ie_pedon(list(designation = c("Oh", "Bw", "C"), top_cm = c(0, t, 60),
                                  bottom_cm = c(t, 60, 100), oc_pct = c(35, 1, 0.3),
                                  clay_pct = c(NA, 20, 20), caco3_pct = 0, ph_cacl2 = 5,
                                  munsell_hue_moist = "10YR", munsell_value_moist = c(2, 4, 5),
                                  munsell_chroma_moist = c(1, 4, 4), redoximorphic_features_pct = 0),
                             list(parent_material = "glacial till"))
  expect_true(ie_crit(hi(7.5), "histic"))
  expect_false(ie_crit(hi(7), "histic"))
  expect_true(ie_crit(hi(39), "histic"))
  expect_true(ie_crit(hi(40), "organic"))
  expect_identical(ie_codes(hi(40))[1], "02")
})

test_that("calcareous subsurface within 40 cm (item 21) and a composed code (item 17)", {
  p <- ie_with("brown_earth", caco3_pct = c(0, 2.0, 10))
  expect_true(ie_crit(p, "calcareous"))
  expect_identical(ie_codes(p)[2], "11.5.0")
  p <- ie_with("brown_earth", caco3_pct = c(0, 1.9, 10), top_cm = c(0, 25, 41), bottom_cm = c(25, 41, 100))
  expect_false(ie_crit(p, "calcareous"))
  # humic and calcareous: 11.5.6, a code of Table 2
  p <- ie_with("brown_earth", designation = c("Ah", "Bw", "C"), oc_pct = c(6, 0.8, 0.3),
               munsell_value_moist = c(2, 4, 5), munsell_chroma_moist = c(2, 4, 4), caco3_pct = c(0, 5, 10))
  expect_identical(ie_codes(p)[2], "11.5.6")
})

test_that("management of the peat soils comes from the site (items 24, 28)", {
  p <- make_ie_sis2014_example("ombrotrophic")
  p$site$peat_extraction <- "industrial"
  expect_identical(ie_codes(p)[2], "01.9.0")
  p$site$peat_extraction <- "hand-cut"
  expect_identical(ie_codes(p)[2], "01.8.0")
  p$site$peat_extraction <- NULL; p$site$artificially_drained <- NULL
  r <- classify_ie_sis2014(p, on_missing = "silent")
  expect_identical(r$levels$code, "01")
})

test_that("T and CG are read only in the declared Irish notation (item 23)", {
  x <- soilKey:::.ie_parse_designation(c("T", "CG", "Bw(g)", "Bg/A"), declared = TRUE)
  expect_identical(x$master, c("T", "C", "B", "B"))
  expect_true(x$cg[2])
  expect_false(grepl("g", x$suffix[3]))
  y <- soilKey:::.ie_parse_designation(c("T", "CG"), declared = FALSE)
  expect_false(isTRUE(y$cg[2]))
})
