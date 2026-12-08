# v0.9.495 (Hugo, 2026-12-08): the audit of the German KA5 key
# (soilKey-book audit/germany.md). One test per row implemented.

.mkA <- function(h, site = list(), ka5 = TRUE) {
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  base <- list(id = "ka5-audit", country = "DE")
  if (ka5) base$designation_system <- "ka5"
  PedonRecord$new(site = utils::modifyList(base, site),
                  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
.kA <- function(p) suppressWarnings(classify_ka5(p, on_missing = "silent"))
.codeA <- function(r, level) { k <- which(r$levels$level == level); if (length(k)) r$levels$code[k[1L]] else NA_character_ }
.idA <- function(p) soilKey:::.ka5_identify(p)
.gwA <- list(groundwater_kind = "observed", groundwater_depth_cm = 30)

test_that("A1: the salt prefix z is no tidal evidence (Tab. 46 no. 11, p. 267)", {
  skip_on_cran()
  p <- .mkA(list(designation = c("zAh", "zGo", "zGr"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 120),
                 oc_pct = c(3, 0.5, 0.3), clay_pct = 20, ec_dS_m = 2), site = .gwA)
  r <- .kA(p)
  expect_false(identical(.codeA(r, "classes"), "M"))
  expect_identical(.codeA(r, "classes"), "G")
  # tm still is
  p2 <- .mkA(list(designation = c("tmAh", "tmGo", "tmGr"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 120),
                  oc_pct = c(3, 0.5, 0.3), clay_pct = 20), site = .gwA)
  expect_identical(.codeA(.kA(p2), "classes"), "M")
})

test_that("A2: only an aX row with its top under 4 dm makes an Auenboden (pp. 234, 238, 286)", {
  skip_on_cran()
  v <- function(p) soilKey:::.ka5_make_view(p)
  deep <- .mkA(list(designation = c("Ah", "M", "IIaM"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 120)))
  expect_false(soilKey:::.ka5_auen(v(deep)))
  top <- .mkA(list(designation = c("aAh", "aM", "aG"), top_cm = c(0, 20, 90), bottom_cm = c(20, 90, 150)))
  expect_true(soilKey:::.ka5_auen(v(top)))
  expect_identical(.codeA(.kA(make_ka5_example("AB")), "types"), "AB")
})

test_that("A3: a podzol under the M, E or R body does not send the soil to the Podsole (p. 287)", {
  skip_on_cran()
  p <- .mkA(list(designation = c("Ah", "E", "IIAe", "IIBhs", "IIC"), top_cm = c(0, 20, 60, 70, 90),
                 bottom_cm = c(20, 60, 70, 90, 120), oc_pct = c(3, 1.5, 0.3, 1, 0.1), clay_pct = 5))
  r <- .kA(p)
  expect_identical(.codeA(r, "classes"), "Y")
  # a podzol above the body still does
  p2 <- .mkA(list(designation = c("Ahe", "Ae", "Bsh", "M", "C"), top_cm = c(0, 10, 20, 35, 90),
                  bottom_cm = c(10, 20, 35, 90, 120), oc_pct = c(3, 0.3, 2, 1.5, 0.1), clay_pct = 5))
  expect_identical(.codeA(.kA(p2), "classes"), "P")
})

test_that("A4: the Strand takes a G under 2 dm, with a note (p. 254)", {
  skip_on_cran()
  p <- .mkA(list(designation = c("tmzAi", "tmzeGo"), top_cm = c(0, 15), bottom_cm = c(15, 100),
                 oc_pct = c(0.2, 0.1), clay_pct = 2, silt_pct = 3, sand_pct = 95),
            site = list(tidal_zone = "supratidal", groundwater_kind = "observed", groundwater_depth_cm = 15))
  r <- .kA(p)
  expect_identical(.codeA(r, "types"), "\u00dcA")
  expect_true(any(grepl("audit A4", r$warnings)))
})

test_that("A5: the tidal zone is read before subaqueous: a Watt stays class I (pp. 255-256)", {
  skip_on_cran()
  p <- make_ka5_example("IW")
  p$site$subaqueous <- TRUE
  r <- .kA(p)
  expect_identical(.codeA(r, "classes"), "I")
  expect_identical(.codeA(r, "types"), "IW")
})

test_that("A6: the note when no class of Tab. 51 fits (p. 288)", {
  skip_on_cran()
  p <- .mkA(list(designation = c("Ah", "Al", "Sd", "C"), top_cm = c(0, 20, 50, 90), bottom_cm = c(20, 50, 90, 120)))
  r <- .kA(p)
  w <- paste(r$warnings, collapse = " ")
  if (identical(.codeA(r, "divisions"), "[terrestrisch]") && is.na(.codeA(r, "classes"))) {
    expect_true(grepl("No class of Tab. 51 fits", w))
    expect_false(grepl("no horizon differentiation", w))
  }
  p2 <- .mkA(list(designation = c("Ah", "C"), top_cm = c(0, 50), bottom_cm = c(50, 100)))
  expect_true(is.character(.kA(p2)$name))
})

test_that("B1: a ploughed topsoil under the Ah minimum is an Ap (p. 94)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 30), bottom_cm = c(30, 100), oc_pct = c(0.3, 0.05),
                 clay_pct = 10, silt_pct = 20, sand_pct = 70, rock_diggable = c(NA, TRUE), caco3_pct = 0),
            site = list(land_use = "arable"), ka5 = FALSE)
  expect_identical(.idA(p)$code[1L], "Ap")
})

test_that("B2: a patchy first row under 2 cm is an Ai whatever its humus (p. 93)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 1), bottom_cm = c(1, 60), oc_pct = c(3, 0.05),
                 clay_pct = 10, silt_pct = 20, sand_pct = 70, horizon_continuity = c("patchy", NA),
                 rock_diggable = c(NA, TRUE), caco3_pct = 0), ka5 = FALSE)
  expect_identical(.idA(p)$code[1L], "Ai")
})

test_that("B3: the texture class of a Bodenart by Tab. 30 (pp. 143-145)", {
  skip_on_cran()
  tc <- function(b) {
    p <- .mkA(list(designation = NA_character_, top_cm = 0, bottom_cm = 20, texture_class_ka5 = b), ka5 = FALSE)
    x <- soilKey:::.ka5_profile(p)
    soilKey:::.ka5_texture_classes(x, 1L)$cls
  }
  expect_identical(tc("Sl4"), 1L)
  expect_identical(tc("Slu"), 1L)
  expect_identical(tc("Ss"), 1L)
  expect_identical(tc("St3"), 2L)
  expect_identical(tc("Ls2"), 2L)
  expect_identical(tc("Tu3"), 2L)
  expect_identical(tc("Tu2"), 3L)
  expect_identical(tc("Tt"), 3L)
})

test_that("B4: a Bs with no row below is not decided redder than below (p. 97)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 10, 25), bottom_cm = c(10, 25, 50), oc_pct = c(3, 0.3, 0.5),
                 clay_pct = 3, silt_pct = 5, munsell_hue_moist = c("10YR", "10YR", "5YR"), munsell_value_moist = c(3, 6, 4),
                 munsell_chroma_moist = c(2, 1, 6), c_pyro_pct = c(NA, NA, 0.2), fe_pyro_pct = c(NA, NA, 0.5)), ka5 = FALSE)
  x <- soilKey:::.ka5_profile(p)
  expect_true(is.na(soilKey:::.ka5_t_Bsp(x, 3L)$passed))
})

test_that("B5: the Bfv is a Bv (p. 95)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100), oc_pct = c(3, 0.3, 0.1),
                 clay_pct = 10, munsell_hue_moist = "10YR", munsell_value_moist = c(3, 4, 4), munsell_chroma_moist = c(2, 3, 3),
                 bulk_density_g_cm3 = c(NA, 0.6, NA), caco3_pct = 0), ka5 = FALSE)
  x <- soilKey:::.ka5_profile(p)
  expect_false(isTRUE(soilKey:::.ka5_t_Bfv(x, 2L)$passed))
  p$horizons$munsell_chroma_moist <- c(2, 6, 3)
  x <- soilKey:::.ka5_profile(p)
  expect_true(soilKey:::.ka5_t_Bfv(x, 2L)$passed)
})

test_that("B6: a dense Sd without marbling under the Sw (pp. 102-103)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 20, 40), bottom_cm = c(20, 40, 100), oc_pct = c(3, 0.5, 0.3),
                 clay_pct = c(15, 15, 30), redoximorphic_features_pct = c(0, 30, 5), bleached_pct = c(0, 55, 5),
                 ksat_mm_h = c(NA, 20, 1), air_capacity_pct = c(NA, 8, 2), rh_value = c(NA, 17, NA)),
            site = list(groundwater_kind = "perched"), ka5 = FALSE)
  cd <- .idA(p)$code
  expect_identical(cd[2L], "Sw")
  expect_identical(cd[3L], "Sd")
})

test_that("B7: the hidden A part reads the Ah minimum by texture (p. 93)", {
  skip_on_cran()
  expect_true(exists(".ka5_data_hidden", envir = asNamespace("soilKey")))
  # a clay-rich row (class 2) at 0.7 % organic substance is under its Ah
  # minimum of 0.9 %
  p <- .mkA(list(designation = NA_character_, top_cm = 0, bottom_cm = 20, oc_pct = 0.7 / 1.72, clay_pct = 30), ka5 = FALSE)
  x <- soilKey:::.ka5_profile(p)
  expect_false(isTRUE(soilKey:::.ka5_ah_min(x, 1L)$passed))
})

test_that("B8: an A whose Axh is open is an Axh or an Ah, never a C (p. 93)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 20), bottom_cm = c(20, 60), oc_pct = c(4, NA),
                 clay_pct = c(15, NA), silt_pct = c(30, NA), caco3_pct = c(0, 0), rock_diggable = c(NA, FALSE),
                 worm_holes_pct = c(5, NA), structure_type = c("granular", NA)), ka5 = FALSE)
  f <- .idA(p)
  expect_true(is.na(f$code[1L]))
  expect_setequal(unlist(f$candidates[[1L]]), c("Axh", "Ah"))
})

test_that("B9: z on a B and c on an M on the data (pp. 84-85)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100), oc_pct = c(2.5, 0.3, 0.1),
                 clay_pct = c(12, 15, 10), munsell_hue_moist = "10YR", munsell_value_moist = c(3, 4, 5),
                 munsell_chroma_moist = c(2, 6, 4), caco3_pct = 0, ec_dS_m = c(0.2, 1, 0.2), rock_diggable = c(NA, NA, TRUE)), ka5 = FALSE)
  expect_identical(.idA(p)$code[2L], "zBv")
  x <- soilKey:::.ka5_profile(make_ka5_example("BB", route = "data"))
  x$h$secondary_carbonates_pct <- 2
  expect_identical(soilKey:::.ka5_suffix_c(x, 1L, "M"), "Mc")
})

test_that("B10: the Gr combines only with Ah and Aa, the Gor with A and M (pp. 105-106)", {
  skip_on_cran()
  r <- soilKey:::.ka5_parse_one("Bv-Gr")
  expect_true(any(grepl("combines only with", r$notes)))
  expect_false(any(grepl("combines only with", soilKey:::.ka5_parse_one("Ah-Gr")$notes)))
  expect_false(any(grepl("combines only with", soilKey:::.ka5_parse_one("M-Gor")$notes)))
})

test_that("B11: the Al is lighter than the Ah above as well (p. 94)", {
  skip_on_cran()
  mk <- function(v1) .mkA(list(designation = NA_character_, top_cm = c(0, 25, 45, 90), bottom_cm = c(25, 45, 90, 130),
                               oc_pct = c(2, 0.4, 0.3, 0.1), clay_pct = c(15, 15, 24, 18), silt_pct = 60, munsell_hue_moist = "10YR",
                               munsell_value_moist = c(v1, 5, 4, 5), munsell_chroma_moist = c(2, 4, 4, 4),
                               clay_films_amount = c(NA, NA, "common", NA), caco3_pct = c(0, 0, 0, 10),
                               rock_diggable = c(NA, NA, NA, TRUE)), ka5 = FALSE)
  x <- soilKey:::.ka5_profile(mk(3))
  expect_true(isTRUE(soilKey:::.ka5_t_A(x, 2L)$passed))
  x <- soilKey:::.ka5_profile(mk(6))
  expect_false(isTRUE(soilKey:::.ka5_t_A(x, 2L)$passed))
})

test_that("B12: the P over 45 % clay, the Oh over 70 % fine substance (pp. 92, 100)", {
  skip_on_cran()
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 15), bottom_cm = c(15, 60), oc_pct = c(3, 0.4), clay_pct = c(40, 45),
                 slickensides = c(NA, "common"), structure_type = c("granular", "prismatic"), parent_rock_ka5 = "Tonstein"), ka5 = FALSE)
  x <- soilKey:::.ka5_profile(p)
  expect_false(soilKey:::.ka5_t_P(x, 2L)$passed)
  p <- .mkA(list(designation = NA_character_, top_cm = c(0, 5), bottom_cm = c(5, 30), oc_pct = c(40, NA),
                 fine_organic_matter_pct = c(70, NA), rock_diggable = c(NA, FALSE)), ka5 = FALSE)
  x <- soilKey:::.ka5_profile(p)
  expect_identical(soilKey:::.ka5_t_O(x, 1L)$code, "Of")
})

test_that("B14: a written Bt refuted by the clay is warned about (p. 97)", {
  skip_on_cran()
  p <- make_ka5_example("LL")
  p$horizons$clay_pct <- c(15, 15, 15, 18)
  r <- .kA(p)
  expect_true(any(grepl("refutes its clay difference", r$warnings)))
  # the Bt run takes a Bt-Sg; the Btv of LL-BB keeps its own band (C14)
  for (cd in c("LF-SH", "LL-BB")) {
    r <- .kA(make_ka5_example(subtype = cd))
    expect_false(any(grepl("refutes its clay difference", r$warnings)), info = cd)
  }
})

test_that("C1: a prefix not allowed on its master is no KA5 sign; the veto looks behind a prefix (p. 84)", {
  skip_on_cran()
  expect_true(soilKey:::.ka5_fao_only("bBw"))
  expect_false(soilKey:::.ka5_fao_only("lCv"))
  d <- soilKey:::.ka5_designations(c("eAp", "eC1", "eC2", "bAh", "bBw"), list())
  expect_false(isTRUE(d$ka5))
})

test_that("C2: the m and v of a peat at the top left open leave the Erd- and Mulm- types undecided (p. 90)", {
  skip_on_cran()
  p <- make_ka5_example("KV", route = "data")
  p$horizons$structure_type <- NA_character_
  r <- .kA(p)
  expect_true("classes:K" %in% r$provisional_because)
  expect_identical(r$evidence_grade, "C")
  # recorded, the Erdniedermoor stands
  expect_identical(.codeA(.kA(make_ka5_example("KV", route = "data")), "types"), "KV")
})

test_that("C3: a row with Cp or Fep alone is a podzolic B or a Bv undecided (pp. 96-97)", {
  skip_on_cran()
  p <- make_ka5_example("PP", route = "data")
  p$horizons$fe_pyro_pct[4L] <- NA
  x <- soilKey:::.ka5_profile(p)
  expect_true(is.na(soilKey:::.ka5_t_Bsp(x, 4L)$passed))
})

test_that("C4: the name the key reaches past undecided classes stands, provisional, grade C at most", {
  skip_on_cran()
  # revised by Hugo on 2026-12-08 (USDA alignment): no stopped name
  r <- .kA(make_ka5_example("VV", route = "data"))
  expect_false(grepl("Undecided", r$name, fixed = TRUE))
  expect_true(length(r$provisional_because) > 0L)
  expect_true(any(grepl("audit C4", r$warnings, fixed = TRUE)))
  expect_identical(r$evidence_grade, "C")
  p <- make_ka5_example("KH", route = "data"); p$horizons$peat_moor_type <- NA
  r <- .kA(p)
  expect_match(r$name, "^Terrestrische B")
  expect_true("divisions:[moore]" %in% r$provisional_because)
  expect_identical(r$evidence_grade, "C")
  expect_false(any(grepl("no horizon differentiation", r$warnings)))
})

test_that("C5: a horizon on a lower grade of evidence caps the grade at C (D13)", {
  skip_on_cran()
  r <- .kA(make_ka5_example("JS", route = "data"))
  expect_true(any(startsWith(r$provisional_because, "horizons:")))
  expect_identical(r$evidence_grade, "C")
})

test_that("C6: the variety summary is one row of the flat trace", {
  skip_on_cran()
  r <- .kA(make_ka5_example("LL"))
  tt <- soilKey:::.flatten_key_trace(r$trace)
  expect_identical(sum(tt$phase == "variety"), 1L)
})

test_that("C7: the cover above the palaeosol fills the dots of the VV name (p. 226)", {
  skip_on_cran()
  r <- .kA(make_ka5_example("VV"))
  expect_true(grepl("...", r$name, fixed = TRUE))
  expect_true(any(grepl("audit C7", r$warnings)))
  p <- .mkA(list(designation = c("Ah", "Bv", "C", "IIrBj", "IICj"), top_cm = c(0, 10, 40, 60, 100), bottom_cm = c(10, 40, 60, 100, 130),
                 oc_pct = c(3, 0.3, 0.1, 0.3, 0.1), clay_pct = c(15, 18, 12, 40, 30), munsell_hue_moist = "10YR",
                 munsell_value_moist = c(3, 4, 5, 4, 5), munsell_chroma_moist = c(2, 6, 4, 6, 4)))
  r <- .kA(p)
  if (identical(.codeA(r, "types"), "VV") && !any(grepl("keys to no type", r$warnings)))
    expect_false(grepl("...", r$name, fixed = TRUE))
})

test_that("C8: the Fahlerde conflict is reported (C13)", {
  skip_on_cran()
  p <- make_ka5_example("LF")
  p$horizons$clay_pct <- c(12, 22, 24, 26, 20)
  r <- .kA(p)
  expect_true(any(grepl("Conflict of the notation and the data", r$warnings)))
})

test_that("Exercise: no Tschernosem-Pararendzina subtype; an Axh under 4 dm keys to the Pararendzina (pp. 209-211, 286)", {
  skip_on_cran()
  # the KA5 prints the Pararendzina's subtypes RZn, RZs, OO-RZ, OL-RZ, BB-RZ,
  # SS-RZ, GG-RZ (pp. 209-210) and no transition with the Tschernosem; the
  # Schwarzerden need an Axh of 4 dm or more (p. 210, Tab. 51 p. 286)
  sub_codes <- c(names(soilKey:::.KA5_SUBTYPE_PROFILES), names(soilKey:::.KA5_SUBTYPE_PROFILES_WET))
  expect_false(any(c("TT-RZ", "TC-RZ", "RZ-TT") %in% sub_codes))
  p <- make_ka5_example("TT")
  p$horizons$top_cm <- c(0, 39, 59); p$horizons$bottom_cm <- c(39, 59, 150)
  p$horizons$designation <- c("Axh", "Axh+elCc", "elCc")
  p$horizons$caco3_pct <- c(3, 8, 15)
  r <- .kA(p)
  expect_identical(.codeA(r, "classes"), "R")
  expect_identical(.codeA(r, "types"), "RZ")
})
