# v0.9.517 (Hugo, 2026-12-14, cz_tksp): the Czech TKSP 2011 key, built from
# the CZU teaching texts of 2020-2021 and the 2001 web list (item 1 (b)).

.cz_name <- function(p) {
  r <- classify_cz_tksp(p, on_missing = "silent")
  r$levels$name[r$levels$level == "types"][1L] %||% NA_character_
}
.cz_code_of <- function(r, level) r$levels$code[r$levels$level == level][1L]

.cz_mk <- function(h, site = list(), ds = "tksp") {
  site <- c(list(id = "cz-test", country = "CZ"), if (!is.null(ds)) list(designation_system = ds), site)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}

test_that("the registry lists cz_tksp with classes and types", {
  expect_true("cz_tksp" %in% soilkey_systems()$id)
  r <- soilKey:::.system_get("cz_tksp")
  expect_identical(r$classifier, "classify_cz_tksp")
  expect_identical(unlist(r$levels), c("classes", "types"))
  expect_identical(soilKey:::.system_resolve("tksp"), "cz_tksp")
  v <- soilKey:::.validate_rules("cz_tksp")
  expect_equal(v$missing, character(0))
  rules <- load_rules("cz_tksp")
  expect_length(rules$classes, 15L)
  expect_identical(sum(lengths(rules$types)), 26L)
})

test_that("every example keys to its own type, graded C at most", {
  types <- eval(formals(make_cz_tksp_example)$type)
  expected <- c(organozem = "OR", antropozem = "AN", kultizem = "KU", soloncak = "SK",
                slanec = "SC", glej = "GL", stagnoglej = "SG", pseudoglej = "PG",
                smonice = "SM", podzol = "PZ", kryptopodzol = "KP", cernice = "CC",
                cernozem = "CE", sedozem = "SE", luvizem = "LU", hnedozem = "HN",
                andozem = "AD", fluvizem = "FL", koluvizem = "KO", litozem = "LI",
                rendzina = "RZ", pararendzina = "PR", ranker = "RN", pelozem = "PE",
                kambizem = "KA", regozem = "RG")
  expect_setequal(types, names(expected))
  for (t in types) {
    r <- classify_cz_tksp(make_cz_tksp_example(t), on_missing = "silent")
    expect_identical(.cz_code_of(r, "types"), expected[[t]], info = t)
    expect_true(is.na(r$evidence_grade) || r$evidence_grade %in% c("C", "D"), info = t)
    expect_true(any(grepl("2020 CZU texts and the 2001 web list", r$warnings)), info = t)
  }
})

test_that("item 26: the TKSP notation is declared or recognised, never by country", {
  nt <- soilKey:::.cz_notation
  p <- function(des, ds = NULL) .cz_mk(list(designation = des, top_cm = seq_along(des) * 10 - 10,
                                            bottom_cm = seq_along(des) * 10), ds = ds)
  expect_true(nt(p(c("Ah", "Bv", "C"), "czech"))$tksp)
  expect_false(nt(p(c("Ah", "Bv", "C")))$tksp)              # shared signs only
  expect_true(nt(p(c("Ap", "Aza1", "fAc")))$tksp)           # Aza is TKSP-only
  expect_true(nt(p(c("O", "Ah", "El", "Bt", "C")))$tksp)
  expect_true(is.na(nt(p(c("Ah", "Ep", "Bw", "C")))$tksp))  # mixed
  expect_false(nt(p(c("Ah", "Bvs", "C"), "fao"))$tksp)      # declared otherwise
  pr <- soilKey:::.cz_parse(c("fAc", "IIC", "Aza2", "Ac/Ck", "Bhs"))
  expect_identical(pr$master, c("A", "C", "A", "A", "B"))
  expect_identical(pr$code, c("c", "", "za", "c", "hs"))
  expect_identical(pr$fossil, c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("item 7: an Ac of 30 cm counts whole; 28 cm does not", {
  ce <- function(bot) .cz_mk(list(
    designation = c("Ap", "Ac", "Ck"), top_cm = c(0, 20, bot), bottom_cm = c(20, bot, 100),
    clay_pct = 24, oc_pct = c(1.5, 1.2, 0.2), bs_pct = 100, caco3_pct = c(0, 0, 15),
    structure_type = c("crumb", "granular", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(3, 3, 6), munsell_chroma_moist = c(2, 2, 3)),
    list(parent_material = "loess"))
  r30 <- classify_cz_tksp(ce(30), on_missing = "silent")
  r28 <- classify_cz_tksp(ce(28), on_missing = "silent")
  expect_identical(.cz_code_of(r30, "types"), "CE")
  expect_false(identical(.cz_code_of(r28, "types"), "CE"))
  # item 9: value 3.5 is dark; 4 is not
  p <- ce(40); p$horizons$munsell_value_moist[1:2] <- 3.5
  expect_identical(.cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "types"), "CE")
  p$horizons$munsell_value_moist[1:2] <- 4
  expect_false(identical(.cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "types"), "CE"))
})

test_that("item 17: Bt ratio 1.3 (3 points in light soils); item 14: 50 cm of peat", {
  lu <- function(ce, cb, phys = NA) .cz_mk(list(
    designation = c("Ap", "Bt", "C"), top_cm = c(0, 30, 80), bottom_cm = c(30, 80, 110),
    clay_pct = c(ce, cb, ce), phys_clay_pct = c(phys, NA, NA), oc_pct = c(1.4, 0.5, 0.2),
    bs_pct = 90, clay_films_amount = c("none", "common", "none"),
    structure_type = c("crumb", "blocky", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 6), munsell_chroma_moist = c(3, 4, 3)),
    list(parent_material = "loess"))
  expect_identical(.cz_code_of(classify_cz_tksp(lu(20, 26), on_missing = "silent"), "classes"), "LUV")
  expect_false(identical(.cz_code_of(classify_cz_tksp(lu(20, 25.8), on_missing = "silent"), "classes"), "LUV"))
  # light: 10 % to 13 % passes by 3 points although the ratio is 1.3 exactly
  expect_identical(.cz_code_of(classify_cz_tksp(lu(10, 13, phys = 15), on_missing = "silent"), "classes"), "LUV")
  expect_false(identical(.cz_code_of(classify_cz_tksp(lu(10, 12.5, phys = 15), on_missing = "silent"), "classes"), "LUV"))
  # data prevail: films recorded as none, no Bt although written Bt
  p <- lu(20, 30); p$horizons$clay_films_amount[2] <- "none"
  expect_false(identical(.cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "classes"), "LUV"))

  peat <- function(th) .cz_mk(list(designation = c("Tm", "Gr"), top_cm = c(0, th), bottom_cm = c(th, th + 40),
                                   oc_pct = c(40, 1), clay_pct = c(NA, 30)))
  expect_identical(.cz_code_of(classify_cz_tksp(peat(50), on_missing = "silent"), "classes"), "ORG")
  expect_false(identical(.cz_code_of(classify_cz_tksp(peat(45), on_missing = "silent"), "classes"), "ORG"))
})

test_that("item 15: salic 8 dS/m within 60 cm; reading R6 reads no EC as absent", {
  sk <- function(ec) .cz_mk(list(designation = c("Ah", "C"), top_cm = c(0, 30), bottom_cm = c(30, 100),
                                 ec_dS_m = ec, clay_pct = 25, oc_pct = c(1.5, 0.2)),
                            list(parent_material = "alluvial clay"))
  expect_identical(.cz_code_of(classify_cz_tksp(sk(c(8, 6)), on_missing = "silent"), "classes"), "SAL")
  expect_false(identical(.cz_code_of(classify_cz_tksp(sk(c(7.9, 6)), on_missing = "silent"), "classes"), "SAL"))
  a <- soilKey:::.cz_analyse(sk(c(NA, NA)))
  expect_false(a$salic$value)
  expect_true(any(grepl("R6", a$salic$notes)))
})

test_that("item 21: rock class from names, else undecided within the Leptosoly", {
  lep <- function(pm) .cz_mk(list(designation = c("Ah", "R"), top_cm = c(0, 25), bottom_cm = c(25, 40),
                                  clay_pct = c(20, NA), oc_pct = c(3, NA), bs_pct = c(80, NA),
                                  munsell_hue_moist = c("10YR", NA), munsell_value_moist = c(3, NA),
                                  munsell_chroma_moist = c(2, NA)), list(parent_material = pm))
  expect_identical(.cz_code_of(classify_cz_tksp(lep("vápenec"), on_missing = "silent"), "types"), "RZ")
  expect_identical(.cz_code_of(classify_cz_tksp(lep("opuka"), on_missing = "silent"), "types"), "PR")
  expect_identical(.cz_code_of(classify_cz_tksp(lep("žula"), on_missing = "silent"), "types"), "RN")
  r <- classify_cz_tksp(lep(NA), on_missing = "silent")
  expect_identical(.cz_code_of(r, "classes"), "LEP")
  expect_true(is.na(.cz_code_of(r, "types")))
})

# ---------------------------------------------------------------------------
# CV I (Penizek and Zadorova 2021): the 10 profiles with their answer key
# (pp. 22-23), as short facts. Horizons as the profile descriptions give
# them; laboratory values from the table rows that cover each horizon.
# Variant "key": with the TKSP designations of the answer key. Variant
# "data": the same rows with no designation but R, the morphology in the
# columns.
# ---------------------------------------------------------------------------

.cv1 <- function(variant = c("key", "data")) {
  variant <- match.arg(variant)
  P <- list()
  P$p1 <- list(answer = "CE", h = list(
    designation = c("Ap", "Ac", "C", "Ck"), top_cm = c(0, 20, 34, 70), bottom_cm = c(20, 34, 70, 100),
    clay_pct = c(22.6, 24.1, 22.9, 20.7), oc_pct = c(1.43, 1.31, 0.65, 0.18), bs_pct = 100,
    caco3_pct = c(0, 0, 0.4, 17.2), coarse_fragments_pct = 0, structure_type = c("crumb", "crumb", "prismatic", "prismatic"),
    munsell_hue_moist = c("7.5YR", "7.5YR", "10YR", "10YR"), munsell_value_moist = c(3, 3, 6, 6),
    munsell_chroma_moist = c(3, 3, 3, 3)),
    site = list(parent_material = "loess"))
  P$p2 <- list(answer = "RN", h = list(
    designation = c("Ah", "Cr", "R"), top_cm = c(0, 21, 40), bottom_cm = c(21, 40, 60),
    clay_pct = c(20.3, 23.1, NA), oc_pct = c(1.10, 0.45, NA), bs_pct = c(73, 76, NA),
    coarse_fragments_pct = c(54, 76, NA), structure_type = c("crumb", "blocky", NA),
    munsell_hue_moist = c("10YR", "10YR", NA), munsell_value_moist = c(4, 5, NA),
    munsell_chroma_moist = c(3, 4, NA)),
    site = list(parent_material = "quartzite"))
  P$p3 <- list(answer = "GL", h = list(
    designation = c("Ot", "Ahg", "Gro", "Gor"), top_cm = c(-10, 0, 5, 32), bottom_cm = c(0, 5, 32, 90),
    clay_pct = c(NA, 25.6, 26.7, 24.8), oc_pct = c(20.1, 5.6, 1.3, 0.5), bs_pct = c(48, 45, 47, 49),
    coarse_fragments_pct = c(NA, 0, 0, 5),
    reduced_matrix_pct = c(NA, NA, 40, 96), redoximorphic_features_pct = c(NA, 3, 40, 4),
    redox_segregations_location = c(NA, "voids", "ped faces", "ped faces"),
    structure_type = c(NA, "crumb", "blocky", "massive"),
    munsell_hue_moist = c("7.5YR", "7.5YR", "5YR", "10YR"), munsell_value_moist = c(2, 3, 6, 4),
    munsell_chroma_moist = c(3, 3, 4, 1)),
    site = list(parent_material = "granodiorite slope deposits", landform = "floodplain",
                groundwater_kind = "observed", groundwater_depth_cm = 5))
  P$p4 <- list(answer = "LU", h = list(
    designation = c("O", "Ah", "El", "Bt", "C"), top_cm = c(-3, 0, 3, 35, 85), bottom_cm = c(0, 3, 35, 85, 110),
    clay_pct = c(NA, 21.4, 24.3, 37.1, 23.9), oc_pct = c(25.1, 1.54, 0.54, 0.20, 0.13),
    bs_pct = c(NA, 57, 74, 81, 75.9), coarse_fragments_pct = c(NA, 0, 0, 12, 14),
    clay_films_amount = c(NA, "none", "none", "common", "none"),
    structure_type = c(NA, "crumb", "platy", "prismatic", "massive"),
    munsell_hue_moist = c("7.5YR", "7.5YR", "7.5YR", "7.5YR", NA), munsell_value_moist = c(2, 3, 6, 5, NA),
    munsell_chroma_moist = c(3, 3, 3, 4, NA)),
    site = list(parent_material = "shale slope deposits with loess loam"))
  P$p5 <- list(answer = "RG", h = list(
    designation = c("Ap", "C"), top_cm = c(0, 40), bottom_cm = c(40, 75),
    clay_pct = c(7.2, 4.3), oc_pct = c(0.67, 0.09), bs_pct = c(73, 76), coarse_fragments_pct = 0,
    structure_type = c("granular", "single grain"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6), munsell_chroma_moist = c(1, 6)),
    site = list(parent_material = "blown sand"))
  P$p6 <- list(answer = "KA", h = list(
    designation = c("Ap", "Bv", "IIC"), top_cm = c(0, 32, 57), bottom_cm = c(32, 57, 75),
    clay_pct = c(12.4, 13.6, NA), oc_pct = c(1.82, 0.41, 0.01), bs_pct = c(54, 51, 61),
    coarse_fragments_pct = c(0, 5, 70), clay_films_amount = c("none", "none", "none"),
    structure_type = c("crumb", "crumb", "single grain"),
    munsell_hue_moist = "7.5YR", munsell_value_moist = c(4, 4, 4), munsell_chroma_moist = c(2, 4, 3)),
    site = list(parent_material = "granodiorite"))
  P$p7 <- list(answer = "PZ", h = list(
    designation = c("O", "Ah", "Ep", "Bhs", "C"), top_cm = c(-8, 0, 18, 45, 50), bottom_cm = c(0, 18, 45, 50, 90),
    clay_pct = c(NA, 2.3, 3.4, 2.7, 3.1), oc_pct = c(15.3, 2.10, 0.24, 3.10, 0.56),
    bs_pct = c(26, 21, 24, 27, 32), coarse_fragments_pct = c(NA, 0, 0, 0, 0), structure_type = c(NA, "single grain", "single grain", "single grain", "single grain"),
    munsell_hue_moist = c("10YR", "7.5YR", "10YR", "5YR", "7.5YR"), munsell_value_moist = c(2, 5, 7, 3, 4),
    munsell_chroma_moist = c(3, 1, 1, 2, 6)),
    site = list(parent_material = "quartz sandstone"))
  P$p8 <- list(answer = "PG", h = list(
    designation = c("Adg", "Bm", "Gro"), top_cm = c(0, 21, 47), bottom_cm = c(21, 47, 65),
    clay_pct = c(24.6, 32.4, 30.9), oc_pct = c(4.60, 0.51, 0.09), bs_pct = c(45, 49, 41),
    coarse_fragments_pct = c(0, 5, 70), mottle_morphology = c(NA, "marbled", NA),
    reduced_matrix_pct = c(NA, 50, 70), redoximorphic_features_pct = c(2, 50, 30),
    redox_segregations_location = c(NA, NA, "ped faces"),
    structure_type = c("blocky", "blocky", "blocky"),
    munsell_hue_moist = c("7.5YR", "7.5YR", "10YR"), munsell_value_moist = c(2, 5, 6),
    munsell_chroma_moist = c(2, 6, 1)),
    site = list(parent_material = "granodiorite slope deposits", groundwater_kind = "perched"))
  P$p9 <- list(answer = "KO", h = list(
    designation = c("Ap", "Aza1", "Aza2", "Aza3", "fAc"), top_cm = c(0, 25, 65, 85, 115),
    bottom_cm = c(25, 65, 85, 115, 150),
    clay_pct = c(23.3, 22.1, 21.3, 22.3, 23.2), oc_pct = c(0.85, 0.76, 1.54, 2.17, 2.51),
    bs_pct = c(100, 100, 100, 100, 95), caco3_pct = c(7.8, 5.6, 3.9, 1.5, 0.1),
    artefacts_pct = c(0, 1, 1, 0, 0), coarse_fragments_pct = 0,
    layer_origin = c(NA, "colluvic", "colluvic", "colluvic", NA), structure_type = c("crumb", "crumb", "blocky", "blocky", "crumb"),
    munsell_hue_moist = "7.5YR", munsell_value_moist = c(4, 4, 4, 4, 3),
    munsell_chroma_moist = c(2, 4, 3, 2, 2)),
    site = list(parent_material = "loess", landform_element = "footslope"))
  P$p10 <- list(answer = "RZ", h = list(
    designation = c("Ad", "Ck", "Rk"), top_cm = c(0, 23, 45), bottom_cm = c(23, 45, 60),
    clay_pct = c(25.6, 18.2, NA), oc_pct = c(1.45, 0.10, NA), bs_pct = c(100, 100, NA),
    caco3_pct = c(21, 53, 98), coarse_fragments_pct = c(22, 61, 100),
    structure_type = c("crumb", "massive", NA),
    munsell_hue_moist = c("10YR", "2.5YR", "7.5YR"), munsell_value_moist = c(3, 7, 4),
    munsell_chroma_moist = c(2, 2, 3)),
    site = list(parent_material = "limestone", land_use = "vineyard"))
  lapply(P, function(e) {
    h <- e$h
    if (variant == "data") h$designation <- ifelse(grepl("^R", h$designation), "R", NA_character_)
    list(answer = e$answer,
         pedon = .cz_mk(h, e$site, ds = if (variant == "key") "tksp" else NULL))
  })
}

.cv1_agreement <- function(variant) {
  P <- .cv1(variant)
  got <- vapply(P, function(e) {
    r <- classify_cz_tksp(e$pedon, on_missing = "silent")
    .cz_code_of(r, "types") %||% NA_character_
  }, "")
  data.frame(profile = names(P), answer = vapply(P, `[[`, "", "answer"), got = got,
             stringsAsFactors = FALSE)
}

test_that("CV I, with the designations of the answer key: 9 of 10 (profile 4 a known miss)", {
  a <- .cv1_agreement("key")
  # profile 4: Bt/El clay ratio 1.53, below the 1.8 of the Luvizem (ZP I
  # p. 49), and the El at 7.5YR 6/3 is not albic: Hnedozem by ZP I's numbers
  expect_identical(a$got[a$profile == "p4"], "HN")
  ok <- a$profile != "p4"
  expect_identical(a$got[ok], a$answer[ok])
})

test_that("CV I, from the data alone (no designation but R)", {
  a <- .cv1_agreement("data")
  ok <- !a$profile %in% c("p4")
  expect_identical(a$got[ok], a$answer[ok])
})
