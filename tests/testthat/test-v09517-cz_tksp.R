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

test_that("item 7, A2: an Ac over 30 cm counts whole; 30 cm does not", {
  ce <- function(bot) .cz_mk(list(
    designation = c("Ap", "Ac", "Ck"), top_cm = c(0, 20, bot), bottom_cm = c(20, bot, 100),
    clay_pct = 24, oc_pct = c(1.5, 1.2, 0.2), bs_pct = 100, caco3_pct = c(0, 0, 15),
    structure_type = c("crumb", "granular", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(3, 3, 6), munsell_chroma_moist = c(2, 2, 3)),
    list(parent_material = "loess"))
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp A2, B7): "nad 30 cm" is strict
  r31 <- classify_cz_tksp(ce(31), on_missing = "silent")
  r30 <- classify_cz_tksp(ce(30), on_missing = "silent")
  expect_identical(.cz_code_of(r31, "types"), "CE")
  expect_false(identical(.cz_code_of(r30, "types"), "CE"))
  # item 9: value 3.5 is dark; 4 is not
  p <- ce(40); p$horizons$munsell_value_moist[1:2] <- 3.5
  expect_identical(.cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "types"), "CE")
  p$horizons$munsell_value_moist[1:2] <- 4
  expect_false(identical(.cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "types"), "CE"))
})

test_that("item 17: Bt ratio 1.3 (over 3 points in light soils); item 14: over 50 cm of peat", {
  lu <- function(ce, cb, phys = NA) .cz_mk(list(
    designation = c("Ap", "Bt", "C"), top_cm = c(0, 30, 80), bottom_cm = c(30, 80, 110),
    clay_pct = c(ce, cb, ce), phys_clay_pct = c(phys, NA, NA), oc_pct = c(1.4, 0.5, 0.2),
    bs_pct = 90, clay_films_amount = c("none", "common", "none"),
    structure_type = c("crumb", "blocky", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 6), munsell_chroma_moist = c(3, 4, 3)),
    list(parent_material = "loess"))
  expect_identical(.cz_code_of(classify_cz_tksp(lu(20, 26), on_missing = "silent"), "classes"), "LUV")
  expect_false(identical(.cz_code_of(classify_cz_tksp(lu(20, 25.8), on_missing = "silent"), "classes"), "LUV"))
  # light: over 3 points (A2, B7: strict); 10 % to 13.1 % passes, to 13 % not
  expect_identical(.cz_code_of(classify_cz_tksp(lu(10, 13.1, phys = 15), on_missing = "silent"), "classes"), "LUV")
  expect_false(identical(.cz_code_of(classify_cz_tksp(lu(10, 13, phys = 15), on_missing = "silent"), "classes"), "LUV"))
  # data prevail: films recorded as none, no Bt although written Bt
  p <- lu(20, 30); p$horizons$clay_films_amount[2] <- "none"
  expect_false(identical(.cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "classes"), "LUV"))

  peat <- function(th) .cz_mk(list(designation = c("Tm", "Gr"), top_cm = c(0, th), bottom_cm = c(th, th + 40),
                                   oc_pct = c(40, 1), clay_pct = c(NA, 30)))
  expect_identical(.cz_code_of(classify_cz_tksp(peat(51), on_missing = "silent"), "classes"), "ORG")
  expect_false(identical(.cz_code_of(classify_cz_tksp(peat(50), on_missing = "silent"), "classes"), "ORG"))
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
    coatings_value_moist = c(NA, NA, NA, 3, NA),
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

# ---------------------------------------------------------------------------
# v0.9.517 (Hugo, 2026-12-14): fixes of audits A, B and C.
# ---------------------------------------------------------------------------

.cz_cls <- function(p) .cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "classes")
.cz_typ <- function(p) .cz_code_of(classify_cz_tksp(p, on_missing = "silent"), "types")

test_that("audit C1: a depth not recorded never stops the key", {
  for (t in eval(formals(make_cz_tksp_example)$type)) {
    p <- make_cz_tksp_example(t)
    h <- data.table::copy(p$horizons)
    h$bottom_cm[nrow(h)] <- NA
    r <- classify_cz_tksp(PedonRecord$new(site = p$site, horizons = h), on_missing = "silent")
    expect_s3_class(r, "ClassificationResult")
    h$top_cm <- NA; h$bottom_cm <- NA
    expect_no_error(classify_cz_tksp(PedonRecord$new(site = p$site, horizons = h), on_missing = "silent"))
  }
  # an Ac with an open bottom is undecided, not an error
  p <- .cz_mk(list(designation = c("Ac", "C"), top_cm = c(0, 40), bottom_cm = c(NA, 100),
                   clay_pct = 24, oc_pct = c(1.5, 0.2), bs_pct = 100, structure_type = c("crumb", "massive"),
                   munsell_hue_moist = "10YR", munsell_value_moist = c(2, 6), munsell_chroma_moist = c(1, 3)),
              list(parent_material = "loess"))
  expect_true(is.na(soilKey:::.cz_analyse(p)$chernic$value))
})

test_that("audit C3: a TKSP-only letter in mixed notation stays undecided", {
  p <- .cz_mk(list(designation = c("Ah", "El", "Bw", "Bm", "C"), top_cm = c(0, 10, 25, 50, 90),
                   bottom_cm = c(10, 25, 50, 90, 120), clay_pct = 20, bs_pct = 60), ds = NULL)
  x <- soilKey:::.cz_rows(p)
  expect_true(is.na(x$tksp))
  expect_true(is.na(soilKey:::.cz_bm_rows(x)[4]))
  r <- classify_cz_tksp(p, on_missing = "silent")
  expect_true("classes:STA" %in% r$provisional_because)
})

test_that("audits C4, C5: TKSP declarations, one list, unknown values decide nothing", {
  h <- data.frame(designation = c("Ap", "Gr", "K", "S", "Bt"))
  expect_true(all(is.na(soilKey:::.wrb_no_b_master_read(h, list(designation_system = "tksp")))))
  expect_identical(soilKey:::.wrb_no_b_master_read(h, list(designation_system = "fao")),
                   c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(soilKey:::.desg_declared_notation(list(designation_system = "TKSP")), "present")
  dc <- soilKey:::.cz_declared
  expect_true(dc(list(designation_system = "czech")))
  expect_false(dc(list(designation_system = "ka5")))
  expect_true(is.na(dc(list(designation_system = "field notes"))))
  expect_true(is.na(dc(list(designation_system = "Czechia"))))
  allowed <- yaml::read_yaml(system.file("schemas", "site-attributes.yaml", package = "soilKey"))
  ds <- Filter(function(e) identical(e$name, "designation_system"), allowed$attributes %||% allowed)
  if (length(ds)) expect_true(all(soilKey:::.CZ_DECLARED %in% ds[[1L]]$allowed))
})

test_that("audits B2, C6: an organic layer without clay and the zero of depths", {
  p <- .cz_mk(list(designation = c("L", "H", "Ah", "R"), top_cm = c(0, 3, 8, 16), bottom_cm = c(3, 8, 16, 40),
                   oc_pct = c(45, 15, 5, NA), clay_pct = c(NA, NA, 15, NA),
                   munsell_hue_moist = c(NA, NA, "10YR", NA), munsell_value_moist = c(NA, NA, 3, NA),
                   munsell_chroma_moist = c(NA, NA, 2, NA)), list(parent_material = "granite"))
  x <- soilKey:::.cz_rows(p)
  expect_identical(x$surf, 8)
  expect_identical(.cz_typ(p), "LI")                       # rock 8 cm below the mineral surface
  # no designation: OC 15 with no clay is read by the clay-free 12 % line
  q <- .cz_mk(list(top_cm = c(0, 10), bottom_cm = c(10, 60), oc_pct = c(15, 1), clay_pct = c(NA, 20)), ds = NULL)
  expect_identical(soilKey:::.cz_rows(q)$organic, c(TRUE, FALSE))
})

test_that("audit C7: humus rising again needs a fall above it", {
  fl <- function(oc) .cz_mk(list(designation = c("Ah", "C1", "C2"), top_cm = c(0, 20, 50),
                                 bottom_cm = c(20, 50, 100), oc_pct = oc, clay_pct = 20, bs_pct = 80))
  expect_false(soilKey:::.cz_analyse(fl(c(2.0, 2.3, 0.4)))$fluvic$value)
  expect_true(soilKey:::.cz_analyse(fl(c(2.0, 0.6, 1.0)))$fluvic$value)
})

test_that("audit B1: a Gr is read from its letter or from its colour alone", {
  g <- function(...) .cz_mk(c(list(designation = c("Ah", "Gr"), top_cm = c(0, 20), bottom_cm = c(20, 100),
                                   clay_pct = 30), list(...)))
  expect_identical(.cz_cls(g()), "GLE")
  expect_identical(.cz_cls(g(munsell_hue_moist = c(NA, "5GY"), munsell_value_moist = c(NA, 5),
                             munsell_chroma_moist = c(NA, 1), redoximorphic_features_pct = c(NA, 0))), "GLE")
})

test_that("audit B3: an E above 25 cm is not a class criterion", {
  p <- .cz_mk(list(designation = c("O", "Ah", "Ep", "Bv", "C"), top_cm = c(-5, 0, 3, 8, 60),
                   bottom_cm = c(0, 3, 8, 60, 100), oc_pct = c(40, 5, 1, 0.8, 0.2), clay_pct = c(NA, 10, 8, 12, 10),
                   bs_pct = 20, structure_type = c(NA, "granular", "single grain", "blocky", "massive"),
                   clay_films_amount = "none", munsell_hue_moist = c(NA, "10YR", "10YR", "7.5YR", "10YR"),
                   munsell_value_moist = c(NA, 3, 6, 5, 5), munsell_chroma_moist = c(NA, 2, 2, 6, 4)),
              list(parent_material = "granite"))
  expect_identical(.cz_typ(p), "KA")
})

test_that("audit B4: Sedozem needs a dark A over the Bth; CV I profile 4 with its dark coatings", {
  se <- make_cz_tksp_example("sedozem")
  expect_identical(.cz_typ(se), "SE")
  h <- data.table::copy(se$horizons); h$designation[1] <- "Ap"; h$munsell_value_moist[1] <- 5
  expect_identical(.cz_typ(PedonRecord$new(site = se$site, horizons = h)), "HN")
  P <- .cv1("key")
  expect_identical(.cz_typ(P$p4$pedon), "HN")
})

test_that("audits B5, B6: Bp from clay and pressure faces; Bj is a TKSP code", {
  p <- .cz_mk(list(top_cm = c(0, 20, 70), bottom_cm = c(20, 70, 120), clay_pct = c(40, 48, 45),
                   pressure_faces = c(NA, "many", NA), structure_type = c("granular", "prismatic", "massive"),
                   oc_pct = c(2, 0.6, 0.3), bs_pct = 90, munsell_hue_moist = "10YR",
                   munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = 3),
              list(parent_material = "claystone"), ds = NULL)
  expect_identical(.cz_typ(p), "PE")
  q <- .cz_mk(list(designation = c("Ahn", "Bj", "C"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 100)), ds = NULL)
  expect_true(soilKey:::.cz_notation(q)$tksp)
})

test_that("audit A1: a melanic A on rock keys to the Leptosoly", {
  lp <- function(pm, cf1, caco3) .cz_mk(list(
    designation = c("Am", "Cr", "R"), top_cm = c(0, 35, 50), bottom_cm = c(35, 50, 70),
    clay_pct = c(30, 20, NA), oc_pct = c(5, 1, NA), bs_pct = c(100, 100, NA), caco3_pct = caco3,
    coarse_fragments_pct = c(cf1, 70, NA), structure_type = c("granular", "massive", NA),
    munsell_hue_moist = c("10YR", "10YR", NA), munsell_value_moist = c(2, 5, NA),
    munsell_chroma_moist = c(1, 3, NA)), list(parent_material = pm))
  expect_identical(.cz_typ(lp("limestone", 20, c(5, 70, NA))), "RZ")
  expect_identical(.cz_typ(lp("serpentinite", 55, c(0, 0, NA))), "RN")
})

test_that("audit C: the thresholds on both sides", {
  rock <- function(d, cf = 20) .cz_mk(list(designation = c("Ah", "R"), top_cm = c(0, d), bottom_cm = c(d, d + 20),
                                           clay_pct = c(20, NA), oc_pct = c(3, NA), bs_pct = c(80, NA),
                                           coarse_fragments_pct = c(cf, NA)), list(parent_material = "granite"))
  expect_identical(.cz_typ(rock(10)), "LI"); expect_identical(.cz_typ(rock(11)), "RN")
  expect_identical(.cz_cls(rock(30)), "LEP"); expect_false(identical(.cz_cls(rock(31)), "LEP"))
  sk <- function(cf) .cz_mk(list(designation = c("Ah", "C"), top_cm = c(0, 20), bottom_cm = c(20, 60),
                                 clay_pct = 20, oc_pct = c(3, 0.5), bs_pct = 80, coarse_fragments_pct = c(10, cf)),
                            list(parent_material = "granite"))
  expect_identical(.cz_cls(sk(51)), "LEP"); expect_false(identical(.cz_cls(sk(50)), "LEP"))
  peat <- function(th) .cz_mk(list(designation = c("Tm", "R"), top_cm = c(0, th), bottom_cm = c(th, th + 20),
                                   oc_pct = c(40, NA)))
  expect_identical(.cz_cls(peat(30)), "ORG"); expect_false(identical(.cz_cls(peat(29)), "ORG"))
  ec <- function(v) .cz_mk(list(designation = c("Ah", "C1", "C2"), top_cm = c(0, 30, 60), bottom_cm = c(30, 60, 100),
                                ec_dS_m = c(2, 2, v), clay_pct = 25, oc_pct = c(1.5, 0.4, 0.2)),
                           list(parent_material = "alluvial clay"))
  expect_identical(.cz_cls(ec(16.1)), "SAL"); expect_false(identical(.cz_cls(ec(16)), "SAL"))
  na <- function(v) .cz_mk(list(designation = c("Ah", "Bn", "C"), top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100),
                                esp_pct = c(5, v, 10), clay_pct = 30, oc_pct = c(1.5, 0.5, 0.2)),
                           list(parent_material = "loess"))
  expect_identical(.cz_cls(na(15.1)), "NAT"); expect_false(identical(.cz_cls(na(15)), "NAT"))
  kp <- function(bd) .cz_mk(list(designation = c("Ah", "B", "C"), top_cm = c(0, 8, 40), bottom_cm = c(8, 40, 100),
                                 clay_pct = 10, oc_pct = c(8, 3, 0.3), bs_pct = 15, bulk_density_g_cm3 = c(0.7, bd, 1.4),
                                 munsell_hue_moist = c("10YR", "7.5YR", "10YR"), munsell_value_moist = c(2, 4, 6),
                                 munsell_chroma_moist = c(1, 6, 3)), list(parent_material = "granite"))
  expect_identical(.cz_typ(kp(0.99)), "KP"); expect_false(identical(.cz_typ(kp(1.0)), "KP"))
  lu <- function(cb, bs = 80, bt_bot = 90) .cz_mk(list(
    designation = c("Ap", "El", "Bt", "C"), top_cm = c(0, 25, 45, bt_bot), bottom_cm = c(25, 45, bt_bot, bt_bot + 30),
    clay_pct = c(16, 15, cb, 20), oc_pct = c(1.5, 0.3, 0.3, 0.1), bs_pct = c(70, 60, bs, 85),
    clay_films_amount = c("none", "none", "many", "none"), structure_type = c("crumb", "platy", "prismatic", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(4, 7, 5, 6), munsell_chroma_moist = c(2, 2, 4, 4)),
    list(parent_material = "loess"))
  expect_identical(.cz_typ(lu(27)), "LU"); expect_identical(.cz_typ(lu(26.9)), "HN")
  expect_identical(.cz_cls(lu(30, bs = 30)), "LUV"); expect_false(identical(.cz_cls(lu(30, bs = 29)), "LUV"))
  expect_identical(.cz_cls(lu(30, bt_bot = 60.1)), "LUV"); expect_false(identical(.cz_cls(lu(30, bt_bot = 60)), "LUV"))
  gl <- function(top) .cz_mk(list(designation = c("Ah", "Bv", "Gr"), top_cm = c(0, 20, top), bottom_cm = c(20, top, 120),
                                  clay_pct = 25, oc_pct = c(3, 0.5, 0.2)))
  expect_identical(.cz_cls(gl(50)), "GLE"); expect_false(identical(.cz_cls(gl(51)), "GLE"))
  bm <- function(top) .cz_mk(list(designation = c("Ah", "Bv", "Bm"), top_cm = c(0, 20, top), bottom_cm = c(20, top, 120),
                                  clay_pct = 25, oc_pct = c(3, 0.5, 0.2), mottle_morphology = c(NA, NA, "marbled")))
  expect_identical(.cz_cls(bm(50)), "STA"); expect_false(identical(.cz_cls(bm(51)), "STA"))
  ko <- function(b) .cz_mk(list(designation = c("Ap", "Aza", "fAc"), top_cm = c(0, 25, b), bottom_cm = c(25, b, b + 30),
                                clay_pct = 22, oc_pct = c(1.0, 0.8, 1.6), bs_pct = 100),
                           list(parent_material = "loess", landform_element = "footslope"))
  expect_identical(.cz_typ(ko(51)), "KO"); expect_false(identical(.cz_typ(ko(50)), "KO"))
  # item 7: a horizon ending at 25 cm does not count, one ending at 26 does
  b25 <- function(b) .cz_mk(list(designation = c("Ah", "Bm", "C"), top_cm = c(0, 10, b), bottom_cm = c(10, b, 100),
                                 clay_pct = 25, oc_pct = c(3, 0.5, 0.2), mottle_morphology = c(NA, "marbled", NA)))
  expect_identical(.cz_cls(b25(26)), "STA"); expect_false(identical(.cz_cls(b25(25)), "STA"))
})

# ---------------------------------------------------------------------------
# v0.9.517 (Hugo, 2026-12-14): decisions on A3, A4/C2 and A5.
# ---------------------------------------------------------------------------

test_that("A3: Vertisoly need cracks and slickensides together inside the As", {
  vt <- function(sl, cw, desg = c("Ah1", "Ah2", "C")) .cz_mk(c(list(
    designation = desg, top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 110),
    clay_pct = c(52, 55, 50), oc_pct = c(2.2, 1.5, 0.4), bs_pct = c(95, 98, 100),
    slickensides = sl, cracks_width_cm = cw, caco3_pct = c(0, 0, 10),
    structure_type = c("granular", "granular", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(2, 2.5, 4), munsell_chroma_moist = c(1, 1, 2))),
    list(parent_material = "Tertiary clay"))
  expect_identical(.cz_typ(vt(c("few", "many", "common"), c(2, 2, NA))), "SM")
  # slickensides alone: a Cernozem with weaker vertic features stays a Cernozem
  expect_identical(.cz_typ(vt(c("few", "many", "common"), c(NA, NA, NA))), "CE")
  # cracks alone
  expect_identical(.cz_typ(vt(c(NA, NA, NA), c(2, 2, NA))), "CE")
  # vertic features only below the dark A
  p <- vt(c(NA, NA, "many"), c(NA, NA, 2))
  expect_false(identical(.cz_cls(p), "VER"))
})

test_that("A4, C2: a G within 50 cm over a Bm below 50 cm is a Glej", {
  gb <- function(bm_top) .cz_mk(list(designation = c("Ah", "Gr", "Bm"), top_cm = c(0, 20, bm_top),
                                     bottom_cm = c(20, bm_top, bm_top + 40), clay_pct = 25,
                                     oc_pct = c(3, 0.5, 0.2), mottle_morphology = c(NA, NA, "marbled")))
  expect_identical(.cz_typ(gb(60)), "GL")
  expect_identical(.cz_typ(gb(45)), "SG")
})

test_that("A5: a colluvial Aza over 50 cm is a Koluvizem; a counted Az blocks the Regozem", {
  ko <- function(b) .cz_mk(list(designation = c("Aza", "C"), top_cm = c(0, b), bottom_cm = c(b, b + 40),
                                clay_pct = 22, oc_pct = c(1.0, 0.3), bs_pct = 100,
                                munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6), munsell_chroma_moist = c(2, 3)),
                           list(parent_material = "loess"))
  expect_identical(.cz_typ(ko(55)), "KO")
  expect_false(identical(.cz_typ(ko(50)), "KO"))
  expect_false(identical(.cz_typ(ko(50)), "RG"))
})

test_that("v0.9.518: recorded data prevail over the As letter for vertic features", {
  vs <- function(sl, cw) .cz_mk(c(list(
    designation = c("As1", "As2", "C"), top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 110),
    clay_pct = c(52, 55, 50), oc_pct = c(2.2, 1.5, 0.4), bs_pct = c(95, 98, 100),
    slickensides = sl, cracks_width_cm = cw, caco3_pct = c(0, 0, 10),
    structure_type = c("granular", "granular", "massive"),
    munsell_hue_moist = "10YR", munsell_value_moist = c(2, 2.5, 4), munsell_chroma_moist = c(1, 1, 2))),
    list(parent_material = "Tertiary clay", designation_system = "tksp"))
  # not recorded: the letter As reads them
  expect_identical(.cz_typ(vs(c(NA, NA, NA), c(NA, NA, NA))), "SM")
  # recorded as none: no Smonice
  expect_false(identical(.cz_typ(vs(c("none", "none", "none"), c(0, 0, 0))), "SM"))
})

test_that("v0.9.519: the Luvizem example's C has no clay films", {
  p <- make_cz_tksp_example("luvizem")
  expect_identical(p$horizons$clay_films_amount[4], "none")
  expect_identical(classify_cz_tksp(p, on_missing = "silent")$name, "Luvizem")
})
