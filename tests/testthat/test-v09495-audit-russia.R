# v0.9.495 (Hugo, 2026-12-08): the audit of the Russian key (KIDPR 2008) of
# 2026-12-06 (book audit/russia.md) and the gleying species of the book
# exercises.

.aud_ru_mk <- function(h, site = list(designation_system = "kidpr")) {
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = utils::modifyList(list(id = "aud-ru", country = "RU"), site),
                  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
.aud_ru_codes <- function(p) {
  h <- identify_horizons(p, "kidpr2008")
  ifelse(is.na(h$code), paste0("?", vapply(h$candidates, function(z) paste(z, collapse = "/"), "")), h$code)
}
.aud_ru_undes <- function(p) {
  h <- data.table::copy(p$horizons); h$designation <- NA_character_; p$horizons <- h
  s <- p$site; s$designation_system <- NULL; p$site <- s
  p
}

test_that("A1: a layer with no diagnostic horizon between two horizons leaves 'directly over' undecided", {
  skip_on_cran()
  p <- .aud_ru_mk(list(designation = c("A", "B", "Bg", "Cg"), top_cm = c(0, 25, 45, 90), bottom_cm = c(25, 45, 90, 130),
                       oc_pct = c(5, 0.1, 0.4, 0.2), clay_pct = 30, silt_pct = 40, sand_pct = 30, ph_h2o = c(6.8, 6, 7.2, 7.4),
                       munsell_hue_moist = c("10YR", "10YR", "5GY", "5GY"), munsell_value_moist = c(2, 5, 5, 5),
                       munsell_chroma_moist = c(1, 4, 1, 1), munsell_hue_dry = c("10YR", "10YR", "5GY", "5GY"),
                       munsell_value_dry = c(3, 6, 6, 6), munsell_chroma_dry = c(1, 4, 1, 1),
                       structure_type = c("granular", "massive", "massive", "massive"),
                       effervescence_class = "none"), list(designation_system = "fao"))
  r <- classify_kidpr2008(p, on_missing = "silent")
  expect_identical(r$levels$code[1L], "C")
  expect_true("divisions:CH" %in% r$provisional_because)
})

test_that("A3: a stratified body of exactly 40 cm is no stratozem; over 40 cm it is", {
  skip_on_cran()
  v40 <- .kidpr_dv_pedon(.aud_ru_mk(list(designation = c("RY", "D"), top_cm = c(0, 40), bottom_cm = c(40, 90))))
  expect_false(stratified_body_kidpr(v40, min_cm = 40)$passed)
  v41 <- .kidpr_dv_pedon(.aud_ru_mk(list(designation = c("RY", "D"), top_cm = c(0, 41), bottom_cm = c(41, 90))))
  expect_true(stratified_body_kidpr(v41, min_cm = 40)$passed)
})

# the sod-podzolic profile of the report (F3) in FAO letters
.aud_ru_f3 <- function(des = c("A", "E", "EB", "Bt1", "Bt2", "C")) {
  .aud_ru_mk(list(designation = des, top_cm = c(0, 15, 30, 45, 80, 120), bottom_cm = c(15, 30, 45, 80, 120, 150),
                  oc_pct = c(2.5, 0.6, 0.4, 0.3, 0.2, 0.1), clay_pct = c(14, 12, 18, 30, 32, 26), silt_pct = 55,
                  sand_pct = c(31, 33, 27, 15, 13, 19), ph_h2o = c(5.2, 5.0, 5.1, 5.3, 5.6, 6.0),
                  munsell_hue_moist = c("10YR", "10YR", "10YR", "7.5YR", "7.5YR", "10YR"),
                  munsell_value_moist = c(3, 6, 5, 4, 4, 5), munsell_chroma_moist = c(2, 2, 3, 4, 4, 4),
                  munsell_hue_dry = c("10YR", "10YR", "10YR", "7.5YR", "7.5YR", "10YR"),
                  munsell_value_dry = c(5, 8, 7, 6, 6, 7), munsell_chroma_dry = c(2, 2, 3, 4, 4, 4),
                  structure_type = c("granular", "platy", "subangular blocky", "angular blocky", "angular blocky", "massive")),
             list(designation_system = "fao"))
}

test_that("B1: key 49 passes over an FAO transition to the middle horizon", {
  skip_on_cran()
  p <- .aud_ru_f3()
  expect_identical(.aud_ru_codes(p)[2L], "EL")
  r <- classify_kidpr2008(p, on_missing = "silent")
  expect_identical(r$levels$code[r$levels$level == "divisions"], "CA")
})

test_that("B2: 49a is for sand to light loam; a heavier E of the same texture is E or EL undecided", {
  skip_on_cran()
  p <- .aud_ru_mk(list(designation = c("A", "E", "Bt", "C"), top_cm = c(0, 15, 35, 90), bottom_cm = c(15, 35, 90, 140),
                       oc_pct = c(2.5, 0.5, 0.3, 0.1), texture_class_ru = "medium loam", ph_h2o = 5.2,
                       munsell_hue_dry = "10YR", munsell_value_dry = c(5, 8, 6, 7), munsell_chroma_dry = c(2, 1, 4, 3),
                       munsell_hue_moist = "10YR", munsell_value_moist = c(3, 7, 4, 5), munsell_chroma_moist = c(2, 1, 4, 3),
                       structure_type = c("granular", "platy", "angular blocky", "massive"),
                       clay_films_amount = c(NA, NA, "many", NA)), list(designation_system = "fao"))
  expect_identical(.aud_ru_codes(p)[2L], "?E/EL")
  # light loam: E as before
  h <- data.table::copy(p$horizons); h$texture_class_ru <- "light loam"; p$horizons <- h
  expect_identical(.aud_ru_codes(p)[2L], "E")
})

test_that("B3: a whitish platy light horizon on hard rock is a light horizon, not AY", {
  skip_on_cran()
  oer <- function(sand = 90, clay = 3) {
    .aud_ru_mk(list(designation = c("O", "E", "R"), top_cm = c(0, 5, 15), bottom_cm = c(5, 15, 40), oc_pct = c(40, 0.4, NA),
                    clay_pct = c(NA, clay, NA), sand_pct = c(NA, sand, NA), silt_pct = c(NA, 100 - sand - clay, NA),
                    ph_h2o = c(3.9, 4.2, NA), munsell_hue_dry = c("10YR", "10YR", NA), munsell_value_dry = c(3, 7, NA),
                    munsell_chroma_dry = c(1, 1, NA), structure_type = c(NA, "platy", NA)), list(designation_system = "fao"))
  }
  expect_identical(.aud_ru_codes(oer())[2L], "E")
  x <- .kidpr_profile(oer())
  expect_true(.kidpr_q22(x, 2L)$passed)
  # medium loam on the rock: E or EL undecided
  x2 <- .kidpr_profile(oer(sand = 30, clay = 30))
  expect_true(is.na(.kidpr_q49(x2, 2L)$passed))
  expect_length(.kidpr_q49(x2, 2L)$missing, 0L)
})

test_that("B4: layering at the surface with no origin recorded leaves the deposit undecided", {
  skip_on_cran()
  p <- .aud_ru_undes(make_kidpr2008_example("BC"))
  x <- .kidpr_profile(p)
  d <- .kidpr_deposit(x)
  expect_true(is.na(d$passed))
  expect_true(all(c("layer_origin", "rock_origin") %in% d$missing))
  r <- classify_kidpr2008(p, on_missing = "silent")
  expect_true("trunks:B" %in% r$provisional_because)
  # an origin recorded that is a deposit: a deposit
  h <- data.table::copy(p$horizons); h$layer_origin <- "aeolian"; p$horizons <- h
  expect_true(.kidpr_deposit(.kidpr_profile(p))$passed)
  # an origin recorded that is none: no deposit
  h$layer_origin <- "residual weathering"; p$horizons <- h
  expect_false(.kidpr_deposit(.kidpr_profile(p))$passed)
})

test_that("B6: the GY and G pages are gley at value 5-6 only, any chroma (p. 54)", {
  skip_on_cran()
  g <- function(hue, v, c) {
    hp <- .munsell_hue_parts(hue)
    .kidpr_is_gley(list(family = hp$family, number = hp$number, value = v, chroma = c))
  }
  expect_identical(g("5GY", 5, 2), "chart")
  expect_identical(g("5G", 6, 4), "chart")
  expect_false(g("5GY", 4, 1))
  expect_false(g("5G", 7, 1))
  expect_identical(g("5BG", 4, 1), "chart")
  expect_identical(g("N", 7, 0), "chart")
})

test_that("B7: ASN needs a moist value under 3 (p. 52)", {
  skip_on_cran()
  mk <- function(v) .kidpr_profile(.aud_ru_mk(list(designation = "A", top_cm = 0, bottom_cm = 20, munsell_hue_moist = "10YR",
                                                   munsell_value_moist = v, munsell_chroma_moist = 1),
                                              list(designation_system = "fao")))
  expect_false(.kidpr_q59(mk(3), 1L)$passed)
  expect_true(.kidpr_q59(mk(2), 1L)$passed)
})

test_that("B8: a mixed layer needs over 80 % of fragments of other horizons", {
  skip_on_cran()
  mk <- function(ff) .kidpr_profile(.aud_ru_mk(list(designation = "A", top_cm = 0, bottom_cm = 20, foreign_fragments_pct = ff),
                                               list(designation_system = "fao")))
  expect_false(.kidpr_mixed(mk(80), 1L)$passed)
  expect_true(.kidpr_mixed(mk(81), 1L)$passed)
})

test_that("B9: the feature nn takes iron concretions of 10 % or more", {
  skip_on_cran()
  mk <- function(fn) .kidpr_ft_context(.aud_ru_mk(list(designation = c("AY", "EL", "BT"), top_cm = c(0, 15, 30),
                                                       bottom_cm = c(15, 30, 80), ferric_nodules_pct = c(NA, fn, NA))))
  expect_true(.kidpr_ft_nn(mk(25), 2L)$passed)
  expect_true(.kidpr_ft_nn(mk(10), 2L)$passed)
  expect_false(.kidpr_ft_nn(mk(5), 2L)$passed)
})

test_that("C1: a layer with no top depth keeps its place, and the ground not recorded leaves the species undecided", {
  skip_on_cran()
  p <- make_kidpr2008_example("CA")
  h <- data.table::copy(p$horizons); h$top_cm[3L] <- NA; p$horizons <- h
  expect_identical(.kidpr_profile(p)$ord, 1:6)
  r0 <- classify_kidpr2008(make_kidpr2008_example("CA"), on_missing = "silent")
  h <- data.table::copy(make_kidpr2008_example("CA")$horizons); h$top_cm[1L] <- NA
  p1 <- make_kidpr2008_example("CA"); p1$horizons <- h
  r1 <- classify_kidpr2008(p1, on_missing = "silent")
  expect_identical(r1$levels$code[1:3], r0$levels$code[1:3])
  expect_true("bleached" %in% r1$qualifiers$species_undecided)
  expect_false(any(grepl("eluvial", r1$qualifiers$species)))
})

test_that("C6: the species depth is measured from the first layer under the O, small horizons included", {
  skip_on_cran()
  mk <- function(des) .aud_ru_mk(list(designation = des, top_cm = c(0, 3, 6, 23), bottom_cm = c(3, 6, 23, 80)))
  ctx <- .kidpr_ft_context(mk(c("O", "e", "EL", "BT")), "CA")
  expect_identical(.kidpr_sp_surface(ctx), 3)
  ctx0 <- .kidpr_ft_context(mk(c("O", "O", "EL", "BT")), "CA")
  expect_identical(.kidpr_sp_surface(ctx0), 6)
})

test_that("decision 14: an AY over 30 cm names no species, and the trace says so", {
  skip_on_cran()
  p <- make_kidpr2008_example("CN")
  h <- data.table::copy(p$horizons); h$bottom_cm[1L] <- 35; h$top_cm[2L] <- 35; p$horizons <- h
  r <- classify_kidpr2008(p, on_missing = "silent")
  tr <- r$trace$species$humus_light
  expect_false(tr$passed)
  expect_true(any(grepl("no class of the table", tr$evidence)))
  expect_false(grepl("thick", r$name))
})

test_that("gleying species: a BTg of 45-80 cm with nothing gleyed below is not surface-gleyed", {
  skip_on_cran()
  p <- make_kidpr2008_example("CA")
  h <- data.table::copy(p$horizons); h$designation[4L] <- "BTg"; p$horizons <- h
  r <- classify_kidpr2008(p, on_missing = "silent")
  expect_false(grepl("surface-gleyed", r$name))
  expect_false(isTRUE(r$trace$species$gley_place$passed))
  # a gleyed layer that ends above 50 cm is surface-gleyed
  h$designation[3L] <- "BELg"; h$designation[4L] <- "BT1"; p$horizons <- h
  r2 <- classify_kidpr2008(p, on_missing = "silent")
  expect_true(grepl("surface-gleyed", r2$name))
  tab <- Filter(function(t) t$id == "gley_place", .kidpr_sp_rules()$tables)[[1L]]
  expect_identical(.kidpr_sp_gley_class(c(FALSE, TRUE, FALSE), c(0, 45, 80), c(TRUE, FALSE, FALSE), tab, c(45, 80, 120)), "")
  expect_identical(.kidpr_sp_gley_class(c(FALSE, TRUE, FALSE), c(0, 30, 45), c(TRUE, FALSE, FALSE), tab, c(30, 45, 120)), "surface")
  expect_true(is.na(.kidpr_sp_gley_class(c(FALSE, TRUE, FALSE), c(0, 30, 45), c(TRUE, FALSE, FALSE), tab, c(30, NA, 120))))
})

test_that("C2: KA5 horizons in capitals do not make AH Russian", {
  skip_on_cran()
  for (d in list(c("AH", "SW", "SW", "SD", "SD", "C"), c("AH", "GO", "GO", "GR", "GR", "C"), c("AH", "M", "SW", "SD"))) {
    x <- .kidpr_designations(d, list())
    expect_false(x$kidpr, info = paste(d, collapse = "-"))
  }
  # AH beside a Russian-only index stays Russian
  expect_true(.kidpr_designations(c("AH", "TT", "C"), list())$kidpr)
})

test_that("C3: a declared notation reads its own letters for the hints", {
  skip_on_cran()
  cs <- .kidpr_designations(c("Ah", "Bmz", "Cz"), list(designation_system = "cssc"))
  expect_false(any(c("s") %in% unlist(cs$hint_features)))
  expect_true("\u22a5" %in% cs$hint_features[[2L]])
  fa <- .kidpr_designations(c("Ah", "Bf", "Cf"), list(designation_system = "fao"))
  expect_false("BHF" %in% fa$hint[[2L]])
  expect_true("\u22a5" %in% fa$hint_features[[2L]])
  # undeclared: as before (the iron B)
  un <- .kidpr_designations(c("Ah", "Bf", "Cf"), list())
  expect_true("BHF" %in% un$hint[[2L]])
})

test_that("C4: a chemozem whose original soil passes undecided classes has grade C at most", {
  skip_on_cran()
  p <- make_kidpr2008_example("CU")
  h <- data.table::copy(p$horizons); h$designation[2L] <- NA; p$horizons <- h
  r <- classify_kidpr2008(p, on_missing = "silent")
  expect_true(any(startsWith(r$provisional_because, "original_soil:")))
  expect_identical(r$evidence_grade, "C")
  expect_identical(classify_kidpr2008(make_kidpr2008_example("CU"), on_missing = "silent")$evidence_grade, "A")
})

test_that("C8: the CB and CJ examples write what their data say", {
  skip_on_cran()
  cb <- make_kidpr2008_example("CB")
  h <- data.table::copy(cb$horizons); h$oc_pct[3L] <- NA; cb$horizons <- h
  expect_identical(classify_kidpr2008(cb, on_missing = "silent")$name,
                   classify_kidpr2008(make_kidpr2008_example("CB"), on_missing = "silent")$name)
  cj <- make_kidpr2008_example("CJ")
  h <- data.table::copy(cj$horizons); h$caco3_pct <- NA; cj$horizons <- h
  expect_identical(classify_kidpr2008(cj, on_missing = "silent")$name,
                   classify_kidpr2008(make_kidpr2008_example("CJ"), on_missing = "silent")$name)
})

test_that("the readings of 2026-12-08 are recorded and system.yaml names the release", {
  skip_on_cran()
  rd <- yaml::read_yaml(system.file("rules", "kidpr2008", "readings.yaml", package = "soilKey"))$readings
  aud <- Filter(function(x) grepl("^Audit of 2026-12-06", x$topic), rd)
  expect_length(aud, 7L)
  for (x in aud) expect_true(grepl("\\(Hugo, 2026-12-08\\)\\.$", x$reading), info = x$topic)
  sy <- yaml::read_yaml(system.file("rules", "kidpr2008", "system.yaml", package = "soilKey"))
  expect_match(sy$implementation_status, "^soilKey v0\\.9\\.495")
})
