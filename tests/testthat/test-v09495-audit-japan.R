# v0.9.495 (Hugo, 2026-12-08): the audit of the Japanese keys (SCSJ 2017 and
# CSCJ 2011). Made-up profiles and the package examples; no Japanese data.

.jpa <- function(h, site = list()) {
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  base <- list(id = "t", country = "JP", designation_system = "scsj", drainage_class = "well drained",
               land_use = "forest")
  PedonRecord$new(site = utils::modifyList(base, site), horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
.set <- function(p, ...) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  a <- list(...)
  for (k in names(a)) h[[k]] <- a[[k]]
  q$horizons <- h
  q
}
.code <- function(r) r$levels$code[nrow(r$levels)]

test_that("A1: Alo alone decides Alo + 1/2 Feo when it passes and Feo is missing", {
  skip_on_cran()
  h <- data.frame(phosphate_absorption_coef = NA_real_, phosphate_retention_pct = NA_real_,
                  al_ox_pct = c(2.5, 1.0), fe_ox_pct = NA_real_, fiber_content_rubbed_pct = NA_real_)
  des <- list(role = c("A", "A"))
  kb <- .scsj_kuroboku_rows(h, des, c(5, 5))
  expect_true(kb[1L]); expect_true(is.na(kb[2L]))
  # B4: in the CSCJ, not in a layer of volcanic ejecta
  kb2 <- .scsj_kuroboku_rows(h, des, c(5, 5), list(ejecta = c(TRUE, FALSE)), "cscj2011")
  expect_true(is.na(kb2[1L]))
  expect_true(.scsj_kuroboku_rows(h, des, c(5, 5), list(ejecta = c(FALSE, FALSE)), "cscj2011")[1L])
  # the immature kuroboku range: Alo of 2.0 % already above it
  # v0.9.499 (item 10): out of the range by Alo + 1/2 Feo, but the P
  # retention is not measured and could fall in it: undecided
  ik <- .scsj_immature_kuroboku_rows(h, des, c(1, 1), list(ejecta = c(TRUE, TRUE)))
  expect_true(is.na(ik[1L]))
  h2 <- h; h2$phosphate_retention_pct <- 90
  expect_false(.scsj_immature_kuroboku_rows(h2, des, c(1, 1), list(ejecta = c(TRUE, TRUE)))[1L])
  # the Andic subgroups at 1.2 %
  b <- make_scsj2017_example("brown_forest")
  b <- .set(b, phosphate_absorption_coef = NA_real_, phosphate_retention_pct = NA_real_,
            al_ox_pct = 1.6, fe_ox_pct = NA_real_)
  expect_true(andic_subgroup_scsj(b)$passed)
  # the Andosol example without the coefficient keys as an Andosol
  a <- make_scsj2017_example("andosol")
  a <- .set(a, phosphate_absorption_coef = NA_real_, phosphate_retention_pct = NA_real_, fe_ox_pct = NA_real_)
  if (all(is.na(a$horizons$al_ox_pct))) a <- .set(a, al_ox_pct = 3)
  expect_identical(classify_scsj2017(a, on_missing = "silent")$levels$code[1L], "C")
})

test_that("A2: a designated B without a colour is undecided for the bleached horizon", {
  skip_on_cran()
  x <- .scsj_profile(.jpa(list(designation = c("A", "E", "Bw", "Bs"), top_cm = c(0, 10, 20, 40),
                               bottom_cm = c(10, 20, 40, 60), oc_pct = c(4, 1, 0.5, 1))))
  bl <- .scsj_bleached_rows(x)
  expect_identical(bl, c(FALSE, TRUE, NA, FALSE))
})

test_that("A3: a red layer below 1 m does not undo a Podzol", {
  skip_on_cran()
  p <- make_scsj2017_example("podzol")
  expect_true(podzols_scsj(p)$passed)
  h <- as.data.frame(p$horizons)
  last <- nrow(h)
  add <- h[last, , drop = FALSE]
  bot <- max(h$bottom_cm, na.rm = TRUE)
  add$designation <- "2C"; add$top_cm <- max(bot, 120); add$bottom_cm <- add$top_cm + 30
  add$munsell_hue_moist <- "2.5YR"; add$munsell_value_moist <- 4; add$munsell_chroma_moist <- 6
  add$oc_pct <- 0.2
  if (bot < 120) {
    gap <- h[last, , drop = FALSE]; gap$top_cm <- bot; gap$bottom_cm <- 120; gap$designation <- "C"
    add <- rbind(gap, add)
  }
  q <- PedonRecord$new(site = p$site, horizons = ensure_horizon_schema(data.table::as.data.table(rbind(h, add))))
  expect_true(podzols_scsj(q)$passed)
})

test_that("A4, B1, B2: the Japanese texture classes are read", {
  skip_on_cran()
  h <- data.frame(field_texture = c("LiC", "SiL", "LS", NA, "sandy loam"),
                  texture_class_jp = c(NA, NA, NA, "S", "LS"), stringsAsFactors = FALSE)
  expect_identical(.scsj_sl_or_finer(h), c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(.scsj_jp_sandy(data.frame(texture_class_jp = c("\u7802\u571f", "CoSL", "x"))), c(TRUE, FALSE, NA))
  r <- make_scsj2017_example("regosol")
  expect_true(sandy_regosols_scsj(r)$passed)
  q <- .set(r, field_texture = NA_character_, clay_pct = NA_real_, silt_pct = NA_real_, sand_pct = NA_real_,
            texture_class_jp = "S")
  expect_true(sandy_regosols_scsj(q)$passed)
  q <- .set(q, texture_class_jp = "SiL")
  expect_false(sandy_regosols_scsj(q)$passed)
})

test_that("A5: the Red-Yellow 25 cm are added up over the argic horizon", {
  skip_on_cran()
  p <- .jpa(list(designation = c("A", "Bt1", "Bt2", "Bt3", "C"), top_cm = c(0, 15, 30, 40, 55),
                 bottom_cm = c(15, 30, 40, 55, 100), oc_pct = c(3, 0.6, 0.5, 0.4, 0.2),
                 munsell_hue_moist = c("10YR", "2.5YR", "10YR", "2.5YR", "10YR"),
                 munsell_value_moist = c(3, 4, 4, 4, 5), munsell_chroma_moist = c(3, 6, 4, 6, 4),
                 clay_pct = c(15, 30, 30, 32, 25), clay_films_amount = c(NA, "common", "common", "common", NA),
                 ph_h2o = 4.8, bs_pct = 20, structure_grade = "moderate",
                 layer_origin = "weathered sedimentary rock", redoximorphic_features_pct = 0))
  r <- red_yellow_soils_scsj(p)
  expect_true(r$evidence$argic_red_yellow)
  expect_true(r$passed)
})

test_that("A6: field observations not recorded are absent in a described undesignated horizon", {
  skip_on_cran()
  x <- .scsj_profile(.jpa(list(top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 90), oc_pct = c(3, 0.5, 0.3),
                               munsell_hue_moist = c("10YR", "10YR", "5GY"), munsell_value_moist = c(3, 5, 5),
                               munsell_chroma_moist = c(2, 4, 1), clay_pct = c(20, 25, 25)),
                          list(designation_system = NA)))
  g <- .scsj_gley_feature_rows(x)
  expect_false(g[2L]); expect_true(is.na(g[3L]))
  w <- .scsj_wetness_rows(x)
  expect_false(w$any[2L])
  expect_false(.scsj_unrecorded_absent(x)[3L])
})

test_that("B3: the CSCJ names a fill by the features of its material", {
  skip_on_cran()
  ry <- make_cscj2011_example("red_yellow"); hr <- as.data.frame(ry$horizons)
  mk <- function(th) {
    fill <- hr[grepl("^Bt", hr$designation), ][1:2, ]
    fill$designation <- c("C1", "C2"); fill$top_cm <- c(0, th / 2); fill$bottom_cm <- c(th / 2, th)
    fill$layer_origin <- "fill"
    below <- hr; below$top_cm <- below$top_cm + th; below$bottom_cm <- below$bottom_cm + th
    below$designation <- paste0("2", below$designation)
    PedonRecord$new(site = list(id = "f", country = "JP", designation_system = "scsj", landform = "hill"),
                    horizons = ensure_horizon_schema(data.table::rbindlist(list(fill, below), fill = TRUE)))
  }
  p <- mk(40)
  x <- .scsj_profile(.cscj_marked(p))
  mf <- .cscj_fill_features(x, which(x$orig$fill))
  expect_true(mf$hit); expect_identical(mf$possible, "G")
  r <- classify_cscj2011(p, on_missing = "silent")
  expect_identical(r$levels$code[1L], "G")
})

test_that("B4: the CSCJ reads Alo + 1/2 Feo only outside layers of volcanic ejecta", {
  skip_on_cran()
  a <- make_cscj2011_example("andosol")
  q <- .set(a, phosphate_absorption_coef = NA_real_, phosphate_retention_pct = NA_real_,
            al_ox_pct = 2.2, fe_ox_pct = 1.0, active_al_test = NA_character_)
  x <- .scsj_profile(.cscj_marked(q))
  expect_true(all(is.na(x$kb[x$orig$ejecta])))
  xs <- .scsj_profile(q)
  expect_true(all(xs$kb[xs$orig$ejecta] %in% TRUE))
})

test_that("C1: other declared notations are read only where the letters agree", {
  skip_on_cran()
  d <- .scsj_designations(c("R-Ap", "R", "Bv", "Go", "Ae", "Bt"), list(designation_system = "ka5"))
  expect_identical(d$role, c("other", "other", "B", "G", "other", "B"))
  d <- .scsj_designations(c("Ao", "A1", "A2", "B2h", "Cs", "C"), list(designation_system = "cpcs"))
  expect_identical(d$role, c("other", "A", "other", "B", "other", "C"))
  d <- .scsj_designations(c("Bs", "Bg"), list(designation_system = "kidpr2008"))
  expect_identical(d$role, c("other", "B"))
  # KA5 Rigosol: R is deep-ploughed, not bedrock
  p <- .jpa(list(designation = c("R-Ap", "R", "C"), top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 120),
                 oc_pct = c(2, 1, 0.3), clay_pct = 20), list(designation_system = "ka5"))
  expect_false(isTRUE(lithosols_scsj(p)$passed))
})

test_that("C2: L and F are the forest floor only on top, and only in the Japanese notation", {
  skip_on_cran()
  d <- .scsj_designations(c("L", "F", "H", "A", "B"), list(), top = c(0, 2, 4, 8, 30))
  expect_identical(d$role, c("O", "O", "O", "A", "B"))
  d <- .scsj_designations(c("H1", "H2", "C", "L", "F"), list(), top = c(0, 30, 60, 110, 120))
  expect_identical(d$role, c("H", "H", "C", "other", "other"))
  d <- .scsj_designations(c("H", "L"), list(), top = c(0, 50))
  expect_identical(d$role, c("H", "other"))
  d <- .scsj_designations(c("A", "L"), list(designation_system = "fao"), top = c(0, 30))
  expect_identical(d$role, c("A", "other"))
})

test_that("C3: A0 and A00 are the forest floor in the Japanese notation", {
  skip_on_cran()
  d <- .scsj_designations(c("A00", "A0", "A1", "B"), list(), top = c(0, 2, 8, 30))
  expect_identical(d$role, c("O", "O", "A", "B"))
  d <- .scsj_designations(c("A0", "A1"), list(designation_system = "fao2006"))
  expect_identical(d$role, c("A", "A"))
})

test_that("C4: Cr is a reduced C in the FAO 1977 and 1990, ISRIC and HSCS notations", {
  skip_on_cran()
  for (ds in c("fao1977", "FAO 1990", "isric", "hscs", "fao2006"))
    expect_true(.scsj_designations("Cr1", list(designation_system = ds))$gley_master, info = ds)
  expect_true(.scsj_designations("Cr", list(designation_system = "usda"))$weathered_rock)
  expect_true(.scsj_designations("Cr", list())$weathered_rock)
})

test_that("C5: an unreadable designation leaves the humic surface horizon undecided", {
  skip_on_cran()
  h <- list(designation = c("A1", "A2", "Bw", "C"), top_cm = c(0, 20, 45, 80), bottom_cm = c(20, 45, 80, 120),
            oc_pct = c(9, 6, 2, 0.8), phosphate_absorption_coef = c(2200, 2100, 1900, 1600),
            munsell_hue_moist = "10YR", munsell_value_moist = c(2, 2, 4, 5), munsell_chroma_moist = c(1, 2, 4, 6),
            structure_grade = "moderate", clay_pct = 20, layer_origin = "volcanic ash",
            redoximorphic_features_pct = 0)
  expect_true(humic_surface_scsj(.jpa(h))$passed)
  h$designation <- c("A1", "XX9", "Bw", "C")
  r <- humic_surface_scsj(.jpa(h))
  expect_true(is.na(r$passed))
  expect_true("designation" %in% r$missing)
})

test_that("C7: the offline ISIS benchmark of the Japanese keys maps the old names", {
  skip_on_cran()
  f <- system.file("benchmarks", "jp_isis.R", package = "soilKey")
  skip_if(!nzchar(f))
  e <- new.env()
  sys.source(f, envir = e)
  expect_true(is.function(e$jp_isis_benchmark))
  expect_identical(e$.jp_isis_target("Brown Lowland Paddy Soil", "cscj2011"), "F")
  expect_identical(e$.jp_isis_target("Gleyed Ando Soil", "scsj2017"), "C")
  expect_true(is.na(e$.jp_isis_target("Unknown", "scsj2017")))
})
