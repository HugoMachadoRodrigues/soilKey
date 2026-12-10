# v0.9.499: the WRB decisions of Hugo, 2026-12-09 (DECISOES.md items 1, 2, 3,
# 11 and 13; A6 kept): the argic horizon (texture of loamy sand or finer,
# criterion 4.b, thickness of the horizon, one tenth of the overlying mineral
# material, not part of a natric horizon), the ferralic horizon (8 % clay,
# coarse fragments, weatherable minerals, andic and vitric properties),
# is_loamy_sand_or_finer() and the text columns of harmonize_to_gsm().

.v499_pedon <- function(h) {
  PedonRecord$new(site = list(id = "v499", country = "XX", lat = 47, lon = 8),
                  horizons = ensure_horizon_schema(data.table::as.data.table(h)))
}

# An E over a Bt with clay films, loamy sand by default (9 % clay, 4 % silt:
# silt + 1.5 clay = 17.5, silt + 2 clay = 22).
.v499_argic <- function(bt_top = 30, bt_bottom = 60, bt_clay = 9, bt_silt = 4) {
  .v499_pedon(data.frame(
    designation = c("A", "E", "Bt", "C"),
    top_cm = c(0, 10, bt_top, bt_bottom),
    bottom_cm = c(10, bt_top, bt_bottom, bt_bottom + 40),
    clay_pct = c(2, 2, bt_clay, 3), silt_pct = c(3, 3, bt_silt, 3),
    sand_pct = c(95, 95, 100 - bt_clay - bt_silt, 94),
    oc_pct = c(1, 0.3, 0.2, 0.1)))
}

test_that("is_loamy_sand_or_finer() reads the limit of Table 8.39 (item 3)", {
  # silt + 1.5 clay >= 15 (p. 182); it was silt + 2 clay >= 15
  expect_false(is_loamy_sand_or_finer(90, 4, 6))     # 4 + 9 = 13
  expect_true(is_loamy_sand_or_finer(88, 6, 6))      # 6 + 9 = 15
  expect_true(is_loamy_sand_or_finer(NA, NA, 10))    # 10 % clay alone
  expect_true(is_loamy_sand_or_finer(NA, 15, NA))    # 15 % silt alone
  expect_false(is_loamy_sand_or_finer(92, NA, 4))    # silt = 100 - sand - clay = 4
  expect_true(is.na(is_loamy_sand_or_finer(NA, NA, 5)))
})

test_that("a field texture class reads as loamy sand or finer (item 1)", {
  r <- .texture_class_reading(c("LS", "LFS", "SL", "S", "FS", "US", "C", NA))
  expect_identical(r$loamy_sand_or_finer, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, NA))
  h <- data.frame(designation = c("A", "Bt"), top_cm = c(0, 20), bottom_cm = c(20, 40),
                  clay_pct = NA_real_, sand_pct = NA_real_, silt_pct = NA_real_,
                  texture_class_usda = c("S", "LS"))
  t <- test_texture_loamy_sand_or_finer(h)
  expect_true(t$passed)
  expect_identical(t$layers, 2L)
})

test_that("a loamy sand argic horizon passes with 15 cm, not with less (item 1, 4.b)", {
  a <- argic(.v499_argic())
  expect_true(a$passed)
  expect_identical(a$layers, 3L)
  expect_equal(a$evidence$thickness$details[[1]]$threshold, 15)
  # 10 cm of loamy sand: criterion 4.b asks 15 cm
  expect_false(argic(.v499_argic(bt_top = 30, bt_bottom = 40))$passed)
  # 10 cm of sandy loam (12 % clay, 10 % silt): 7.5 cm suffice (4.a)
  expect_true(argic(.v499_argic(bt_top = 30, bt_bottom = 40, bt_clay = 12, bt_silt = 10))$passed)
  # the USDA argillic reading keeps sandy loam or finer
  expect_false(isTRUE(argic(.v499_argic(), system = "usda")$passed))
  # a sand (6 % silt + 1.5 x 5 % clay < 15) is not argic even with enough clay increase
  s <- argic(.v499_argic(bt_clay = 7, bt_silt = 2))
  expect_false(isTRUE(s$passed))
})

test_that("the argic thickness is that of the horizon; a gap breaks it (item 1)", {
  h <- data.frame(designation = c("A", "E", "Bt1", "Bt2", "C"),
                  top_cm = c(0, 10, 30, 35, 40), bottom_cm = c(10, 30, 35, 40, 80),
                  clay_pct = c(10, 10, 25, 25, 12), silt_pct = c(30, 30, 30, 30, 30),
                  sand_pct = c(60, 60, 45, 45, 58), oc_pct = c(1, 0.3, 0.2, 0.2, 0.1))
  a <- argic(.v499_pedon(h))
  expect_true(a$passed)                       # 5 + 5 cm together
  expect_identical(a$layers, c(3L, 4L))
  # an undescribed 35-37 cm between the two layers breaks the run
  h2 <- h; h2$top_cm[4] <- 37; h2$bottom_cm[4] <- 42; h2$top_cm[5] <- 42
  expect_false(isTRUE(argic(.v499_pedon(h2))$passed))
})

test_that("the argic horizon is one tenth of the overlying mineral material (item 1)", {
  # a 10 cm Bt at 120-130 cm: one tenth of 120 cm is 12 cm
  h <- data.frame(designation = c("A", "E", "Bt", "C"),
                  top_cm = c(0, 20, 120, 130), bottom_cm = c(20, 120, 130, 160),
                  clay_pct = c(10, 10, 25, 12), silt_pct = c(30, 30, 30, 30),
                  sand_pct = c(60, 60, 45, 58), oc_pct = c(1, 0.3, 0.2, 0.1))
  a <- argic(.v499_pedon(h))
  expect_false(isTRUE(a$passed))
  d <- a$evidence$thickness$details[[1]]
  expect_equal(d$one_tenth_overlying, 12)
  # 20 cm of Bt at 120-140 cm passes
  h$bottom_cm[3] <- 140; h$top_cm[4] <- 140
  expect_true(argic(.v499_pedon(h))$passed)
})

test_that("argic() takes out the layers of a natric horizon (item 2, criterion 3.a)", {
  p <- make_solonetz_canonical()
  n <- natric_horizon(p)
  core <- .argic_core(p)
  a <- argic(p)
  expect_true(n$passed)
  expect_true(core$passed)
  expect_true(all(n$layers %in% core$layers))
  expect_length(intersect(a$layers, n$layers), 0L)
  expect_identical(a$evidence$not_natric$natric_layers, n$layers)
  # the name does not change: the Solonetz is keyed by its natric horizon
  expect_match(classify_wrb2022(p, on_missing = "silent")$name, "Solonetz")
  # the stand-ins of the other systems read the core test
  x <- list(pedon = p, cache = new.env())
  expect_true(.kidpr_wrb(x, "argic")$passed)
  expect_identical(.kidpr_wrb(x, "argic")$layers, core$layers)
  # a Luvisol without sodium data keeps its argic horizon
  l <- make_luvisol_canonical()
  expect_identical(argic(l)$layers, .argic_core(l)$layers)
})

test_that("ferralic() tests 8 % clay, coarse fragments, weatherable minerals, andic (items 3, 11)", {
  f <- make_ferralsol_canonical()
  fr <- ferralic(f)
  expect_true(fr$passed)
  expect_true(all(c("clay_min", "coarse_fragments", "weatherable_minerals",
                    "not_andic_vitric") %in% names(fr$evidence)))
  # weatherable minerals recorded at 10 % or more: the layers are not ferralic
  h <- data.table::copy(f$horizons)
  h$weatherable_minerals_pct <- 15
  expect_false(isTRUE(ferralic(PedonRecord$new(site = f$site, horizons = h))$passed))
  # not recorded: read as met, with a note (WRB reading, as USDA L21)
  h$weatherable_minerals_pct <- NA_real_
  r <- ferralic(PedonRecord$new(site = f$site, horizons = h))
  expect_true(r$passed)
  expect_match(r$notes, "Weatherable minerals not recorded")
  expect_true(length(r$evidence$weatherable_minerals$details$read_as_met) > 0L)
  # 80 % coarse fragments or more: not ferralic
  h <- data.table::copy(f$horizons); h$coarse_fragments_pct <- 85
  expect_false(isTRUE(ferralic(PedonRecord$new(site = f$site, horizons = h))$passed))
  # under 8 % clay: not ferralic (a sandy loam with 5 % clay and 30 % silt)
  h <- data.table::copy(f$horizons)
  h$clay_pct <- 5; h$silt_pct <- 30; h$sand_pct <- 65; h$cec_cmol <- 0.5
  r <- ferralic(PedonRecord$new(site = f$site, horizons = h))
  expect_false(isTRUE(r$passed))
  expect_identical(r$evidence$clay_min$layers, integer(0))
  # clay not recorded: criterion 1 undecided, unless a clay-rich field class
  expect_true(is.na(.ferralic_wrb2022_criteria(
    .v499_pedon(data.frame(designation = "Bw", top_cm = 0, bottom_cm = 50,
                           clay_pct = NA_real_)))$tests$clay_min$passed))
  expect_true(.ferralic_wrb2022_criteria(
    .v499_pedon(data.frame(designation = "Bw", top_cm = 0, bottom_cm = 50,
                           clay_pct = NA_real_, texture_class_usda = "C")))$tests$clay_min$passed)
  # a layer with vitric properties is excluded
  h <- data.table::copy(f$horizons)
  h$volcanic_glass_pct <- 20; h$al_ox_pct <- 1; h$fe_ox_pct <- 1
  h$phosphate_retention_pct <- 50
  r <- ferralic(PedonRecord$new(site = f$site, horizons = h))
  expect_false(isTRUE(r$passed))
  expect_identical(r$evidence$not_andic_vitric$layers, integer(0))
})

test_that("harmonize_to_gsm(): 'not recorded' competes as a value (item 13)", {
  # the 100-200 cm slice: Bt2 over 5 cm with clay films, C over 45 cm without
  expect_identical(.modal_by_overlap(c("common", NA), c(60, 105), c(105, 150), c(100, 200)),
                   NA_character_)
  # a value over most of the covered part wins; depth below the pit not counted
  expect_identical(.modal_by_overlap(c("C", NA), c(100, 140), c(140, 150), c(100, 200)), "C")
  # equal overlaps of a value and "not recorded": NA
  expect_identical(.modal_by_overlap(c("x", NA), c(0, 10), c(10, 20), c(0, 20)), NA_character_)
  # ties between two values go to the uppermost horizon (item 3), not the
  # alphabetically first
  expect_identical(.modal_by_overlap(c("massive", "blocky"), c(0, 10), c(10, 20), c(0, 20)),
                   "massive")
  skip_if_not_installed("mpspline2")
  horizons <- data.frame(designation = c("Ap", "E", "Bt1", "Bt2", "C"),
    top_cm = c(0, 18, 35, 60, 105), bottom_cm = c(18, 35, 60, 105, 150),
    munsell_hue_moist = c("10YR", "10YR", "7.5YR", "7.5YR", "10YR"),
    munsell_value_moist = c(3, 5, 4, 4, 5), munsell_chroma_moist = c(3, 3, 4, 4, 4),
    sand_pct = c(45, 47, 33, 34, 44), silt_pct = c(37, 38, 32, 33, 36),
    clay_pct = c(18, 15, 35, 33, 20), oc_pct = c(1.4, 0.5, 0.4, 0.3, 0.1),
    ph_h2o = c(6.2, 6.3, 6.5, 6.8, 7.2), cec_cmol = c(14, 9, 22, 20, 12),
    bs_pct = c(75, 72, 82, 88, 95), clay_films_amount = c(NA, NA, "common", "common", NA),
    structure_type = c("granular", "platy", "subangular blocky", "subangular blocky", "massive"))
  field <- PedonRecord$new(site = list(id = "my-profile", country = "CH", lat = 47.1, lon = 8.4),
                           horizons = horizons)
  sl <- harmonize_to_gsm(list(field), verbose = FALSE)[[1]]$horizons
  last <- nrow(sl)
  expect_identical(sl$designation[last], "C")
  expect_identical(sl$structure_type[last], "massive")
  expect_true(is.na(sl$clay_films_amount[last]))
})

test_that("the WRB readings file holds the readings of 2026-12-09", {
  f <- system.file("rules", "wrb2022", "readings.yaml", package = "soilKey")
  expect_true(nzchar(f))
  y <- yaml::read_yaml(f)$readings
  # v0.9.500: the Technosols readings follow the four of 0.9.499
  expect_gte(length(y), 4L)
  expect_true(any(grepl("weatherable minerals", vapply(y, `[[`, "", "topic"))))
})
