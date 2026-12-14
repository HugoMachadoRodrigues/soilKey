# v0.9.502: the Polish soil classification (Systematyka gleb Polski, 6th ed.,
# 2019; SGP6), classify_sgp6(): the examples, and synthetic profiles just
# inside and just outside the decision points of the key (the reading sheet
# pl_sgp6, labels 3a; items 1-41 decided by Hugo on 2026-12-09).

# A mineral profile with the example's defaults: no artefacts, mottles,
# coarse fragments, carbonates, slickensides or clay films; dry colours one
# step lighter; a bulk density of 1.4 in mineral rows.
sgp6_profile <- function(h, site = list()) {
  site <- utils::modifyList(list(id = "sgp6-test", country = "PL", designation_system = "pl_sgp6",
                                 landform = "plain", groundwater_kind = "none observed"), site)
  base <- list(redoximorphic_features_pct = 0, coarse_fragments_pct = 0, caco3_pct = 0,
               artefacts_pct = 0, slickensides = "none", clay_films_amount = "none",
               boundary_topography = "smooth")
  h <- utils::modifyList(base, h)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  if (is.null(h$munsell_value_dry)) h$munsell_value_dry <- h$munsell_value_moist + 1
  if (is.null(h$munsell_chroma_dry)) h$munsell_chroma_dry <- h$munsell_chroma_moist + 1
  if (is.null(h$bulk_density_g_cm3))
    h$bulk_density_g_cm3 <- ifelse(is.na(h$oc_pct) | h$oc_pct < 12, 1.4, NA)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}

# A brown soil (kambik) to modify: A 0-25, Bw 25-60, BC 60-90, C 90-150.
sgp6_brown <- function(...) {
  h <- list(designation = c("A", "Bw", "BC", "C"), top_cm = c(0, 25, 60, 90), bottom_cm = c(25, 60, 90, 150),
            oc_pct = c(1.5, 0.4, 0.2, 0.1), ph_h2o = c(5.0, 4.8, 5.0, 5.5),
            clay_pct = 14, silt_pct = 30, sand_pct = 56,
            structure_grade = c("weak", "moderate", "weak", "structureless"),
            structure_type = c("granular", "subangular blocky", "subangular blocky", "massive"),
            munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5, 6), munsell_chroma_moist = c(3, 6, 4, 3))
  utils::modifyList(h, list(...))
}

sgp6_codes <- function(p) {
  r <- classify_sgp6(p, on_missing = "silent")
  lv <- r$levels
  list(order = lv$code[lv$level == "orders"][1L], type = lv$code[lv$level == "types"][1L],
       name = r$name, grade = r$evidence_grade, res = r)
}

test_that("the system is registered", {
  s <- soilkey_systems()
  expect_true("sgp6" %in% s$id)
  r <- classify_sgp6(make_sgp6_example("brunatnoziemne"), on_missing = "silent")
  expect_identical(r$system_id, "sgp6")
  rd <- yaml::read_yaml(system.file("rules", "sgp6", "readings.yaml", package = "soilKey"))$readings
  # v0.9.512 (Hugo, 2026-12-11, items 14 and 22): readings 50 and 51 added
  expect_length(rd, 51L)
  st <- yaml::read_yaml(system.file("rules", "sgp6", "subtypes.yaml", package = "soilKey"))
  expect_identical(sum(lengths(st$subtypes)), 183L)
  expect_length(st$subtypes, 30L)
  va <- yaml::read_yaml(system.file("rules", "sgp6", "varieties.yaml", package = "soilKey"))$varieties
  expect_length(va, 60L)
})

test_that("each example keys to its order and type with nothing undecided", {
  want <- c(organiczne = "O/OT", antropogeniczne = "A/AX", peczniejace = "W/WW", czarnoziemne = "C/CC",
            plowoziemne = "P/PP", bielicoziemne = "L/LA", glejoziemne = "G/GG", brunatnoziemne = "B/BB",
            slabo_uksztaltowane = "S/SN", rdzawe = "B/BV")
  for (t in names(want)) {
    k <- sgp6_codes(make_sgp6_example(t))
    expect_identical(paste(k$order, k$type, sep = "/"), want[[t]], info = t)
    # v0.9.512 (Hugo, 2026-12-11, item 14): the rusty soil has no laboratory
    # data for path 3b of the spodik; reading 50 decides it, grade B
    expect_identical(k$grade, if (t == "rdzawe") "B" else "A", info = t)
    expect_length(k$res$provisional_because %||% character(0), 0L)
  }
  expect_match(sgp6_codes(make_sgp6_example("plowoziemne"))$name, "^Gleby p\u0142owe typowe")
  expect_identical(sgp6_codes(make_sgp6_example("bielicoziemne"))$name, "Bielice")
  expect_identical(sgp6_codes(make_sgp6_example("brunatnoziemne"))$name, "Gleby brunatne w\u0142a\u015bciwe")
})

test_that("order 1: 30 cm of organic material within 60 cm", {
  org <- function(th) sgp6_profile(list(designation = c("Oa", "Cgg"), top_cm = c(0, th), bottom_cm = c(th, 120),
      oc_pct = c(40, 0.3), water_saturation_days = c(365, 365), clay_pct = c(NA, 3), silt_pct = c(NA, 4), sand_pct = c(NA, 93),
      munsell_hue_moist = c("10YR", "5Y"), munsell_value_moist = c(2, 5), munsell_chroma_moist = c(1, 1)),
      site = list(groundwater_kind = "observed", groundwater_depth_cm = 40, landform = "valley floor"))
  expect_identical(sgp6_codes(org(30))$order, "O")
  expect_false(identical(sgp6_codes(org(25))$order, "O"))
})

test_that("order 1: 12 % Corg is organic only where saturated 30 days (item 10)", {
  wet <- function(days) sgp6_profile(list(designation = c("Oa", "C"), top_cm = c(0, 40), bottom_cm = c(40, 120),
      oc_pct = c(15, 0.3), water_saturation_days = c(days, NA), clay_pct = c(NA, 3), silt_pct = c(NA, 4), sand_pct = c(NA, 93),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 6), munsell_chroma_moist = c(1, 4)))
  expect_identical(sgp6_codes(wet(60))$order, "O")
  expect_false(identical(sgp6_codes(wet(10))$order, "O"))
})

test_that("order 1: 10 cm of organic material directly on rock", {
  rk <- function(th) sgp6_profile(list(designation = c("Oa", "R"), top_cm = c(0, th), bottom_cm = c(th, th + 30),
      oc_pct = c(35, NA), water_saturation_days = c(10, NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, NA), munsell_chroma_moist = c(1, NA)),
      site = list(parent_material = "granite"))
  expect_identical(sgp6_codes(rk(10))$order, "O")
  expect_false(identical(sgp6_codes(rk(8))$order, "O"))
})

test_that("order 2: 20 % artefacts on average to 100 cm", {
  art <- function(a) sgp6_profile(sgp6_brown(artefacts_pct = a, artefacts_urbic_pct = a))
  expect_identical(sgp6_codes(art(20))$order, "A")
  expect_identical(sgp6_codes(art(15))$order, "B")
})

test_that("order 2: 10 % reactive artefacts on average to 100 cm", {
  art <- function(a) sgp6_profile(sgp6_brown(artefacts_pct = a, artefacts_industrial_pct = a,
                                             artefacts_organic = "absent"))
  expect_identical(sgp6_codes(art(10))$order, "A")
  expect_identical(sgp6_codes(art(8))$order, "B")
})

test_that("order 2: a geomembrane within 100 cm", {
  gm <- function(d) sgp6_profile(sgp6_brown(), site = list(geomembrane = "yes", geomembrane_depth_cm = d))
  expect_identical(sgp6_codes(gm(95))$order, "A")
  expect_identical(sgp6_codes(gm(110))$order, "B")
})

test_that("order 3: a wertik within 100 cm under 30 % clay", {
  w <- function(clay_top) sgp6_profile(list(designation = c("A", "Bi", "C"), top_cm = c(0, 25, 80), bottom_cm = c(25, 80, 130),
      clay_pct = c(clay_top, 55, 50), silt_pct = c(35, 30, 35), sand_pct = c(65 - clay_top, 15, 15), oc_pct = c(1.0, 0.8, 0.4),
      ph_h2o = c(7.0, 7.4, 7.6), slickensides = c("none", "many", "common"),
      structure_grade = c("moderate", "strong", "moderate"),
      structure_type = c("subangular blocky", "wedge-shaped", "prismatic"), cracks_width_cm = c(1, 1.5, NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(3, 3, 3)))
  expect_identical(sgp6_codes(w(30))$order, "W")
  expect_false(identical(sgp6_codes(w(28))$order, "W"))
})

test_that("order 4: a mollik 30 cm thick", {
  m <- function(th) sgp6_profile(list(designation = c("A", "Bw", "C"), top_cm = c(0, th, 70), bottom_cm = c(th, 70, 140),
      oc_pct = c(2.0, 0.4, 0.2), ph_h2o = c(6.5, 6.8, 7.0), clay_pct = 15, silt_pct = 40, sand_pct = 45,
      structure_grade = c("moderate", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 5, 6), munsell_chroma_moist = c(2, 5, 4),
      munsell_value_dry = c(3, 6, 7), munsell_chroma_dry = c(2, 5, 4)))
  expect_identical(sgp6_codes(m(30))$order, "C")
  expect_identical(sgp6_codes(m(25))$order, "B")
})

test_that("order 4: pHw 5.5 parts mollik and umbrik; CS either way", {
  m <- function(ph) {
    p <- sgp6_profile(list(designation = c("A", "Bw", "C"), top_cm = c(0, 35, 70), bottom_cm = c(35, 70, 140),
      oc_pct = c(2.0, 0.4, 0.2), ph_h2o = c(ph, ph, ph), clay_pct = 15, silt_pct = 40, sand_pct = 45,
      structure_grade = c("moderate", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 5, 6), munsell_chroma_moist = c(2, 5, 4),
      munsell_value_dry = c(3, 6, 7), munsell_chroma_dry = c(2, 5, 4)))
    x <- .sgp6_x(p)
    list(k = sgp6_codes(p), mol = .sgp6_mollic(x, "mollik", 30)$passed, umb = .sgp6_mollic(x, "umbrik", 30)$passed)
  }
  a <- m(5.5); b <- m(5.4)
  expect_identical(c(a$k$type, b$k$type), c("CS", "CS"))
  expect_true(a$mol); expect_false(a$umb)
  expect_false(b$mol); expect_true(b$umb)
})

test_that("CC: secondary carbonates within 150 cm (item 29)", {
  cc <- function(sec, bottom = 160) {
    p <- make_sgp6_example("czarnoziemne")
    h <- data.table::copy(p$horizons)
    h$secondary_carbonates_pct <- c(0, 0, sec, sec)
    h$designation <- c("Ap", "A", "AC", "C")
    h$bottom_cm[4] <- bottom
    h$caco3_pct <- c(0, 0, 0, 0)
    PedonRecord$new(site = p$site, horizons = h)
  }
  expect_identical(sgp6_codes(cc(3))$type, "CC")
  expect_identical(sgp6_codes(cc(0))$type, "CS")
  # a description that ends above 150 cm without them is undecided
  k <- sgp6_codes(cc(0, bottom = 120))
  expect_identical(k$type, "CS")
  expect_identical(k$grade, "C")
})

test_that("CR: carbonate rock within 40 cm under a mollik", {
  cr <- function(d) sgp6_profile(list(designation = c("A", "R"), top_cm = c(0, d), bottom_cm = c(d, d + 40),
      oc_pct = c(3.0, NA), ph_h2o = c(7.5, NA), caco3_pct = c(5, NA), clay_pct = c(25, NA), silt_pct = c(40, NA), sand_pct = c(35, NA),
      structure_grade = c("strong", NA), structure_type = c("granular", NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, NA), munsell_chroma_moist = c(2, NA),
      munsell_value_dry = c(3, NA), munsell_chroma_dry = c(2, NA)),
      site = list(parent_material = "limestone"))
  expect_identical(sgp6_codes(cr(40))$type, "CR")
  expect_identical(sgp6_codes(cr(45))$type, "CS")
})

test_that("CD: gley from 80 cm under a mollik of pHw 5.5", {
  cd <- function(top) {
    p <- sgp6_profile(list(designation = c("A", "BC", "Cgg"), top_cm = c(0, 35, top), bottom_cm = c(35, top, top + 40),
      oc_pct = c(2.5, 0.8, 0.2), ph_h2o = c(6.5, 7.0, 7.2), clay_pct = 20, silt_pct = 50, sand_pct = 30,
      structure_grade = c("moderate", "weak", "structureless"), structure_type = c("granular", "subangular blocky", "massive"),
      redoximorphic_features_pct = c(0, 0, 5),
      munsell_hue_moist = c("10YR", "10YR", "5Y"), munsell_value_moist = c(2, 4, 5), munsell_chroma_moist = c(1, 3, 1),
      munsell_value_dry = c(3, 5, 6), munsell_chroma_dry = c(1, 3, 1)),
      site = list(groundwater_kind = "observed", groundwater_depth_cm = top + 10, landform = "plain"))
    sgp6_codes(p)$type
  }
  expect_identical(cd(80), "CD")
  expect_identical(cd(110), "CS")
})

test_that("argik: + 4 points of clay below 10 % clay above", {
  a <- function(bt) sgp6_profile(list(designation = c("Ap", "Et", "Bt", "C"), top_cm = c(0, 25, 40, 90), bottom_cm = c(25, 40, 90, 150),
      oc_pct = c(1.0, 0.3, 0.2, 0.1), ph_h2o = 6.0, clay_pct = c(8, 8, bt, 10), silt_pct = c(20, 20, 20, 20),
      sand_pct = c(72, 72, 80 - bt, 70), clay_films_amount = c("none", "none", "few", "none"),
      structure_grade = c("weak", "weak", "moderate", "structureless"),
      structure_type = c("granular", "platy", "subangular blocky", "massive"),
      boundary_distinctness = "gradual",
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "10YR"), munsell_value_moist = c(4, 6, 5, 6),
      munsell_chroma_moist = c(3, 3, 5, 4), munsell_value_dry = c(5, 7, 6, 7), munsell_chroma_dry = c(3, 3, 5, 5)))
  expect_identical(sgp6_codes(a(12))$order, "P")
  expect_false(identical(sgp6_codes(a(11))$order, "P"))
})

test_that("argik: x 1.4 the clay above from 10 %", {
  a <- function(bt) sgp6_profile(list(designation = c("Ap", "Et", "Bt", "C"), top_cm = c(0, 25, 40, 90), bottom_cm = c(25, 40, 90, 150),
      oc_pct = c(1.0, 0.3, 0.2, 0.1), ph_h2o = 6.0, clay_pct = c(15, 15, bt, 18), silt_pct = 60,
      sand_pct = c(25, 25, 40 - bt, 22), clay_films_amount = c("none", "none", "few", "none"),
      structure_grade = c("weak", "weak", "moderate", "structureless"),
      structure_type = c("granular", "platy", "subangular blocky", "massive"),
      boundary_distinctness = "gradual",
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "10YR"), munsell_value_moist = c(4, 6, 5, 6),
      munsell_chroma_moist = c(3, 3, 5, 4), munsell_value_dry = c(5, 7, 6, 7), munsell_chroma_dry = c(3, 3, 5, 5)))
  expect_identical(sgp6_codes(a(21))$order, "P")
  expect_false(identical(sgp6_codes(a(20))$order, "P"))
})

test_that("argik: lamellae summing to 15 cm", {
  l <- function(cum) sgp6_profile(list(designation = c("A", "E", "E&Bt", "C"), top_cm = c(0, 20, 50, 120), bottom_cm = c(20, 50, 120, 170),
      oc_pct = c(1.0, 0.2, 0.1, 0.05), ph_h2o = 5.5, clay_pct = c(3, 3, 4, 3), silt_pct = 4, sand_pct = c(93, 93, 92, 93),
      lamellae_cumulative_cm = c(NA, NA, cum, NA),
      structure_type = c("granular", "single grain", "single grain", "single grain"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6, 6, 7), munsell_chroma_moist = c(3, 3, 4, 4)))
  expect_identical(sgp6_codes(l(15))$order, "P")
  expect_false(identical(sgp6_codes(l(12))$order, "P"))
})

test_that("order 6: a spodik within 100 cm", {
  s <- function(top) {
    p <- make_sgp6_example("bielicoziemne")
    h <- data.table::copy(p$horizons)
    # Ofh 0-6, Es 6-top, Bhs top-(top+10), Bs to top+35, C below
    h$bottom_cm[2] <- top; h$top_cm[3] <- top; h$bottom_cm[3] <- top + 10
    h$top_cm[4] <- top + 10; h$bottom_cm[4] <- top + 35; h$top_cm[5] <- top + 35; h$bottom_cm[5] <- top + 100
    PedonRecord$new(site = p$site, horizons = h)
  }
  expect_identical(sgp6_codes(s(100))$order, "L")
  expect_false(identical(sgp6_codes(s(110))$order, "L"))
})

test_that("order 7: groundwater gley from 30 cm", {
  g <- function(top) {
    p <- sgp6_profile(list(designation = c("A", "Bw", "Cgg"), top_cm = c(0, 20, top), bottom_cm = c(20, top, 150),
      oc_pct = c(1.5, 0.4, 0.2), ph_h2o = 6.0, clay_pct = 12, silt_pct = 40, sand_pct = 48,
      structure_grade = c("weak", "moderate", "structureless"), structure_type = c("granular", "subangular blocky", "massive"),
      redoximorphic_features_pct = c(0, 0, 5),
      munsell_hue_moist = c("10YR", "10YR", "5Y"), munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 6, 1)),
      site = list(groundwater_kind = "observed", groundwater_depth_cm = top + 10, landform = "plain"))
    sgp6_codes(p)$order
  }
  expect_identical(g(30), "G")
  expect_identical(g(40), "B")
})

test_that("order 7: stagnic gley 50 cm thick from 25 cm", {
  s <- function(bot) {
    p <- sgp6_profile(list(designation = c("A", "Bg", "BC"), top_cm = c(0, 25, bot), bottom_cm = c(25, bot, 150),
      oc_pct = c(1.5, 0.4, 0.2), ph_h2o = 6.0, clay_pct = 14, silt_pct = 40, sand_pct = 46,
      structure_grade = c("weak", "moderate", "weak"), structure_type = c("granular", "subangular blocky", "subangular blocky"),
      redoximorphic_features_pct = c(0, 60, 0), mottle_colors = c(NA, "7.5YR 5/8; 2.5Y 6/2", NA),
      munsell_hue_moist = c("10YR", "10YR", "10YR"), munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 4, 4)))
    sgp6_codes(p)$order
  }
  expect_identical(s(75), "G")
  expect_false(identical(s(65), "G"))
})

test_that("order 8: rubik, kambik and siderik types", {
  expect_identical(sgp6_codes(make_sgp6_example("brunatnoziemne"))$type, "BB")
  expect_identical(sgp6_codes(make_sgp6_example("rdzawe"))$type, "BV")
  # the parent colour is the nearest C or BC below (item 24)
  # a rubik is gp (loamy sand to sandy loam) or coarser, gl excluded
  rb <- sgp6_profile(sgp6_brown(munsell_hue_moist = c("10YR", "5YR", "10YR", "10YR"), designation = c("A", "Bo", "BC", "C"),
                                clay_pct = c(14, 8, 14, 14), silt_pct = c(30, 15, 30, 30), sand_pct = c(56, 77, 56, 56)))
  expect_identical(sgp6_codes(rb)$type, "BH")
  # one hue page redder than the parent rock is not a rubik (item 25)
  nb <- sgp6_profile(sgp6_brown(munsell_hue_moist = c("10YR", "5YR", "7.5YR", "10YR"), designation = c("A", "Bw", "BC", "C")))
  expect_identical(sgp6_codes(nb)$type, "BB")
})

test_that("BB: w, wy and kw by pHw 4.7 in 25-100 cm", {
  bb <- function(ph) sgp6_profile(sgp6_brown(ph_h2o = c(5.0, ph, ph, ph)))
  n1 <- sgp6_codes(bb(4.5))$name
  n2 <- sgp6_codes(bb(4.7))$name
  expect_match(n1, "kwa\u015bne")
  expect_false(grepl("kwa\u015bne", n2))
})

test_that("order 9: initial soils, rankers and rendzinas by rock depth", {
  rk <- function(d, lith = "granite", caco3 = 0) sgp6_profile(list(designation = c("A", "C", "R"),
      top_cm = c(0, min(10, d - 1), d), bottom_cm = c(min(10, d - 1), d, d + 30),
      oc_pct = c(1.5, 0.3, NA), ph_h2o = c(5.5, 6.0, NA), caco3_pct = c(caco3, caco3, NA),
      clay_pct = c(10, 10, NA), silt_pct = c(30, 30, NA), sand_pct = c(60, 60, NA),
      structure_grade = c("weak", "structureless", NA), structure_type = c("granular", "massive", NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, NA), munsell_chroma_moist = c(3, 4, NA)),
      site = list(parent_material = lith))
  expect_identical(sgp6_codes(rk(9))$type, "SI")
  expect_identical(sgp6_codes(rk(50))$type, "SQ")
  expect_identical(sgp6_codes(rk(55))$type, "SY")
  expect_identical(sgp6_codes(rk(30, "limestone", 5))$type, "SR")
  expect_identical(sgp6_codes(rk(35, "limestone", 5))$type, "SQ")
})

test_that("order 9: SN sands to 100 cm, finer layers 10 % at most", {
  sn <- function(th) sgp6_profile(list(designation = c("A", "C1", "C2", "C3"), top_cm = c(0, 15, 60, 60 + th),
      bottom_cm = c(15, 60, 60 + th, 150), oc_pct = c(0.8, 0.1, 0.1, 0.05), ph_h2o = 5.5,
      clay_pct = c(3, 2, 15, 2), silt_pct = c(5, 3, 40, 3), sand_pct = c(92, 95, 45, 95),
      structure_type = c("granular", "single grain", "massive", "single grain"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6, 5, 7), munsell_chroma_moist = c(2, 4, 3, 3)),
      site = list(landform = "dune"))
  expect_identical(sgp6_codes(sn(10))$type, "SN")
  expect_identical(sgp6_codes(sn(15))$type, "SY")
})

test_that("mady need a Holocene setting (item 36)", {
  md <- function(landform) sgp6_profile(list(designation = c("A", "C1", "C2", "C3"), top_cm = c(0, 15, 40, 80),
      bottom_cm = c(15, 40, 80, 150), oc_pct = c(1.2, 0.8, 0.2, 0.6), ph_h2o = 6.5,
      clay_pct = c(10, 15, 5, 20), silt_pct = c(40, 50, 10, 50), sand_pct = c(50, 35, 85, 30),
      layer_origin = c(NA, "fluvial", "fluvial", "fluvial"), stratification_pattern = c(NA, "stratified", "stratified", "stratified"),
      structure_type = c("granular", "massive", "single grain", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 6, 5), munsell_chroma_moist = c(3, 4, 4, 3)),
      site = list(landform = landform))
  expect_identical(sgp6_codes(md("floodplain"))$type, "SF")
  expect_identical(sgp6_codes(md("moraine plateau"))$type, "SY")
})

test_that("the naming rules: typowe alone, priority replaces the type name, extra subtypes to the varieties", {
  r <- classify_sgp6(make_sgp6_example("rdzawe"), on_missing = "silent")
  expect_identical(r$name, "Gleby rdzawe typowe")
  r <- classify_sgp6(make_sgp6_example("bielicoziemne"), on_missing = "silent")
  expect_false(grepl("typowe", r$name))
  expect_identical(r$qualifiers$subtypes, "bi")
  # a subtype list of more than two: the third goes to the varieties
  st <- .sgp6_tables()
  ex <- st$sub$exclusive$all
  expect_gt(length(ex), 20L)
  expect_true(any(vapply(ex, function(p) setequal(unlist(p), c("pm", "gg")), NA)))
})

test_that("buried soils and covers: pz for 10-50 cm over a buried soil (item 7)", {
  bz <- function(th) sgp6_profile(list(designation = c("C", "Ab", "Bwb", "Cb"), top_cm = c(0, th, th + 25, th + 60),
      bottom_cm = c(th, th + 25, th + 60, th + 120), oc_pct = c(0.2, 1.5, 0.4, 0.1), ph_h2o = 5.5,
      clay_pct = 10, silt_pct = 30, sand_pct = 60,
      structure_grade = c("structureless", "weak", "moderate", "structureless"),
      structure_type = c("single grain", "granular", "subangular blocky", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(6, 4, 5, 6), munsell_chroma_moist = c(4, 3, 6, 3)))
  v1 <- classify_sgp6(bz(30), on_missing = "silent")$qualifiers$varieties
  v2 <- classify_sgp6(bz(8), on_missing = "silent")$qualifiers$varieties
  expect_true("pz" %in% v1)
  expect_false("pz" %in% v2)
})

test_that("the Polish notation: a mixed profile leaves its readings undecided (item 9)", {
  p <- sgp6_profile(list(designation = c("Ah", "Bgg", "Hb"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100),
      oc_pct = c(1.5, 0.4, 20), clay_pct = 12, silt_pct = 40, sand_pct = 48,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 2), munsell_chroma_moist = c(3, 2, 1)),
      site = list(designation_system = NA))
  n <- .sgp6_notation(p)
  expect_true(is.na(n$pl))
  q <- sgp6_profile(list(designation = c("Ah", "Bgg", "Cgg"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100),
      oc_pct = c(1.5, 0.4, 0.2), clay_pct = 12, silt_pct = 40, sand_pct = 48,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 2, 1)),
      site = list(designation_system = NA, country = "PL"))
  expect_true(isTRUE(.sgp6_notation(q)$pl))
  # never from the country
  r <- sgp6_profile(list(designation = c("A", "Bw", "C"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100),
      oc_pct = c(1.5, 0.4, 0.2), clay_pct = 12, silt_pct = 40, sand_pct = 48,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 4, 4)),
      site = list(designation_system = NA, country = "PL"))
  expect_false(isTRUE(.sgp6_notation(r)$pl))
})

test_that("PTG texture classes from the fractions (item 22)", {
  f <- function(s, si, c) .sgp6_ptg_from_pct(c, si, s)
  expect_identical(f(97, 2, 1), "pl")
  expect_identical(f(90, 6, 4), "ps")
  expect_identical(f(80, 15, 5), "pg")
  expect_identical(f(30, 40, 30), "gi")
  expect_identical(f(5, 30, 65), "ic")
})

test_that("salinity not measured is undecided; a measured ECe decides (item 40, follow-up 8)", {
  x <- .sgp6_x(make_sgp6_example("brunatnoziemne"))
  expect_true(all(is.na(.sgp6_salinity_rows(x, "saline"))))
  p <- sgp6_profile(sgp6_brown(ec_dS_m = 1))
  x <- .sgp6_x(p)
  expect_true(all(.sgp6_salinity_rows(x, "saline") %in% FALSE))
  expect_true(all(.sgp6_salinity_rows(x, "saline_sodic") %in% FALSE))
  expect_true(all(is.na(.sgp6_salinity_rows(x, "sodic"))))
  q <- sgp6_profile(sgp6_brown(ec_dS_m = 6, ph_saturation_extract = 7.8, sar = 5))
  expect_true(all(.sgp6_salinity_rows(.sgp6_x(q), "saline") %in% TRUE))
})
