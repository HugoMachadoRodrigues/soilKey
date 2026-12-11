# v0.9.495 (Hugo, 2026-12-08): the audit of the Australian Soil
# Classification (book audit/asc.md): the defects of class (a) and the
# decisions taken on the readings.

.mk_asc495 <- function(h, site = list()) {
  site <- utils::modifyList(list(id = "t", country = "AU", designation_system = "asc",
                                 drainage_class = "well drained"), site)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}

.set_cols <- function(p, ...) {
  q <- p$clone(deep = TRUE)
  v <- list(...)
  for (k in names(v)) q$horizons[[k]] <- v[[k]]
  q
}

test_that("A1: the 30 mm of the textural B is read on the A horizons above it", {
  skip_on_cran()
  p <- make_asc3_example("chromosols")
  # a thick A1 over a 3 cm A2e: the A is 30 cm thick, the A2e alone 3 cm
  q <- .set_cols(p, top_cm = c(0, 27, 30, 55, 80), bottom_cm = c(27, 30, 55, 80, 110))
  expect_true(soilKey:::textural_b_asc(q)$passed)
  expect_identical(classify_asc3(q, on_missing = "silent")$rsg_or_order, "Chromosol")
  # a 3 cm A over the B still fails
  r <- .mk_asc495(list(designation = c("A1", "B21t", "B22t"), top_cm = c(0, 3, 30), bottom_cm = c(3, 30, 60),
                       field_texture = c("SL", "LMC", "MC"), clay_pct = c(14, 42, 48),
                       boundary_distinctness = c("abrupt", "gradual", NA)))
  expect_false(soilKey:::textural_b_asc(r)$passed)
})

test_that("A2: an intertidal flat or a tidal creek is tidal flooding", {
  skip_on_cran()
  d <- make_asc3_example("dermosols")
  expect_false(isTRUE(soilKey:::hydrosol_asc(d)$passed))
  d$site$landform_element <- "intertidal flat"
  expect_true(soilKey:::hydrosol_asc(d)$passed)
  o <- make_asc3_example("organosols")
  expect_true(soilKey:::organosol_asc(o)$passed)
  o$site$landform_element <- "tidal creek"
  expect_false(soilKey:::organosol_asc(o)$passed)
  # a supratidal flat is not read as tidal flooding
  o$site$landform_element <- "supratidal flat"
  expect_true(soilKey:::organosol_asc(o)$passed)
})

test_that("A3: organic materials on saprolite or fragmental material are an Organosol (ii)", {
  skip_on_cran()
  base <- list(designation = c("P1", "C"), top_cm = c(0, 15), bottom_cm = c(15, 100),
               field_texture = c("HP", "SL"), clay_pct = c(NA, 12), oc_pct = c(35, 0.3))
  sap <- .mk_asc495(c(base, list(layer_origin = c(NA, "saprolite"))))
  expect_true(soilKey:::organosol_asc(sap)$passed)
  frag <- .mk_asc495(c(base, list(coarse_fragments_pct = c(0, 80))))
  expect_true(soilKey:::organosol_asc(frag)$passed)
  # over thick unconsolidated mineral material it is not
  allu <- .mk_asc495(c(base, list(layer_origin = c(NA, "alluvium"), coarse_fragments_pct = c(0, 5))))
  expect_false(soilKey:::organosol_asc(allu)$passed)
})

test_that("A4: an O1 litter with no organic C is not organic material", {
  skip_on_cran()
  p <- .mk_asc495(list(designation = c("O1", "R"), top_cm = c(0, 12), bottom_cm = c(12, 40),
                       oc_pct = c(NA, NA)))
  x <- soilKey:::.asc_horizons(p)
  expect_identical(soilKey:::.asc_organic_material(x, p)[1], FALSE)
  expect_false(soilKey:::organosol_asc(p)$passed)
  # with organic C measured, the C decides
  q <- .set_cols(p, oc_pct = c(30, NA))
  x <- soilKey:::.asc_horizons(q)
  expect_identical(soilKey:::.asc_organic_material(x, q)[1], TRUE)
})

test_that("A5: a trace of artefacts is not anthropic material", {
  skip_on_cran()
  expect_true(soilKey:::anthroposol_asc(make_asc3_example("anthroposols"))$passed)
  r <- make_asc3_example("rudosols")
  # artefacts in a layer of unrecorded origin: undecided
  q <- .set_cols(r, artefacts_pct = c(1, 0, NA))
  expect_true(is.na(soilKey:::anthroposol_asc(q)$passed))
  # in a layer of recorded natural origin: a trace
  q2 <- .set_cols(q, layer_origin = c("aeolian", "aeolian", NA))
  expect_false(soilKey:::anthroposol_asc(q2)$passed)
})

test_that("B1: the base status uses the known cations as a lower bound", {
  skip_on_cran()
  p <- make_asc3_example("chromosols")
  q <- .set_cols(p, na_cmol = c(0.1, 0.1, NA, NA, NA))
  bs <- soilKey:::.asc_base_status(soilKey:::.asc_horizons(q))
  expect_true(all(is.infinite(bs$hi[3:5])))
  expect_true(soilKey:::base_status_asc(q, "eutrophic")$passed)
  expect_false(soilKey:::base_status_asc(q, "mesotrophic")$passed)
  expect_match(classify_asc3(q, on_missing = "silent")$name, "Eutrophic")
  # no cation at all: no base status
  r <- .set_cols(p, na_cmol = NA_real_, ca_cmol = NA_real_, mg_cmol = NA_real_, k_cmol = NA_real_)
  expect_true(is.na(soilKey:::base_status_asc(r, "eutrophic")$passed))
  # a low known sum cannot rule out a higher class
  s <- .set_cols(p, ca_cmol = c(4, 2, 0.5, 0.5, 0.5), mg_cmol = NA_real_, k_cmol = NA_real_, na_cmol = NA_real_)
  expect_true(is.na(soilKey:::base_status_asc(s, "dystrophic")$passed))
})

test_that("B3: a calcareous soil with no calcareous horizon is Calcic", {
  skip_on_cran()
  p <- make_asc3_example("calcarosols")
  # strongly calcareous, 5 % segregations, no k and no calcareous horizon
  q <- .set_cols(p, designation = c("A1", "B21", "B22", "BC", "C"),
                 secondary_carbonates_pct = c(0, 5, 5, 5, 5), carbonate_soft_pct = c(0, 4, 4, 4, 4),
                 carbonate_hard_pct = c(0, 1, 1, 1, 0), caco3_pct = c(2, 6, 6, 5, 5))
  x <- soilKey:::.asc_horizons(q)
  expect_false(any(soilKey:::.asc_calcareous_horizons(x) %in% TRUE))
  expect_false(soilKey:::carbonate_suborder_asc(q, "hypocalcic")$passed)
  expect_true(soilKey:::carbonate_suborder_asc(q, "calcic")$passed)
  res <- classify_asc3(q, on_missing = "silent")
  expect_identical(res$levels$code[res$levels$level == "suborders"], "BD")
  # a soil with no carbonate is not
  d <- make_asc3_example("dermosols")
  expect_false(soilKey:::carbonate_suborder_asc(d, "calcic")$passed)
})

test_that("B4b: a thin massive top over a massive A is part of a Massive surface", {
  skip_on_cran()
  v <- make_asc3_example("vertosols")
  v$site$surface_condition <- "cracking"
  m <- .mk_asc495(list(designation = c("A11", "A12", "B21", "B22"), top_cm = c(0, 2, 10, 50),
                       bottom_cm = c(2, 10, 50, 100), field_texture = c("MC", "HC", "HC", "HC"),
                       clay_pct = c(50, 58, 60, 60), structure_grade = c("structureless", "weak", "strong", "strong"),
                       structure_type = c("massive", "massive", "lenticular", "lenticular"),
                       slickensides = c("absent", "absent", "many", "many")), list(surface_condition = "cracking"))
  expect_true(soilKey:::vertosol_surface_asc(m, "massive")$passed)
  expect_false(soilKey:::vertosol_surface_asc(m, "crusty")$passed)
  # over a pedal A the thin top is a crust
  p <- .set_cols(m, structure_grade = c("structureless", "strong", "strong", "strong"),
                 structure_type = c("massive", "blocky", "lenticular", "lenticular"))
  expect_true(soilKey:::vertosol_surface_asc(p, "crusty")$passed)
  expect_false(soilKey:::vertosol_surface_asc(p, "massive")$passed)
})

test_that("B5 (reviewed in 0.9.505, item 16): an ESP over two classes has no class", {
  skip_on_cran()
  p <- make_asc3_example("sodosols")
  # upper 0.2 m of the B2t: 10 cm at ESP 10, 10 cm at ESP 20 (mean 15).
  # v0.9.505 (Hugo, 2026-12-09, item 16): no class covers the major part, so
  # none holds; 0.9.495 to 0.9.499 took the weighted mean (Mesonatric)
  q <- .set_cols(p, top_cm = c(0, 12, 30, 40, 80), bottom_cm = c(12, 30, 40, 80, 110),
                 cec_cmol = c(8, 5, 20, 20, 18), na_cmol = c(0.1, 0.1, 2, 4, 4))
  expect_false(soilKey:::esp_great_group_asc(q, "mesonatric")$passed)
  expect_false(soilKey:::esp_great_group_asc(q, "subnatric")$passed)
  expect_false(soilKey:::esp_great_group_asc(q, "hypernatric")$passed)
  # a class covering the major part still decides
  r <- .set_cols(q, na_cmol = c(0.1, 0.1, 2, 2, 4))
  expect_true(soilKey:::esp_great_group_asc(r, "subnatric")$passed)
  expect_false(soilKey:::esp_great_group_asc(r, "mesonatric")$passed)
})

test_that("C3: Tenosols reached past an undecided order keep the name, grade C", {
  skip_on_cran()
  te <- classify_asc3(make_asc3_example("tenosols"), on_missing = "silent")
  expect_identical(te$rsg_or_order, "Tenosol")
  # drainage unrecorded: the Hydrosols are undecided before the Tenosols
  p <- make_asc3_example("tenosols")
  p$site$drainage_class <- NA
  r <- classify_asc3(p, on_missing = "silent")
  expect_identical(r$rsg_or_order, "Tenosol")
  expect_false(grepl("Undecided", r$name))
  expect_identical(r$evidence_grade, "C")
  expect_true("orders:HY" %in% r$provisional_because)
  expect_true(any(grepl("inferred by elimination", r$warnings)))
})

test_that("C4: no Arenosol credit for 3rd-edition labels", {
  skip_on_cran()
  f <- soilKey:::.asc_label_third_edition
  expect_true(f(list(sali_asc_edition = "3rd (2021)")))
  expect_false(f(list(sali_asc_edition = "2nd (2016)")))
  expect_true(f(list(date = "2023-05-02")))
  expect_true(f(list(date = "02052023")))
  expect_false(f(list(date = "19052001")))
  expect_false(f(list(date = "1987-11-20")))
  expect_true(is.na(f(list())))
})

test_that("C9: suffixes after the digits and suffix-only designations are read", {
  skip_on_cran()
  d <- soilKey:::.asc_designations(c("A1", "Bt1k", "Bt2n", "Ap2cc", "k", "m", "A0"), list(designation_system = "asc"))
  expect_identical(d$role, c("A1", "B2", "B2", "A1", "other", "other", "other"))
  expect_identical(d$k[c(2, 5)], c(TRUE, TRUE))
  expect_identical(d$t[2], TRUE)
  expect_identical(d$p[4], TRUE)
  expect_identical(d$m[6], TRUE)
  expect_false(d$known[5])
  # FAO/USDA notation: a suffix after the subdivision digit
  u <- soilKey:::.asc_designations(c("A", "Bt1k", "C"), list(country = "AU"))
  expect_identical(u$k[2], TRUE)
})

test_that("C11: NatSoil total gypsum (11A1) is read as caso4_pct", {
  skip_on_cran()
  expect_true("11A1" %in% soilKey:::.NATSOIL_LAB$caso4_pct$codes)
})
