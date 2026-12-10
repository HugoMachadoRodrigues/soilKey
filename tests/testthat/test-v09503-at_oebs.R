# v0.9.503 (Hugo, 2026-12-09, at_oebs): the Austrian soil classification
# (OeBS 2011 keyed in the order of 2002), and KA6 item 19 (Dh, bare E and M).

# A profile in the declared OeBS notation.
.oebs_test_p <- function(designation, top, bottom, ..., site = list()) {
  h <- data.frame(designation = designation, top_cm = top, bottom_cm = bottom, stringsAsFactors = FALSE)
  extra <- list(...)
  for (k in names(extra)) h[[k]] <- rep_len(extra[[k]], nrow(h))
  PedonRecord$new(site = c(list(id = "oebs-test", country = "AT", designation_system = "OeBS 2011"), site),
                  horizons = ensure_horizon_schema(data.table::as.data.table(h)))
}
.oebs_type <- function(p) {
  r <- classify_oebs2011(p, on_missing = "silent")
  r$levels$code[r$levels$level == "types"] %||% NA_character_
}
.oebs_passed <- function(fn, p, ...) fn(p, ...)$passed

test_that("the registry carries the Austrian system and its rules validate", {
  expect_true("oebs2011" %in% soilkey_systems()$id)
  expect_identical(.system_resolve("at_oebs"), "oebs2011")
  v <- .validate_rules("oebs2011")
  expect_length(v$missing, 0L)
  expect_length(v$unsuffixed, 0L)
  expect_length(v$mixed, 0L)
  expect_length(v$malformed, 0L)
  expect_length(v$codes, 0L)
})

test_that("every example keys to its own type", {
  for (t in .OEBS_EXAMPLE_TYPES) {
    expect_identical(.oebs_type(make_oebs2011_example(t)), t, info = t)
  }
})

test_that("the result carries the levels, the horizons read and the order", {
  r <- classify_oebs2011(make_oebs2011_example("braunerde"), on_missing = "silent")
  expect_identical(r$levels$level, c("orders", "classes", "types", "subtypes"))
  expect_identical(r$levels$code[4L], "braunerde_typisch")
  expect_identical(r$evidence_grade, "A")
  expect_identical(r$qualifiers$oebs_horizons$horizon, c("A", "Bv", "C"))
  expect_identical(r$rsg_or_order, "Terrestrische B\u00f6den")
})

test_that("the notation reader splits the OeBS suffixes", {
  expect_identical(.oebs_parse_one("Go,r")$code, "Go,r")
  expect_identical(.oebs_parse_one("Aegd")$code, "Ae,gd")
  expect_identical(.oebs_parse_one("Cn")$code, "Cn")
  expect_identical(.oebs_parse_one("Ynat")$code, "Ynat")
  expect_identical(.oebs_parse_one("A/B")$caps, "AB")
  expect_false(.oebs_parse_one("Xq")$ok)
})

test_that("organic matter limits of the Anmoor: 10 % and 35 %, more than 30 cm", {
  g <- function(oc, bot = 40) .oebs_test_p(c("A", "Gr"), c(0, bot), c(bot, 100), oc_pct = c(oc, 0.3),
                                           redoximorphic_features_pct = c(0, 1), reduction_colours_pct = c(0, 95),
                                           caco3_pct = 0, site = list(slope_pct = 1))
  expect_identical(.oebs_type(g(10 / 1.72 + 1e-6)), "anmoor")
  expect_false(identical(.oebs_type(g(9.9 / 1.72)), "anmoor"))
  expect_false(identical(.oebs_type(g(35 / 1.72 + 1e-6)), "anmoor"))
  # 30 cm exactly is the anmoorig subtype, not the Anmoor (item 22)
  expect_false(identical(.oebs_type(g(15 / 1.72, bot = 30)), "anmoor"))
  expect_identical(.oebs_type(g(15 / 1.72, bot = 31)), "anmoor")
})

test_that("a peat soil needs 30 cm of T", {
  t <- function(b) .oebs_test_p(c("T", "G"), c(0, b), c(b, 100), oc_pct = c(40, 0.5),
                                site = list(mire_water_supply = "groundwater"))
  expect_true(.oebs_passed(peat_soil_oebs, t(30)))
  expect_false(.oebs_passed(peat_soil_oebs, t(29)))
})

test_that("the humus horizon of the Tschernoseme is more than 30 cm", {
  a <- function(b) .oebs_test_p(c("A", "C"), c(0, b), c(b, 100), oc_pct = c(2.5, 0.2), caco3_pct = c(2, 15))
  expect_false(.oebs_passed(a_deep_oebs, a(30)))
  expect_true(.oebs_passed(a_deep_oebs, a(31)))
})

test_that("a B soil needs 10 cm of B (Kalklehm-Rendzina below)", {
  b <- function(th) .oebs_test_p(c("A", "Bv,rel", "Cn"), c(0, 20, 20 + th), c(20, 20 + th, 60),
                                 oc_pct = c(5, 0.7, 0.1), carbonate_whole_soil_pct = c(NA, NA, 92))
  expect_true(.oebs_passed(b_ge10_oebs, b(10)))
  expect_false(.oebs_passed(b_ge10_oebs, b(9)))
})

test_that("carbonate-free is under 0.5 %; pure carbonate rock is over 75 %", {
  cf <- function(x) .oebs_test_p(c("A", "C"), c(0, 30), c(30, 100), oc_pct = c(2, 0.2), caco3_pct = x)
  expect_true(.oebs_passed(carbonate_free_100_oebs, cf(0.49)))
  expect_false(.oebs_passed(carbonate_free_100_oebs, cf(0.5)))
  rk <- function(x, so4 = 0) .oebs_test_p(c("A", "Cn"), c(0, 20), c(20, 50), oc_pct = c(5, 0.1),
                                           carbonate_whole_soil_pct = c(NA, x), caso4_pct = c(NA, so4))
  expect_false(.oebs_passed(rock_pure_carbonate_oebs, rk(75)))
  expect_true(.oebs_passed(rock_pure_carbonate_oebs, rk(75.1)))
  expect_true(.oebs_passed(rock_pure_carbonate_oebs, rk(60, so4 = 20)))
  # gypsum as a field observation (follow-up 2 b): nothing recorded, CaSO4
  # absent with a note; a sign of gypsum not measured, undecided
  r0 <- rock_pure_carbonate_oebs(rk(75, so4 = NA))
  expect_false(r0$passed)
  expect_true(r0$assumed)
  expect_match(r0$notes, "no gypsum recorded")
  expect_true(.oebs_passed(rock_pure_carbonate_oebs, rk(80, so4 = NA)))
  gv <- .oebs_test_p(c("A", "Cn"), c(0, 20), c(20, 50), oc_pct = c(5, 0.1), carbonate_whole_soil_pct = c(NA, 60),
                     gypsum_visible_pct = c(NA, 5))
  r1 <- rock_pure_carbonate_oebs(gv)
  expect_true(is.na(r1$passed))
  expect_true("caso4_pct" %in% r1$missing)
  gs <- .oebs_test_p(c("A", "Cn,cs"), c(0, 20), c(20, 50), oc_pct = c(5, 0.1), carbonate_whole_soil_pct = c(NA, 60))
  expect_true(is.na(.oebs_passed(rock_pure_carbonate_oebs, gs)))
  gl <- .oebs_test_p(c("A", "Cn"), c(0, 20), c(20, 50), oc_pct = c(5, 0.1), carbonate_whole_soil_pct = c(NA, 60),
                     site = list(parent_material = "Anhydrit"))
  expect_true(is.na(.oebs_passed(rock_pure_carbonate_oebs, gl)))
  # a measured CaSO4 always decides
  expect_false(.oebs_passed(rock_pure_carbonate_oebs, .oebs_test_p(c("A", "Cn,cs"), c(0, 20), c(20, 50),
    oc_pct = c(5, 0.1), carbonate_whole_soil_pct = c(NA, 60), caso4_pct = c(NA, 10))))
  # a loose C counts as the substrate
  lc <- .oebs_test_p(c("A", "Cv"), c(0, 20), c(20, 80), oc_pct = c(3, 0.2), caco3_pct = c(NA, 0), caso4_pct = c(NA, 0))
  expect_false(.oebs_passed(rock_pure_carbonate_oebs, lc))
})

test_that("the Pseudogley gate: P of 10 cm or Agd + P of 20 cm, within 50 cm", {
  s <- list(slope_pct = 1)
  p1 <- function(top, bot) .oebs_test_p(c("A", "P", "C"), c(0, top, bot), c(top, bot, 120),
                                        oc_pct = c(3, 0.5, 0.1), caco3_pct = 0, site = s)
  expect_true(.oebs_passed(stagnic_gate_oebs, p1(20, 30)))
  expect_false(.oebs_passed(stagnic_gate_oebs, p1(20, 29)))
  expect_true(.oebs_passed(stagnic_gate_oebs, p1(49, 70)))
  expect_false(.oebs_passed(stagnic_gate_oebs, p1(50, 70)))
  p2 <- function(bot) .oebs_test_p(c("Agd", "P", "C"), c(0, 12, bot), c(12, bot, 120),
                                   oc_pct = c(3, 0.5, 0.1), caco3_pct = 0, site = s)
  expect_true(.oebs_passed(stagnic_gate_oebs, p2(20)))
  expect_false(.oebs_passed(stagnic_gate_oebs, p2(19)))
})

test_that("the Gleye: a Gr or Go,r within 80 cm; the Brauner Gley at 40 cm", {
  g <- function(top) .oebs_test_p(c("A", "Gr"), c(0, top), c(top, 120), oc_pct = c(3, 0.2),
                                  redoximorphic_features_pct = c(0, 1), caco3_pct = 0, site = list(slope_pct = 1))
  expect_true(.oebs_passed(groundwater_g_oebs, g(79)))
  expect_false(.oebs_passed(groundwater_g_oebs, g(80)))
  b <- function(bg) .oebs_test_p(c("A", "BGo", "Gr"), c(0, 20, bg), c(20, bg, 100), oc_pct = c(3, 0.5, 0.2),
                                 caco3_pct = 0, site = list(slope_pct = 1))
  expect_true(.oebs_passed(brown_gley_oebs, b(40)))
  expect_false(.oebs_passed(brown_gley_oebs, b(39)))
})

test_that("Podsol against Semipodsol: an Ae of 3 cm", {
  p <- function(ae) .oebs_test_p(c("Ae", "Bs", "C"), c(0, ae, 40), c(ae, 40, 80), oc_pct = c(1, 1, 0.2), caco3_pct = 0)
  expect_identical(.oebs_type(p(3)), "podsol")
  expect_identical(.oebs_type(p(2)), "semipodsol")
})

test_that("the Bt of the Parabraunerde: clay over 25 % and 15 % more than the topsoil", {
  p <- function(top_clay, bt_clay) .oebs_test_p(c("A", "Bt", "C"), c(0, 25, 80), c(25, 80, 120),
                                                oc_pct = c(2, 0.3, 0.1), clay_pct = c(top_clay, bt_clay, 20), caco3_pct = 0)
  expect_true(.oebs_passed(parabraunerde_oebs, p(20, 26)))
  expect_false(.oebs_passed(parabraunerde_oebs, p(20, 25)))
  expect_false(.oebs_passed(parabraunerde_oebs, p(23, 26)))
})

test_that("slope water: 5 degrees are 8.75 %", {
  p <- function(sl) .oebs_test_p(c("A", "P", "S", "C"), c(0, 10, 25, 80), c(10, 25, 80, 110),
                                 oc_pct = c(3, 0.6, 0.3, 0.1), caco3_pct = 0, site = list(slope_pct = sl))
  expect_identical(.oebs_type(p(8.75)), "hangpseudogley")
  expect_false(identical(.oebs_type(p(8.7)), "hangpseudogley"))
})

test_that("the Deponieboden: 20 cm of technogenic material within 70 cm", {
  p <- function(top, bot) .oebs_test_p(c("A", "C", "Ytec", "C"), c(0, 10, top, bot), c(10, top, bot, 120),
                                       oc_pct = c(3, 0.3, 1, 0.1), caco3_pct = 0)
  expect_true(.oebs_passed(deponie_oebs, p(50, 70)))
  expect_false(.oebs_passed(deponie_oebs, p(51, 70)))
  expect_false(.oebs_passed(deponie_oebs, p(70, 100)))
  # a layer technogenic only by soilKey's 50 % line: provisional, grade C
  a <- .oebs_test_p(c("A", "C", "C"), c(0, 10, 40), c(10, 40, 100), oc_pct = c(3, 1, 0.1),
                    artefacts_pct = c(0, 60, 0), caco3_pct = 0, caso4_pct = 0)
  expect_true(.oebs_passed(deponie_oebs, a))
  expect_true(deponie_oebs(a)$provisional)
  ra <- classify_oebs2011(a, on_missing = "silent")
  expect_identical(ra$levels$code[ra$levels$level == "types"], "deponieboden")
  expect_identical(ra$evidence_grade, "C")
  expect_false(deponie_oebs(p(50, 70))$provisional)
  # artefacts between 0 and 50 % leave the layer undecided
  q <- .oebs_test_p(c("A", "C"), c(0, 10), c(10, 60), oc_pct = c(3, 0.3), artefacts_pct = c(0, 30), caco3_pct = 0)
  expect_true(is.na(.oebs_passed(deponie_oebs, q)))
})

test_that("types resting on rarely recorded data stay undecided (item 15, 18)", {
  m <- make_oebs2011_example("hochmoor")
  m$site$mire_water_supply <- NULL
  r <- classify_oebs2011(m, on_missing = "silent")
  expect_match(r$name, "^\\[Undecided in the ")
  expect_match(r$name, "hochmoor"); expect_match(r$name, "niedermoor")
  expect_identical(r$levels$code[r$levels$level == "classes"], "moore_anmoore")
  d <- make_oebs2011_example("dy")
  d$horizons$layer_origin <- NA_character_
  r <- classify_oebs2011(d, on_missing = "silent")
  expect_match(r$name, "dy \\(dy\\)|\\(dy\\)"); expect_match(r$name, "gyttja"); expect_match(r$name, "sapropel")
  p <- make_oebs2011_example("reliktpseudogley")
  p$site$water_regime_oebs <- NULL
  r <- classify_oebs2011(p, on_missing = "silent")
  expect_match(r$name, "reliktpseudogley"); expect_match(r$name, "typischer_pseudogley")
  expect_true("water_regime_oebs" %in% r$missing_data)
})

test_that("an undeclared Austrian profile is read through the KA5 recogniser, provisional", {
  p <- PedonRecord$new(site = list(id = "at-ka5", country = "AT"), horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(designation = c("Ah", "Bv", "Cv"), top_cm = c(0, 10, 50),
      bottom_cm = c(10, 50, 100), oc_pct = c(4, 0.6, 0.1), caco3_pct = 0,
      munsell_hue_moist = c("10YR", "10YR", "2.5Y"), munsell_value_moist = c(3, 5, 6),
      munsell_chroma_moist = c(2, 6, 3)))))
  # no gypsum recorded: CaSO4 absent, with a note (follow-up 2 b)
  r <- classify_oebs2011(p, on_missing = "silent")
  expect_true(any(grepl("no gypsum recorded", r$warnings)))
  expect_identical(r$levels$code[r$levels$level == "types"], "braunerde")
  expect_true(r$evidence_grade %in% c("C", "D"))
  expect_true(any(grepl("KA5 recogniser", r$warnings)))
  expect_true(all(r$qualifiers$oebs_horizons$route == "ka5"))
})

test_that("a declared OeBS is no longer taken by the KA5 as its own (item 14)", {
  k <- function(x) .ka5_key_is_ka5(.ka5_declared_key(list(designation_system = x)))
  expect_false(k("Bodensystematik 2000"))
  expect_false(k("Bodensystematik 2011"))
  expect_false(k("\u00d6BS 2011"))
  expect_true(k("Bodensystematik"))
  expect_true(k("KA5"))
  expect_true(.oebs_declared(list(designation_system = "\u00d6sterreichische Bodensystematik")))
  expect_true(.oebs_declared(list(designation_system = "AT")))
  expect_false(.oebs_declared(list(designation_system = "KA5")))
  expect_false(.oebs_declared(list(country = "AT")))
})

test_that("KA6 item 19: Dh is the KA5 Ex; a bare E or M stays unread in a KA6 profile", {
  d6 <- .ka5_designations(c("Ah", "Dh", "E", "M", "IIM2", "Bv"), site = list(designation_system = "KA6"))
  expect_identical(d6$code[2L], "Ex")
  expect_true(all(is.na(d6$code[3:5])))
  expect_true(all(lengths(d6$unread[3:5]) == 1L))
  expect_true(any(grepl("KA6 item 19", unlist(d6$notes[3:5]))))
  expect_identical(d6$code[6L], "Bv")
  d5 <- .ka5_designations(c("Ah", "E", "M", "Bv"), site = list(designation_system = "KA5"))
  expect_identical(d5$code[2:3], c("E", "M"))
  # Au stays unread until the KA6 book
  expect_true(is.na(.ka5_designations(c("Au", "Bv"), site = list(designation_system = "KA6"))$code[1L]))
})

test_that("the KA5-route cap applies only to exits that test horizons (follow-up 5)", {
  for (t in c("dy", "gyttja", "sapropel")) {
    r <- classify_oebs2011(make_oebs2011_example(t), on_missing = "silent")
    expect_identical(r$evidence_grade, "A", info = t)
    expect_false(any(grepl("KA5 recogniser", r$warnings)), info = t)
  }
})
