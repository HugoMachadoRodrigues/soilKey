# v0.9.512 (Hugo, 2026-12-11): decisions on the national keys of Cuba
# (items 8, 20, 21), Ireland (items 9, 10), the Netherlands (items 11, 23)
# and Romania (item 15); item numbers are those of the decision sheet of
# 2026-12-11.

ed <- function(p, f) { p <- p$clone(deep = TRUE); f(p); p }

# ---- Cuba ---------------------------------------------------------------------

test_that("cu2015 item 8: without designations a sandy single-grain row is not a B", {
  p <- ed(make_cu2015_example("poco_evolucionado"), function(p) p$horizons$designation <- NA_character_)
  r <- classify_cu2015(p, on_missing = "silent")
  expect_false(isTRUE(grepl("^Pardo|^P ", r$name)))
  expect_identical(r$rsg_or_order, "Poco Evolucionados")
  m <- soilKey:::.cu_main(p)
  expect_true(any(m$doubt))
  expect_true(all(is.na(m$sial[m$doubt]) | m$sial[m$doubt] %in% FALSE))
  # with the designations the example is unchanged
  r0 <- classify_cu2015(make_cu2015_example("poco_evolucionado"), on_missing = "silent")
  expect_identical(r0$rsg_or_order, "Poco Evolucionados")
  # a designated profile never takes the doubt
  expect_false(any(soilKey:::.cu_main(make_cu2015_example("pardo"))$doubt))
})

test_that("cu2015 items 20 and 21 are confirmed and noted in the readings", {
  p <- ed(make_cu2015_example("ferralitico"), function(p) {
    b <- grep("^B", p$horizons$designation)
    p$horizons$munsell_hue_moist[b] <- "7.5YR"
    p$horizons$munsell_value_moist[b] <- 3
    p$horizons$munsell_chroma_moist[b] <- 6
  })
  expect_true(is.na(classify_cu2015(p, on_missing = "silent")$name))
  q <- ed(make_cu2015_example("ferralitico"), function(p) p$horizons$bs_pct[1] <- 49)
  expect_identical(classify_cu2015(q, on_missing = "silent")$name, "FRR h\u00e1plico, d\u00edstrico")
  rd <- yaml::read_yaml(system.file("rules", "cu2015", "readings.yaml", package = "soilKey"))$readings
  txt <- vapply(rd, `[[`, "", "reading")
  expect_true(any(grepl("item 20", txt)) && any(grepl("item 21", txt)) && any(grepl("item 8", txt)))
})

# ---- Ireland --------------------------------------------------------------------

test_that("ie_sis2014 item 9: a stagnic horizon under 15 cm is FALSE by its thickness", {
  lv <- make_ie_sis2014_example("luvisol")
  thin <- ed(lv, function(p) {
    p$horizons$redoximorphic_features_pct[3] <- 10
    p$horizons$bottom_cm[3] <- 50
    p$horizons$top_cm[4] <- 50
  })
  r <- classify_ie_sis2014(thin, on_missing = "silent")
  expect_identical(r$name, "Typical Luvisols")
  # 15 cm or more with mottles of unknown location stays undecided
  thick <- ed(lv, function(p) p$horizons$redoximorphic_features_pct[3] <- 10)
  expect_identical(classify_ie_sis2014(thick, on_missing = "silent")$name, "Luvisol")
})

test_that("ie_sis2014 item 10: no B horizon, no item 12 grade cap", {
  rz <- ed(make_ie_sis2014_example("rendzina"), function(p) {
    p$horizons$bottom_cm[1] <- 31
    p$horizons$top_cm[2] <- 31
  })
  r <- classify_ie_sis2014(rz, on_missing = "silent")
  expect_identical(r$name, "Humic Brown Earths")
  expect_identical(r$evidence_grade, "A")
  expect_false(any(grepl("item 12", r$warnings)))
  expect_true(any(grepl("item 15", r$warnings)))
  # a transitional AB keeps the cap
  ab <- ed(rz, function(p) p$horizons$designation[1] <- "AB")
  a <- soilKey:::.ie_analyse(ab)
  expect_false(a$fe_al$value)
  expect_true(length(a$fe_al$caps) > 0L)
})

# ---- the Netherlands -----------------------------------------------------------

test_that("nlsc1989 item 23: criteria (e) and (f) take an A of 50 cm or less", {
  # "een A dunner dan 50 cm" (1989 p. 80) is the complement of the dikke A
  # (more than 50 cm, p. 67), as in step 9b (p. 106)
  at <- function(d) ed(make_nlsc1989_example("eerd"), function(p) {
    p$horizons$bottom_cm[2] <- d
    p$horizons$top_cm[3] <- d
    p$horizons$iron_coatings_nl[3] <- FALSE
  })
  a49 <- soilKey:::.nl_analyse(at(49)); a50 <- soilKey:::.nl_analyse(at(50)); a51 <- soilKey:::.nl_analyse(at(51))
  expect_true(a49$hydro_eerd_vaag$value)
  expect_false(a50$dikke_a$value)
  expect_true(a50$hydro_eerd_vaag$value)
  expect_true(a51$dikke_a$value)
  expect_identical(classify_nlsc1989(at(50), on_missing = "silent")$name, "Vlakvaaggronden")
  rd <- yaml::read_yaml(system.file("rules", "nlsc1989", "readings.yaml", package = "soilKey"))$readings
  expect_true(any(grepl("an A of exactly 50 cm is tested by (e) and (f)",
                        vapply(rd, `[[`, "", "reading"), fixed = TRUE)))
})

test_that("nlsc1989 item 11: vorst grade, missing designation, candidates", {
  r <- classify_nlsc1989(make_nlsc1989_example("vorst"), on_missing = "silent")
  expect_identical(r$name, "Vorstvaaggronden")
  expect_identical(r$evidence_grade, "A")
  expect_false(any(grepl("colour not recorded", r$warnings)))
  nocol <- ed(make_nlsc1989_example("vorst"), function(p) p$horizons$munsell_value_moist[2] <- NA)
  r2 <- classify_nlsc1989(nocol, on_missing = "silent")
  expect_identical(r2$evidence_grade, "C")
  expect_true(any(grepl("a brown Bw read from the horizon letters", r2$warnings)))
  # no designations: the eerdlaag lists designation as missing, and the
  # undecided order lists the candidates only
  nd <- ed(make_nlsc1989_example("eerd"), function(p) p$horizons$designation <- NA_character_)
  r3 <- classify_nlsc1989(nd, on_missing = "silent")
  expect_true("designation" %in% attr(r3$missing_data, "by_class")[["orders:4"]])
  expect_false(grepl("or not classified", r3$name))
  expect_true(grepl("Eerdgronden \\(4\\) or Vaaggronden \\(5\\)\\]$", r3$name))
})

# ---- Romania -------------------------------------------------------------------

test_that("ro_srts2012 item 15 (a): an Am over a light AC with a Cca is a Cernisol", {
  cz <- make_ro_srts2012_example("cernisoluri")
  light <- ed(cz, function(p) {
    p$horizons$munsell_value_moist[2] <- 4
    p$horizons$munsell_chroma_moist[2] <- 3
  })
  r <- classify_ro_srts2012(light, on_missing = "silent")
  expect_identical(r$rsg_or_order, "Cernisoluri")
  expect_identical(r$levels$name[r$levels$level == "types"][1], "Cernoziom")
  expect_true(any(grepl("reading R14", r$warnings)))
  expect_false(any(grepl("Read as met although not recorded:.*R14", r$warnings)))
  # the Cca deeper than 125 cm does not open the path
  deep <- ed(light, function(p) {
    p$horizons$bottom_cm[2] <- 130; p$horizons$top_cm[3] <- 130
    p$horizons$bottom_cm[3] <- 170; p$horizons$top_cm[4] <- 170
  })
  expect_false(identical(classify_ro_srts2012(deep, on_missing = "silent")$rsg_or_order, "Cernisoluri"))
  # the example itself keeps its name and no R14 warning
  r0 <- classify_ro_srts2012(cz, on_missing = "silent")
  expect_identical(r0$name, "Cernoziom tipic")
  expect_false(any(grepl("R14", r0$warnings)))
})

test_that("ro_srts2012 item 15 (b): an Ao over an AC over a Cca is a Regosol", {
  ao <- ed(make_ro_srts2012_example("cernisoluri"), function(p) p$horizons$oc_pct[1] <- 0.57)
  r <- classify_ro_srts2012(ao, on_missing = "silent")
  expect_identical(r$rsg_or_order, "Protisoluri")
  expect_identical(r$levels$name[r$levels$level == "types"][1], "Regosol")
  expect_true(any(grepl("reading R15", r$warnings)))
  # under an Am the Cca stays specific
  x <- soilKey:::.srts_x(make_ro_srts2012_example("cernisoluri"))
  expect_true(isTRUE(soilKey:::.srts_specific(x)))
  rd <- yaml::read_yaml(system.file("rules", "ro_srts2012", "readings.yaml", package = "soilKey"))$readings
  expect_true(all(c("R14", "R15") %in% vapply(rd, function(z) as.character(z$item), "")))
})
