# =============================================================================
# v0.9.501 (Hugo, 2026-12-09, corr items 1-9): WRB edition correspondence
# tables (inst/extdata/wrb_correspondence/) and translate_wrb_label().
# =============================================================================

.corr_tab <- function(f) {
  utils::read.csv(system.file("extdata", "wrb_correspondence", f, package = "soilKey"),
                  stringsAsFactors = FALSE, colClasses = "character",
                  na.strings = character(0))
}

test_that("v0.9.501: the tables ship, are ASCII and have one default per old name", {
  for (f in c("steps_rsg.csv", "steps_qualifier.csv", "direct_rsg.csv",
              "direct_qualifier.csv", "resolvers.csv", "aliases.csv", "codes.csv")) {
    p <- system.file("extdata", "wrb_correspondence", f, package = "soilKey")
    expect_true(nzchar(p), info = f)
    txt <- readLines(p, warn = FALSE)
    expect_false(any(grepl("[^ -~]", txt)), info = f)
  }
  for (f in c("direct_rsg.csv", "direct_qualifier.csv")) {
    d <- .corr_tab(f)
    k <- paste(d$from_edition, d$from_name)
    nd <- tapply(d$is_default == "TRUE", k, sum)
    expect_true(all(nd == 1L), info = f)
    expect_setequal(unique(d$from_edition), c("1998", "2006", "2007", "2014", "2015"))
  }
  # every source group reaches a 2022 group
  r <- .corr_tab("direct_rsg.csv")
  expect_true(all(nzchar(r$to_name)))
  expect_true(all(r$to_code %in% c("HS", "AT", "TC", "CR", "LP", "SN", "VR", "SC", "GL",
                                    "AN", "PZ", "PT", "PL", "ST", "NT", "FR", "CH", "KS",
                                    "PH", "UM", "DU", "GY", "CL", "RT", "AC", "LX", "AL",
                                    "LV", "CM", "FL", "AR", "RG")))
})

test_that("v0.9.501 item 2: Albeluvisols default to Retisols, with the other targets", {
  x <- translate_wrb_label("Haplic Albeluvisol (Ferric)", from = "2006")
  expect_identical(x$rsg_read, "Albeluvisols")
  expect_identical(x$rsg_default, "Retisols")
  cand <- strsplit(x$rsg_candidates, "; ")[[1]]
  expect_true(all(c("Retisols", "Stagnosols", "Planosols", "Umbrisols", "Gleysols") %in% cand))
  expect_identical(cand[1], "Retisols")
  expect_true(x$ambiguous)
  d <- attr(x, "details")[[1]]$rsg
  expect_true(all(nzchar(d$conditions[d$to_name != "Retisols"])))
  expect_match(d$pages[d$to_name == "Retisols"], "2014 p111")
})

test_that("v0.9.501 item 2: the full name resolves a split", {
  x <- translate_wrb_label(c("Stagnic Albeluvisol", "Umbric Albeluvisol",
                             "Abruptic Stagnic Albeluvisol", "Technolithic Leptosol (Calcaric)",
                             "Plinthic Cambisol (Eutric)"),
                           from = c("2006", "2007", "2006", "2015", "2015"))
  # corr follow-up 1: Stagnic alone does not resolve the Albeluvisols
  expect_identical(x$rsg_default, c("Retisols", "Umbrisols", "Planosols", "Technosols",
                                    "Plinthosols"))
  expect_identical(x$resolved_by, c(NA, "Umbric", "Abruptic+Stagnic", "Technolithic",
                                    "Plinthic"))
  expect_true("Stagnosols" %in% strsplit(x$rsg_candidates[1], "; ")[[1]])
  # without the qualifier the default stays
  expect_identical(translate_wrb_label("Leptosol", from = "2015")$rsg_default, "Leptosols")
})

test_that("v0.9.501 item 1: group codes always, qualifier codes only when unique", {
  x <- translate_wrb_label(c("AB", "Vr", "LVcr"), from = c("2007", "2006", "2006"))
  expect_identical(x$rsg_read, c("Albeluvisols", "Vertisols", "Luvisols"))
  expect_identical(x$rsg_default[1], "Retisols")
  expect_identical(x$qualifiers_2022[3], "Chromic")
  # 'na' is Natric and Nudiargic in 2007: ambiguous, both named
  y <- translate_wrb_label("LV-na", from = "2007")
  q <- attr(y, "details")[[1]]$qualifiers
  expect_true(all(q$ambiguous))
  expect_match(y$notes, "not unique in WRB 2007")
  expect_true(all(c("Natric", "Nudiargic") %in% q$to_name))
  expect_error(translate_wrb_label("Haplic Luvisol"), "edition")
  expect_error(translate_wrb_label("Haplic Luvisol", from = "2022"), "Unknown WRB edition")
})

test_that("v0.9.501 item 3: no invented equivalents; 1998 Dystric not resolved", {
  x <- translate_wrb_label(c("Hyperochric Calcisol", "Solodic Planosol", "Dystric Cambisol",
                             "Haplic Cambisol"),
                           from = c("2006", "2007", "1998", "1998"))
  expect_identical(x$unresolved, c(TRUE, TRUE, TRUE, FALSE))
  q <- attr(x, "details")[[2]]$qualifiers
  expect_identical(q$to_name, "")
  expect_false("Columnic" %in% q$to_name)
  expect_match(x$qualifiers_2022[2], "^-$")
  d <- attr(x, "details")[[3]]$qualifiers
  expect_setequal(d$to_name, c("Dystric", "Eutric"))
})

test_that("v0.9.501 items 4 and 5: Ombric/Rheic of 1998 and the misprint readings", {
  s <- .corr_tab("steps_qualifier.csv")
  om <- s[s$step == "1998-2006" & s$from_name == "Ombric", ]
  expect_identical(om$flag, "meaning_read_as_2006")
  lx <- s[s$step == "2006-2007" & s$from_name == "Lixic", ]
  expect_identical(lx$relation, "same")
  expect_identical(lx$flag, "misprint_read")
  hd <- s[s$step == "1998-2006" & s$from_name %in% c("Hypoduric", "Endoduric"), ]
  expect_true(all(hd$relation == "unresolved"))
  x <- translate_wrb_label(c("Aricic Leptosol", "Hypogyspic Gypsisol", "Oligeoeutric Arenosol"),
                           from = c("1998", "1998", "2015"))
  expect_identical(x$qualifiers_2022, c("Aric", "Gypsic", "Oligoeutric"))
  expect_match(attr(x, "details")[[1]]$qualifiers$flags, "misprint_read")
  pq <- .corr_tab("direct_qualifier.csv")
  expect_false(any(pq$to_name == "Hypergypsic" & pq$to_code != "jg"))
})

test_that("v0.9.501 item 6: same text with a changed diagnostic is same_name_changed_criteria", {
  s <- .corr_tab("steps_qualifier.csv")
  cc <- s[s$step == "1998-2006" & s$from_name == "Ferric", ]
  expect_identical(cc$relation, "same_name_changed_criteria")
  expect_match(cc$note, "ferric horizon")
  cal <- s[s$step == "2015-2022" & s$from_name == "Calcic", ]
  expect_identical(cal$relation, "same_name_changed_criteria")
})

test_that("v0.9.501 item 7: WRB06 reads as 2006 and goes through 2006-2007", {
  x <- translate_wrb_label("Haplic Albeluvisol", from = "WRB06")
  expect_identical(x$edition, "2006")
  d <- .corr_tab("direct_rsg.csv")
  expect_true(all(startsWith(d$pages[d$from_edition == "2006"], "2006 p")))
  expect_true(all(grepl("2007 p", d$pages[d$from_edition == "2006"])))
})

test_that("v0.9.501 item 8: inferred targets are candidates and marked", {
  d <- .corr_tab("direct_rsg.csv")
  cl <- d[d$from_edition == "2015" & d$from_name == "Calcisols" & d$to_name == "Leptosols", ]
  expect_identical(cl$inferred, "TRUE")
  expect_identical(cl$is_default, "FALSE")
  x <- translate_wrb_label("Haplic Calcisol", from = "2015")
  expect_true("Leptosols" %in% strsplit(x$rsg_candidates, "; ")[[1]])
  expect_false(x$inferred)
})

test_that("v0.9.501: syntax of each edition, specifiers and other-edition names", {
  x <- translate_wrb_label(c("Calcari-Gleyic Luvisols", "Stagnic Endoeutri Plinthosol (Abruptic)",
                             "Chromi-EndolepticCambisols", "Endo-Petric Plinthosol",
                             "Leptosol Lithic", "Endogleyic Luvisol (Clayic, Humic)",
                             "Haplic Albeluvisol"),
                           from = c("1998", "1998", "2006", "2006", "2006", "2014", "2015"))
  expect_identical(x$rsg_read[1:6], c("Luvisols", "Plinthosols", "Cambisols", "Plinthosols",
                                      "Leptosols", "Luvisols"))
  q <- attr(x, "details")[[1]]$qualifiers
  expect_setequal(q$read_as, c("Calcaric", "Gleyic"))
  expect_match(x$qualifiers_2022[2], "Endoeutric")
  expect_match(x$notes[3], "EndolepticCambisols")
  expect_identical(attr(x, "details")[[4]]$qualifiers$read_as[1], "Endopetric")
  expect_match(x$notes[5], "after the group name")
  expect_identical(x$rsg_default[7], "Retisols")
  expect_match(x$notes[7], "not a WRB 2015 group")
  # a 2022 name is assembled from the default group's lists
  y <- translate_wrb_label("Rhodic Ferralsol (Clayic)", from = "2014")
  expect_identical(y$name_default, "Rhodic Ferralsol (Clayic)")
})

test_that("v0.9.501: vectorised, repeated labels, empty and unknown labels", {
  x <- translate_wrb_label(c("AB", "AB", NA, "Foo"), from = "2006")
  expect_equal(nrow(x), 4L)
  expect_identical(x$rsg_default[1], x$rsg_default[2])
  expect_true(all(is.na(x$rsg_default[3:4])))
  expect_true(all(x$unresolved[3:4]))
  expect_length(attr(x, "details"), 4L)
})

test_that("v0.9.501 item 4: wrb06_code_to_rsg() reads the 2006 table, same return", {
  expect_identical(wrb06_code_to_rsg(c("AB", "LV", " vr ", "SN", "RT", "XX")),
                   c("Retisol", "Luvisol", "Vertisol", "Solonetz", "Retisol", NA))
  d <- .corr_tab("direct_rsg.csv")
  d <- d[d$from_edition == "2006" & d$is_default == "TRUE", ]
  expect_identical(wrb06_code_to_rsg(d$from_code), sub("s$", "", d$to_name))
})

test_that("v0.9.501: with a pedon, the 2022 result is set against the candidates", {
  skip_on_cran()
  p <- make_retisol_canonical()
  x <- translate_wrb_label(c("Haplic Albeluvisol", "Haplic Vertisol", "Haplic Albeluvisol"),
                           from = "2006", pedon = list(p, p, PedonRecord$new(site = list(id = "x"),
                                                         horizons = data.frame(top_cm = 0, bottom_cm = 10))))
  expect_identical(x$soilkey_rsg[1:2], c("Retisols", "Retisols"))
  expect_identical(x$compatible[1:2], c("compatible", "not compatible"))
  expect_true(x$compatible[3] %in% c("undecided", "compatible", "not compatible"))
})

test_that("v0.9.501 item 5: AfSP edition note and benchmark split", {
  skip_on_cran()
  p <- make_retisol_canonical()
  p$site$reference_wrb <- "Retisol"
  p$site$reference_wrb06_full <- "Haplic Albeluvisol"
  p$site$reference_wrb_edition <- "2006"
  b <- benchmark_afsp(list(p), verbose = FALSE)
  expect_identical(b$edition, "2006")
  expect_identical(b$disagreement, "agree")
})

test_that("v0.9.501 follow-ups 2 and 3: resolvers keep the old group; rows from ISIS flagged", {
  x <- translate_wrb_label(c("Cutanic Pisoplinthic Alisol (Profondic, Chromic)",
                             "Pisoplinthic Ferralsol (Xanthic)"), from = "2006")
  expect_identical(x$rsg_default, c("Plinthosols", "Plinthosols"))
  expect_true("Alisols" %in% strsplit(x$rsg_candidates[1], "; ")[[1]])
  expect_true("Ferralsols" %in% strsplit(x$rsg_candidates[2], "; ")[[1]])
  expect_identical(x$inferred_from_isis, c(TRUE, TRUE))
  expect_false(any(x$inferred))
  s <- .corr_tab("steps_rsg.csv")
  fi <- s[s$flag == "inferred_from_isis", ]
  expect_equal(nrow(fi), 21L)
  expect_true(all(fi$step == "2015-2022" & fi$inferred_from_isis == "TRUE" & fi$inferred == "FALSE"))
  # the Cambisols row is stated by the text, not added from ISIS
  cm <- s[s$step == "2015-2022" & s$from_name == "Cambisols" & s$to_name == "Plinthosols", ]
  expect_identical(cm$inferred_from_isis, "FALSE")
})

test_that("v0.9.501 follow-up 4: SoilGrids and LUCAS read AB through the table", {
  lut <- soilgrids_wrb_lut()
  expect_identical(unname(lut["1"]), "RT")
  expect_identical(unname(lut[c("0", "22", "29")]), c("AC", "PT", "VR"))
  expect_identical(unname(soilKey:::.soilgrids_wrb_name_codes()["albeluvisols"]), "RT")
  expect_identical(soilKey:::.wrbc_default_target(c("AB", "LV", "XX"), "1998", "name"),
                   c("Retisols", "Luvisols", NA))
})
