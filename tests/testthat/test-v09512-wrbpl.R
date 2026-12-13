# v0.9.512 (Hugo, 2026-12-11): DECISOES items 5, 6, 7, 13, 14 and 22.

# ---- item 7: WRB Brunic, criterion 1.b from the sand fractions ---------------

test_that("Brunic decides criterion 1.b when sand and very fine sand are recorded (item 7)", {
  q <- get("qual_brunic", asNamespace("soilKey"))
  p <- make_sgp6_example("rdzawe")
  # no very fine sand recorded: undecided, as before
  b0 <- q(p)
  expect_true(is.na(b0$passed))
  expect_true("very_fine_sand_pct" %in% b0$missing)
  # a sand with 8 % very fine sand fails criterion 1: the Bv is Brunic
  p1 <- p$clone(deep = TRUE); p1$horizons$very_fine_sand_pct <- 8
  b1 <- q(p1)
  expect_true(isTRUE(b1$passed))
  expect_true(2L %in% b1$layers)
  w <- classify_wrb2022(p1, on_missing = "silent")
  expect_identical(w$rsg_or_order, "Arenosols")
  expect_true("Brunic" %in% w$qualifiers$principal)
  # 50 % or more very fine sand (Table 8.40, p. 183: % of the fine earth)
  # meets criterion 1.b, so the layer is not Brunic
  p2 <- p$clone(deep = TRUE); p2$horizons$very_fine_sand_pct <- 50
  expect_false(q(p2)$passed)
  # very fine sand without total sand stays undecided
  p3 <- p1$clone(deep = TRUE); p3$horizons$sand_pct <- NA
  expect_true(is.na(q(p3)$passed))
})

# ---- item 13: WRB Technosols, criterion 1.b from the designations -------------

test_that("a Technosol without clay is decided from its designations (item 13)", {
  p <- make_technosol_canonical()
  p$horizons$clay_pct <- NA
  tf <- technic_features(p)
  expect_true(isTRUE(tf$evidence$criteria$item1b))
  expect_true(isTRUE(tf$passed))
  expect_true(all(c("argic", "natric", "ferralic") %in% names(tf$evidence$designation_reading)))
  expect_match(tf$notes, "read from the designations")
  r <- classify_wrb2022(p, on_missing = "silent")
  expect_identical(r$rsg_or_order, "Technosols")
  expect_identical(r$evidence_grade, "C")
  expect_true(any(grepl("criterion 1.b was decided from the designations", r$warnings)))
})

test_that("the designation reading of item 13 needs a designation without B", {
  p <- make_technosol_canonical()
  p$horizons$clay_pct <- NA
  # a Bw in the fill: it may hold an argic horizon, so 1.b stays undecided
  p1 <- p$clone(deep = TRUE); p1$horizons$designation <- c("Au", "Bw", "C2")
  expect_true(is.na(technic_features(p1)$evidence$criteria$item1b))
  expect_false(identical(classify_wrb2022(p1, on_missing = "silent")$rsg_or_order, "Technosols"))
  # no designations: undecided
  p2 <- p$clone(deep = TRUE); p2$horizons$designation <- NA_character_
  expect_true(is.na(technic_features(p2)$evidence$criteria$item1b))
  # a notation whose other letters name subsurface horizons (KA5): not read
  p3 <- p$clone(deep = TRUE); p3$site$designation_system <- "ka5"
  expect_true(is.na(technic_features(p3)$evidence$criteria$item1b))
  # clay recorded: the reading is not used and the canonical profile keeps
  # its name and grade
  r <- classify_wrb2022(make_technosol_canonical(), on_missing = "silent")
  expect_identical(r$rsg_or_order, "Technosols")
  expect_false(any(grepl("item 13", r$warnings)))
  expect_length(technic_features(make_technosol_canonical())$evidence$designation_reading, 0L)
})

test_that(".wrb_no_b_master_read reads the master letters", {
  f <- get(".wrb_no_b_master_read", asNamespace("soilKey"))
  h <- data.frame(designation = c("Au", "C1", "2C", "AB", "Bt", "E/Bt", "BC", "R", NA),
                  stringsAsFactors = FALSE)
  expect_identical(f(h), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, NA))
  expect_identical(f(h, site = list(designation_system = "ka5")), rep(NA, 9L))
})

# ---- items 5, 6, 14, 22: Poland (SGP6) ------------------------------------------

test_that("the SGP6 citation is the book; the article is cited apart (item 5)", {
  s <- yaml::read_yaml(system.file("rules", "sgp6", "system.yaml", package = "soilKey"))
  expect_match(s$citation, "ISBN 978-83-7717-321-3", fixed = TRUE)
  expect_false(grepl("70(3)", s$citation, fixed = TRUE))
  expect_false(grepl("70(3)", s$citation_short, fixed = TRUE))
  expect_match(s$citation_article, "70(2): 71-97", fixed = TRUE)
  expect_match(s$citation_article, "10.2478/ssa-2019-0009", fixed = TRUE)
  ref <- get(".SGP6_REF", asNamespace("soilKey"))
  expect_false(grepl("70(3)", ref, fixed = TRUE))
  expect_match(ref, "978-83-7717-321-3", fixed = TRUE)
})

test_that("varieties.yaml numbers its entries with n, read as a name (item 6)", {
  va <- yaml::read_yaml(system.file("rules", "sgp6", "varieties.yaml", package = "soilKey"))$varieties
  expect_length(va, 60L)
  expect_true(all(vapply(va, function(e) identical(names(e)[1], "n"), NA)))
  expect_false(any(vapply(va, function(e) "FALSE" %in% names(e), NA)))
  expect_identical(vapply(va, function(e) as.integer(e$n), 1L), 3:62)
})

test_that("reading 50: path 3b of the spodik with no tests recorded (item 14)", {
  rd <- yaml::read_yaml(system.file("rules", "sgp6", "readings.yaml", package = "soilKey"))$readings
  items <- vapply(rd, function(e) as.integer(e$item), 1L)
  expect_true(all(c(50L, 51L) %in% items))
  # the rusty soil without laboratory data: the reading decides the podzolic
  # order, so the grade is B and the trace and warnings say so
  r <- classify_sgp6(make_sgp6_example("rdzawe"), on_missing = "silent")
  expect_match(r$name, "^Gleby rdzawe typowe")
  expect_identical(r$evidence_grade, "B")
  expect_true(any(grepl("^Read as not met although not recorded: spodik, path 3b", r$warnings)))
  nts <- unlist(lapply(r$trace$orders, function(e) {
    unlist(lapply(e$evidence %||% list(), function(ev) ev$notes %||% NA_character_))
  }))
  expect_true(any(grepl("Reading 50 (item 14)", nts, fixed = TRUE)))
  # an example where the reading does not decide anything keeps grade A
  r2 <- classify_sgp6(make_sgp6_example("brunatnoziemne"), on_missing = "silent")
  expect_identical(r2$evidence_grade, "A")
  expect_false(any(grepl("reading 50", r2$warnings, fixed = TRUE)))
  # one of the four tests recorded: tested as it stands, no reading
  p <- make_sgp6_example("rdzawe")
  p$horizons$cracked_coatings_pct <- 0
  r3 <- classify_sgp6(p, on_missing = "silent")
  expect_false(any(grepl("reading 50", r3$warnings, fixed = TRUE)))
})

test_that("a grey Bv keys to the groundwater gley soils, with reading 51 (item 22)", {
  rd <- yaml::read_yaml(system.file("rules", "sgp6", "readings.yaml", package = "soilKey"))$readings
  r51 <- Filter(function(e) identical(as.integer(e$item), 51L), rd)[[1]]
  expect_match(r51$reading, "groundwater gley")
  expect_match(r51$page, "p. 49")
  # the behaviour the note describes: a 2.5Y Bv of chroma 2, no groundwater
  # observed (the example's site), keys to the gley soils
  p <- make_sgp6_example("brunatnoziemne")
  p$horizons$munsell_hue_moist[2] <- "2.5Y"
  p$horizons$munsell_chroma_moist[2] <- 2
  expect_identical(p$site$groundwater_kind, "none observed")
  expect_match(classify_sgp6(p, on_missing = "silent")$name, "^Gleby gruntowo-glejowe")
})
