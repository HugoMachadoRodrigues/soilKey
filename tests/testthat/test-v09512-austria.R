# v0.9.512 (Hugo, 2026-12-11, items 1, 2, 3, 4, 16, 17): the decisions on the
# Austrian soil classification (OeBS 2011) taken after the book chapter.

.at512_p <- function(designation, top, bottom, ..., site = list(), declared = TRUE) {
  h <- data.frame(designation = designation, top_cm = top, bottom_cm = bottom, stringsAsFactors = FALSE)
  extra <- list(...)
  for (k in names(extra)) h[[k]] <- rep_len(extra[[k]], nrow(h))
  s <- c(list(id = "oebs-512", country = "AT"), if (declared) list(designation_system = "OeBS 2011"), site)
  PedonRecord$new(site = s, horizons = ensure_horizon_schema(data.table::as.data.table(h)))
}
.at512_res <- function(p) suppressWarnings(classify_oebs2011(p, on_missing = "silent"))
.at512_type <- function(r) {
  t <- r$levels$code[r$levels$level == "types"]
  if (length(t)) t[1L] else NA_character_
}
.at512_undeclared <- function(type) {
  p <- make_oebs2011_example(type)
  p$site$designation_system <- NULL
  p
}

test_that("item 1: a P beginning at 50 cm or deeper leaves a Braunerde terrestrial, pseudovergleyt", {
  p <- .at512_p(c("A", "Bv", "P", "S", "C"), c(0, 10, 60, 90, 120), c(10, 60, 90, 120, 150),
                oc_pct = c(4, 0.6, 0.3, 0.2, 0.1), caco3_pct = 0, carbonate_whole_soil_pct = c(NA, NA, NA, NA, 0))
  r <- .at512_res(p)
  expect_identical(.at512_type(r), "braunerde")
  expect_true("pseudovergleyt" %in% r$qualifiers$oebs_qualifiers)
  expect_true(isTRUE(bv_only_oebs(p)$passed))
  expect_true(any(grepl("item 1", bv_only_oebs(p)$notes)))
  # the same P from 40 cm is a Pseudogley horizon: no longer terrestrial
  q <- .at512_p(c("A", "Bv", "P", "S", "C"), c(0, 10, 40, 60, 120), c(10, 40, 60, 120, 150),
                oc_pct = c(4, 0.6, 0.3, 0.2, 0.1), caco3_pct = 0, carbonate_whole_soil_pct = c(NA, NA, NA, NA, 0))
  expect_false(isTRUE(bv_only_oebs(q)$passed))
  expect_true(isTRUE(hydromorphic_oebs(q)$passed))
})

test_that("item 1: a G whose Gr begins at 80 cm or deeper leaves the soil terrestrial, vergleyt", {
  p <- .at512_p(c("A", "Bv", "Go", "Gr", "C"), c(0, 10, 50, 90, 120), c(10, 50, 90, 120, 150),
                oc_pct = c(4, 0.6, 0.3, 0.2, 0.1), caco3_pct = 0, carbonate_whole_soil_pct = c(NA, NA, NA, NA, 0))
  r <- .at512_res(p)
  expect_identical(.at512_type(r), "braunerde")
  expect_true("vergleyt" %in% r$qualifiers$oebs_qualifiers)
  # a Gr from 70 cm makes a Gley
  q <- .at512_p(c("A", "Bv", "Go", "Gr", "C"), c(0, 10, 50, 70, 120), c(10, 50, 70, 120, 150),
                oc_pct = c(4, 0.6, 0.3, 0.2, 0.1), caco3_pct = 0, carbonate_whole_soil_pct = c(NA, NA, NA, NA, 0))
  expect_false(isTRUE(bv_only_oebs(q)$passed))
  expect_true(isTRUE(groundwater_g_oebs(q)$passed))
})

test_that("item 1: an A-C profile over a deep P is keyed, no longer unclassified", {
  p <- .at512_p(c("A", "P", "S", "C"), c(0, 20, 60, 100), c(20, 60, 100, 130),
                oc_pct = c(3, 0.5, 0.3, 0.1), coarse_fragments_pct = 5, caco3_pct = 0,
                carbonate_whole_soil_pct = c(NA, NA, NA, 0))
  # the P from 20 cm: hydromorphic, not A-C
  expect_false(isTRUE(ac_profile_oebs(p)$passed))
  p2 <- .at512_p(c("A", "P", "S", "C"), c(0, 50, 75, 100), c(50, 75, 100, 130),
                 oc_pct = c(3, 0.5, 0.3, 0.1), coarse_fragments_pct = 5, caco3_pct = 0,
                 carbonate_whole_soil_pct = c(NA, NA, NA, 0))
  expect_true(isTRUE(ac_profile_oebs(p2)$passed))
  r <- .at512_res(p2)
  expect_false(is.na(r$name))
  expect_true("pseudovergleyt" %in% r$qualifiers$oebs_qualifiers)
  # an undecided depth leaves the test undecided
  p3 <- p2$clone(deep = TRUE); p3$horizons$top_cm[2] <- NA
  expect_true(is.na(.oebs_terrestrial_other(p3, .oebs_make_view(p3))[2]))
})

test_that("item 2: a layer with 35 % OM or more counts as peat whatever its letter", {
  p <- make_oebs2011_example("anmoor")
  p$horizons$oc_pct[1] <- 21                       # OM 36.1 %
  expect_true(isTRUE(peat_soil_oebs(p)$passed))
  expect_true(any(grepl("item 2", peat_soil_oebs(p)$notes)))
  r <- .at512_res(p)
  # Hochmoor or Niedermoor (the water supply is not recorded), not a Gley
  expect_true(is.na(.at512_type(r)))
  expect_identical(r$levels$code[r$levels$level == "classes"], "moore_anmoore")
  expect_match(r$name, "Niedermoor")
  p$site$mire_water_supply <- "groundwater"
  expect_identical(.at512_type(.at512_res(p)), "niedermoor")
  # under 35 % it stays an Anmoor
  q <- make_oebs2011_example("anmoor"); q$horizons$oc_pct[1] <- 19   # OM 32.7 %
  expect_false(isTRUE(peat_soil_oebs(q)$passed))
  expect_identical(.at512_type(.at512_res(q)), "anmoor")
  # a forest floor is never peat
  f <- .at512_p(c("L", "F", "H", "Ahb", "Cn"), c(0, 5, 20, 40, 55), c(5, 20, 40, 55, 80),
                oc_pct = c(45, 40, 35, 6, 0.3))
  expect_false(isTRUE(peat_soil_oebs(f)$passed))
})

test_that("item 3: an undecided forest-floor layer keeps the humus form undecided", {
  p <- .at512_undeclared("rendzina")   # L and F read as T/F
  expect_true(is.na(humus_layers_oebs(p, form = "moder")$passed))
  # at most 5 cm of L + F: not a Tangel either way
  expect_false(humus_layers_oebs(p, form = "tangel")$passed)
  # declared, the layers decide
  d <- make_oebs2011_example("rendzina")
  expect_true(isTRUE(humus_layers_oebs(d, form = "moder")$passed))
  expect_false(isTRUE(humus_layers_oebs(d, form = "tangel")$passed))
  expect_identical(.at512_res(d)$name, "Moder-Rendzina")
})

test_that("item 4: the key has 72 exits and the readings say so", {
  rl <- load_rules("oebs2011")
  expect_length(rl$key, 72L)
  rd <- yaml::read_yaml(system.file("rules", "oebs2011", "readings.yaml", package = "soilKey"))$readings
  expect_true(grepl("72 exits", rd[[1]]$reading))
  sy <- yaml::read_yaml(system.file("rules", "oebs2011", "system.yaml", package = "soilKey"))
  expect_true(grepl("72 exits", sy$implementation_status))
  expect_length(unique(vapply(rl$key, function(e) e$code, "")), 72L)
})

test_that("item 16: one salt measure under its limit, the other not measured, is not saline", {
  p <- make_oebs2011_example("gley")
  expect_true(is.na(saline_oebs(p)$passed))
  expect_identical(.at512_res(p)$evidence_grade, "C")
  p$horizons$soluble_salts_pct <- 0.05
  s <- saline_oebs(p)
  expect_false(s$passed)
  expect_true(s$assumed)
  r <- .at512_res(p)
  expect_identical(r$evidence_grade, "A")
  expect_true(any(grepl("item 16", r$warnings)))
  q <- make_oebs2011_example("gley"); q$horizons$ec_dS_m <- 0.5
  expect_false(saline_oebs(q)$passed)
  # one measure over its limit still decides
  q$horizons$soluble_salts_pct <- c(0.5, NA, NA)
  expect_true(saline_oebs(q)$passed)
})

test_that("item 17 a: the plough sign survives the KA5 route", {
  p <- .at512_undeclared("kultur_rohboden")
  expect_identical(.oebs_make_view(p)$frame$codes[[1]], "Ap")
  r <- .at512_res(p)
  expect_identical(.at512_type(r), "kultur_rohboden")
  expect_identical(r$evidence_grade, "C")
  expect_identical(.oebs_ka5_letters(list(codes = "A", flags = character(0)), "2Ap")$codes, "Ap")
  expect_identical(.oebs_ka5_letters(list(codes = "A", flags = character(0)), "Ah")$codes, "A")
})

test_that("item 17 b: an undeclared P is undecided between the Pelosol and the perched-water P", {
  p <- .at512_undeclared("haftnaesse_pseudogley")
  expect_setequal(.oebs_make_view(p)$frame$codes[[2]], c("Bv", "P"))
  r <- .at512_res(p)
  expect_true(is.na(.at512_type(r)))
  expect_match(r$name, "Haftn")
  expect_match(r$name, "Braunerde")
  expect_true(any(grepl("item 17", r$warnings)))
  # declared, the P is the OeBS P
  expect_identical(.at512_type(.at512_res(make_oebs2011_example("haftnaesse_pseudogley"))), "haftnaesse_pseudogley")
  # without the Pelosol reading the letter adds nothing
  expect_identical(.oebs_ka5_letters(list(codes = "Bv", flags = character(0)), "P", pelosol = FALSE)$codes, "Bv")
})

test_that("every example still keys to its own type when declared", {
  for (t in .OEBS_EXAMPLE_TYPES) expect_identical(.at512_type(.at512_res(make_oebs2011_example(t))), t, info = t)
})
