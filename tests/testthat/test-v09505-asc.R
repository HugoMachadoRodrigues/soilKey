# v0.9.505 (Hugo, 2026-12-09): the ASC decisions of group 3 of that day
# (DECISOES.md, "Grupo 3: decidido por Hugo em 2026-12-09").
#   18 ESP of very low charge (CEC or effective CEC <= 3 and/or Na <= 0.3): no
#      ESP, the sodic test undecided (it was "not sodic"); the effective CEC
#      is the denominator where pHw <= 5.5 (glossary 'ESP', p. 129).
#   16 a B2t (or B2) with no base-status class over its major part: no class,
#      the name stops (ZZ); the weighted mean of 0.9.499 (item 14) is
#      withdrawn, and the ESP great groups of the Sodosols (audit B5) read the
#      same way (major part; stop, or undecided).
#   15 the base-status window stays the whole B2t or B2 (readings.yaml).
#   Kurosols, Eutrophic: no clause on calcareous B and BC horizons (p. 75).
#   Checks that the FAO 1974 oxic B of the canonical Ferralsol is the BA alone
#   with no boundaries invented (0.9.499; the symmetric reading of the
#   Japanese substitutes behind JP004's grade C is tested in
#   test-v09499-sibcs.R, item 10).

.k505 <- function(o, ...) {
  p <- make_asc3_example(o)
  a <- list(...)
  for (k in names(a)) p$horizons[[k]] <- a[[k]]
  p
}

# ---- item 18 -------------------------------------------------------------------

test_that("item 18: very low charge leaves the sodic test undecided, with a note", {
  skip_on_cran()
  h <- data.frame(ph_h2o = c(6, 6, 5, 6, 6, 6), na_cmol = c(0.2, 0.4, 0.2, 0.2, 0.8, 0.5),
                  cec_cmol = c(2.5, 2.5, 10, 10, 10, 20), ecec_cmol = c(NA, NA, 2.5, NA, NA, NA))
  e <- .asc_esp(h)
  # the printed text: CEC (or effective CEC) <= 3 and/or Na <= 0.3 (Hugo,
  # 2026-12-09): either limit alone sets the horizon apart. Row 2: CEC 2.5;
  # row 3: pHw 5, the effective CEC 2.5 is the denominator; row 4: Na 0.2
  # with CEC 10 (0.9.499 needed both limits)
  expect_identical(e$low_charge, c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  # rows 1-4 undecided (0.9.499: rows 1 and 3 not sodic, row 2 sodic, row 4
  # not sodic); row 5 ESP 8 sodic; row 6 ESP 2.5 not sodic
  expect_identical(.asc_sodic(h), c(NA, NA, NA, NA, TRUE, FALSE))
  # the Sodosol example with a B2t of very low charge: the order is undecided
  # between Sodosol and Chromosol, and the trace says why
  p <- .k505("sodosols", cec_cmol = c(8, 5, 2.5, 2.5, 2.5), na_cmol = c(0.1, 0.1, 0.2, 0.2, 0.2))
  s <- sodosol_asc(p)
  expect_true(is.na(s$passed))
  expect_match(s$notes, "advises against computing an ESP", fixed = TRUE)
  r <- classify_asc3(p, on_missing = "silent")
  expect_true("orders:SO" %in% r$provisional_because)
  # the ESP great groups, Natric and the Sodic subgroups are undecided too
  for (k in c("subnatric", "mesonatric", "hypernatric"))
    expect_true(is.na(esp_great_group_asc(p, k)$passed), info = k)
  expect_true(is.na(natric_asc(p)$passed))
  expect_match(natric_asc(p)$notes, "item 18", fixed = TRUE)
  expect_true(is.na(lower_b_sodic_asc(p)$passed))
  # a profile with no low-charge horizon carries no such note
  expect_false(isTRUE(grepl("item 18", sodosol_asc(make_asc3_example("chromosols"))$notes)))
  # an ESP the laboratory reports, with no Na or CEC, still decides
  q <- .k505("sodosols", na_cmol = NA_real_, cec_cmol = NA_real_)
  q$horizons$esp_pct <- c(1, 1, 20, 20, 20)
  expect_true(isTRUE(sodosol_asc(q)$passed))
})

test_that("item 18: Episodic and the hypersodic solum read a low-charge horizon as unknown", {
  skip_on_cran()
  p <- make_asc3_example("vertosols")
  n <- nrow(p$horizons)
  p$horizons$cec_cmol <- rep(2.5, n); p$horizons$na_cmol <- rep(0.2, n)
  p$horizons$ecec_cmol <- NA_real_; p$horizons$esp_pct <- NA_real_
  ep <- episodic_asc(p)
  expect_true(is.na(ep$passed))
  expect_match(ep$notes, "item 18", fixed = TRUE)
  expect_true(is.na(solum_part_asc(p, "hypersodic", "upper", "major")$passed))
})

test_that("item 18: the reading is recorded", {
  skip_on_cran()
  rd <- yaml::read_yaml(system.file("rules", "asc3", "readings.yaml", package = "soilKey"))$readings
  e <- Filter(function(z) identical(z$topic, "Sodic and ESP"), rd)[[1L]]
  expect_match(e$reading, "0.9.505", fixed = TRUE)
  expect_match(e$reading, "undecided", fixed = TRUE)
  expect_match(e$reading, "p. 129", fixed = TRUE)
  expect_match(e$reading, "and/or", fixed = TRUE)
})

# ---- item 16 and audit B5 ------------------------------------------------------

test_that("item 16: a B2t split between base-status classes has no class; the name stops", {
  skip_on_cran()
  # B21t (25 cm) eutrophic, 37.9; B22t (25 cm) mesotrophic, 8.75: no class
  # covers the major part (0.9.499 took the weighted mean, 23.3, Eutrophic)
  p <- make_asc3_example("chromosols")
  p$horizons$ca_cmol[4] <- 2; p$horizons$mg_cmol[4] <- 1.5; p$horizons$k_cmol[4] <- 0.3
  v <- vapply(c("dystrophic", "mesotrophic", "eutrophic"), function(k) base_status_asc(p, k, "b2t")$passed, NA)
  expect_identical(unname(v), c(FALSE, FALSE, FALSE))
  expect_null(base_status_asc(p, "eutrophic", "b2t")$evidence$split_by_mean)
  r <- classify_asc3(p, on_missing = "silent")
  expect_identical(r$name, "Red Chromosol")
  # the stop is recorded (item 8 of 0.9.499) and is not an undecided class
  expect_true("great_groups:none" %in% r$provisional_because)
  expect_length(.hier_undecided(r$provisional_because), 0L)
  # one horizon of the window with no base status: undecided, not a stop
  p$horizons$clay_pct[4] <- NA; p$horizons$field_texture[4] <- NA
  b <- base_status_asc(p, "eutrophic", "b2t")
  expect_true(is.na(b$passed))
  expect_true(all(c("clay_pct", "field_texture") %in% b$missing))
  # the helper of the weighted mean is gone
  expect_false(exists(".asc_base_status_by_mean", envir = asNamespace("soilKey"), inherits = FALSE))
})

test_that("B5 reviewed (item 16): the ESP great groups read the major part and stop", {
  skip_on_cran()
  # upper 0.2 m of the B2t: 10 cm at ESP 10, 10 cm at ESP 20 (0.9.495 to
  # 0.9.499: the weighted mean, 15, Mesonatric)
  p <- make_asc3_example("sodosols")
  p$horizons$top_cm <- c(0, 12, 30, 40, 80); p$horizons$bottom_cm <- c(12, 30, 40, 80, 110)
  p$horizons$cec_cmol <- c(8, 5, 20, 20, 18); p$horizons$na_cmol <- c(0.1, 0.1, 2, 4, 4)
  for (k in c("subnatric", "mesonatric", "hypernatric"))
    expect_false(esp_great_group_asc(p, k)$passed, info = k)
  r <- classify_asc3(p, on_missing = "silent")
  expect_identical(r$name, "Red Sodosol")
  expect_true("great_groups:none" %in% r$provisional_because)
  # a class over the major part still decides
  q <- p$clone(deep = TRUE); q$horizons$na_cmol <- c(0.1, 0.1, 2, 2, 4)
  expect_true(esp_great_group_asc(q, "subnatric")$passed)
  expect_false(esp_great_group_asc(q, "mesonatric")$passed)
  # a horizon of unknown ESP that could decide: undecided, not a stop
  u <- p$clone(deep = TRUE); u$horizons$na_cmol[3] <- NA
  expect_true(is.na(esp_great_group_asc(u, "mesonatric")$passed))
  expect_false(esp_great_group_asc(u, "hypernatric")$passed)
  expect_false(esp_great_group_asc(u, "subnatric")$passed)
})

test_that("items 15 and 16: the readings say so, with the pages", {
  skip_on_cran()
  rd <- yaml::read_yaml(system.file("rules", "asc3", "readings.yaml", package = "soilKey"))$readings
  g <- Filter(function(z) identical(z$topic, "Great groups of the B2t and B2: Pedaric, Subplastic, Magnesic, Natric, base status"), rd)[[1L]]
  expect_match(g$reading, "item 15", fixed = TRUE)
  expect_match(g$reading, "Kurosols p. 75", fixed = TRUE)
  expect_match(g$reading, "Appendix 4 (p. 169)", fixed = TRUE)
  expect_match(g$reading, "item 16", fixed = TRUE)
  expect_match(g$reading, "code ZZ", fixed = TRUE)
  expect_false(grepl("upper 0.2 m of the B2t or B2 is open", g$reading, fixed = TRUE))
  s <- Filter(function(z) identical(z$topic, "Sodosol great groups"), rd)[[1L]]
  expect_match(s$reading, "withdrawn", fixed = TRUE)
  expect_false(grepl("the class is that of the thickness-weighted ESP", s$reading, fixed = TRUE))
})

# ---- Kurosols, Eutrophic -------------------------------------------------------

test_that("Kurosols: Eutrophic needs no non-calcareous B and BC (p. 75)", {
  skip_on_cran()
  # B21t 19.8 and B22t 17.3 cmol(+)/kg clay, eutrophic; a calcareous BC
  p <- make_asc3_example("kurosols")
  p$horizons$ca_cmol[3:5] <- 6
  p$horizons$effervescence_class <- c(NA, NA, NA, NA, "moderate")
  # the clause (other orders) rules Eutrophic out; the Kurosol reading does not
  expect_false(base_status_asc(p, "eutrophic", "b2t")$passed)
  b <- base_status_asc(p, "eutrophic", "b2t", calcareous_clause = FALSE)
  expect_true(b$passed)
  expect_false(b$evidence$calcareous_clause)
  r <- classify_asc3(p, on_missing = "silent")
  expect_match(r$name, "Eutrophic, Red Kurosol", fixed = TRUE)
  # with the carbonate record open, the Kurosol test needs no carbonate data
  p$horizons$effervescence_class <- NA_character_; p$horizons$ph_h2o[3:5] <- NA
  p$horizons$ph_cacl2 <- NA_real_
  b <- base_status_asc(p, "eutrophic", "b2t", calcareous_clause = FALSE)
  expect_false(any(c("effervescence_class", "caco3_pct") %in% b$missing))
  # every Kurosol Eutrophic entry of the rules carries the reading
  gg <- load_rules("asc3")$great_groups
  ku <- unlist(lapply(gg[grep("^KU-", names(gg))], function(l) Filter(function(t) identical(t$code, "AH"), l)),
               recursive = FALSE)
  expect_length(ku, 5L)
  for (t in ku) expect_false(t$tests$all_of[[1L]]$base_status_asc$calcareous_clause)
  # the other orders keep the clause
  ch <- Filter(function(t) identical(t$code, "AH"), gg[["CH-AA"]])[[1L]]
  expect_null(ch$tests$all_of[[1L]]$base_status_asc$calcareous_clause)
})

# ---- already in 0.9.499 ---------------------------------------------------------

test_that("the canonical Ferralsol: FAO 1974 oxic B is the BA alone, no boundaries invented", {
  skip_on_cran()
  # v0.9.524 (Hugo, 2026-12-17, diffuse boundaries): the profile now records
  # its boundaries; with them taken away, the oxic B is the BA alone
  p <- make_ferralsol_canonical()
  p$horizons$boundary_distinctness <- NA_character_
  r <- oxic_b_fao74(p)
  expect_true(isTRUE(r$passed))
  expect_identical(p$horizons$designation[r$layers], "BA")
  f <- classify_fao(p, edition = "1974", on_missing = "silent")
  expect_identical(f$evidence_grade, "A")
})

test_that("the canonical Ferralsol: with diffuse boundaries the FAO 1974 oxic B runs from the BA down", {
  skip_on_cran()
  p <- make_ferralsol_canonical()
  expect_identical(p$horizons$boundary_distinctness[1:4], rep("diffuse", 4))
  r <- oxic_b_fao74(p)
  expect_true(isTRUE(r$passed))
  expect_identical(p$horizons$designation[r$layers], c("BA", "Bw1", "Bw2"))
  f <- classify_fao(p, edition = "1974", on_missing = "silent")
  expect_identical(f$evidence_grade, "A")
})
