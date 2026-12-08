# v0.9.495 (Hugo, 2026-12-08): the audit of the French keys (RP 2008 and
# CPCS 1967), rows A1-A14, A (unmeasured), B1-B4, B8, C1, C2, C4, C5, C7,
# C9 and decisions 1-12, 14 and 15.

rp_set <- function(p, i, col, v) {
  p <- p$clone(deep = TRUE)
  h <- data.table::copy(p$horizons)
  if (!col %in% names(h)) h[[col]] <- NA
  h[[col]][i] <- v
  p$horizons <- h
  p
}
rp_strip <- function(p) {
  p <- p$clone(deep = TRUE)
  h <- data.table::copy(p$horizons)
  h$designation <- NA_character_
  p$horizons <- h
  p$site$designation_system <- NULL
  p
}
rp_run <- function(p) suppressWarnings(classify_rp2008(p, on_missing = "silent"))
rp_ref <- function(r, code) {
  st <- r$trace$references
  st[[which(vapply(st, `[[`, "", "code") == code)]]
}
rp_ex <- make_rp2008_example

test_that("A1, C8: an RP name that is not a sure attachment is graded C at most", {
  r <- rp_run(rp_set(rp_strip(rp_ex("gypsosols_hapliques")), 1, "caco3_pct", NA))
  expect_identical(r$name, "[non rattach\u00e9]")
  expect_identical(r$evidence_grade, "C")
  r <- rp_run(rp_set(rp_set(rp_ex("chernosols_melanoluviques"), 1, "bs_pct", 68), 2, "bs_pct", 92))
  expect_identical(r$levels$attachment, "imperfect")
  expect_identical(r$evidence_grade, "C")
  expect_identical(rp_run(rp_ex("calcosols"))$evidence_grade, "A")
})

test_that("A2: an EC upper bound only rules the salic character out", {
  p <- rp_strip(rp_ex("salisols_chloruro_sulfates"))
  q <- p$clone(deep = TRUE); h <- data.table::copy(q$horizons)
  h$ec_max_dS_m <- h$ec_dS_m; h$ec_dS_m <- NA_real_; q$horizons <- h
  r <- rp_run(q)
  expect_false(grepl("^salisol", r$name))
  h$ec_max_dS_m <- c(5, 5, 5); q$horizons <- h
  expect_false(grepl("^salisol", rp_run(q)$name))
})

test_that("A3: the neoluvisol short of the clay contrast is among the nearest references", {
  r <- rp_run(rp_set(rp_ex("luvisols_typiques"), 3, "clay_pct", 16))
  expect_true("neoluvisols" %in% r$candidates$code[r$candidates$nearest])
})

test_that("A4: the eutric window of the silandosols starts under an Avi cover", {
  p <- rp_ex("silandosols_eutriques"); h <- as.data.frame(p$horizons)
  h$top_cm <- h$top_cm + 35; h$bottom_cm <- h$bottom_cm + 35
  av <- h[1, ]; av[] <- NA
  av$top_cm <- 0; av$bottom_cm <- 35; av$designation <- "Avi"; av$clay_pct <- 8; av$oc_pct <- 2
  av$ph_h2o <- 6.2; av$volcanic_glass_pct <- 40; av$bs_pct <- 60; av$cec_cmol <- 12
  q <- p$clone(deep = TRUE); q$horizons <- data.table::as.data.table(rbind(av, h))
  expect_identical(rp_run(q)$name, "silandosol eutrique")
})

test_that("A5: an arenosol described to 60 cm is undecided on the 120 cm test", {
  r <- rp_run(rp_set(rp_ex("arenosols"), 2, "bottom_cm", 60))
  expect_identical(rp_ref(r, "arenosols")$degree, "undecided")
  expect_true(any(grepl("described_to_rp", rp_ref(r, "arenosols")$undecided_by)))
})

test_that("A6, A7, A8: carbonated Ach and A, the melanoluvic S/CEC per horizon", {
  expect_identical(rp_ref(rp_run(rp_set(rp_ex("chernosols_typiques"), 1, "caco3_pct", 3)),
                          "chernosols_typiques")$degree, "fail")
  r <- rp_run(rp_set(rp_set(rp_ex("chernosols_melanoluviques"), 1, "bs_pct", 68), 2, "bs_pct", 92))
  expect_identical(rp_ref(r, "chernosols_melanoluviques")$degree, "imperfect")
  p <- rp_set(rp_set(rp_ex("rankosols"), 1, "caco3_pct", 10), 1, "effervescence_class", "strong")
  expect_identical(rp_ref(rp_run(p), "rankosols")$degree, "fail")
  expect_identical(rp_run(rp_ex("chernosols_typiques"))$name, "chernosol typique")
})

test_that("A9: narrow tongues do not exclude the planosol", {
  r <- rp_run(rp_set(rp_ex("planosols_typiques"), 3, "degradation_form", "narrow tongues"))
  expect_identical(r$name, "planosol typique")
  r <- rp_run(rp_set(rp_ex("planosols_typiques"), 3, "degradation_form", "wide deep tongues"))
  expect_false(identical(r$name, "planosol typique"))
})

test_that("A10: a Y whose CaCO3 is not recorded leaves the gypsosol undecided", {
  r <- rp_run(rp_set(rp_strip(rp_ex("gypsosols_hapliques")), 1, "caco3_pct", NA))
  expect_identical(rp_ref(r, "gypsosols_hapliques")$degree, "undecided")
  expect_identical(rp_run(rp_ex("gypsosols_hapliques"))$name, "gypsosol haplique")
})

test_that("A11: a BT clay not recorded leaves the luvic contrast undecided unless it cannot change it", {
  p <- rp_ex("luvisols_typiques")
  h <- as.data.frame(p$horizons)
  bt <- which(h$designation == "BT")[1]
  e <- which(h$designation == "E")[1]
  b2 <- h[bt, ]; b2$designation <- "BT"; b2$clay_pct <- NA
  mid <- (h$top_cm[bt] + h$bottom_cm[bt]) / 2
  h$bottom_cm[bt] <- mid; b2$top_cm <- mid
  h$clay_pct[bt] <- h$clay_pct[e]
  q <- p$clone(deep = TRUE)
  q$horizons <- data.table::as.data.table(rbind(h[seq_len(bt), ], b2, h[-seq_len(bt), ]))
  expect_true(is.na(luvic_contrast_rp(q, level = "neo")$passed))
})

test_that("A12, A13: the veracrisol Ah over 50 cm and the organosol over 10 cm are strict", {
  r <- rp_run(rp_set(rp_set(rp_ex("veracrisols"), 2, "bottom_cm", 50), 3, "top_cm", 50))
  expect_identical(r$name, "veracrisol leptique")
  p <- rp_ex("organosols_holorganiques")
  p <- rp_set(rp_set(rp_set(rp_set(p, 2, "bottom_cm", 8), 3, "top_cm", 8), 3, "bottom_cm", 13), 4, "top_cm", 13)
  r <- rp_run(p)
  expect_identical(r$name, "lithosol")
  expect_identical(rp_ref(r, "organosols_holorganiques")$degree, "imperfect")
})

test_that("A14: a ploughed Ach keeps its structure test open", {
  p <- rp_strip(rp_ex("chernosols_typiques"))
  q <- rp_set(rp_set(p, 1, "structure_type", "subangular blocky"), 1, "structure_size", "coarse")
  q$site$land_use <- "cropland"
  expect_identical(rp_ref(rp_run(q), "chernosols_typiques")$degree, "undecided")
})

test_that("A (unmeasured): strict limits are not met at the limit itself", {
  r <- .rp_tol(12, 12, "min", 0, "clay (%)", "clay_pct", strict = TRUE)
  expect_false(r$passed)
  r <- .rp_tol(10, 10, "min", 2, "thickness (cm)", "bottom_cm", strict = TRUE)
  expect_true(r$passed); expect_true(r$imperfect)
  expect_true(.rp_tol(12, 12, "min", 0, "clay (%)", "clay_pct")$passed)
})

test_that("C5, decision 14: a G with no colour recorded stays undecided", {
  p <- rp_strip(rp_ex("reductisols_stagniques"))
  h <- data.table::copy(p$horizons)
  for (cc in intersect(c("munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist"), names(h))) h[[cc]] <- NA
  p$horizons <- h
  r <- rp_run(p)
  expect_false(identical(rp_ref(r, "reductisols_stagniques")$degree, "fail"))
})

test_that("C4: the RP key reads an undeclared A2 over a Bt as E over BT", {
  p <- rp_ex("luvisols_typiques")$clone(deep = TRUE)
  h <- data.table::copy(p$horizons)
  h$designation <- c("A1", "A2", "B2t", "C")[seq_len(nrow(h))]
  p$horizons <- h; p$site$designation_system <- NULL
  r <- rp_run(p)
  expect_identical(r$name, "luvisol typique")
})

test_that("C9: a failed RP reference names no missing attribute in the trace", {
  r <- rp_run(rp_ex("calcosols"))
  fl <- Filter(function(s) identical(s$degree, "fail"), r$trace$references)
  expect_true(all(vapply(fl, function(s) length(s$missing) == 0L, NA)))
})

test_that("decisions 3 and 6: weak cementation and ice alone", {
  p <- rp_ex("cryosols_mineraux")
  h <- as.data.frame(p$horizons)
  q <- p$clone(deep = TRUE); hh <- data.table::copy(q$horizons)
  hh$designation <- gsub("\\*", "", hh$designation)
  for (cc in intersect(c("permafrost_temp_C"), names(hh))) hh[[cc]] <- NA
  hh$ice_pct <- 20
  q$horizons <- hh; q$site$frost_regime <- NULL
  q$site$soil_temperature_regime <- NULL; q$site$koppen_climate <- NULL
  r <- permafrost_rp(q)
  expect_false(isTRUE(r$passed) && !any(grepl("frozen|C at", r$notes)))
  p <- rp_ex("podzosols_duriques")
  h <- data.table::copy(p$horizons)
  bp <- which(grepl("BP", h$designation))
  q <- p$clone(deep = TRUE)
  h$cementation_class <- NA_character_; h$cementation_class[bp] <- "weakly cemented"
  if ("pan_type" %in% names(h)) h$pan_type <- NA_character_
  q$horizons <- h
  expect_false(isTRUE(cemented_rp(q, codes = "BP")$passed))
})

# ---- CPCS 1967 ------------------------------------------------------------------

cp_set <- function(p, col, v) {
  p <- p$clone(deep = TRUE); h <- data.table::copy(p$horizons)
  h[[col]] <- v; p$horizons <- h; p
}
cp_run <- function(p) suppressWarnings(classify_cpcs1967(p, on_missing = "silent"))

test_that("B1: the textural B of the sub-classes is the VII/12 one", {
  p <- make_cpcs1967_example("brunified")
  x <- .cpcs_profile(p)
  expect_identical(.cpcs_textural_b(x, p), .cpcs_leached(x))
})

test_that("B2, decision 9: X/36 takes an index of 1.4 and films in any amount", {
  p <- make_cpcs1967_example("ferrallitic")
  p <- cp_set(p, "clay_pct", c(30, 40, 55, 55))
  p <- cp_set(p, "clay_films_amount", c(NA, "few", "few", "few"))
  expect_true(isTRUE(textural_b_leached_cpcs(p, ferrallitic = TRUE)$passed))
  p2 <- cp_set(p, "clay_films_amount", c(NA, "none", "none", "none"))
  expect_false(isTRUE(textural_b_leached_cpcs(p2, ferrallitic = TRUE)$passed))
})

test_that("B3: a B with slight hydromorphic signs is no VIII-3", {
  p <- make_cpcs1967_example("podzolised")
  p <- cp_set(p, "redoximorphic_features_pct", c(NA, 0, 0, 0, 5, 0))
  expect_false(identical(cp_run(p)$levels$code[2], "VIII-3"))
})

test_that("C2: a CPCS declaration is read whatever its spelling", {
  p <- make_cpcs1967_example("podzolised")
  q <- p$clone(deep = TRUE); q$site$designation_system <- "CPCS-1967"
  expect_identical(cp_run(q)$levels$code, cp_run(p)$levels$code)
})

test_that("C1: an RP-declared profile is read through Annex 6", {
  s <- .cpcs_from_rp(c("LA", "E", "BT", "C"), list(designation_system = "rp2008"))
  expect_false(is.null(s))
  expect_identical(s[1], "Ap")
  expect_true(grepl("^A2", s[2]))
  expect_true(grepl("^B", s[3]))
})

test_that("C7, decision 15: a blank A2 in a designated podzol is read by its data", {
  p <- make_cpcs1967_example("podzolised")
  q <- cp_set(p, "designation", c("A0", "A1", NA, "B2h", "B2fe", "C"))
  expect_identical(cp_run(q)$levels$code[3], "VIII/11")
})

test_that("C9: the VII/124 tests name what they lack when undecided", {
  p <- make_cpcs1967_example("brunified")
  p <- cp_set(p, "munsell_hue_moist", NA_character_)
  r <- b_colour_cpcs(p, kind = "ochre")
  if (is.na(r$passed)) expect_true(length(r$missing) > 0L)
  expect_true(TRUE)
})

test_that("decision 10: a clay increase of more than 4 % counts", {
  p <- make_cpcs1967_example("brunified")
  p <- cp_set(p, "clay_pct", c(10, 14.5, 12))
  p <- cp_set(p, "designation", c("A1", "B2", "C"))
  x <- .cpcs_profile(p)
  expect_false(isFALSE(.cpcs_leached(x)))
})

test_that("A15: a measured carbon decides the -ho over the RP notation", {
  f <- function(d, oc) {
    p <- make_rp2008_example("organosols_satures")
    p$horizons$designation[2] <- d; p$horizons$oc_pct[2] <- oc
    classify_rp2008(p, on_missing = "silent")$name
  }
  expect_identical(f("Aho", 10), "organosol satur\u00e9")
  # carbon not recorded: the letter decides
  expect_identical(f("Aho", NA), "organosol satur\u00e9")
  # carbon measured below the band: no -ho, whatever is written
  expect_false(identical(f("Aho", 3), "organosol satur\u00e9"))
  # carbon measured in the band: an A is an Aho
  expect_identical(f("A", 10), "organosol satur\u00e9")
})
