# v0.9.500 (Hugo, 2026-12-09): the Technosols key of WRB 2022 Ch 4 (p. 97)
# as worded (criteria 1.a.ii, 1.b and 1.c, 1.a.i to a limiting layer,
# technic hard material starting <= 100 cm, artefacts not recorded read as
# absent), the Technic qualifier kept apart from it, and Neocambic/Neobrunic
# in the supplementary list of the Luvisols (p. 122).

# The canonical Technosol with its horizons replaced by `rows` (a list of
# columns; one value is recycled), the other columns copied from its first
# horizon.
tc5_ped <- function(rows) {
  base <- make_technosol_canonical()
  h0 <- base$horizons
  n <- max(lengths(rows))
  h <- h0[rep(1L, n), ]
  for (nm in names(rows)) h[[nm]] <- rep_len(rows[[nm]], n)
  PedonRecord$new(site = base$site, horizons = ensure_horizon_schema(h))
}
tc5_set <- function(p, col, v) {
  p <- p$clone(deep = TRUE)
  h <- data.table::copy(p$horizons)
  h[[col]] <- v
  p$horizons <- h
  p
}
tc5_crit <- function(p) technic_features(p)$evidence$criteria

test_that("the canonical Technosol keys as a Technosol by every criterion", {
  p <- make_technosol_canonical()
  r <- technic_features(p)
  expect_true(isTRUE(r$passed))
  cr <- r$evidence$criteria
  expect_true(cr$item1a_i)
  expect_true(cr$item1b)
  expect_true(cr$item1c)
  expect_false(cr$item2)
  expect_equal(classify_wrb2022(p, on_missing = "silent")$rsg_or_order, "Technosols")
})

test_that("1.a.ii: a layer >= 10 cm thick starting <= 50 cm with >= 80 % artefacts", {
  # 12 cm of 90 % artefacts over clean soil: the 100 cm average is 10.8 %.
  p <- tc5_ped(list(top_cm = c(0, 12, 35, 80), bottom_cm = c(12, 35, 80, 150),
                    designation = c("Au1", "Au2", "C1", "C2"),
                    artefacts_pct = c(90, 0, 0, 0)))
  cr <- tc5_crit(p)
  expect_false(cr$item1a_i)
  expect_true(cr$item1a_ii)
  expect_true(isTRUE(technic_features(p)$passed))
  # 8 cm only: too thin (8 cm of 90 % and 2 cm of 0 % average 72 %).
  p8 <- tc5_set(p, "bottom_cm", c(8, 35, 80, 150))
  p8 <- tc5_set(p8, "top_cm", c(0, 8, 35, 80))
  expect_false(tc5_crit(p8)$item1a_ii)
  expect_false(isTRUE(technic_features(p8)$passed))
  # The layer may span horizons: 6 cm of 100 % over 6 cm of 70 % is 85 %.
  ps <- tc5_ped(list(top_cm = c(0, 6, 12, 80), bottom_cm = c(6, 12, 80, 150),
                     designation = c("Au1", "Au2", "C1", "C2"),
                     artefacts_pct = c(100, 70, 0, 0)))
  expect_true(tc5_crit(ps)$item1a_ii)
  # Starting below 50 cm it does not count.
  pd <- tc5_ped(list(top_cm = c(0, 55, 70, 80), bottom_cm = c(55, 70, 80, 150),
                     designation = c("Au", "C1", "C2", "C3"),
                     artefacts_pct = c(0, 95, 0, 0)))
  expect_false(tc5_crit(pd)$item1a_ii)
})

test_that("1.a.i: the average stops at a limiting layer", {
  # 30 % artefacts over 0-40 cm on continuous rock: 30 % to the rock (it
  # was 12 % over 100 cm).
  p <- tc5_ped(list(top_cm = c(0, 40), bottom_cm = c(40, 150),
                    designation = c("Au", "R"), artefacts_pct = c(30, 0)))
  r <- technic_features(p)
  expect_true(r$evidence$criteria$item1a_i)
  expect_equal(r$evidence$artefacts$details$summary$window_cm, c(0, 40))
})

test_that("1.b: artefacts in a layer that is a fragic horizon exclude the soil, unless buried", {
  # The fill of the canonical Technosol made dense (1.70): with its massive
  # structure it reads as a fragic horizon (layers 2 and 3).
  p <- tc5_set(make_technosol_canonical(), "bulk_density_g_cm3", c(1.55, 1.70, 1.75))
  expect_true(isTRUE(fragic(p)$passed))
  r <- technic_features(p)
  expect_false(r$evidence$criteria$item1b)
  expect_identical(r$evidence$horizons_with_artefacts$present, "fragic")
  expect_false(isTRUE(r$passed))
  expect_false(identical(classify_wrb2022(p, on_missing = "silent")$rsg_or_order, "Technosols"))
  # Buried (suffix b), the fragic layers do not count.
  pb <- tc5_set(p, "designation", c("Au", "Bxb1", "Bxb2"))
  expect_true(technic_features(pb)$evidence$criteria$item1b)
  expect_true(isTRUE(technic_features(pb)$passed))
  # A fragic horizon in layers without artefacts does not count either.
  pn <- tc5_set(p, "artefacts_pct", c(70, 0, 0))
  expect_true(technic_features(pn)$evidence$criteria$item1b)
})

test_that("1.b: an undecided horizon in layers with artefacts leaves the key undecided", {
  # Carbonates not recorded: the petrocalcic horizon is undecided.
  p <- tc5_set(make_technosol_canonical(), "caco3_pct", c(NA_real_, NA, NA))
  expect_true(is.na(petrocalcic(p)$passed))
  r <- technic_features(p)
  expect_true(is.na(r$evidence$criteria$item1b))
  expect_true(is.na(r$passed))
  expect_true("caco3_pct" %in% r$missing)
  # The same with every layer buried: no layer with artefacts is left to
  # hold the horizon, so the criterion is met.
  pb <- tc5_set(p, "designation", c("Ab", "Bwb1", "Bwb2"))
  expect_true(technic_features(pb)$evidence$criteria$item1b)
})

test_that("1.c: a natural limiting layer starting <= 10 cm excludes the soil", {
  p <- tc5_ped(list(top_cm = c(0, 8, 40), bottom_cm = c(8, 40, 150),
                    designation = c("Au", "Ckm", "C"),
                    cementation_class = c(NA, "strongly cemented", NA),
                    artefacts_pct = c(35, 0, 0)))
  cr <- tc5_crit(p)
  expect_true(cr$item1a_i)            # 35 % over the 8 cm above the pan
  expect_false(cr$item1c)
  expect_false(isTRUE(technic_features(p)$passed))
  # Made of artefacts (technic hard material), it keys by item 2 instead.
  ph <- tc5_set(p, "technic_hardmaterial_pct", c(NA, 100, NA))
  expect_true(tc5_crit(ph)$item2)
  expect_true(isTRUE(technic_features(ph)$passed))
})

test_that("2: technic hard material counts starting <= 100 cm (it was <= 5 cm)", {
  p <- tc5_ped(list(top_cm = c(0, 35, 80), bottom_cm = c(35, 80, 150),
                    designation = c("A", "Bw", "C"),
                    artefacts_pct = 0, technic_hardmaterial_pct = c(0, 0, 100)))
  r <- technic_features(p)
  expect_true(r$evidence$criteria$item2)
  expect_true(isTRUE(r$passed))
  expect_equal(r$layers, 3L)
  # Below 100 cm it does not.
  pd <- tc5_set(p, "top_cm", c(0, 35, 110))
  pd <- tc5_set(pd, "bottom_cm", c(35, 110, 150))
  expect_false(isTRUE(technic_features(pd)$passed))
  # Less than 95 % cover is not technic hard material.
  p9 <- tc5_set(p, "technic_hardmaterial_pct", c(0, 0, 90))
  expect_false(tc5_crit(p9)$item2)
  # A geomembrane still counts to 100 cm.
  pg <- tc5_set(p, "technic_hardmaterial_pct", c(0, 0, 0))
  pg <- tc5_set(pg, "geomembrane_present", c(FALSE, FALSE, TRUE))
  expect_true(isTRUE(technic_features(pg)$passed))
})

test_that("artefacts, hard material and geomembranes not recorded are read as absent", {
  p <- tc5_set(make_technosol_canonical(), "artefacts_pct", c(NA_real_, NA, NA))
  r <- technic_features(p)
  expect_false(r$passed)
  expect_length(r$missing, 0L)
  expect_match(r$notes, "read as absent")
  expect_match(r$notes, "artefacts_pct in layer\\(s\\) 1,2,3")
  # A soil with nothing technic recorded is no longer undecided.
  f <- technic_features(make_ferralsol_canonical())
  expect_false(f$passed)
})

test_that("buried layers are read from the designation suffix b", {
  b <- .wrb_buried_layers(data.frame(designation = c(
    "Ab", "2Btb", "Btb1", "Bhsb", "Btb/Eb", "Bt", "Bt/Eb", "AB", NA, "Bw")))
  expect_identical(b, c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("the Technic qualifier keeps its own reading", {
  expect_true(isTRUE(qual_technic(make_technosol_canonical())$passed))
  # Criterion 1.b of the Technosols is not part of the qualifier: a fill
  # whose layers with artefacts are a fragic horizon is not a Technosol but
  # is still Technic (24 % artefacts in the upper 100 cm).
  p <- tc5_set(make_technosol_canonical(), "bulk_density_g_cm3", c(1.55, 1.70, 1.75))
  expect_false(isTRUE(technic_features(p)$passed))
  expect_true(isTRUE(qual_technic(p)$passed))
  # 1.a.ii alone (12 cm of 90 %, 10.8 % in 100 cm) is not the qualifier.
  p2 <- tc5_ped(list(top_cm = c(0, 12, 35, 80), bottom_cm = c(12, 35, 80, 150),
                     designation = c("Au1", "Au2", "C1", "C2"),
                     artefacts_pct = c(90, 0, 0, 0)))
  expect_true(isTRUE(technic_features(p2)$passed))
  expect_false(isTRUE(qual_technic(p2)$passed))
})

test_that("Luvisols list Neocambic/Neobrunic between Aric and Columnic (p. 122)", {
  sup <- .wrb_qualifier_rules()$rsg_qualifiers$LV$supplementary
  i <- match("Neocambic/Neobrunic", sup)
  expect_false(is.na(i))
  expect_identical(sup[i - 1L], "Aric")
  expect_identical(sup[i + 1L], "Columnic")
  p <- make_luvisol_canonical()
  tr <- resolve_wrb_qualifiers(p, "LV")$trace_supplementary
  expect_true(all(c("Neocambic", "Neobrunic") %in% names(tr)))
  expect_false(isTRUE(tr$Neocambic$passed))
  # A Luvisol that has it is named with it.
  local_mocked_bindings(qual_neocambic = function(pedon)
    DiagnosticResult$new(name = "Neocambic", passed = TRUE, layers = 1L),
    .package = "soilKey")
  expect_true("Neocambic" %in% resolve_wrb_qualifiers(p, "LV")$supplementary)
})

test_that("Leptosols do not read technic hard material; Technosols take it first", {
  # Concrete from 15 cm (WRB 2022 Ch 4, Leptosols p. 99: continuous rock
  # only): a Technosol, keyed before the Leptosols.
  p <- tc5_ped(list(top_cm = c(0, 15), bottom_cm = c(15, 60),
                    designation = c("A", "Cu"), artefacts_pct = c(5, 100),
                    technic_hardmaterial_pct = c(0, 100), coarse_fragments_pct = 10))
  expect_false(isTRUE(leptic_features(p)$passed))
  expect_true(isTRUE(technic_features(p)$passed))
  expect_equal(classify_wrb2022(p, on_missing = "silent")$rsg_or_order, "Technosols")
})
