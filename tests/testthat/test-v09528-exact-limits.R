# v0.9.528 (Hugo, 2026-12-30): clay ratios exactly on a printed limit, the
# texture of the South African examples, the Austrian and Polish notations in
# validate(), and the two steps of the Slovak correspondence.

test_that("a ratio exactly on a limit follows the arithmetic on paper", {
  ge <- soilKey:::.limit_ge
  gt <- soilKey:::.limit_gt
  expect_lt(16.9 / 13, 1.3)
  expect_gt(23.1 / 16.5, 1.4)
  up <- 100:500
  for (l in c(12, 13, 14, 15, 18, 20)) {
    lo <- up * l / 10
    k <- abs(lo - round(lo)) < 1e-9
    r <- (round(lo[k]) / 10) / (up[k] / 10)
    expect_true(all(ge(r, l / 10)), info = l)
    expect_false(any(gt(r, l / 10)), info = l)
  }
  # no tolerance of the classification
  expect_false(ge(1.2999, 1.3))
  expect_true(gt(1.8001, 1.8))
  expect_identical(ge(c(NA, 2), 1.3), c(NA, TRUE))
  expect_true(gt(Inf, 1.4))
})

# An example with other clays in its layers; the sand is dropped so that the
# texture keeps no wrong sum.
.v528_clay <- function(p, rows, clay) {
  p$horizons$clay_pct[rows] <- clay
  p$horizons$sand_pct <- NA_real_
  p
}

test_that("RP 2008: 16.9 % over 13 % is an index of 1.3, a neoluvisol", {
  name <- function(bt)
    classify_rp2008(.v528_clay(make_rp2008_example("luvisols_typiques"), 3, bt),
                    on_missing = "silent")$name
  expect_identical(name(16.9), "n\u00e9oluvisol")
  expect_identical(name(16.9), name(17))
  expect_identical(name(16.8), "[non rattach\u00e9]")
})

test_that("RP 2008: the index of two sets of horizons keeps both sides of 1.3", {
  p <- .v528_clay(make_rp2008_example("luvisols_typiques"), 3, 16.9)
  idt <- function(...) soilKey:::idt_rp(p, upper = "E", lower = "BT", ...)$passed
  expect_true(idt(min = 1.3))
  expect_false(idt(min = 1.3, open = TRUE))
  expect_true(idt(max = 1.3))
  expect_false(idt(max = 1.3, open = TRUE))
})

test_that("CPCS 1967: 23.1 % over 16.5 % is an index of 1.4, not above it", {
  prof <- function(a, b)
    PedonRecord$new(site = list(id = "v528", country = "FR", designation_system = "cpcs"),
                    horizons = ensure_horizon_schema(data.table::data.table(
                      designation = c("A1", "A2", "B2t", "C"),
                      top_cm = c(0, 15, 40, 90), bottom_cm = c(15, 40, 90, 130),
                      clay_pct = c(a, a, b, a), bs_pct = 60, ph_h2o = 6)))
  on <- prof(16.5, 23.1)
  expect_false(textural_b_leached_cpcs(on)$passed)
  expect_false(clay_index_cpcs(on, above = 1.4)$passed)
  expect_true(clay_index_cpcs(on, at_most = 1.4)$passed)
  over <- prof(16.5, 23.2)
  expect_true(textural_b_leached_cpcs(over)$passed)
  expect_true(clay_index_cpcs(over, above = 1.4)$passed)
})

test_that("Czech TKSP: 23.4 % over 18 % is an increase of 1.3 times", {
  name <- function(e, bt) {
    p <- make_cz_tksp_example("hnedozem")
    b <- grep("^B", p$horizons$designation)
    p <- .v528_clay(p, seq_len(nrow(p$horizons)), e)
    classify_cz_tksp(.v528_clay(p, b, bt), on_missing = "silent")$name
  }
  expect_identical(name(18, 23.4), "Hn\u011bdozem")
  expect_false(identical(name(18, 23.3), "Hn\u011bdozem"))
  # under 15 % clay the increase is more than 3 points: 12.3 over 9.3 is 3
  expect_false(identical(name(9.3, 12.3), "Hn\u011bdozem"))
  expect_identical(name(9.3, 12.4), "Hn\u011bdozem")
})

test_that("South African examples: every texture adds up to 100", {
  fs <- soilKey:::.za_forms()
  families <- soilKey:::.za_families_file()$families
  sums <- function(...) {
    h <- make_za1991_example(...)$horizons
    h$clay_pct + h$silt_pct + h$sand_pct
  }
  for (special in c("lithosol", "undecided", "buried", "truncated"))
    expect_equal(sums(special), rep(100, length(sums(special))), info = special)
  for (f in fs) {
    s <- sums(tolower(f$name))
    expect_equal(s, rep(100, length(s)), info = f$name)
    for (e in families[[f$code]]) {
      s <- sums(tolower(f$name), family = e$code)
      expect_equal(s, rep(100, length(s)), info = e$code)
    }
  }
})

test_that("the Austrian and Polish notations are known to the shared reader", {
  read <- function(ds) soilKey:::.desg_declared_notation(list(designation_system = ds))
  for (ds in c("OeBS 2011", "\u00d6BS", "at", "\u00d6sterreichische Bodensystematik 2000",
               "pl_sgp6", "SGP6", "ptg", "Systematyka gleb Polski 2019"))
    expect_identical(read(ds), "present", info = ds)
  expect_true(is.na(read("made up")))
  note <- function(p) soilKey:::.desg_notation_note(p$site)
  expect_true(is.na(note(make_oebs2011_example("parabraunerde"))))
  expect_true(is.na(note(make_sgp6_example("bielicoziemne"))))
  expect_match(soilKey:::.desg_notation_note(list(designation_system = "made up")),
               "not a notation soilKey knows")
  # the Polish suffix pl is no mark of the notation used until 1988: the A2
  # stays the second part of the A
  d <- c("A1", "A2", "Bpl")
  expect_identical(soilKey:::.desg_master(d, site = list(designation_system = "pl_sgp6")), d)
  expect_identical(soilKey:::.desg_master(d), c("A1", "E", "Bpl"))
})

test_that("Slovak key: the warning names both steps of the correspondence", {
  w <- classify_sk_mksp(make_sk_mksp_example("kambizem"), on_missing = "silent")$warnings
  w <- grep("^Correspondence", w, value = TRUE)
  expect_length(w, 1L)
  expect_match(w, "WRB 2015 names Saksa and Fulajtar (2017, unofficial) propose", fixed = TRUE)
  expect_match(w, "WRB 2022 group(s) Cambisols", fixed = TRUE)
  expect_match(w, "step to 2022 by soilKey", fixed = TRUE)
})
