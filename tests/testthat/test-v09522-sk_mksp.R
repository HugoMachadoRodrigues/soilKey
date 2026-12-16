# v0.9.522 (Hugo, 2026-12-16): six fixes to the provisional Slovak MKSP key
# (Hortizem letter, D4 note, WRB provisional flag, Fluvizem layering,
# Regozem A, thin mollic A).

.sk22_res <- function(p) classify_sk_mksp(p, on_missing = "silent")
.sk22_code <- function(r) r$levels$code[r$levels$level == "types"][1L]
.sk22_edit <- function(type, ..., site = list()) {
  p <- make_sk_mksp_example(type)
  h <- data.table::copy(p$horizons)
  ch <- list(...)
  for (k in names(ch)) data.table::set(h, j = k, value = ch[[k]])
  s <- p$site
  for (k in names(site)) s[[k]] <- site[[k]]
  PedonRecord$new(site = s, horizons = h)
}
.sk22_passed <- function(r, code) {
  e <- Filter(function(e) is.list(e) && identical(e$code, code), r$trace$types)
  if (length(e)) e[[1L]]$passed else NULL
}
.sk22_notes <- function(r, code) {
  e <- Filter(function(e) is.list(e) && identical(e$code, code), r$trace$types)
  if (!length(e)) return(character(0))
  unlist(lapply(e[[1L]]$evidence, function(ev) ev$evidence$mksp_notes))
}
.sk22_amb <- function(r) vapply(r$ambiguities, function(a) as.character(a$rsg_code), "")

test_that("fix 1: a measured value beats the Ako letter of the Hortizem", {
  # worm holes measured at 5 %: the full hortic test fails, so no Hortizem
  r <- .sk22_res(.sk22_edit("hortizem", worm_holes_pct = c(5, 5)))
  expect_false(identical(.sk22_code(r), "HZ"))
  expect_false(.sk22_passed(r, "HZ"))
  expect_true(any(grepl("measured value fails the hortic horizon", r$warnings)))
  # the hortic measurements not recorded: the Ako decides by its letter, noted
  r <- .sk22_res(.sk22_edit("hortizem", worm_holes_pct = NA_real_, p_mehlich3_mg_kg = NA_real_))
  expect_identical(.sk22_code(r), "HZ")
  expect_true(any(grepl("hortic measurements not all recorded, so the Ako decides by its letter", r$warnings)))
  # the example, with every hortic criterion measured, by its data
  r <- .sk22_res(make_sk_mksp_example("hortizem"))
  expect_identical(.sk22_code(r), "HZ")
  expect_false(any(grepl("decides by its letter", r$warnings)))
})

test_that("fix 2: the D4 note only on carbonate or carbonate-silicate rock", {
  # a Kambizem on gneiss: the Rendzina fails by the rock, no D4 note
  r <- .sk22_res(make_sk_mksp_example("kambizem"))
  expect_identical(.sk22_code(r), "KM")
  expect_false(any(grepl("D4 \\(a\\)", r$warnings)))
  # a Bv over 15 cm on limestone: the note stays
  p <- .sk22_edit("kambizem", designation = c("Ao", "Bv", "Cc"), caco3_pct = c(0, 0, 40),
                  site = list(parent_material = "limestone (sv)"))
  r <- .sk22_res(p)
  expect_identical(.sk22_code(r), "KM")
  expect_true(any(grepl("D4 \\(a\\): a Bv over 15 cm on carbonate or carbonate-silicate rock", r$warnings)))
})

test_that("fix 3: a WRB name reached past undecided Technosols is flagged provisional", {
  r <- classify_wrb2022(make_sk_mksp_example("technozem"), on_missing = "silent")
  expect_identical(r$rsg_or_order, "Phaeozems")
  expect_true("rsgs:TC" %in% r$provisional_because)
  expect_true(all(grepl("^rsgs:", r$provisional_because)))
  expect_identical(r$evidence_grade, "C")
  # the flag lists exactly the reference soil groups the warning names
  w <- grep("^The name was reached past", r$warnings, value = TRUE)
  expect_length(w, 1L)
  for (k in sub("^rsgs:", "", r$provisional_because)) expect_true(grepl(k, w, fixed = TRUE))
})

test_that("fix 4: alluvial layering is not evidence of a Bv", {
  # the Fluvizem with its designations stripped: the clay contrast between
  # fluvial layers no longer makes a Bv, so it is not a Kambizem
  r <- .sk22_res(.sk22_edit("fluvizem", designation = NA_character_))
  expect_false(identical(.sk22_code(r), "KM"))
  expect_true(identical(.sk22_code(r), "FM") || is.null(.sk22_code(r)) || is.na(.sk22_code(r)))
  expect_false(isTRUE(.sk22_passed(r, "KM")))
  expect_true(any(grepl("alluvial layering, not a sign of a Bv", .sk22_notes(r, "KM"))))
  # the same rows on gneiss (not fluvial): the clay sign still counts
  r <- .sk22_res(.sk22_edit("fluvizem", designation = NA_character_,
                            site = list(parent_material = "gneiss (m)", landform = NA_character_)))
  expect_false(any(grepl("alluvial layering", .sk22_notes(r, "KM"))))
  # the Fluvizem example itself
  expect_identical(.sk22_code(.sk22_res(make_sk_mksp_example("fluvizem"))), "FM")
})

test_that("fix 5: the Regozem takes only an ochric A (Ao)", {
  # a dark, base-saturated A of 8 cm on blown sand is an Am by data, not an Ao
  p <- .sk22_edit("regozem", top_cm = c(0, 8), bottom_cm = c(8, 100),
                  munsell_value_moist = c(2, 6), munsell_chroma_moist = c(2, 4),
                  oc_pct = c(2, 0.1), bs_pct = c(80, 70))
  r <- .sk22_res(p)
  expect_false(identical(.sk22_code(r), "RM"))
  # not a Regozem by its A, and not left with no type: undecided between
  # the neighbouring types (the generalised thin mollic A rule)
  expect_true(is.na(.sk22_passed(r, "RM")))
  expect_match(r$name, "^\\[Undecided in the ")
  # colour of the A not recorded: whether it is an Ao stays undecided
  r <- .sk22_res(.sk22_edit("regozem", munsell_value_moist = c(NA, 6), munsell_chroma_moist = c(NA, 4)))
  expect_true(is.na(.sk22_passed(r, "RM")))
  expect_true("RM" %in% .sk22_amb(r))
  # an Au-like thin A (BS under 50 %) is still accepted (item 7)
  p <- .sk22_edit("regozem", top_cm = c(0, 8), bottom_cm = c(8, 100),
                  munsell_value_moist = c(2, 6), munsell_chroma_moist = c(2, 4),
                  oc_pct = c(2, 0.1), bs_pct = c(30, 40))
  expect_identical(.sk22_code(.sk22_res(p)), "RM")
  # the example, an ochric A
  expect_identical(.sk22_code(.sk22_res(make_sk_mksp_example("regozem"))), "RM")
})

test_that("fix 6: a mollic A of 11 to 29 cm is undecided between the neighbouring types", {
  # on loess: Cernozem or Regozem
  p <- .sk22_edit("cernozem", designation = c("Amc", "C", "Cc"), top_cm = c(0, 20, 40),
                  bottom_cm = c(20, 40, 120), munsell_value_moist = c(2, 5, 6))
  r <- .sk22_res(p)
  expect_true(is.null(.sk22_code(r)) || is.na(.sk22_code(r)))
  expect_match(r$name, "^\\[Undecided in the ")
  expect_setequal(.sk22_amb(r), c("ČM", "RM"))
  expect_true(any(grepl("thinner than the 30 cm of the Cernozem", r$warnings)))
  expect_true(all(grepl("thinner than the 30 cm of the Cernozem", vapply(r$ambiguities, `[[`, "", "reason"))))
  # over a luvic B: Cernozem or Hnedozem
  p <- .sk22_edit("hnedozem", top_cm = c(0, 20, 80), bottom_cm = c(20, 80, 120),
                  munsell_value_moist = c(2, 5, 6), munsell_chroma_moist = c(2, 4, 3),
                  oc_pct = c(2, 0.4, 0.2), bs_pct = c(90, 90, 100))
  r <- .sk22_res(p)
  expect_match(r$name, "^\\[Undecided in the ")
  expect_setequal(.sk22_amb(r), c("ČM", "HM"))
  # over a Bv on loose sediments: Kambizem or Cernozem
  p <- .sk22_edit("kambizem", designation = c("Ao", "Bv", "C"), top_cm = c(0, 15, 60),
                  bottom_cm = c(15, 60, 100), munsell_value_moist = c(2, 5, 6),
                  munsell_chroma_moist = c(2, 6, 3), bs_pct = c(80, 70, 70),
                  site = list(parent_material = "loess (ne2)"))
  r <- .sk22_res(p)
  expect_match(r$name, "^\\[Undecided in the ")
  expect_true(all(c("KM", "\u010cM") %in% .sk22_amb(r)))
  # an Am of 30 cm or more stays a Cernozem
  expect_identical(.sk22_code(.sk22_res(make_sk_mksp_example("cernozem"))), "ČM")
})

test_that("a dark, base-saturated A of 10 cm or less on sand is undecided, never no type", {
  p <- .sk22_edit("regozem", top_cm = c(0, 8), bottom_cm = c(8, 100),
                  munsell_value_moist = c(2, 6), munsell_chroma_moist = c(2, 4),
                  oc_pct = c(2, 0.1), bs_pct = c(80, 70))
  r <- .sk22_res(p)
  expect_match(r$name, "^\\[Undecided in the ")
  expect_setequal(.sk22_amb(r), c("\u010cM", "RM"))
  expect_true(any(grepl("thinner than the 30 cm of the Cernozem", r$warnings)))
  expect_true(all(grepl("thinner than the 30 cm", vapply(r$ambiguities, `[[`, "", "reason"))))
  expect_identical(r$evidence_grade, "C")
})

test_that("the 24 examples still key to their own type, grade C", {
  for (t in eval(formals(make_sk_mksp_example)$type)) {
    r <- .sk22_res(make_sk_mksp_example(t))
    expect_identical(r$evidence_grade, "C", info = t)
    expect_false(is.na(.sk22_code(r)), info = t)
  }
})
