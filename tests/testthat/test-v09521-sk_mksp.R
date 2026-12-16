# v0.9.521 (Hugo, 2026-12-15, sk_mksp): the provisional key of the Slovak
# MKSP, the 24 types of 2014 with the criteria of MKSP 2000 (items 1-30 of
# the reading sheet).

.sk_res <- function(p) classify_sk_mksp(p, on_missing = "silent")
.sk_code <- function(r, level = "types") r$levels$code[r$levels$level == level][1L]
.sk_type <- function(p) .sk_code(.sk_res(p))

.sk_mk <- function(h, site = list(), ds = "mksp") {
  site <- c(list(id = "sk-test", country = "SK"), if (!is.null(ds)) list(designation_system = ds), site)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(
    data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
# change some columns of an example
.sk_edit <- function(type, ..., site = list()) {
  p <- make_sk_mksp_example(type)
  h <- data.table::copy(p$horizons)
  ch <- list(...)
  for (k in names(ch)) data.table::set(h, j = k, value = ch[[k]])
  s <- p$site
  for (k in names(site)) s[[k]] <- site[[k]]
  PedonRecord$new(site = s, horizons = h)
}

test_that("the registry lists sk_mksp with its types; the rules validate", {
  expect_true("sk_mksp" %in% soilkey_systems()$id)
  r <- soilKey:::.system_get("sk_mksp")
  expect_identical(r$classifier, "classify_sk_mksp")
  expect_identical(unlist(r$levels), "types")
  expect_identical(as.integer(r$order), 26L)
  expect_identical(soilKey:::.system_resolve("mksp"), "sk_mksp")
  expect_identical(soilKey:::.system_resolve("slovakia"), "sk_mksp")
  v <- soilKey:::.validate_rules("sk_mksp")
  expect_equal(v$missing, character(0))
  rules <- load_rules("sk_mksp")
  expect_length(rules$types, 24L)
  expect_length(rules$groups, 14L)
  # every type names a group, every group holds a type
  expect_setequal(unique(vapply(rules$types, `[[`, "", "group")),
                  vapply(rules$groups, `[[`, "", "code"))
  # item 4: the precedence
  expect_identical(vapply(rules$types, `[[`, "", "name"),
                   c("Technozem", "Antrozem", "Hortizem", "Kultizem", "Organozem", "Slanisko",
                     "Slanec", "Smonica", "Čiernica", "Andozem", "Podzol", "Pseudoglej",
                     "Litozem", "Ranker", "Umbrizem", "Glej", "Černozem", "Luvizem",
                     "Hnedozem", "Rendzina", "Pararendzina", "Kambizem", "Fluvizem", "Regozem"))
})

test_that("every example keys to its own type and group, graded C, provisional", {
  types <- eval(formals(make_sk_mksp_example)$type)
  expected <- c(technozem = "TZ", antrozem = "AN", hortizem = "HZ", kultizem = "KT",
                organozem = "OM", slanisko = "SK", slanec = "SC", smonica = "SA",
                ciernica = "ČA", andozem = "AM", podzol = "PZ", pseudoglej = "PG",
                litozem = "LI", ranker = "RN", umbrizem = "UZ", glej = "GL",
                cernozem = "ČM", luvizem = "LM", hnedozem = "HM", rendzina = "RA",
                pararendzina = "PR", kambizem = "KM", fluvizem = "FM", regozem = "RM")
  expect_setequal(types, names(expected))
  rules <- load_rules("sk_mksp")
  grp_of <- setNames(vapply(rules$types, `[[`, "", "group"), vapply(rules$types, `[[`, "", "code"))
  groups <- character(0)
  for (t in types) {
    r <- .sk_res(make_sk_mksp_example(t))
    expect_identical(.sk_code(r), expected[[t]], info = t)
    # item 2: the group comes from the type
    expect_identical(r$levels$level[1L], "groups", info = t)
    expect_identical(.sk_code(r, "groups"), grp_of[[expected[[t]]]], info = t)
    expect_identical(r$rsg_or_order, r$levels$name[1L], info = t)
    groups <- c(groups, .sk_code(r, "groups"))
    # item 1: grade C at most, flagged provisional
    expect_true(is.na(r$evidence_grade) || r$evidence_grade %in% c("C", "D"), info = t)
    expect_true(any(grepl("^Provisional: MKSP 2014 types keyed with the criteria of MKSP 2000", r$warnings)), info = t)
  }
  expect_length(unique(groups), 14L)
})

test_that("the WRB correspondence of the label reader is reported", {
  r <- .sk_res(make_sk_mksp_example("kambizem"))
  expect_true(any(grepl("Saksa and Fulajtar \\(2017, unofficial\\).*Cambisols", r$warnings)))
})

test_that("item 19: the Am of the Cernozem is 30 cm or more", {
  ok <- .sk_mk(list(designation = c("Amc", "Cc"), top_cm = c(0, 30), bottom_cm = c(30, 120),
                    clay_pct = c(24, 20), oc_pct = c(2, 0.3), bs_pct = 100, caco3_pct = c(1, 16),
                    munsell_hue_moist = "10YR", munsell_value_moist = c(2, 6), munsell_chroma_moist = c(2, 3)),
               site = list(parent_material = "loess (ne2)"))
  expect_identical(.sk_type(ok), "ČM")
  thin <- .sk_mk(list(designation = c("Amc", "Cc"), top_cm = c(0, 29), bottom_cm = c(29, 120),
                      clay_pct = c(24, 20), oc_pct = c(2, 0.3), bs_pct = 100, caco3_pct = c(1, 16),
                      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 6), munsell_chroma_moist = c(2, 3)),
                 site = list(parent_material = "loess (ne2)"))
  expect_false(identical(.sk_type(thin), "ČM"))
})

test_that("item 7: the Umbrizem needs an Au over 30 cm", {
  au <- function(b) .sk_mk(list(designation = c("Au", "Bv", "C"), top_cm = c(0, b, 75),
                                bottom_cm = c(b, 75, 110), clay_pct = c(16, 18, 14),
                                oc_pct = c(4, 0.8, 0.3), bs_pct = c(20, 30, 35),
                                coarse_fragments_pct = c(10, 20, 40),
                                structure_type = c("granular", "subangular blocky", "massive"),
                                munsell_hue_moist = "10YR", munsell_value_moist = c(2, 5, 6),
                                munsell_chroma_moist = c(2, 6, 3)),
                           site = list(parent_material = "gneiss (m)"))
  expect_identical(.sk_type(au(31)), "UZ")
  expect_identical(.sk_type(au(30)), "KM")
})

test_that("item 15: the Gr of the Glej starts within 50 cm", {
  gl <- function(t) .sk_edit("glej", top_cm = c(0, 20, t), bottom_cm = c(20, t, 110))
  expect_identical(.sk_type(gl(50)), "GL")
  expect_false(identical(.sk_type(gl(51)), "GL"))
})

test_that("item 12: the Organozem has peat over 30 cm", {
  om <- function(b) .sk_mk(list(designation = c("Otf", "Gr"), top_cm = c(0, b), bottom_cm = c(b, 120),
                                loi_pct = c(85, NA), oc_pct = c(45, 1.2), clay_pct = c(NA, 30),
                                munsell_hue_moist = c("7.5YR", "5GY"), munsell_value_moist = c(2.5, 5),
                                munsell_chroma_moist = c(2, 1)))
  expect_identical(.sk_type(om(31)), "OM")
  expect_false(identical(.sk_type(om(30)), "OM"))
})

test_that("item 10: the Kultizem is cultivated deeper than 35 cm", {
  kt <- function(d) .sk_edit("kultizem", designation = c("Ak", "Cc"), top_cm = c(0, d), bottom_cm = c(d, 110),
                             site = list(mechanical_mixing_depth_cm = d))
  expect_identical(.sk_type(kt(36)), "KT")
  expect_false(identical(.sk_type(kt(35)), "KT"))
})

test_that("item 9: the Antrozem has 35 cm of transported material", {
  an <- function(b) .sk_edit("antrozem", top_cm = c(0, 15, b), bottom_cm = c(15, b, 110))
  expect_identical(.sk_type(an(35)), "AN")
  expect_false(identical(.sk_type(an(34)), "AN"))
  # transported material not recorded is absent
  none <- .sk_edit("antrozem", anthropic_material = NA_character_)
  expect_false(identical(.sk_type(none), "AN"))
  expect_false("types:AN" %in% .sk_res(none)$provisional_because)
})

test_that("item 26: the Ranker has over 50 % coarse fragments under the A", {
  rn <- function(cf) .sk_edit("ranker", coarse_fragments_pct = c(35, cf, NA))
  expect_identical(.sk_type(rn(51)), "RN")
  expect_false(identical(.sk_type(rn(50)), "RN"))
})

test_that("the Litozem has hard rock within 10 cm", {
  li <- function(b) .sk_edit("litozem", top_cm = c(0, b), bottom_cm = c(b, 30))
  expect_identical(.sk_type(li(10)), "LI")
  # an A directly on silicate rock deeper than 10 cm is a Ranker
  expect_identical(.sk_type(li(11)), "RN")
})

test_that("item 11: the Smonica has over 30 % clay to 60 cm", {
  sa <- function(cl) .sk_edit("smonica", clay_pct = c(cl, cl, 50))
  expect_identical(.sk_type(sa(31)), "SA")
  expect_false(identical(.sk_type(sa(30)), "SA"))
  # cracks and slickensides recorded together decide
  nocr <- .sk_edit("smonica", cracks_width_cm = c(0.5, 0.5, NA))
  expect_false(identical(.sk_type(nocr), "SA"))
})

test_that("item 22: the S of the Slanisko has EC over 15", {
  sk <- function(ec) .sk_edit("slanisko", ec_dS_m = c(12, ec, 9))
  expect_identical(.sk_type(sk(16)), "SK")
  expect_false(identical(.sk_type(sk(15)), "SK"))
})

test_that("item 22: salts and sodium not suggested are absent, not undecided", {
  r <- .sk_res(make_sk_mksp_example("hnedozem"))
  expect_identical(.sk_code(r), "HM")
  expect_false(any(c("types:SK", "types:SC") %in% r$provisional_because))
  expect_true(any(grepl("item 22 \\(b\\)", r$warnings)))
})

test_that("item 22: the 'under' limits of the Bt fail only when measured", {
  # exchangeable Na and oxalate Fe not recorded: the Bt stands
  expect_identical(.sk_type(make_sk_mksp_example("hnedozem")), "HM")
  # measured above the limit: no Bt
  na5 <- .sk_edit("hnedozem", esp_pct = c(2, 6, 2))
  expect_false(identical(.sk_type(na5), "HM"))
  na4 <- .sk_edit("hnedozem", esp_pct = c(2, 4, 2))
  expect_identical(.sk_type(na4), "HM")
})

test_that("item 21: clay films decide, else the Bt letter", {
  # films recorded as none: no Bt
  nof <- .sk_edit("hnedozem", clay_films_amount = c("none", "none", "none"))
  expect_false(identical(.sk_type(nof), "HM"))
  # films not recorded: the Bt letter decides
  nr <- .sk_edit("hnedozem", clay_films_amount = NA_character_)
  expect_identical(.sk_type(nr), "HM")
})

test_that("item 27: a Fluvizem with no origin recorded is undecided", {
  p <- .sk_edit("fluvizem", site = list(parent_material = NA_character_, landform = NA_character_))
  r <- .sk_res(p)
  expect_true("types:FM" %in% r$provisional_because || is.na(.sk_code(r)))
})

test_that("item 8: the Hortizem is absent when nothing suggests a hortic use", {
  r <- .sk_res(make_sk_mksp_example("kambizem"))
  expect_false("types:HZ" %in% r$provisional_because)
  expect_true(any(grepl("item 8: no sign of hortic use", r$warnings)))
})

test_that("item 30: the MKSP notation is declared or recognised, never by country", {
  nt <- soilKey:::.mksp_notation
  p <- function(des, ds = NULL) .sk_mk(list(designation = des, top_cm = seq_along(des) * 10 - 10,
                                            bottom_cm = seq_along(des) * 10), ds = ds)
  expect_true(nt(p(c("Ao", "Bv", "C"), "slovak"))$mksp)
  expect_true(nt(p(c("Ao", "Bv", "C"), "sk_mksp"))$mksp)
  expect_false(isTRUE(nt(p(c("Ao", "Bv", "C")))$mksp))           # shared signs only
  expect_true(nt(p(c("Akp", "Bvu", "C")))$mksp)                   # MKSP-only signs
  expect_true(nt(p(c("Amč", "Gro", "Gr")))$mksp)
  expect_true(is.na(nt(p(c("Akp", "Bw", "C")))$mksp))             # mixed
  expect_false(nt(p(c("Akp", "Bvu", "C"), "fao"))$mksp)           # declared otherwise
  # the shared reader of declarations knows the MKSP values
  expect_true(soilKey:::.mksp_key_is_mksp(soilKey:::.notation_key("MKSP 2014")))
})

test_that("the key runs on a profile with no designations and no depths", {
  p <- make_sk_mksp_example("luvizem")
  h <- data.table::copy(p$horizons)
  h$designation <- NA_character_
  s <- p$site; s$designation_system <- NULL
  expect_identical(.sk_type(PedonRecord$new(site = s, horizons = h)), "LM")
  h2 <- data.table::copy(p$horizons); h2$top_cm <- NA_real_; h2$bottom_cm <- NA_real_
  r <- .sk_res(PedonRecord$new(site = p$site, horizons = h2))
  expect_s3_class(r, "ClassificationResult")
  expect_true(is.na(r$evidence_grade) || r$evidence_grade %in% c("C", "D"))
})
