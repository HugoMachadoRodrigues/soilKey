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
  # v0.9.521 (Hugo, 2026-12-16, audit C2): with no depths the Luvizem is
  # undecided (before, a Regozem with nothing undecided)
  expect_true("types:LM" %in% r$provisional_because)
})


# ---- v0.9.521 (Hugo, 2026-12-16): audit decisions D1-D7 and audit fixes ----

.sk_und <- function(r, code) is.na(.sk_code(r)) || code %in% sub("^types:", "", r$provisional_because)
.sk_gneiss <- function(...) .sk_mk(..., site = list(parent_material = "gneiss (m)"))

test_that("D1 (a): a calcareous C of unknown consolidation does not make a Pararendzina", {
  # no parent material: the C (16 % CaCO3) may be loess or marl
  p <- .sk_edit("cernozem", site = list(parent_material = NULL))
  r <- .sk_res(p)
  expect_false(identical(.sk_code(r), "PR"))
  expect_true(.sk_und(r, "ČM"))
  p2 <- .sk_edit("regozem", caco3_pct = c(0, 5), site = list(parent_material = NULL))
  expect_false(identical(.sk_type(p2), "PR"))
  # consolidation known (a C with 50 % or more coarse fragments): the
  # carbonate gives the class
  r3 <- .sk_res(.sk_edit("rendzina", site = list(parent_material = NULL)))
  expect_identical(.sk_code(r3), "RA")
})

test_that("D2 (a)+(b): P recorded alone does not trigger the Hortizem; the hortic test is complete", {
  cz <- .sk_edit("cernozem", p_mehlich3_mg_kg = c(120, 60, 20))
  expect_identical(.sk_type(cz), "ČM")
  hm <- .sk_edit("hnedozem", p_mehlich3_mg_kg = c(150, 30, 10))
  expect_identical(.sk_type(hm), "HM")
  # a garden soil without the Ako: the WRB 2022 hortic criteria in full
  g <- function(worm) .sk_mk(list(designation = c("Ap", "C"), top_cm = c(0, 40), bottom_cm = c(40, 100),
                                  clay_pct = c(20, 18), oc_pct = c(3, 0.3), bs_pct = c(90, 90),
                                  p_mehlich3_mg_kg = c(300, 30), worm_holes_pct = c(worm, NA),
                                  munsell_hue_moist = "10YR", munsell_value_moist = c(2.5, 5),
                                  munsell_chroma_moist = c(2, 3)),
                             site = list(parent_material = "loess (ne2)", land_use = "garden"))
  expect_identical(.sk_type(g(30)), "HZ")
  r <- .sk_res(g(NA))
  expect_true(.sk_und(r, "HZ"))
  expect_false(identical(.sk_type(g(10)), "HZ"))
})

test_that("D3 (b): free Fe alone does not make a Bs against a Bv letter", {
  km <- .sk_edit("kambizem", fe_dcb_pct = c(1.0, 1.5, 1.0))
  expect_identical(.sk_type(km), "KM")
  # Al measured but only 'no coatings' as a sign of (d): not against the Bv letter
  km2 <- .sk_edit("kambizem", fe_dcb_pct = c(1.2, 1.6, 1.1), al_dcb_pct = c(0.2, 0.4, 0.2),
                  bs_pct = c(80, 85, 90), ph_h2o = c(6, 6.2, 6.5), clay_films_amount = "none")
  expect_identical(.sk_type(km2), "KM")
  # Al measured and pH under 5: the Fe decides
  pz <- .sk_edit("kambizem", fe_dcb_pct = c(1.0, 1.5, 1.0), al_dcb_pct = c(0.2, 0.5, 0.2),
                 ph_h2o = c(4.2, 4.5, 4.8))
  expect_identical(.sk_type(pz), "PZ")
})

test_that("D4 (a): an A over a decarbonated Bv on carbonate rock is a Kambizem", {
  kv <- function(a_des, bs) .sk_mk(list(designation = c(a_des, "Bv", "Cc", "R"), top_cm = c(0, 20, 45, 60),
                                       bottom_cm = c(20, 45, 60, 80), clay_pct = c(30, 32, 25, NA),
                                       oc_pct = c(5, 1, 0.5, NA), bs_pct = c(bs, 90, 100, NA),
                                       caco3_pct = c(0, 0, 70, NA), coarse_fragments_pct = c(10, 20, 70, NA),
                                       structure_type = c("granular", "subangular blocky", "massive", NA),
                                       munsell_hue_moist = c("10YR", "7.5YR", "10YR", NA),
                                       munsell_value_moist = c(2.5, 4, 6, NA), munsell_chroma_moist = c(2, 6, 3, NA)),
                                  site = list(parent_material = "limestone (sv)"))
  expect_identical(.sk_type(kv("Am", 100)), "KM")
  expect_identical(.sk_type(kv("Au", 40)), "KM")
  # without the Bv the Rendzina stands
  expect_identical(.sk_type(make_sk_mksp_example("rendzina")), "RA")
})

test_that("D5 (a): coarse fragments not recorded under the A leave the Ranker undecided", {
  r <- .sk_res(.sk_edit("ranker", coarse_fragments_pct = NA_real_))
  expect_true("types:RN" %in% r$provisional_because)
  # an A directly on hard silicate rock is still a Ranker
  li <- .sk_edit("litozem", top_cm = c(0, 15), bottom_cm = c(15, 30))
  expect_identical(.sk_type(li), "RN")
})

test_that("D6 (a): the Gro needs a grey matrix and oxidation features, not a gley hue", {
  ca <- function(hue, redox) .sk_mk(list(designation = c("Amč", "Gro", "Gr"), top_cm = c(0, 40, 90),
                                          bottom_cm = c(40, 90, 130), clay_pct = 28, oc_pct = c(2.5, 0.5, 0.3),
                                          bs_pct = 100, fe_mn_nodules_pct = c(3, 0, 0),
                                          redoximorphic_features_pct = c(0, redox, NA),
                                          munsell_hue_moist = c("10YR", hue, "10YR"),
                                          munsell_value_moist = c(2, 5, 5), munsell_chroma_moist = c(1, 1, 4)),
                                     site = list(parent_material = "fluvial clay (nf)"))
  expect_identical(.sk_type(ca("10YR", 30)), "ČA")
  # rust not recorded: no Gro (a field observation not recorded is absent)
  nod <- .sk_mk(list(designation = NA_character_, top_cm = c(0, 40, 90), bottom_cm = c(40, 90, 130),
                     clay_pct = 28, oc_pct = c(2.5, 0.5, 0.3), bs_pct = 100, fe_mn_nodules_pct = c(3, 0, 0),
                     reduced_matrix_pct = c(0, 40, 0),
                     munsell_hue_moist = c("10YR", "2.5Y", "10YR"), munsell_value_moist = c(2, 5, 5),
                     munsell_chroma_moist = c(1, 4, 4)),
                site = list(parent_material = "fluvial clay (nf)"), ds = NULL)
  expect_false(identical(.sk_type(nod), "ČA"))
})

test_that("D7 (a): a row with no top depth is not moved to the bottom (Slovak key)", {
  p <- .sk_edit("ciernica", top_cm = c(NA, 40, 80))
  r <- .sk_res(p)
  expect_false(identical(.sk_code(r), "GL"))
  expect_true(identical(.sk_code(r), "ČA") || .sk_und(r, "ČA"))
  p2 <- .sk_edit("luvizem", top_cm = c(0, NA, 40, 90))
  expect_false(identical(.sk_type(p2), "HM"))
})

test_that("D7 (a): a row with no top depth is not moved to the bottom (Czech key)", {
  p <- make_cz_tksp_example("luvizem")
  h <- data.table::copy(p$horizons); h$top_cm[1L] <- NA
  r <- classify_cz_tksp(PedonRecord$new(site = p$site, horizons = h), on_missing = "silent")
  expect_identical(r$name, "Luvizem")
  p <- make_cz_tksp_example("stagnoglej")
  h <- data.table::copy(p$horizons); h$top_cm[1L] <- NA
  r <- classify_cz_tksp(PedonRecord$new(site = p$site, horizons = h), on_missing = "silent")
  expect_identical(r$name, "Stagnoglej")
  # every Czech example keys as before
  for (t in eval(formals(make_cz_tksp_example)$type)) {
    r <- classify_cz_tksp(make_cz_tksp_example(t), on_missing = "silent")
    expect_false(is.na(r$name), info = t)
    expect_identical(r$levels$level[nrow(r$levels)], "types", info = t)
  }
})

test_that("audit B2: a top row with no OC and no designation does not move the zero", {
  p <- .sk_mk(list(top_cm = c(0, 25, 55), bottom_cm = c(25, 55, 120), clay_pct = c(25, 26, 28),
                   oc_pct = c(NA, 0.5, 0.3), bs_pct = 80,
                   munsell_hue_moist = c("10YR", "10YR", "5GY"), munsell_value_moist = c(4, 5, 5),
                   munsell_chroma_moist = c(3, 4, 1)),
              site = list(parent_material = "fluvial loam (nf)"), ds = NULL)
  expect_false(identical(.sk_type(p), "GL"))
})

test_that("audit C1: English words in parent_material are not substrate codes", {
  expect_identical(.sk_type(.sk_edit("rendzina", site = list(parent_material = "limestone at 40 cm"))), "RA")
  expect_identical(.sk_type(.sk_edit("kambizem", site = list(parent_material = "gneiss at 1 m"))), "KM")
  expect_identical(.sk_type(.sk_edit("ranker", site = list(parent_material = "granite, no saprolite"))), "RN")
  # codes still read in parentheses or as the whole value
  expect_identical(.sk_type(.sk_edit("fluvizem", site = list(parent_material = "nf", landform = NULL))), "FM")
})

test_that("audit C2: a depth not recorded leaves the type undecided, not decided otherwise", {
  lv <- .sk_res(.sk_edit("luvizem", bottom_cm = c(25, 40, NA, 130)))
  expect_true(.sk_und(lv, "LM"))
  hm <- .sk_res(.sk_edit("hnedozem", bottom_cm = c(25, NA, 120)))
  expect_true(.sk_und(hm, "HM"))
  kt <- .sk_res(.sk_edit("kultizem", bottom_cm = c(NA, 110), site = list(mechanical_mixing_depth_cm = NULL)))
  expect_true(.sk_und(kt, "KT"))
  gl <- .sk_res(.sk_mk(list(designation = c("Ao", "Gr"), top_cm = c(0, NA), bottom_cm = c(20, NA),
                            clay_pct = 30, oc_pct = c(2, 0.3), bs_pct = 80, reduced_matrix_pct = c(0, 95),
                            munsell_hue_moist = c("10YR", "5GY"), munsell_value_moist = c(4, 5),
                            munsell_chroma_moist = c(2, 1)),
                       site = list(parent_material = "fluvial clay (nf)")))
  expect_false(identical(.sk_code(gl), "FM"))
  expect_true(.sk_und(gl, "GL"))
})

test_that("audit A5: litter (Oo) and sod (Om) are not peat", {
  li <- .sk_mk(list(designation = c("Oo", "R"), top_cm = c(0, 12), bottom_cm = c(12, 40), oc_pct = c(40, NA)),
               site = list(parent_material = "granite (i)"))
  expect_identical(.sk_type(li), "LI")
  li2 <- .sk_mk(list(designation = c("Oof", "Ooh", "R"), top_cm = c(0, 6, 14), bottom_cm = c(6, 14, 40),
                     oc_pct = c(45, 35, NA)), site = list(parent_material = "granite (i)"))
  expect_identical(.sk_type(li2), "LI")
  # the peat itself still makes an Organozem
  expect_identical(.sk_type(make_sk_mksp_example("organozem")), "OM")
})

test_that("audit A6: the Organozem kultizemna (an Akp over the peat) is reachable", {
  p <- .sk_mk(list(designation = c("Akp", "Oh", "Gro", "Gr"), top_cm = c(0, 25, 100, 120),
                   bottom_cm = c(25, 100, 120, 150), oc_pct = c(6, 20, 0.5, 0.3), loi_pct = c(12, 40, NA, NA),
                   reduced_matrix_pct = c(NA, NA, 50, 95), redoximorphic_features_pct = c(NA, NA, 30, 5),
                   munsell_hue_moist = c("10YR", "10YR", "2.5Y", "5GY"), munsell_value_moist = c(3, 2, 5, 5),
                   munsell_chroma_moist = c(2, 1, 2, 1)))
  expect_identical(.sk_type(p), "OM")
})

test_that("audit A8: a bare 'B' with sodium is not a letter against the Bn", {
  p <- .sk_edit("slanec", designation = c("Aoe", "B", "C"),
                soluble_salts_sodium_pct = NA_real_, soluble_salts_chloride_pct = NA_real_)
  r <- .sk_res(p)
  expect_false(identical(.sk_code(r), "KM"))
  expect_true(.sk_und(r, "SC"))
})

test_that("audit A9: a grey Bg recorded as marbled is not a Gr", {
  p <- .sk_edit("pseudoglej", munsell_hue_moist = c("10YR", "10YR", "2.5Y", "10YR"),
                munsell_value_moist = c(4, 6, 6, 5), munsell_chroma_moist = c(2, 2, 1, 4),
                redoximorphic_features_pct = c(2, 15, NA, 20))
  expect_identical(.sk_type(p), "PG")
})

test_that("audit B4: a Gro is not read as a Gr in the FAO reading", {
  p <- .sk_mk(list(designation = c("Ao", "Gro", "Gr"), top_cm = c(0, 25, 70), bottom_cm = c(25, 70, 120),
                   clay_pct = 28, oc_pct = c(2, 0.5, 0.3), bs_pct = 80),
              site = list(parent_material = "fluvial clay (nf)"), ds = NULL)
  expect_false(identical(.sk_type(p), "GL"))
  expect_true(soilKey:::.mksp_notation(p)$mksp)
})

test_that("audit B5: an O made mineral by its data does not remove the A below", {
  p <- .sk_mk(list(designation = c("Oo", "Au", "Bv", "C"), top_cm = c(0, 4, 45, 80),
                   bottom_cm = c(4, 45, 80, 110), oc_pct = c(12, 5, 0.8, 0.3), bs_pct = c(NA, 20, 30, 35),
                   clay_pct = c(NA, 16, 18, 14), coarse_fragments_pct = c(NA, 10, 20, 40),
                   structure_type = c(NA, "granular", "subangular blocky", "massive"),
                   munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 5, 6),
                   munsell_chroma_moist = c(1, 2, 6, 3)),
              site = list(parent_material = "granite (i)"))
  expect_identical(.sk_type(p), "UZ")
})

test_that("audit B6: a gley row is not the C of the Bv comparison", {
  p <- .sk_mk(list(top_cm = c(0, 25, 55), bottom_cm = c(25, 55, 120), clay_pct = c(25, 26, 28),
                   oc_pct = c(1.2, 0.5, 0.3), bs_pct = 80,
                   munsell_hue_moist = c("10YR", "10YR", "5GY"), munsell_value_moist = c(4, 5, 5),
                   munsell_chroma_moist = c(3, 4, 1)),
              site = list(parent_material = "fluvial loam (nf)"), ds = NULL)
  expect_false(identical(.sk_type(p), "KM"))
})

test_that("audit B8: slien, 'sedimentary' and 'sandy' are read right", {
  am <- function(pm) .sk_mk(list(designation = c("Am", "R"), top_cm = c(0, 25), bottom_cm = c(25, 40),
                                 oc_pct = c(4, NA), bs_pct = c(100, NA), clay_pct = c(30, NA),
                                 munsell_hue_moist = c("10YR", NA), munsell_value_moist = c(2, NA),
                                 munsell_chroma_moist = c(2, NA)),
                            site = list(parent_material = pm))
  expect_identical(.sk_type(am("sliň")), "PR")
  expect_identical(.sk_type(am("sedimentary rock (limestone)")), "RA")
  expect_identical(.sk_type(am("sandy marl")), "PR")
  expect_identical(soilKey:::.mksp_rock_class(soilKey:::.mksp_rows(
    .sk_edit("regozem", site = list(parent_material = "loess over sandstone"))))$class, "unconsolidated")
})

test_that("audit C4: a declared notation of the FAO family has its letters read", {
  for (ds in c("NASIS", "Soil Taxonomy", "SSM", "guidelines", "santos", "cssc", "irish")) {
    p <- .sk_edit("hnedozem", clay_films_amount = NA_character_, site = list(designation_system = ds))
    p$horizons$designation <- c("A", "Bt", "Ck")
    expect_identical(.sk_type(p), "HM", info = ds)
  }
})

test_that("audit C5: an unknown first designation does not remove the A", {
  p <- .sk_mk(list(designation = c("L", "Ah", "Ck", "R"), top_cm = c(0, 3, 25, 40), bottom_cm = c(3, 25, 40, 60),
                   oc_pct = c(NA, 5, 1, NA), bs_pct = c(NA, 100, 100, NA), caco3_pct = c(NA, 5, 80, NA),
                   coarse_fragments_pct = c(NA, 10, 70, NA), clay_pct = c(NA, 30, 25, NA),
                   munsell_hue_moist = c(NA, "10YR", "10YR", NA), munsell_value_moist = c(NA, 2, 5, NA),
                   munsell_chroma_moist = c(NA, 2, 3, NA)),
              site = list(parent_material = "limestone"), ds = NULL)
  expect_identical(.sk_type(p), "RA")
})

test_that("audit C6: no max() warning replayed for bottoms not recorded", {
  p <- .sk_mk(list(designation = c("Amn1", "Amn2"), top_cm = c(0, 30), bottom_cm = c(NA, NA),
                   clay_pct = 50, oc_pct = c(2, 1.3), bs_pct = 100,
                   munsell_hue_moist = "10YR", munsell_value_moist = 2, munsell_chroma_moist = 1))
  w <- character(0)
  withCallingHandlers(.sk_res(p), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") })
  expect_false(any(grepl("no non-missing arguments to max", w)))
})

test_that("audit C7: separate Bv rows are not added up to the 15 cm", {
  p <- .sk_mk(list(designation = c("Ao", "Bv", "C", "Bv2", "C2"), top_cm = c(0, 10, 18, 80, 88),
                   bottom_cm = c(10, 18, 80, 88, 120), clay_pct = c(15, 17, 14, 17, 14),
                   oc_pct = c(3, 0.8, 0.3, 0.5, 0.2), bs_pct = 40, coarse_fragments_pct = 10,
                   structure_type = c("granular", "subangular blocky", "massive", "subangular blocky", "massive"),
                   munsell_hue_moist = "10YR", munsell_value_moist = c(3, 5, 6, 5, 6),
                   munsell_chroma_moist = c(2, 6, 3, 6, 3)),
              site = list(parent_material = "gneiss (m)"))
  expect_false(identical(.sk_type(p), "KM"))
})

test_that("audit C8: a row designated S is not a Bv", {
  p <- .sk_edit("slanisko", ec_dS_m = c(12, 15, 9))
  expect_false(identical(.sk_type(p), "KM"))
})

test_that("audit C9: notes of criteria that fail are not reported", {
  r <- .sk_res(make_sk_mksp_example("kambizem"))
  expect_false(any(grepl("darker than the C", r$warnings)))
  expect_false(any(grepl("oxidation features in the Am not recorded", r$warnings)))
  # with an Am they are
  r2 <- .sk_res(make_sk_mksp_example("rendzina"))
  expect_true(any(grepl("darker than the C", r2$warnings)))
})

test_that("audits C10, C11, A10, A11: readings and fluvial words", {
  rd <- yaml::read_yaml(system.file("rules", "sk_mksp", "readings.yaml", package = "soilKey"))$readings
  ho <- Filter(function(e) identical(e$topic, "Key, soilKey's reading: Hortizem sign"), rd)[[1L]]
  expect_false(grepl("or cultivation", ho$reading))
  expect_identical(.sk_type(.sk_edit("regozem", site = list(parent_material = "glaciofluvial sand"))), "RM")
  expect_identical(.sk_type(.sk_edit("regozem", site = list(parent_material = "river terrace sands (nt)"))), "RM")
  expect_true(grepl("raised-bog", make_sk_mksp_example("organozem")$site$parent_material))
})

test_that("audit B9: an Am with OC of 15-17.4 % stays mineral", {
  p <- .sk_mk(list(designation = c("Am", "Am", "Cc"), top_cm = c(0, 15, 40), bottom_cm = c(15, 40, 120),
                   oc_pct = c(16, 3, 0.3), bs_pct = 100, clay_pct = 25, caco3_pct = c(0, 1, 15),
                   munsell_hue_moist = "10YR", munsell_value_moist = c(2, 2, 6), munsell_chroma_moist = c(1, 2, 3)),
              site = list(parent_material = "loess (ne2)"))
  expect_identical(.sk_type(p), "ČM")
})

test_that("audit B10: Oh and Ot are no MKSP-only signs; Omf is Irish", {
  nt <- soilKey:::.mksp_notation
  p <- function(des) .sk_mk(list(designation = des, top_cm = seq_along(des) * 10 - 10,
                                 bottom_cm = seq_along(des) * 10), ds = NULL)
  expect_false(isTRUE(nt(p(c("Ol", "Of", "Oh", "E", "Bs", "C")))$mksp))
  expect_false(isTRUE(nt(p(c("Omf", "Bw", "C")))$mksp))
  expect_true(nt(p(c("Oo", "Bv", "C")))$mksp)
})

test_that("audit B11: El chroma, Bv structure grade, the FAO Eg", {
  # an El as saturated as the A is not an El
  p <- .sk_edit("luvizem", munsell_chroma_moist = c(3, 3, 4, 4))
  expect_false(identical(.sk_type(p), "LM"))
  # a strong blocky B over a weak blocky C is a Bv by its structure grade
  bv <- .sk_mk(list(top_cm = c(0, 10, 40), bottom_cm = c(10, 40, 100), clay_pct = 15, oc_pct = c(4, 0.6, 0.2),
                    bs_pct = 40, coarse_fragments_pct = 10, structure_type = c("granular", "blocky", "blocky"),
                    structure_grade = c("moderate", "strong", "weak"),
                    munsell_hue_moist = "10YR", munsell_value_moist = c(3, 5, 5), munsell_chroma_moist = c(2, 4, 4)),
               site = list(parent_material = "gneiss (m)"), ds = NULL)
  expect_identical(.sk_type(bv), "KM")
  eg <- .sk_mk(list(designation = c("Ah", "Eg", "Bw", "C"), top_cm = c(0, 10, 40, 80), bottom_cm = c(10, 40, 80, 120),
                    clay_pct = 20, oc_pct = c(2, 0.4, 0.3, 0.2), bs_pct = 60,
                    munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6, 5, 6), munsell_chroma_moist = c(2, 2, 6, 3)),
               site = list(parent_material = "loess loam"), ds = "fao")
  expect_false(identical(.sk_type(eg), "PG"))
})

test_that("thresholds: Bn ESP 15 and pH 8.4; Bt ratio 1.2 and 15 cm; Bv 15 cm; CaCO3 75 %; Am 10 cm", {
  sc <- function(esp, ph) .sk_edit("slanec", esp_pct = c(8, esp, 10), ph_h2o = c(7.6, ph, 8.0))
  expect_identical(.sk_type(sc(15.1, 9.1)), "SC")
  expect_false(identical(.sk_type(sc(15, 9.1)), "SC"))
  expect_identical(.sk_type(sc(28, 8.41)), "SC")
  expect_false(identical(.sk_type(sc(28, 8.4)), "SC"))
  hm <- function(cbt) .sk_edit("hnedozem", clay_pct = c(20, cbt, 20))
  expect_identical(.sk_type(hm(24.2)), "HM")
  expect_false(identical(.sk_type(hm(24)), "HM"))
  bt <- function(b) .sk_edit("hnedozem", top_cm = c(0, 25, b), bottom_cm = c(25, b, 120))
  expect_identical(.sk_type(bt(41)), "HM")
  expect_false(identical(.sk_type(bt(40)), "HM"))
  bv <- function(b) .sk_edit("kambizem", top_cm = c(0, 8, b), bottom_cm = c(8, b, 100))
  expect_identical(.sk_type(bv(24)), "KM")
  expect_false(identical(.sk_type(bv(23)), "KM"))
  ra <- function(cc) .sk_edit("rendzina", caco3_pct = c(10, cc, NA), site = list(parent_material = NULL))
  expect_identical(.sk_type(ra(75)), "RA")
  expect_identical(.sk_type(ra(74.9)), "PR")
  am <- function(b) .sk_mk(list(designation = c("Am", "R"), top_cm = c(0, b), bottom_cm = c(b, 40),
                                oc_pct = c(4, NA), bs_pct = c(100, NA), clay_pct = c(30, NA),
                                munsell_hue_moist = c("10YR", NA), munsell_value_moist = c(2, NA),
                                munsell_chroma_moist = c(2, NA)),
                           site = list(parent_material = "limestone (sv)"))
  expect_identical(.sk_type(am(11)), "RA")
  expect_false(identical(.sk_type(am(10)), "RA"))
})

test_that("A5 follow-up: Oe/Oa are peat in Soil Taxonomy notation, litter in FAO, undecided when undeclared", {
  p <- make_sk_mksp_example("organozem")
  p$horizons$designation <- c("Oe", "Oa", "Cg")
  q <- p; q$site$designation_system <- "usda"
  expect_identical(classify_sk_mksp(q)$name, "Organozem")
  q <- p; q$site$designation_system <- "fao"
  expect_false(identical(classify_sk_mksp(q)$name, "Organozem"))
  q <- p; q$site$designation_system <- NULL
  r <- classify_sk_mksp(q)
  expect_true(length(r$ambiguities) > 0)
})

test_that("D7 follow-up: Czech Antropozem with no top depth is undecided, not absent", {
  p <- make_cz_tksp_example("antropozem")
  p$horizons$top_cm[1] <- NA
  r <- classify_cz_tksp(p)
  expect_true(any(vapply(r$ambiguities, function(a) identical(a$rsg_code, "ANT"), NA)))
})
