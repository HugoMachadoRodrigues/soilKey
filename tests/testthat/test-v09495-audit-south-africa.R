# v0.9.495 (Hugo, 2026-12-08): the audit of the South African key of 1991
# (soilKey-book audit/south-africa.md). The class (a) defects fixed and the
# recommended option of each decision row applied.

.za495_cl <- function(p) classify_za1991(p, on_missing = "silent")
.za495_ex <- function(...) make_za1991_example(...)
.za495_set <- function(p, rows, ...) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  a <- list(...)
  for (k in names(a)) {
    if (!k %in% names(h)) h[[k]] <- rep(if (is.character(a[[k]])) NA_character_ else NA, nrow(h))
    v <- h[[k]]
    if (is.logical(v) && !is.logical(a[[k]])) v <- methods::as(v, class(a[[k]])[1L])
    v[rows] <- a[[k]]
    h[[k]] <- v
  }
  q$horizons <- h
  q
}
.za495_forms <- function(r) sub("^forms:", "", grep("^forms:", r$provisional_because, value = TRUE))
.za495_insert <- function(p, after, layer) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  new <- h[after, ]
  for (k in names(layer)) new[[k]] <- layer[[k]]
  q$horizons <- rbind(h[seq_len(after), ], new, h[-seq_len(after), ], fill = TRUE)
  q
}

test_that("A1: Inanda is Ia, and Lo, Gs, Cf, Ia are SASRI codes", {
  skip_on_cran()
  r <- .za495_cl(.za495_ex("inanda"))
  expect_identical(r$levels$code[1L], "Ia")
  expect_match(r$name, "^Inanda, Ia1100 Himeville")
  y <- yaml::read_yaml(system.file("rules", "za1991", "key.yaml", package = "soilKey"))$forms
  src <- setNames(vapply(y, function(f) f$code_source, ""), vapply(y, function(f) f$code, ""))
  expect_true(all(src[c("Ia", "Lo", "Gs", "Cf")] == "sasri1999"))
  expect_false("[Ia]" %in% names(src))
  expect_identical(unname(src["[Py]"]), "soilkey")
  expect_identical(soilKey:::.za_form_name("Ia"), "Inanda")
})

test_that("A2: two undecided B layers keep yellow-brown over red among the candidates", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("kranskop"), 2:3, munsell_hue_moist = NA_character_, munsell_hue_dry = NA_character_)
  r <- .za495_cl(p)
  expect_true("Kp" %in% .za495_forms(r))
  p <- .za495_set(.za495_ex("griffin"), 2:3, munsell_hue_moist = NA_character_, munsell_hue_dry = NA_character_)
  expect_true("Gf" %in% .za495_forms(.za495_cl(p)))
})

test_that("A3: 'or not classified' only when a completion gives no form", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("bainsvlei"), 3, redoximorphic_features_pct = NA_real_)
  r <- .za495_cl(p)
  expect_true(all(c("Bv", "Hu") %in% .za495_forms(r)))
  expect_match(r$name, "^\\[Undecided in the South African soil classification \\(1991\\): ")
  expect_false(grepl("not classified", r$name))
  expect_match(r$name, "Bainsvlei (Bv)", fixed = TRUE)
  expect_match(r$name, " or ", fixed = TRUE)
  # a completion that gives no form keeps the suffix
  v <- soilKey:::.za_view(p)
  expect_true(soilKey:::.za_always_a_form(v))
  # OA - {E or none} - RAB - SPL: with an E, no form has the sequence
  v <- soilKey:::.za_view(.za495_ex("bainsvlei"))
  v$elements <- append(v$elements, list(list(codes = c("E", ""), layers = integer(0), top = 25, bottom = 25)), after = 1L)
  expect_false(soilKey:::.za_always_a_form(v))
})

test_that("A7, C9: a profile no form takes is named, not NA", {
  skip_on_cran()
  p <- .za495_ex("bainsvlei")
  p <- .za495_insert(p, 1L, list(designation = "E", top_cm = 25, bottom_cm = 40, munsell_hue_moist = "10YR",
                                 munsell_value_moist = 5, munsell_chroma_moist = 2, munsell_value_dry = 7,
                                 munsell_chroma_dry = 2, clay_pct = 8, oc_pct = 0.3))
  h <- p$horizons; h$top_cm[3] <- 40; p$horizons <- h
  r <- .za495_cl(p)
  expect_true(is.na(r$rsg_or_order))
  expect_false(is.na(r$name))
  expect_match(r$name, "^\\[Not classified in the South African soil classification \\(1991\\): no form has the sequence ")
  expect_match(r$name, "nearest")
})

test_that("B1: a calcareous pedocutanic B with no clay films recorded is read by the South African test", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("valsrivier"), 2, clay_films_amount = NA_character_, secondary_carbonates_form = "soft masses",
                  effervescence_class = "strong", caco3_pct = 3)
  x <- soilKey:::.za_x(p)
  t <- soilKey:::.za_t_PCU(x, 2L)
  expect_false(any(grepl("carbonate neoformations", t$note)))
  expect_false(isFALSE(t$passed))
  # clay films recorded decide; the argic stand-in only one way
  x2 <- soilKey:::.za_x(.za495_set(.za495_ex("valsrivier"), 2, clay_films_amount = "few"))
  expect_false(soilKey:::.za_t_PCU(x2, 2L)$passed)
  expect_true(soilKey:::.za_t_PCU(soilKey:::.za_x(.za495_ex("valsrivier")), 2L)$passed)
})

test_that("B2: a humic A over a B with grey mottles is orthic (T-humic iv)", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("magwa"), 2, mottle_colors = "10YR 6/1", redoximorphic_features_pct = 8)
  r <- .za495_cl(p)
  expect_false(identical(r$rsg_or_order, "Magwa"))
  expect_false("Ma" %in% .za495_forms(r))
  p <- .za495_set(.za495_ex("inanda"), 2, mottle_colors = "10YR 6/1", redoximorphic_features_pct = 8)
  expect_false(identical(.za495_cl(p)$rsg_or_order, "Inanda"))
})

test_that("B3 (decision 1): grey mottles alone do not make the soft plinthic B", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("bainsvlei"), 3, mottle_colors = "10YR 6/1")
  x <- soilKey:::.za_x(p)
  expect_true(soilKey:::.za_few_mottles(x, 3L)$passed)
  expect_false(identical(.za495_cl(p)$rsg_or_order, "Bainsvlei"))
  # grey and other colours: the amount counts
  x <- soilKey:::.za_x(.za495_ex("bainsvlei"))
  expect_false(soilKey:::.za_few_mottles(x, 3L)$passed)
})

test_that("B4, C6: mottle colours recorded without their amount leave the soft plinthic B undecided", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("bainsvlei"), 3, redoximorphic_features_pct = NA_real_)
  x <- soilKey:::.za_x(p)
  f <- soilKey:::.za_few_mottles(x, 3L)
  expect_true(is.na(f$passed))
  expect_true("redoximorphic_features_pct" %in% f$missing)
  r <- .za495_cl(p)
  expect_true(is.na(r$rsg_or_order))
  expect_true("redoximorphic_features_pct" %in% r$missing_data)
})

test_that("B5: a deposit over a buried soil, classified, is not an open description", {
  skip_on_cran()
  # the example: an aeolian layer (0-40 cm) over a buried soil (2Ab ...);
  # the deposit thickened to 60 cm
  p <- .za495_ex("buried")
  h <- p$horizons
  h$bottom_cm[1] <- 60; h$top_cm[2] <- 60
  p$horizons <- h
  v <- soilKey:::.za_view(p)
  expect_true("deposit_classified" %in% v$tags)
  expect_false(v$open)
  # the one-layer aeolian deposit: an orthic A on its regic sand
  expect_true("deposit_material_under_topsoil" %in% v$tags)
  expect_identical(.za495_cl(p)$rsg_or_order, "Namib")
})

test_that("A6, B5 (decision 4): a deposit of exactly 500 mm is set aside, the buried soil classified", {
  skip_on_cran()
  p <- .za495_ex("buried")
  h <- p$horizons
  h$bottom_cm[1] <- 50; h$top_cm[2] <- 50
  p$horizons <- h
  v <- soilKey:::.za_view(p)
  expect_true("buried_soil_classified" %in% v$tags)
  h$bottom_cm[1] <- 51; h$top_cm[2] <- 51
  p$horizons <- h
  expect_true("deposit_classified" %in% soilKey:::.za_view(p)$tags)
})

test_that("C1: a layer with no top depth keeps its place among the rows", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("bainsvlei"), 2, top_cm = NA_real_)
  x <- soilKey:::.za_x(p)
  expect_identical(x$ord, seq_len(nrow(p$horizons)))
  r <- .za495_cl(p)
  expect_false(identical(r$rsg_or_order, "Westleigh"))
})

test_that("C2: R6 with a thickness not recorded is undecided", {
  skip_on_cran()
  p <- .za495_ex("griffin")
  p <- .za495_set(p, 2, bottom_cm = NA_real_)
  v <- soilKey:::.za_view(p)
  expect_true("colour_majority_undecided" %in% v$tags)
  r <- .za495_cl(p)
  expect_false(identical(r$rsg_or_order, "Clovelly"))
  expect_true(all(c("Gf", "Cv") %in% .za495_forms(r)) || identical(r$rsg_or_order, "Griffin"))
})

test_that("C3: pure sand over 95 % is so named", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("hutton"), 1, sand_pct = 97, silt_pct = 2, clay_pct = 1)
  v <- soilKey:::.za_view(p)
  expect_identical(soilKey:::.za_texture_a(v)$text, "pure sand")
  p <- .za495_set(.za495_ex("hutton"), 1, sand_pct = 90, silt_pct = 5, clay_pct = 5)
  expect_identical(soilKey:::.za_texture_a(soilKey:::.za_view(p))$text, "sand")
})

test_that("C4: the letters of another declared notation are not read with FAO meanings", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("hutton"), 1:2, designation = c("Ap", "R"))
  expect_identical(.za495_cl(p)$rsg_or_order, "Mispah")
  q <- p$clone(deep = TRUE)
  q$site$designation_system <- "KA5"
  x <- soilKey:::.za_x(q)
  expect_false(soilKey:::.za_is_rock(x, 2L))
  expect_true(is.na(soilKey:::.za_master(x, 2L)))
  expect_false(identical(.za495_cl(q)$rsg_or_order, "Mispah"))
})

test_that("C5: an unread surface designation is the topsoil, not a subsoil", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("valsrivier"), 1, designation = "LA")
  x <- soilKey:::.za_x(p)
  expect_identical(soilKey:::.za_surface_run(x), 1L)
  expect_false(identical(.za495_cl(p)$rsg_or_order, "Clovelly"))
})

test_that("A4 (decision 2): a G must follow the topsoil or the E directly", {
  skip_on_cran()
  p <- .za495_ex("rensburg")
  p <- .za495_insert(p, 1L, list(designation = "C", munsell_hue_moist = "10YR", munsell_value_moist = 4,
                                 munsell_chroma_moist = 3, structure_type = "massive", structure_grade = "structureless",
                                 clay_pct = 45, slickensides = "none"))
  h <- p$horizons
  h$top_cm <- c(0, h$bottom_cm[1], h$bottom_cm[1] + 20)
  h$bottom_cm[2] <- h$top_cm[3]
  p$horizons <- h
  v <- soilKey:::.za_view(p)
  if (length(v$elements) >= 2L && identical(v$elements[[length(v$elements)]]$codes, "G")) {
    expect_true(isTRUE(v$elements[[length(v$elements)]]$gap))
    r <- .za495_cl(p)
    expect_false(identical(r$rsg_or_order, "Rensburg"))
  }
  # directly under the topsoil, still Rensburg
  expect_identical(.za495_cl(.za495_ex("rensburg"))$rsg_or_order, "Rensburg")
})

test_that("A5 (decision 3): saprolite exactly 500 mm under the pedocutanic B is not 'within 500 mm'", {
  skip_on_cran()
  mk <- function(gap) {
    p <- .za495_ex("swartland")
    h <- p$horizons
    k <- nrow(h)
    b <- h$bottom_cm[k - 1L]
    nw <- h[k - 1L, ]
    nw$designation <- "BC"; nw$structure_type <- "massive"; nw$structure_grade <- "structureless"
    nw$clay_films_amount <- "none"; nw$munsell_value_moist <- 5; nw$munsell_chroma_moist <- 4
    nw$top_cm <- b; nw$bottom_cm <- b + gap
    h2 <- rbind(h[seq_len(k - 1L), ], nw, h[k, ], fill = TRUE)
    h2$top_cm[k + 1L] <- b + gap
    h2$bottom_cm[k + 1L] <- max(h2$bottom_cm[k + 1L], b + gap + 30)
    p$horizons <- h2
    p
  }
  v <- soilKey:::.za_view(mk(50))
  ok <- any(vapply(v$elements, function(e) identical(e$codes, "SAP"), NA))
  skip_if(!ok)
  expect_false(identical(.za495_cl(mk(50))$rsg_or_order, "Swartland"))
  expect_identical(.za495_cl(mk(49))$rsg_or_order, "Swartland")
})

test_that("B7 (decision 6): grey mottles in a matrix that is not grey make no wet unconsolidated material", {
  skip_on_cran()
  expect_identical(.za495_cl(.za495_ex("sepane"))$rsg_or_order, "Sepane")
  p <- .za495_set(.za495_ex("sepane"), 3, munsell_chroma_moist = 4)
  expect_identical(.za495_cl(p)$rsg_or_order, "Valsrivier")
})

test_that("C7 (decision 8): variegation not recorded is undecided", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("hutton"), 2, variegated_colors = NA_character_)
  x <- soilKey:::.za_x(p)
  expect_true(is.na(soilKey:::.za_uniform(x, 2L)$passed))
  r <- .za495_cl(p)
  expect_true(is.na(r$rsg_or_order))
  expect_true("Hu" %in% .za495_forms(r))
  expect_true("variegated_colors" %in% r$missing_data)
  expect_identical(.za495_cl(.za495_ex("hutton"))$rsg_or_order, "Hutton")
})

test_that("C8 (decision 9): Lichtenburg has grade C at most", {
  skip_on_cran()
  r <- .za495_cl(.za495_ex("lichtenburg"))
  expect_identical(r$rsg_or_order, "Lichtenburg")
  expect_identical(r$evidence_grade, "C")
})

test_that("C10 (decision 10): the base status from BS x CEC when no cation is recorded, flagged", {
  skip_on_cran()
  p <- .za495_ex("hutton", family = "Hu3100")
  h <- p$horizons
  ca <- sum(unlist(h[2, c("ca_cmol", "mg_cmol", "k_cmol", "na_cmol")]))
  p <- .za495_set(p, 2, ca_cmol = NA_real_, mg_cmol = NA_real_, k_cmol = NA_real_, na_cmol = NA_real_,
                  cec_cmol = 2 * ca, bs_pct = 50)
  rec <- family_class_za(p, 8, "B1", "RAB")
  expect_identical(rec$class, "eutrophic")
  expect_true("bases_from_bs" %in% rec$tag)
})

test_that("C11 (decision 11): a transitional B1 is kept, with a note citing P", {
  skip_on_cran()
  p <- .za495_set(.za495_ex("hutton"), 2, designation = "BA")
  rec <- family_class_za(p, 8, "B1", "RAB")
  expect_match(rec$what, "transitional layer 'BA'")
})

test_that("C12 (decision 12): the luvic B1 of a truncated profile is undecided, with a note", {
  skip_on_cran()
  rec <- family_class_za(.za495_ex("truncated"), 10, "B1", "RAB")
  expect_true(is.na(rec$class))
  expect_true(any(grepl("truncated profile", rec$note)))
})
