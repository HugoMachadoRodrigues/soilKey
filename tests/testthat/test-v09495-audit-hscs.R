# v0.9.495 (Hugo, 2026-12-08): the audit of the Hungarian diagnostic soil
# classification (HSCS 2024, Micheli et al. 2024): the class (a) defects
# (C1, C2 left as a shared change, C5, A6, B5, B7) and the decisions (A1-A5,
# A7, B1-B4, B6, C1, C4, C7). Made-up profiles only.

.au_ex <- function(type) make_hscs2024_example(type)
# a copy of an example with columns (and site fields) changed
.au_mod <- function(type, ..., site = NULL) {
  p <- if (is.character(type)) make_hscs2024_example(type) else type$clone(deep = TRUE)
  h <- as.data.frame(p$horizons, stringsAsFactors = FALSE)
  a <- list(...)
  for (k in names(a)) h[[k]] <- a[[k]]
  p$horizons <- ensure_horizon_schema(data.table::as.data.table(h))
  if (!is.null(site)) p$site <- utils::modifyList(p$site, site)
  p
}
# a profile from columns, with what the earlier types read (as the examples)
.au_ped <- function(h, site = list()) {
  base <- list(soluble_salts_pct = 0.02, na_cmol = 0.2, mg_cmol = 3, cec_cmol = 20,
               redoximorphic_features_pct = 0, coarse_fragments_pct = 0, caco3_pct = 0)
  h <- utils::modifyList(base, h)
  n <- max(lengths(h))
  h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
  PedonRecord$new(site = utils::modifyList(list(id = "au", country = "HU", designation_system = "fao2006"), site),
                  horizons = ensure_horizon_schema(data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
}
.au_x <- function(p) soilKey:::.hscs_horizons(p)
.au_p <- function(id, p) get(paste0(".hscs_p_", id), envir = asNamespace("soilKey"))(.au_x(p))
.au_gate <- function(fn, p) get(fn, envir = asNamespace("soilKey"))(p)$passed
.au_res <- function(p) classify_hscs2024(p, on_missing = "silent")
.au_type <- function(p) { r <- .au_res(p); r$levels$code[r$levels$level == "types"][1] }

# a brown earth on weathered bedrock written in the USDA notation
.au_usda_cr <- function(sys) {
  .au_ped(list(designation = c("A", "Bw", "Cr"), top_cm = c(0, 20, 45), bottom_cm = c(20, 45, 120),
               clay_pct = c(20, 22, 20), silt_pct = 40, sand_pct = c(40, 38, 40), oc_pct = c(1.5, 0.5, 0.2),
               structure_grade = c("moderate", "moderate", "structureless"),
               structure_type = c("granular", "subangular blocky", "massive"),
               munsell_hue_moist = "10YR", munsell_value_moist = c(3, 4, 5), munsell_chroma_moist = c(3, 4, 4)),
          site = list(designation_system = sys))
}

test_that("C1: the designations are read in the notation the site declares", {
  skip_on_cran()
  nt <- function(s) soilKey:::.hscs_notation(list(designation_system = s))
  expect_identical(c(nt("fao2006"), nt("WRB 2022"), nt(NA), nt("usda"), nt("KST 13"), nt("cssc"),
                     nt("fao1977"), nt("sibcs"), nt("hscs2024")),
                   c("fao", "fao", "fao", "usda", "usda", "cssc", "old", "other", "fao"))
  # FAO: Cr is a strongly reduced C (r shows reductive conditions)
  xf <- .au_x(.au_usda_cr("fao2006"))
  expect_true(xf$des$r[3])
  # USDA: Cr is weathered bedrock, not reduction
  xu <- .au_x(.au_usda_cr("usda"))
  expect_false(xu$des$r[3])
  expect_identical(.au_type(.au_usda_cr("usda")), "BAR")
  # a USDA g leaves the stagnic pattern undecided; an FAO g shows it
  g <- function(sys) soilKey:::.hscs_pm_stagnic_rows(.au_x(.au_mod(.au_usda_cr(sys), designation = c("A", "Bg", "C"))))[2]
  expect_true(g("fao2006"))
  expect_true(is.na(g("usda")))
  # CSSC: Bm is a modified B, not a cemented one; Ae is the E; its O is peat
  xc <- .au_x(.au_mod(.au_usda_cr("cssc"), designation = c("Ae", "Bm", "Cy")))
  expect_identical(xc$role[1], "E")
  expect_false(any(xc$des$m)); expect_false(any(xc$des$y))
  expect_identical(.au_x(.au_mod(.au_usda_cr("cssc"), designation = c("Om", "Bm", "C")))$role[1], "H")
  # slickensides: ss everywhere, i only in FAO (a SiBCS Bi is incipient)
  expect_true(.au_x(.au_mod(.au_usda_cr("sibcs"), designation = c("A", "Bss", "C")))$des$i[2])
  expect_false(.au_x(.au_mod(.au_usda_cr("sibcs"), designation = c("A", "Bi", "C")))$des$i[2])
  expect_true(.au_x(.au_mod(.au_usda_cr("fao2006"), designation = c("A", "Bi", "C")))$des$i[2])
  # a declared older notation: (B) is the cambic Bw, A2 the E
  xo <- .au_x(.au_mod(.au_usda_cr("fao1977"), designation = c("A2", "(B)", "C")))
  expect_identical(xo$role[1:2], c("E", "B")); expect_true(xo$des$w[2])
  # the parser other keys call keeps its shape
  p1 <- soilKey:::.parse_designation_hscs1("2Btss")
  expect_identical(p1$master, "B"); expect_true(p1$ss)
})

test_that("C4: a row with no designation and no recorded property may be rock", {
  skip_on_cran()
  p <- .au_ped(list(designation = c("A", NA), top_cm = c(0, 8), bottom_cm = c(8, 40),
                    oc_pct = c(3, NA), clay_pct = c(15, NA), silt_pct = c(35, NA), sand_pct = c(50, NA),
                    soluble_salts_pct = c(0.02, NA), na_cmol = c(0.2, NA), mg_cmol = c(3, NA), cec_cmol = c(20, NA),
                    redoximorphic_features_pct = c(0, NA), coarse_fragments_pct = c(0, NA), caco3_pct = c(0, NA)))
  expect_true(is.na(.au_x(p)$rock3[2]))
  expect_true(is.na(.au_gate("rocky_skeletal_type_hscs", p)))
  expect_true(is.na(.au_gate("rock_influenced_type_hscs", p)))
  # a property recorded there: soil, not rock
  q <- .au_mod(p, clay_pct = c(15, 20))
  expect_false(.au_x(q)$rock3[2])
  expect_false(.au_gate("rocky_skeletal_type_hscs", q))
})

test_that("C5: missing names only what is not recorded, and nothing once decided", {
  skip_on_cran()
  r <- .au_res(.au_ex("steppe"))
  expect_length(r$missing_data, 0L)
  # base saturation removed: the Mezosegi gate lists bs_pct, not the recorded
  # attributes it also reads
  p <- .au_mod("steppe", bs_pct = NA_real_)
  g <- soilKey:::steppe_type_hscs(p)
  expect_true(is.na(g$passed))
  expect_true("bs_pct" %in% g$missing)
  expect_false(any(c("oc_pct", "clay_pct", "munsell_value_moist") %in% g$missing))
  # a decided gate lists nothing
  expect_length(soilKey:::peat_type_hscs(.au_ex("steppe"))$missing, 0L)
  # everything recorded, undecided by the soil below the description: bottom_cm
  x <- .au_x(.au_ex("steppe"))
  expect_identical(soilKey:::.hscs_unrecorded(x, c("oc_pct", "clay_pct")), "bottom_cm")
  # properties alike
  st <- r$qualifiers$status
  expect_true(all(st$missing[!is.na(st$passed)] == ""))
})

test_that("A1: fill, spoil, dredged material count 100 % as human-made material", {
  skip_on_cran()
  # a brown earth with 40 cm of fill at the surface, no artefacts recorded
  p <- .au_mod("brown_earth", layer_origin = c("fill", NA, NA), designation = c("A", "Bw", "C"))
  x <- .au_x(p)
  expect_equal(soilKey:::.hscs_artefacts_wmean(x), 25)
  expect_true(.au_gate("anthropogenic_type_hscs", p))
  expect_identical(.au_type(p), "ANT")
  # a natural origin does not count
  expect_equal(soilKey:::.hscs_artefacts_wmean(.au_x(.au_mod("brown_earth", layer_origin = "loess"))), 0)
})

test_that("A2: clay films not recorded on a designated row without t are absent", {
  skip_on_cran()
  # the steppe example ploughed: the AB and Bk have no t and no films recorded
  p <- .au_mod("steppe", designation = c("Ap", "AB", "Bk", "Ck"))
  ok <- soilKey:::.hscs_clay_accum_rows(.au_x(p))
  expect_false(any(ok %in% TRUE)); expect_false(anyNA(ok[2:4]))
  expect_false(.au_gate("clay_illuvial_type_hscs", p))
  expect_identical(.au_type(p), "MEZ")
  # with no designation the films stay undecided
  q <- .au_mod(p, designation = c("Ap", NA, NA, NA))
  expect_true(anyNA(soilKey:::.hscs_clay_accum_rows(.au_x(q))))
  # a t suffix still shows them
  expect_true(.au_gate("clay_illuvial_type_hscs", .au_mod(p, designation = c("Ap", "AB", "Bt", "Ck"),
                                                             clay_pct = c(25, 26, 30, 22))))
})

test_that("A3: clay (Duzzado) and base saturation (Mezosegi) from the mineral soil surface", {
  skip_on_cran()
  oi <- function(type, extra = list()) {
    p <- .au_ex(type)
    h <- as.data.frame(p$horizons, stringsAsFactors = FALSE)
    o <- h[1, ]; o[1, ] <- NA
    o$designation <- "O"; o$top_cm <- -3; o$bottom_cm <- 0; o$oc_pct <- 35
    h <- rbind(o, h)
    h$top_cm <- h$top_cm + 3; h$bottom_cm <- h$bottom_cm + 3
    for (k in names(extra)) h[[k]] <- extra[[k]]
    p$horizons <- ensure_horizon_schema(data.table::as.data.table(h))
    p
  }
  expect_identical(.au_type(oi("swelling_clay", list(soluble_salts_pct = c(NA, 0.02, 0.02, 0.02),
                                                     na_cmol = c(NA, 0.2, 0.2, 0.2)))), "DUZ")
  expect_true(.au_gate("steppe_type_hscs", oi("steppe")))
})

test_that("A4: a B directly on hard rock compares its structure with the massive rock", {
  skip_on_cran()
  p <- .au_ped(list(designation = c("A", "Bw", "R"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 80),
                    clay_pct = c(20, 22, NA), silt_pct = c(40, 40, NA), sand_pct = c(40, 38, NA),
                    oc_pct = c(1.5, 0.5, NA), structure_grade = c("moderate", "moderate", NA),
                    structure_type = c("granular", "subangular blocky", NA),
                    munsell_hue_moist = c("10YR", "10YR", NA), munsell_value_moist = c(3, 4, NA),
                    munsell_chroma_moist = c(3, 4, NA)))
  # (the w passes anyway: read a B without it)
  p <- .au_mod(p, designation = c("A", "B", "R"))
  expect_true(soilKey:::.hscs_cambic_rows(.au_x(p))[2])
  expect_identical(.au_type(p), "BAR")
  # structureless: not more developed than the rock, the colour undecided
  q <- .au_mod(p, structure_grade = c("moderate", "structureless", NA), structure_type = c("granular", "massive", NA))
  expect_true(is.na(soilKey:::.hscs_cambic_rows(.au_x(q))[2]))
})

test_that("A5: mottles in a g row are the perched pattern, not the groundwater one", {
  skip_on_cran()
  p <- .au_mod("meadow", designation = c("A", "Bg", "Cg"), redoximorphic_features_pct = c(0, 20, 20),
               munsell_hue_moist = c("10YR", "10YR", "10YR"), munsell_chroma_moist = c(1, 3, 3),
               childs_test = c(NA, "positive", NA))
  gw <- soilKey:::.hscs_gw_gley_rows(.au_x(p))
  expect_false(gw[2]); expect_false(gw[3])
  expect_false(.au_gate("meadow_type_hscs", p))
  # an l row keeps them; a reduced colour in a g row still counts
  expect_true(soilKey:::.hscs_gw_gley_rows(.au_x(.au_mod(p, designation = c("A", "Bgl", "Cg"))))[2])
  expect_true(soilKey:::.hscs_gw_gley_rows(.au_x(.au_mod(p, munsell_hue_moist = c("10YR", "5Y", "5Y"),
                                                           munsell_chroma_moist = c(1, 1, 1))))[3])
})

test_that("A6: a description ending above 25 cm leaves the rock below it possible", {
  skip_on_cran()
  p <- .au_ped(list(designation = c("A", "C"), top_cm = c(0, 10), bottom_cm = c(10, 20),
                    oc_pct = c(1.5, 0.3), clay_pct = 18, silt_pct = 40, sand_pct = 42))
  expect_true(is.na(.au_gate("rock_influenced_type_hscs", p)))
  # described to 30 cm: no rock within 25 cm
  q <- .au_mod(p, bottom_cm = c(10, 30))
  expect_false(.au_gate("rock_influenced_type_hscs", q))
  # rock recorded at 20 cm decides
  expect_true(.au_gate("rock_influenced_type_hscs", .au_mod(p, designation = c("A", "R"))))
})

test_that("A7: a dry colour not recorded leaves the humic horizon undecided", {
  skip_on_cran()
  x <- .au_x(.au_mod("steppe", munsell_value_dry = NA_real_, munsell_chroma_dry = NA_real_))
  expect_true(all(is.na(soilKey:::.hscs_dark_rows(x)[1:2])))
  expect_true(is.na(soilKey:::steppe_type_hscs(.au_mod("steppe", munsell_value_dry = NA_real_,
                                                       munsell_chroma_dry = NA_real_))$passed))
  expect_true(all(soilKey:::.hscs_dark_rows(.au_x(.au_ex("steppe")))[1:2]))
  # a recorded pale dry colour fails
  expect_false(soilKey:::.hscs_dark_rows(.au_x(.au_mod("steppe", munsell_value_dry = c(6, 6, 6, 7))))[1])
})

test_that("B1: a carbonate degree counts material of that degree or stronger", {
  skip_on_cran()
  # 10 cm at 3 % over 10 cm at 6 %: 20 cm at least gyengen
  p <- .au_ped(list(designation = c("A", "Bk1", "Bk2", "C"), top_cm = c(0, 30, 40, 50), bottom_cm = c(30, 40, 50, 120),
                    caco3_pct = c(0, 3, 6, 0), clay_pct = 20, silt_pct = 40, sand_pct = 40, oc_pct = c(1, 0.4, 0.3, 0.2)))
  expect_true(.au_p("gyengen_karbonatos", p)$passed)
  expect_identical(.au_p("gyengen_karbonatos", p)$top, 30)
  expect_false(.au_p("kozepesen_karbonatos", p)$passed)
  st <- .au_res(p)$qualifiers$status
  expect_true(any(st$named & st$id == "gyengen_karbonatos"))
})

test_that("B2: the humus classes read the umbric horizon too", {
  skip_on_cran()
  p <- .au_mod("clay_illuvial", bs_pct = c(30, 30, 30, 30), oc_pct = c(1.5, 0.6, 0.4, 0.2),
               munsell_value_dry = c(4, 7, 6, 6), munsell_chroma_dry = c(2, 3, 4, 4),
               top_cm = c(0, 25, 35, 80), bottom_cm = c(25, 35, 80, 120))
  expect_true(.au_p("umbrikus", p)$passed)
  expect_true(.au_p("humuszgazdag", p)$passed)
  r <- .au_res(p)
  expect_true(all(c("humuszgazdag", "umbrikus") %in% r$qualifiers$subtypes))
})

test_that("B3: with rock within 20 cm the humus class reads the surface horizon", {
  skip_on_cran()
  p <- .au_ex("rocky_skeletal")
  pr <- .au_p("igen_erosen_humuszos", p)
  expect_true(pr$passed); expect_match(pr$note, "rock within 20 cm")
  expect_match(.au_res(p)$name, "^Igen erősen humuszos Köves-sziklás")
  expect_false(.au_p("humuszgazdag", p)$passed)
})

test_that("B4: nyers is the raw surface of 8.1", {
  skip_on_cran()
  p <- .au_mod("brown_earth", oc_pct = c(0.1, 0.1, 0.05))
  expect_identical(.au_type(p), "BAR")
  expect_true(.au_p("nyers", p)$passed)
  expect_match(.au_res(p)$name, "^Nyers Barnaföld")
  # an anthropogenic surface is a diagnostic surface horizon
  expect_false(.au_p("nyers", .au_mod(p, p2o5_al_mg_kg = c(800, 100, 50)))$passed)
})

test_that("B5: a row of the surface humic horizon is not a fako subsurface horizon", {
  skip_on_cran()
  # the steppe AB (dark) over a clay accumulation horizon, with a pale dry colour
  p <- .au_mod("steppe", designation = c("A", "AB", "Bt", "Ck"), clay_pct = c(20, 20, 32, 22),
               bs_pct = c(90, 92, 90, NA), clay_films_amount = c(NA, NA, "common", NA),
               munsell_value_dry = c(4, 5, 6, 7), munsell_chroma_dry = c(2, 2, 3, 3))
  x <- .au_x(p)
  expect_true(all(soilKey:::.hscs_surface_humic_rows(x)[1:2]))
  expect_false(soilKey:::.hscs_pm_eluvial_rows(x)[2])
  expect_false(.au_p("fako", p)$passed)
  # a real E keeps it
  e <- .au_ex("clay_illuvial")
  e <- .au_mod(e, munsell_value_dry = c(4, 7, 5, 6), munsell_chroma_dry = c(2, 2, 4, 4))
  expect_true(.au_p("fako", e)$passed)
})

test_that("B6: within X cm, at least Y cm thick counts only the part above X", {
  skip_on_cran()
  p <- .au_ex("steppe")    # Ck 90-130 (15 % CaCO3, secondary carbonates): 10 cm within 100
  expect_false(.au_p("eros_karbonatos", p)$passed)
  expect_true(.au_p("kozepesen_karbonatos", p)$passed)
  expect_match(.au_res(p)$name, "^Középmélyen közepesen karbonátos")
  # the key's Mezosegi 2: a layer with secondary carbonates from 90 cm only
  q <- .au_mod("steppe", secondary_carbonates_pct = c(0, 0, 0, 5), caco3_pct = c(0, 2, 0, 15))
  expect_false(.au_gate("steppe_type_hscs", q))
  x <- .au_x(p)
  ok <- c(FALSE, FALSE, FALSE, TRUE)
  expect_false(soilKey:::.hscs_run(x, ok, top_max = 100, min_th = 15, clip = TRUE))
  expect_true(soilKey:::.hscs_run(x, ok, top_max = 100, min_th = 15))
})

test_that("B7: the pages of savanyu, sekely, szaraztozeges, szennyezett and textura (feku)", {
  skip_on_cran()
  pr <- yaml::read_yaml(system.file("rules", "hscs2024", "properties.yaml", package = "soilKey"))$properties
  expect_identical(vapply(c("savanyu", "sekely", "szaraztozeges", "szennyezett"), function(i) as.character(pr[[i]]$page), ""),
                   c(savanyu = "31", sekely = "31", szaraztozeges = "31", szennyezett = "31"))
  expect_identical(as.character(pr$textura_feku$page), "8")
})

test_that("C7: the ISIS benchmark script holds the mapping of section 9", {
  skip_on_cran()
  f <- system.file("benchmarks", "hscs_isis.R", package = "soilKey")
  skip_if(!nzchar(f))
  e <- new.env()
  sys.source(f, envir = e)
  m <- e$.hscs_isis_map
  expect_identical(nrow(m), 20L)
  expect_true(all(m$expected %in% c("LAP", "ANT", "KOV", "KOZ", "SZN", "SZK", "DUZ", "RET", "KAR", "MEZ",
                                    "AGY", "HOM", "BAR", "HOR", "FOL")))
  expect_true(is.function(e$hscs_isis_benchmark))
})
