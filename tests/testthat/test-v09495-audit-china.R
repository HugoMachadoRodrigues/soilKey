# v0.9.495 (Hugo, 2026-12-08): the decisions on the audit of the Chinese
# Soil Taxonomy (2026-12-06): the class (a) defects and the recommended
# option of each decision row.

.cp5 <- function(h, site = list()) PedonRecord$new(site = c(list(id = "cst"), site), horizons = h)
.cg5 <- function(p, id) {
  r <- soilKey:::.cst_hz(soilKey:::.cst_ctx(p), id)
  list(full = r$full, evid = r$evid, r = r)
}
.set5 <- function(p, ...) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  v <- list(...)
  for (k in names(v)) h[[k]] <- v[[k]]
  q$horizons <- h
  q
}
.site5 <- function(p, ...) {
  q <- p$clone(deep = TRUE)
  s <- q$site
  v <- list(...)
  for (k in names(v)) s[k] <- list(v[[k]])
  q$site <- s
  q
}
.cl5 <- function(p) classify_cst2001(p, on_missing = "silent")


test_that("B1, B2: rust mottles; none and grey mottles are no rust", {
  skip_on_cran()
  p <- make_cst2001_example("B1")
  x <- soilKey:::.cst_ctx(.set5(p, mottle_colors = c("none", "10YR 6/1", "7.5YR 5/8", "-")))
  expect_equal(soilKey:::.cst_rust_mottles(x), c(FALSE, FALSE, TRUE, FALSE))
  # the anthrostagnic epipedon: rust mottles of the cultivated layers
  expect_true(any(.cg5(p, "anthrostagnic_epipedon")$full))
  q <- .set5(p, mottle_colors = c("none", NA, "7.5YR 5/8", NA))
  expect_false(any(.cg5(q, "anthrostagnic_epipedon")$full %in% TRUE))
  q <- .set5(p, mottle_colors = c("10YR 6/1", NA, "7.5YR 5/8", NA))
  expect_false(any(.cg5(q, "anthrostagnic_epipedon")$full %in% TRUE))
  expect_false(identical(.cl5(q)$levels$code[1], "B"))
  # the hydragric horizon: a Bg whose mottles are none, with a flat DCB iron
  # and no grey colours, has no redox item
  q <- .set5(p, mottle_colors = c("7.5YR 5/6", NA, "none", NA), fe_dcb_pct = 1.2)
  expect_false(.cg5(q, "hydragric_horizon")$full[3] %in% TRUE)
  expect_true(.cg5(.set5(p, fe_dcb_pct = 1.2), "hydragric_horizon")$full[3])
})

test_that("B3: agric item 4 asks the pH and the base saturation both higher", {
  skip_on_cran()
  mk <- function(bs) {
    .cp5(data.frame(top_cm = c(0, 20, 35), bottom_cm = c(20, 35, 75), designation = c("Ap", "B", "B2"),
                    humus_clay_films_pct = 0, humus_clay_films_mm = 0,
                    munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(3, 3, 4),
                    ph_h2o = c(6, 6, 5), bs_pct = bs))
  }
  expect_true(.cg5(mk(c(70, 70, 50)), "agric_horizon")$full[2])
  expect_false(.cg5(mk(c(70, 55, 50)), "agric_horizon")$full[2])
})

test_that("B4: the Olsen P item only through the phos-agric horizon", {
  skip_on_cran()
  p <- .cp5(data.frame(top_cm = c(0, 20, 35), bottom_cm = c(20, 35, 75), designation = c("Ap", "B", "C"),
                       humus_clay_films_pct = c(NA, 0, NA), humus_clay_films_mm = c(NA, 0, NA),
                       p_olsen_mg_kg = c(60, 40, 10), munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5),
                       munsell_chroma_moist = c(3, 3, 4), ph_h2o = 7, bs_pct = 90))
  expect_false(.cg5(p, "agric_horizon")$full[2])
  expect_true(soilKey:::phos_agric_horizon_cst(p)$passed)
  # Olsen P not measured no longer leaves the agric horizon undecided
  q <- .set5(p, p_olsen_mg_kg = NA_real_)
  expect_false(is.na(.cg5(q, "agric_horizon")$full[2]))
})

test_that("B5, C5: no albic horizon in a cultivated layer; undesignated layers undecided", {
  skip_on_cran()
  p <- .set5(make_cst2001_example("B1"), munsell_value_dry = c(5, 5, 6, 7))
  expect_false(.cg5(p, "albic_horizon")$full[2] %in% TRUE)
  expect_false(grepl("^Albic", .cl5(p)$name))
  # the package's B1.2 group example keys past the Albic subgroup now
  r <- .cl5(make_cst2001_example("B1.2"))
  expect_equal(r$levels$code[3], "B1.2")
  expect_false(identical(r$levels$code[4], "B1.2.2"))
  # without designations, a grey layer below the first is undecided, not albic
  h <- data.frame(top_cm = c(0, 15, 40), bottom_cm = c(15, 40, 90), designation = NA_character_,
                  munsell_hue_moist = "10YR", munsell_value_moist = c(3, 5, 5), munsell_value_dry = c(4, 7, 6),
                  munsell_chroma_moist = c(2, 2, 6), oc_pct = c(2, 0.3, 0.2), clay_pct = 20)
  g <- .cg5(.cp5(h), "albic_horizon")$full
  expect_true(is.na(g[2]))
  expect_false(g[3])
  h$designation <- c("A", "E", "B")
  expect_true(.cg5(.cp5(h), "albic_horizon")$full[2])
  # Trunic on an undesignated first mineral layer is undecided
  k3 <- make_cst2001_example("K3")
  expect_false(is.na(soilKey:::trunic_cst(k3, horizon = "argic_horizon")$passed))
  k3n <- .set5(k3, designation = NA_character_)
  tr <- soilKey:::trunic_cst(k3n, horizon = "argic_horizon")
  expect_false(isTRUE(tr$passed))
  expect_false(grepl("^Trunic", .cl5(k3n)$name))
})

test_that("B6: hydragric structure prismatic or angular blocky, well developed", {
  skip_on_cran()
  p <- make_cst2001_example("B1")
  expect_true(.cg5(p, "hydragric_horizon")$full[3])
  sub <- .set5(p, structure_type = c("granular", "platy", "subangular blocky", "massive"))
  expect_false(.cg5(sub, "hydragric_horizon")$full[3] %in% TRUE)
  ang <- .set5(p, structure_type = c("granular", "platy", "angular blocky", "massive"))
  expect_true(.cg5(ang, "hydragric_horizon")$full[3])
  weak <- .set5(p, structure_grade = c("weak", "weak", "weak", NA))
  expect_false(.cg5(weak, "hydragric_horizon")$full[3] %in% TRUE)
  # a grade not recorded is undecided (the WRB hydragric horizon may stand in)
  nog <- .set5(p, structure_grade = c("weak", "weak", NA, NA))
  r <- .cg5(nog, "hydragric_horizon")
  expect_true(is.na(r$full[3]) || identical(r$r$stand_in[3], "hydragric"))
})

test_that("B7: the glossic evidence is narrow tonguing (Table 3.1)", {
  skip_on_cran()
  mk <- function(vol, w) {
    .cp5(data.frame(top_cm = c(0, 20, 40), bottom_cm = c(20, 40, 80), designation = c("A", "E", "Bt"),
                    tongue_depth_cm = c(NA, NA, 8), tongue_vol_pct = c(NA, NA, vol), tongue_width_mm = c(NA, NA, w),
                    clay_pct = c(15, 12, 18), sand_pct = 45, silt_pct = c(40, 43, 37)))
  }
  e <- function(vol, w) { g <- .cg5(mk(vol, w), "glossic_horizon"); c(g$full[3], g$evid[3]) }
  expect_equal(e(10, 3), c(FALSE, TRUE))
  expect_equal(e(50, 3), c(FALSE, FALSE))
  expect_equal(e(10, 20), c(FALSE, FALSE))
  expect_equal(e(50, 20), c(TRUE, TRUE))
  # the subgroup examples written for the evidence still reach their class
  for (cd in c("J2.4.3", "J2.5.2"))
    expect_equal(tail(.cl5(make_cst2001_example(cd))$levels$code, 1), cd)
})

test_that("C1: histic evidence with the saturation days not recorded", {
  skip_on_cran()
  mk <- function(days) {
    .cp5(data.frame(top_cm = c(0, 10), bottom_cm = c(10, 60), designation = c("Ah", "Bw"),
                    oc_pct = c(15, 1), clay_pct = 20, water_saturation_days = c(days, days)))
  }
  expect_true(.cg5(mk(60), "histic_epipedon")$evid[1])
  expect_false(.cg5(mk(10), "histic_epipedon")$evid[1])
  expect_true(is.na(.cg5(mk(NA), "histic_epipedon")$evid[1]))
})

test_that("B8, C2: structure not recorded leaves claypan, alkalic and aridic platy undecided", {
  skip_on_cran()
  nost <- function(p) .set5(p, structure_type = NA_character_)
  # claypan of the L1.1 group example: absent before, undecided now
  p <- make_cst2001_example("L1.1")
  expect_true(.cg5(p, "claypan")$full[3])
  expect_true(is.na(.cg5(nost(p), "claypan")$full[3]))
  # alkalic horizon: the structure item undecided, the WRB natric horizon
  # standing in where it passes (H1 keeps its class)
  h <- make_cst2001_example("H1")
  x <- soilKey:::.cst_ctx(nost(h))
  r <- soilKey:::.cst_hz(x, "alkalic_horizon")
  expect_true(r$full[2])
  expect_equal(r$stand_in[2], "natric_horizon")
  # the aridic epipedon of G1: a crust of 1 cm recorded over a first layer
  # whose structure is not recorded: undecided, and the order G with it
  g <- make_cst2001_example("G1")
  expect_true(.cg5(g, "aridic_epipedon")$full[1])
  expect_true(is.na(.cg5(nost(g), "aridic_epipedon")$full[1]))
  expect_true("orders:G" %in% .cl5(nost(g))$provisional_because)
})

test_that("C3, C4: the Chinese letters only under no or the Chinese notation", {
  skip_on_cran()
  hk <- soilKey:::.cst_horizon_kind
  expect_equal(hk(c("Ah", "P", "W", "G", "Cr")), c("A", "A", "B", "B", "C"))
  expect_equal(hk(c("Ah", "P", "W", "G", "Cr"), site = list(designation_system = "cst")), c("A", "A", "B", "B", "C"))
  expect_equal(hk(c("Ah", "P", "Go", "Cr"), site = list(designation_system = "ka5")), c("A", "B", "B", NA))
  expect_equal(hk(c("Ah", "P", "W", "Cr"), site = list(designation_system = "fao2006")), c("A", "other", "other", "R"))
  expect_equal(hk("Cr", site = list(designation_system = "sibcs")), "R")
  expect_equal(hk("Cr", site = list(designation_system = "asc")), NA_character_)
  # a recorded contact still makes a Cr paralithic under any notation
  expect_equal(hk("Cr", cr_contact = TRUE, site = list(designation_system = "ka5")), "R")
  # the plough pan P is not read under a declared KA5 notation
  h <- data.frame(top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 100), designation = c("Ah", "P", "eC"))
  x0 <- soilKey:::.cst_ctx(.cp5(h))
  x1 <- soilKey:::.cst_ctx(.cp5(h, list(designation_system = "ka5")))
  expect_true(soilKey:::.cst_cultivated(x0)[2])
  expect_false(isTRUE(soilKey:::.cst_cultivated(x1)[2]))
})

test_that("A2, A3: anthraquic read as anthrostagnic; paddy records over a recorded aquic", {
  skip_on_cran()
  p <- .site5(make_cst2001_example("B1"), flood_irrigated = NULL, land_use = NULL)
  q <- .site5(p, soil_moisture_regime = "anthraquic")
  m <- soilKey:::.cst_moisture_regime(q)$saturation
  expect_equal(m$regime, "anthrostagnic")
  expect_true("anthrostagnic_from_anthraquic" %in% m$flags)
  expect_true(soilKey:::moisture_regime_cst(q, "anthrostagnic")$passed)
  a <- .site5(make_cst2001_example("B1"), soil_moisture_regime = "aquic")
  m <- soilKey:::.cst_moisture_regime(a)$saturation
  expect_equal(m$regime, "anthrostagnic")
  expect_true("paddy_records_over_recorded_aquic" %in% m$flags)
  expect_equal(.cl5(a)$levels$code[1], "B")
  # without paddy records the recorded aquic regime stands
  a2 <- .site5(a, flood_irrigated = NULL, land_use = NULL)
  expect_equal(soilKey:::.cst_moisture_regime(a2)$saturation$regime, "aquic")
})

test_that("A4: irrigation not recorded is absent (M3)", {
  skip_on_cran()
  p <- make_cst2001_example("M3")
  r <- soilKey:::irrigated_cst(.site5(p, irrigated = NULL, flood_irrigated = NULL))
  expect_false(r$passed)
  expect_match(r$notes, "not recorded")
  expect_true(soilKey:::irrigated_cst(.site5(p, irrigated = TRUE))$passed)
})

test_that("A5: a residual past an undecided class keeps its name, grade C, provisional", {
  skip_on_cran()
  p <- .site5(make_cst2001_example("E1"), soil_moisture_regime = NULL, climatic_moisture_regime = NULL,
              aridity_index = NULL)
  r <- .cl5(p)
  expect_equal(r$levels$code, c("E", "[E2]"))
  expect_equal(r$name, "[Other Ferralosols]")
  expect_equal(r$evidence_grade, "C")
  expect_true("suborders:E1" %in% r$provisional_because)
  expect_true(any(grepl("The residual \\[E2\\] .* was reached past E1", r$warnings)))
  # the residual reached with every class before it failing: no such warning
  r2 <- .cl5(make_cst2001_example("[A2.5]"))
  expect_equal(tail(r2$levels$code, 1), "[A2.5]")
  expect_false(any(grepl("was reached past", r2$warnings)))
})

test_that("C6: a class on an open reading with an alternative has grade C at most", {
  skip_on_cran()
  p <- make_cst2001_example("J3.1.1")
  q <- .set5(p, childs_test = NA_character_)
  r <- .cl5(q)
  # gley colours without a ferrous-iron test: Gleyosols on an open reading,
  # the Isohumosol the alternative (grade A up to 0.9.494)
  expect_equal(r$levels$code[1], "I")
  expect_true(any(r$candidates$kind == "alternative"))
  expect_equal(r$evidence_grade, "C")
  r0 <- .cl5(p)
  expect_equal(tail(r0$levels$code, 1), "J3.1.1")
})

test_that("A1, A6: the docs and readings record the decisions", {
  skip_on_cran()
  r <- yaml::read_yaml(system.file("rules", "cst2001", "readings.yaml", package = "soilKey"))$readings
  rd <- vapply(r, `[[`, "", "reading")
  expect_gte(sum(grepl("\\(Hugo, 2026-12-08\\)\\.$", rd)), 13L)
  expect_true(any(grepl("lithic or paralithic contact", rd) & grepl("audit A6", rd)))
})
