# =============================================================================
# v0.9.518 (Hugo, 2026-12-14, id_ktn2014) -- the Indonesian national soil
# classification, 2014 edition (Subardja et al. 2014, Petunjuk Teknis
# Klasifikasi Tanah Nasional, Edisi-1). Synthetic profiles only: the
# examples key to their Jenis and Macam, and the numbers of the text are
# tested at the exact value and just outside (FALSE asserted as FALSE, not
# as "not TRUE"). The second part holds the regressions of the three audits
# of 2026-12-14: open bottoms, no designations, vertic, vitric, Fluvik.
# =============================================================================

idk_with <- function(jenis, rows = NULL, ..., site = NULL) {
  p <- make_id_ktn2014_example(jenis)
  ch <- list(...)
  for (k in names(ch)) {
    if (is.null(rows)) p$horizons[[k]] <- ch[[k]] else data.table::set(p$horizons, rows, k, ch[[k]])
  }
  if (!is.null(site)) for (k in names(site)) p$site[[k]] <- site[[k]]
  p
}
idk_codes <- function(p) {
  r <- classify_id_ktn2014(p, on_missing = "silent")
  lv <- r$levels
  if (!is.data.frame(lv) || !nrow(lv)) return(character(0))
  lv$code
}
idk_pass <- function(fn, p, ...) {
  r <- get(fn, envir = asNamespace("soilKey"))(p, ...)
  r$passed
}

test_that("the system is registered and its rules validate", {
  s <- soilkey_systems()
  expect_true("id_ktn2014" %in% s$id)
  expect_equal(as.numeric(soilKey:::.system_get("id_ktn2014")$order), 25)
  expect_identical(soilKey:::.system_resolve("ktn2014"), "id_ktn2014")
  expect_match(soilKey:::.system_get("id_ktn2014")$edition, "Edisi-1")
  rules <- load_rules("id_ktn2014")
  expect_length(rules$jenis, 20L)
  expect_equal(sum(lengths(rules$macam)), 113L)
  expect_setequal(setdiff(vapply(rules$jenis, function(e) e$code, ""), names(rules$macam)),
                  c("I", "U", "E"))
  v <- soilKey:::.validate_rules("id_ktn2014")
  expect_gt(v$n, 0L)
  for (k in c("missing", "mixed", "unsuffixed", "malformed", "codes")) expect_equal(v[[k]], character(0))
  rd <- yaml::read_yaml(system.file("rules", "id_ktn2014", "readings.yaml", package = "soilKey"))
  expect_true(all(0:32 %in% vapply(rd$readings, function(e) as.integer(e$item), 0L)))
})

test_that("each example keys to its Jenis and Macam with grade A", {
  want <- list(organosol = c("H", "Hh"), litosol = "I", umbrisol = "U", renzina = "E",
               aluvial = c("A", "Ae"), regosol = c("R", "Re"), grumusol = c("V", "Vc"),
               arenosol = c("Q", "Qa"), andosol = c("T", "Tu"), latosol = c("L", "Lr"),
               molisol = c("D", "Dc"), kambisol = c("B", "Bc"), gleisol = c("G", "Ge"),
               nitosol = c("N", "Nr"), podsolik = c("P", "Pi"), mediteran = c("M", "Mi"),
               planosol = c("W", "We"), podsol = c("Z", "Zo"), oksisol = c("O", "Oh"),
               lateritik = c("C", "Ci"))
  for (j in names(want)) {
    r <- classify_id_ktn2014(make_id_ktn2014_example(j), on_missing = "silent")
    expect_identical(r$levels$code, want[[j]], info = j)
    expect_identical(r$evidence_grade, "A", info = j)
    expect_identical(r$system_id, "id_ktn2014", info = j)
  }
})

test_that("Litosol: continuous rock within 20 cm (item 11)", {
  at <- function(d) idk_with("litosol", bottom_cm = c(d, 60), top_cm = c(0, d))
  expect_identical(idk_codes(at(19))[1L], "I")
  expect_identical(idk_codes(at(20))[1L], "I")
  rock <- function(p) idk_pass("fao74_idktn", p, test = "continuous_rock", max_top_cm = 20)
  expect_identical(rock(at(20)), TRUE)
  expect_identical(rock(at(21)), FALSE)
})

test_that("Organosol: 50 cm of H horizon (item 12)", {
  at <- function(d) idk_with("organosol", bottom_cm = c(30, d, 130), top_cm = c(0, 30, d))
  expect_identical(idk_pass("organosol_idktn", at(51)), TRUE)
  expect_identical(idk_pass("organosol_idktn", at(50)), TRUE)
  expect_identical(idk_pass("organosol_idktn", at(49)), FALSE)
})

test_that("Organosol Fibrik, Hemik, Saprik read the unrubbed fibre (item 28)", {
  f <- function(v, k) idk_pass("organic_material_idktn",
                                idk_with("organosol", fiber_content_unrubbed_pct = c(v, v, NA)), kind = k)
  expect_identical(f(76, "fibric"), TRUE)
  expect_identical(f(75, "fibric"), FALSE)
  expect_identical(f(75, "hemic"), TRUE)
  expect_identical(f(15, "hemic"), TRUE)
  expect_identical(f(14.9, "hemic"), FALSE)
  fib <- idk_with("organosol", fiber_content_unrubbed_pct = c(80, 80, NA))
  expect_identical(idk_codes(fib), c("H", "Hf"))
  sap <- idk_with("organosol", fiber_content_unrubbed_pct = c(10, 10, NA))
  expect_identical(idk_codes(sap), c("H", "Hs"))
  # no fibre recorded: Fibrik undecided, the name stops at the Jenis
  none <- idk_with("organosol", fiber_content_unrubbed_pct = NA_real_)
  expect_identical(idk_codes(none), "H")
  # the rubbed fibre only: the bands of the Keys, grade C
  rub <- idk_with("organosol", fiber_content_unrubbed_pct = NA_real_,
                  fiber_content_rubbed_pct = c(50, 50, NA))
  r <- classify_id_ktn2014(rub, on_missing = "silent")
  expect_identical(r$levels$code, c("H", "Hf"))
  expect_identical(r$evidence_grade, "C")
})

test_that("Andosol: a bulk density below 0.90 (item 17)", {
  bd <- function(v) idk_with("andosol", bulk_density_g_cm3 = v)
  expect_identical(idk_pass("andosol_material_idktn", bd(0.89)), TRUE)
  expect_identical(idk_pass("andosol_material_idktn", bd(0.90)), FALSE)
  expect_identical(idk_pass("andosol_material_idktn", bd(0.91)), FALSE)
  # 0.87 passes here and fails the 0.85 of 1974
  expect_identical(idk_pass("andosol_material_idktn", bd(0.87)), TRUE)
  expect_identical(soilKey:::andosol_material_fao74(bd(0.87))$passed, FALSE)
})

test_that("Andosol Eutrik and Distrik split at 50 % at 25-100 cm", {
  bs <- function(v) idk_with("andosol", bs_pct = c(30, v, v))
  expect_identical(idk_pass("fao74_idktn", bs(49), test = "bs_window", lt = 50, top = 25,
                            bottom = 100, mode = "some"), TRUE)
  expect_identical(idk_pass("fao74_idktn", bs(50), test = "bs_window", lt = 50, top = 25,
                            bottom = 100, mode = "some"), FALSE)
})

test_that("Podsolik and Mediteran split at a base saturation of 35 % (item 4)", {
  expect_identical(idk_codes(idk_with("podsolik", bs_pct = 34))[1L], "P")
  expect_identical(idk_codes(idk_with("podsolik", bs_pct = 34.9))[1L], "P")
  expect_identical(idk_codes(idk_with("podsolik", bs_pct = 35))[1L], "M")
  expect_identical(idk_codes(idk_with("mediteran", bs_pct = 36))[1L], "M")
})

test_that("Latosol and Molisol: clay 40 and 60 %, base saturation 50 % (items 5, 18)", {
  lat <- function(cl) idk_with("latosol", rows = 2:4, clay_pct = rep(cl, 3), sand_pct = rep(82 - cl, 3))
  expect_identical(idk_pass("latosol_idktn", lat(41), kind = "latosol"), TRUE)
  expect_identical(idk_pass("latosol_idktn", lat(40), kind = "latosol"), TRUE)
  expect_identical(idk_pass("latosol_idktn", lat(39), kind = "latosol"), FALSE)
  mol <- function(cl) idk_with("molisol", rows = 2:4, clay_pct = rep(cl, 3), sand_pct = rep(82 - cl, 3))
  expect_identical(idk_pass("latosol_idktn", mol(61), kind = "molisol"), TRUE)
  expect_identical(idk_pass("latosol_idktn", mol(60), kind = "molisol"), TRUE)
  expect_identical(idk_pass("latosol_idktn", mol(59), kind = "molisol"), FALSE)
  # base saturation 50: the Molisol passes, the Latosol (below 50 in some layer) fails
  expect_identical(idk_pass("latosol_idktn", idk_with("molisol", rows = 3L, bs_pct = 50),
                            kind = "molisol"), TRUE)
  expect_identical(idk_pass("latosol_idktn", idk_with("molisol", rows = 3L, bs_pct = 49),
                            kind = "molisol"), FALSE)
  expect_identical(idk_pass("latosol_idktn", idk_with("latosol", bs_pct = 50), kind = "latosol"), FALSE)
  # a clear boundary inside the B fails
  expect_identical(idk_pass("latosol_idktn", idk_with("latosol", rows = 2L, boundary_distinctness = "clear"),
                            kind = "latosol"), FALSE)
  # moist consistence not recorded: undecided
  expect_true(is.na(idk_pass("latosol_idktn", idk_with("latosol", consistence_moist = NA_character_),
                             kind = "latosol")))
})

test_that("Rodik needs the dry value: not recorded, the name stops at the Jenis (items 22, 31)", {
  r <- classify_id_ktn2014(idk_with("latosol", munsell_value_dry = NA_real_), on_missing = "silent")
  expect_identical(r$levels$code, "L")
  expect_identical(r$name, "Latosol")
  expect_true(any(grepl("item 31", r$warnings)))
  # value 5 dry over 3 moist: not rhodic, chromic
  expect_identical(idk_codes(idk_with("latosol", rows = 2:4, munsell_value_dry = rep(5, 3))), c("L", "Lc"))
})

test_that("Humik: 12 kg of organic carbon per m2 to 1 m; bulk density missing is undecided (item 20)", {
  hum <- idk_with("kambisol", oc_pct = c(4, 2.5, 0.5))
  st <- soilKey:::oc_stock_idktn(hum)
  expect_identical(st$passed, TRUE)
  expect_gt(st$evidence$stock_kg_m2, 12)
  expect_identical(idk_codes(hum), c("B", "Bh"))
  low <- idk_with("kambisol", oc_pct = c(1.5, 0.8, 0.3))
  expect_identical(soilKey:::oc_stock_idktn(low)$passed, FALSE)
  nobd <- idk_with("kambisol", oc_pct = c(2, 1, 0.5), bulk_density_g_cm3 = NA_real_)
  expect_true(is.na(soilKey:::oc_stock_idktn(nobd)$passed))
  expect_identical(idk_codes(nobd), "B")
})

test_that("Grumusol: an irrigated site without recorded cracks is undecided (item 21)", {
  irr <- idk_with("grumusol", cracks_width_cm = NA_real_, cracks_depth_cm = NA_real_,
                  site = list(irrigated = TRUE))
  expect_true(is.na(idk_pass("grumusol_idktn", irr)))
  expect_identical(idk_pass("grumusol_idktn", make_id_ktn2014_example("grumusol")), TRUE)
  pel <- idk_with("grumusol", rows = 1:2, munsell_chroma_moist = c(1, 1))
  expect_identical(idk_codes(pel), c("V", "Vp"))
})

test_that("Nitosol excludes the ortoksik CEC of the clay of 16 to 24 (item 19)", {
  ort <- idk_with("nitosol", rows = 3:5, cec_cmol = c(12, 12, 11))
  expect_identical(idk_codes(ort)[1L], "P")
  expect_identical(idk_codes(make_id_ktn2014_example("nitosol"))[1L], "N")
  # clay 50 in the Bt: CEC 12 is 24 per kg clay, 7.95 is 15.9 (outside the
  # band, Nitosol); 11.95 is 23.9 and 8 is 16 (ortoksik, not Nitosol)
  nit <- function(v) idk_with("nitosol", rows = 3:5, clay_pct = rep(50, 3), cec_cmol = rep(v, 3))
  band <- function(v) idk_pass("b_cec_clay_idktn", nit(v), kind = "argillic_b", lt = 24, ge = 16)
  expect_identical(band(12), FALSE)
  expect_identical(band(7.95), FALSE)
  expect_identical(band(11.95), TRUE)
  expect_identical(band(8), TRUE)
  expect_identical(idk_codes(nit(12))[1L], "N")
  expect_identical(idk_codes(nit(7.95))[1L], "N")
  expect_identical(idk_codes(nit(8))[1L], "P")
})

test_that("Gleisol Hidrik: always saturated and unripe (item 36, decided 2026-12-14)", {
  wet <- list(drainage_class = "very poorly drained")
  g <- function(..., site = wet) idk_codes(idk_with("gleisol", ..., site = site))
  # saturated: the n value decides at 0.7
  expect_identical(g(n_value = c(0.8, 0.9, 1)), c("G", "Gw"))
  expect_identical(g(n_value = c(0.71, 0.71, 0.71)), c("G", "Gw"))
  expect_identical(g(n_value = c(0.7, 0.7, 0.7)), c("G", "Ge"))
  # permanent saturation not recorded: absent, whatever the n value
  expect_identical(g(n_value = c(0.8, 0.9, 1), site = NULL), c("G", "Ge"))
  # no n value: a measured bulk density decides (0.6 or less is unripe)
  expect_identical(g(n_value = NA_real_, bulk_density_g_cm3 = c(0.6, 0.6, 1.4)), c("G", "Gw"))
  expect_identical(idk_pass("hydric_idktn", idk_with("gleisol", n_value = NA_real_,
                                                     bulk_density_g_cm3 = c(0.61, 0.61, 1.4), site = wet)), FALSE)
  # nothing recorded: not Hidrik; unripe mud recorded: undecided
  expect_identical(idk_pass("hydric_idktn", idk_with("gleisol", n_value = NA_real_,
                                                     bulk_density_g_cm3 = NA_real_, site = wet)), FALSE)
  mud <- idk_with("gleisol", n_value = NA_real_, bulk_density_g_cm3 = NA_real_,
                  ripening_class_nl = "geheel ongerijpt", site = wet)
  expect_true(is.na(idk_pass("hydric_idktn", mud)))
  expect_identical(idk_codes(mud), "G")
})

test_that("Lateritik: 30 % plinthite and iron concretions; not classified otherwise (items 6, 10)", {
  expect_identical(idk_codes(idk_with("lateritik", ferric_nodules_pct = c(5, 31, 20, 5)))[1L], "C")
  expect_identical(idk_codes(idk_with("lateritik", ferric_nodules_pct = c(5, 30, 20, 5)))[1L], "C")
  expect_identical(idk_pass("lateritik_idktn", idk_with("lateritik", ferric_nodules_pct = c(5, 29, 20, 5))), FALSE)
  r <- classify_id_ktn2014(idk_with("lateritik", ferric_nodules_pct = c(5, 29, 20, 5)),
                           on_missing = "silent")
  expect_identical(r$name, "[Not classified in the KTN 2014 (Edisi-1)]")
  expect_true(any(grepl("no residual", r$warnings)))
  # a concretion suffix with no amount: undecided
  r2 <- classify_id_ktn2014(idk_with("lateritik", ferric_nodules_pct = NA_real_,
                                     designation = c("A", "Bc1", "Bc2", "C"), plinthite_pct = NA_real_),
                            on_missing = "silent")
  expect_match(r2$name, "^\\[Undecided in the Indonesian")
  expect_identical(r2$evidence_grade, "C")
})

test_that("an undecided Jenis before the one that passed stops the name (item 31)", {
  p <- idk_with("kambisol", bulk_density_g_cm3 = NA_real_, site = list(parent_material = "volcanic ash"))
  r <- classify_id_ktn2014(p, on_missing = "silent")
  expect_match(r$name, "^\\[Undecided in the Indonesian National Soil Classification")
  expect_match(r$name, "Kambisol \\(B\\)")
  expect_match(r$name, "Andosol \\(T\\)")
  expect_identical(nrow(r$levels), 0L)
  expect_identical(r$evidence_grade, "C")
})

test_that("Regosol and Arenosol: the coarse texture at 25-100 cm (items 8, 9)", {
  expect_identical(idk_pass("texture_idktn", make_id_ktn2014_example("regosol"), coarse = TRUE), TRUE)
  expect_identical(idk_pass("texture_idktn", make_id_ktn2014_example("aluvial"), coarse = TRUE), FALSE)
  expect_identical(idk_pass("texture_idktn", make_id_ktn2014_example("aluvial"), coarse = FALSE), TRUE)
  # the Regosol without its ECEC: Regosol or Arenosol, undecided
  r <- classify_id_ktn2014(idk_with("regosol", ecec_cmol = NA_real_), on_missing = "silent")
  expect_match(r$name, "Regosol \\(R\\), Arenosol \\(Q\\), or not classified")
})

test_that("Arenosol Luvik reads lamellae (item 30)", {
  p <- idk_with("arenosol", lamellae_cumulative_cm = c(NA, NA, 8))
  expect_identical(idk_pass("lamellae_idktn", p), TRUE)
  expect_identical(idk_pass("lamellae_idktn", make_id_ktn2014_example("arenosol")), FALSE)
})

test_that("the oxic B reads the CEC of the clay by NH4OAc only, 30 cm thick (item 14)", {
  p <- make_id_ktn2014_example("oksisol")
  expect_identical(idk_pass("b_horizon_idktn", p, kind = "oxic_b"), TRUE)
  hi <- idk_with("oksisol", rows = 2:4, cec_cmol = c(10, 10, 10))
  expect_identical(idk_pass("b_horizon_idktn", hi, kind = "oxic_b"), FALSE)
  # clay 50: CEC 8 is 16 per kg clay (passes), 8.05 is 16.1 (fails)
  oc <- function(v) idk_with("oksisol", rows = 2:4, clay_pct = rep(50, 3), cec_cmol = rep(v, 3))
  expect_identical(idk_pass("b_horizon_idktn", oc(8), kind = "oxic_b"), TRUE)
  expect_identical(idk_pass("b_horizon_idktn", oc(8.05), kind = "oxic_b"), FALSE)
  # a Bo of 30 cm over a C passes; 29 cm fails
  ox <- function(b) idk_with("oksisol", top_cm = c(0, 20, b, 110), bottom_cm = c(20, b, 110, 180),
                             designation = c("A", "Bo1", "C1", "C2"), cec_cmol = c(8, 6, 25, 25))
  expect_identical(idk_pass("b_horizon_idktn", ox(50), kind = "oxic_b"), TRUE)
  expect_identical(idk_pass("b_horizon_idktn", ox(49), kind = "oxic_b"), FALSE)
})

test_that("the B horizons are 25 cm thick (item 14)", {
  thin <- idk_with("kambisol", top_cm = c(0, 20, 44), bottom_cm = c(20, 44, 130))
  expect_identical(idk_pass("b_horizon_idktn", thin, kind = "cambic_b"), FALSE)
  at25 <- idk_with("kambisol", top_cm = c(0, 20, 45), bottom_cm = c(20, 45, 130))
  expect_identical(idk_pass("b_horizon_idktn", at25, kind = "cambic_b"), TRUE)
  expect_identical(idk_pass("b_horizon_idktn", make_id_ktn2014_example("kambisol"), kind = "cambic_b"), TRUE)
})

test_that("the result names the Jenis in rsg_or_order", {
  r <- classify_id_ktn2014(make_id_ktn2014_example("podsol"), on_missing = "silent")
  expect_s3_class(r, "ClassificationResult")
  expect_identical(r$rsg_or_order, "Podsol")
})

# --- regressions of the audits of 2026-12-14 -------------------------------------------------

idk_peat <- function(top, bottom, des = paste0("H", seq_along(top)), oc = rep(40, length(top))) {
  PedonRecord$new(site = list(id = "peat", drainage_class = "very poorly drained", country = "ID"),
    horizons = ensure_horizon_schema(data.table::data.table(
      designation = des, top_cm = top, bottom_cm = bottom, oc_pct = oc,
      bulk_density_g_cm3 = 0.2, munsell_hue_moist = "10YR",
      munsell_value_moist = 2, munsell_chroma_moist = 1)))
}

test_that("Organosol: a peat that may go on is undecided, not absent (audit C1)", {
  # open bottom
  p <- idk_peat(c(0, 30), c(30, NA))
  expect_true(is.na(idk_pass("organosol_idktn", p)))
  r <- classify_id_ktn2014(p, on_missing = "silent")
  expect_match(r$name, "^\\[Undecided in the Indonesian")
  expect_match(r$name, "Organosol \\(H\\)")
  expect_identical(r$evidence_grade, "C")
  # the description stops in the peat at 45 cm
  expect_true(is.na(idk_pass("organosol_idktn", idk_peat(c(0, 30), c(30, 45)))))
  # the peat stops at 45 cm over mineral soil: not an Organosol
  q <- idk_peat(c(0, 30, 45), c(30, 45, 100), des = c("H1", "H2", "Cg"), oc = c(40, 35, 0.5))
  expect_identical(idk_pass("organosol_idktn", q), FALSE)
  # the peat stops on rock at 45 cm: thinner over rock, an Organosol
  rk <- idk_peat(c(0, 30, 45), c(30, 45, 60), des = c("H1", "H2", "R"), oc = c(40, 35, NA))
  expect_identical(idk_pass("organosol_idktn", rk), TRUE)
})

test_that("Latosol: a B with an open bottom weighs to 125 cm (audit C2)", {
  p <- make_id_ktn2014_example("latosol")
  p$horizons <- p$horizons[1:2, ]
  p$horizons$bottom_cm[2] <- NA
  r <- soilKey:::latosol_idktn(p, kind = "latosol")
  expect_identical(r$passed, TRUE)
  expect_identical(r$evidence$structure, TRUE)
  expect_identical(r$evidence$consistence, TRUE)
})

test_that("no designations: the B is undecided, not absent (audit C3)", {
  p <- make_id_ktn2014_example("latosol")
  p$horizons$designation <- NA_character_
  expect_true(is.na(idk_pass("latosol_idktn", p, kind = "latosol")))
  r <- classify_id_ktn2014(p, on_missing = "silent")
  expect_match(r$name, "Latosol \\(L\\)")
  expect_false(identical(r$name, "[Not classified in the KTN 2014 (Edisi-1)]"))
  expect_identical(r$evidence_grade, "C")
  # no layer with the clay of a Latosol: FALSE even without designations
  q <- make_id_ktn2014_example("regosol")
  q$horizons$designation <- NA_character_
  expect_identical(idk_pass("latosol_idktn", q, kind = "latosol"), FALSE)
})

test_that("Andosol Melanik: a missing colour that could pass leaves it undecided (audit C4)", {
  p <- PedonRecord$new(site = list(id = "mel", parent_material = "volcanic ash", country = "ID"),
    horizons = ensure_horizon_schema(data.table::data.table(
      designation = c("A1", "A2", "A3", "Bw"), top_cm = c(0, 10, 35, 50), bottom_cm = c(10, 35, 50, 120),
      oc_pct = c(0, 8, 5, 4.5), munsell_hue_moist = c(NA, "10YR", NA, "10YR"),
      munsell_value_moist = c(NA, 2, NA, 4), munsell_chroma_moist = c(NA, 1, NA, 4))))
  expect_true(is.na(idk_pass("melanic_idktn", p)))
  data.table::set(p$horizons, c(1L, 3L), "munsell_hue_moist", c("10YR", "10YR"))
  data.table::set(p$horizons, c(1L, 3L), "munsell_value_moist", c(5, 2))
  data.table::set(p$horizons, c(1L, 3L), "munsell_chroma_moist", c(3, 1))
  expect_identical(idk_pass("melanic_idktn", p), TRUE)
})

test_that("vertic properties: cracks wider than 1 cm to 50 cm from the surface (p. 10; audit B3)", {
  vg <- function(w, d, des = c("A", "Bw", "Cg"))
    idk_with("gleisol", cracks_width_cm = c(w, w, NA), cracks_depth_cm = c(d, d, NA), designation = des,
             oc_pct = c(1.5, 0.4, 0.1), site = list(parent_material = "andesite"))
  expect_identical(idk_pass("vertic_idktn", vg(1.1, 50)), TRUE)
  expect_identical(idk_pass("vertic_idktn", vg(1, 60)), FALSE)
  expect_identical(idk_pass("vertic_idktn", vg(2, 49)), FALSE)
  expect_identical(idk_pass("vertic_idktn", make_id_ktn2014_example("gleisol")), FALSE)
  # no B horizon asked: an A-Cg Gleisol with cracks is Vertik
  expect_identical(idk_codes(vg(2, 60, c("A", "Cg1", "Cg2"))), c("G", "Gv"))
  expect_identical(idk_codes(vg(2, 60)), c("G", "Gv"))
  # cracks wider than 1 cm whose depth cannot be told: undecided
  op <- idk_with("gleisol", cracks_width_cm = c(2, NA, NA), cracks_depth_cm = NA_real_,
                 top_cm = c(0, 60, 100), bottom_cm = c(NA, 100, 130))
  expect_true(is.na(idk_pass("vertic_idktn", op)))
})

test_that("vitric Andosol material: more than 60 % (L2 p. 28; audit B4)", {
  gl <- function(v) idk_with("andosol", bulk_density_g_cm3 = NA_real_, volcanic_glass_pct = v)
  expect_identical(idk_pass("andosol_material_idktn", gl(61)), TRUE)
  # 60 % does not pass route (b), and route (a) is undecided with no bulk density
  expect_true(is.na(idk_pass("andosol_material_idktn", gl(60))))
})

test_that("Gleisol Fluvik reads recorded stratification, not flooding (audit A4)", {
  fl <- idk_with("gleisol", site = list(flood_frequency = "occasional"))
  expect_identical(idk_pass("fluvic_idktn", fl), FALSE)
  expect_identical(idk_codes(fl), c("G", "Ge"))
  st <- idk_with("gleisol", rows = 3L, stratification_pattern = "fine")
  expect_identical(idk_pass("fluvic_idktn", st), TRUE)
  expect_identical(idk_codes(st), c("G", "Gf"))
})

# --- the recommendations Hugo accepted on 2026-12-14 ---------------------------------------

test_that("Nitosol: weatherable minerals not measured count as below 10 %, grade C (item 43)", {
  r <- classify_id_ktn2014(make_id_ktn2014_example("nitosol"), on_missing = "silent")
  expect_identical(r$levels$code[1L], "N")
  w <- function(p) idk_pass("weatherable_idktn", p, min_pct = 10, max_top_cm = 50)
  expect_identical(w(make_id_ktn2014_example("nitosol")), FALSE)
  # measured: decides at 10 %
  expect_identical(w(idk_with("nitosol", weatherable_minerals_pct = 10)), TRUE)
  expect_identical(w(idk_with("nitosol", weatherable_minerals_pct = 9.9)), FALSE)
  # not measured on volcanic material: undecided
  expect_true(is.na(w(idk_with("nitosol", weatherable_minerals_pct = NA_real_,
                               site = list(parent_material = "andesite")))))
  # a CEC of the clay above 24 below the A within 50 cm: undecided
  # (the example has them measured; removed, a CEC of the clay of 30 in the Bt
  # within 50 cm leaves them undecided)
  expect_true(is.na(w(idk_with("nitosol", weatherable_minerals_pct = NA_real_))))
})

test_that("Nitosol read with unmeasured weatherable minerals is capped at grade C (item 43)", {
  # not measured, CEC of the clay below 16 in the Bt, no volcanic or young material
  p <- idk_with("nitosol", rows = 3:5, cec_cmol = c(8, 8, 8))
  p$horizons$weatherable_minerals_pct <- NA_real_
  expect_identical(idk_pass("weatherable_idktn", p, min_pct = 10, max_top_cm = 50), FALSE)
  r <- classify_id_ktn2014(p, on_missing = "silent")
  expect_identical(r$levels$code[1L], "N")
  expect_identical(r$evidence_grade, "C")
})

test_that("the sulfuric horizon is allowed in the Gleisol (item 44)", {
  acid <- idk_with("gleisol", rows = 2:3, ph_h2o = c(3.4, 3.2), jarosite_present = c(TRUE, TRUE),
                   bs_pct = c(20, 30))
  expect_identical(soilKey:::sulfuric_fao74(acid)$passed, TRUE)
  expect_identical(idk_codes(acid), c("G", "Gt"))
  expect_identical(idk_pass("only_horizons_idktn", make_id_ktn2014_example("gleisol"),
                            allowed = c("a_horizon", "histic_h", "cambic_b", "calcic", "gypsic", "sulfuric")), TRUE)
})

test_that("an albic E excludes the Podsolik only under the Planosol's conditions (item 39)", {
  # the podsolik example with its AB turned into an albic E, well drained
  e <- idk_with("podsolik", rows = 2L, designation = "E", munsell_value_moist = 6,
                munsell_chroma_moist = 2, munsell_value_dry = 7)
  expect_identical(idk_pass("albic_border_idktn", e), FALSE)
  expect_identical(idk_codes(e)[1L], "P")
  expect_identical(idk_codes(make_id_ktn2014_example("planosol"))[1L], "W")
})

test_that("the mollic and umbric A read the numbers of p. 9 (item 45)", {
  # Kambisol example with a dark A of 22 cm over a deep B: Molik by p. 9
  k <- function(a_bot, oc, bw_bot = 90) {
    idk_with("kambisol", top_cm = c(0, a_bot, bw_bot), bottom_cm = c(a_bot, bw_bot, 150),
             oc_pct = oc, munsell_value_moist = c(3, 4, 5), munsell_chroma_moist = c(2, 4, 4),
             munsell_value_dry = c(4, 6, 6))
  }
  mo <- function(p) idk_pass("dark_a_idktn", p, kind = "mollic")
  expect_identical(mo(k(22, c(2, 0.5, 0.2))), TRUE)
  expect_identical(soilKey:::mollic_a_fao74(k(22, c(2, 0.5, 0.2)))$passed, FALSE)
  expect_identical(idk_codes(k(22, c(2, 0.5, 0.2))), c("B", "Bm"))
  # 18 cm passes, 17 cm fails
  expect_identical(mo(k(18, c(2, 0.5, 0.2))), TRUE)
  expect_identical(mo(k(17, c(2, 0.5, 0.2))), FALSE)
  # OC 1.0 only 0.4 above the C: not mollic; 2.5 passes on its own
  expect_identical(mo(k(30, c(1, 0.8, 0.6))), FALSE)
  expect_identical(mo(k(30, c(2.5, 2.4, 2.3))), TRUE)
  # the umbric A asks more than 2.5 %
  u <- function(oc) idk_pass("dark_a_idktn", idk_with("kambisol", rows = 1L, bs_pct = 30, oc_pct = oc,
                                                     munsell_value_moist = 3, munsell_chroma_moist = 2),
                             kind = "umbric")
  expect_identical(u(2.6), TRUE)
  # colour value 4: not dark, ochric
  expect_identical(idk_pass("dark_a_idktn", idk_with("kambisol", rows = 1L, munsell_value_moist = 4),
                            kind = "ochric"), TRUE)
  # colour not recorded: undecided
  expect_true(is.na(mo(idk_with("kambisol", rows = 1L, munsell_value_moist = NA_real_,
                                oc_pct = 3))))
})

test_that("plinthite is above 5 % of concretions and gravel (item 46)", {
  pl <- function(p) idk_pass("plinthite_idktn", p, max_top_cm = 125)
  expect_identical(pl(idk_with("podsolik", rows = 4L, plinthite_pct = 5)), FALSE)
  expect_identical(pl(idk_with("podsolik", rows = 4L, plinthite_pct = 5.1)), TRUE)
  expect_identical(pl(idk_with("podsolik", rows = 3:4, ferric_nodules_pct = c(3, 3))), FALSE)
  expect_identical(pl(idk_with("podsolik", rows = 4L, ferric_nodules_pct = 20)), TRUE)
  expect_identical(pl(make_id_ktn2014_example("podsolik")), FALSE)
  expect_true(is.na(pl(idk_with("podsolik", rows = 4L, designation = "Btv"))))
  expect_identical(idk_codes(idk_with("podsolik", rows = 4L, plinthite_pct = 2)), c("P", "Pi"))
  expect_identical(idk_codes(idk_with("podsolik", rows = 3:4, ferric_nodules_pct = c(20, 20))), c("P", "Pp"))
  # 2 % plinthite no longer excludes the Latosol
  expect_identical(idk_codes(idk_with("latosol", rows = 3L, plinthite_pct = 2))[1L], "L")
})

test_that("v0.9.519: a cambic B of undesignated layers is undecided, not sure", {
  p <- make_id_ktn2014_example("umbrisol")
  p$horizons$designation <- NA_character_
  x <- soilKey:::.f74_ctx(p)
  st <- vapply(soilKey:::.idk_hz(x, "cambic_b")$units, function(u) u$status, NA)
  expect_true(length(st) > 0)
  expect_true(all(is.na(st)))
  # the designed profile keeps its sure answer
  q <- make_id_ktn2014_example("kambisol")
  y <- soilKey:::.f74_ctx(q)
  expect_true(any(vapply(soilKey:::.idk_hz(y, "cambic_b")$units, function(u) isTRUE(u$status), NA)))
})
