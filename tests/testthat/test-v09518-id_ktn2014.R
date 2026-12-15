# =============================================================================
# v0.9.518 (Hugo, 2026-12-14, id_ktn2014) -- the Indonesian national soil
# classification, 2014 edition (Subardja et al. 2014, Petunjuk Teknis
# Klasifikasi Tanah Nasional, Edisi-1). Synthetic profiles only: the
# examples key to their Jenis and Macam, and the numbers of the text are
# tested just inside and just outside.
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
               planosol = c("W", "We"), podsol = c("Z", "Zo"), oksisol = c("O", "Or"),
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
  expect_false(identical(idk_codes(at(21))[1L], "I"))
})

test_that("Organosol: 50 cm of H horizon (item 12)", {
  at <- function(d) idk_with("organosol", bottom_cm = c(30, d, 130), top_cm = c(0, 30, d))
  expect_true(isTRUE(idk_pass("organosol_idktn", at(51))))
  expect_false(isTRUE(idk_pass("organosol_idktn", at(49))))
})

test_that("Organosol Fibrik, Hemik, Saprik read the unrubbed fibre (item 28)", {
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
  expect_true(isTRUE(idk_pass("andosol_material_idktn", bd(0.89))))
  expect_false(isTRUE(idk_pass("andosol_material_idktn", bd(0.91))))
  # 0.87 passes here and fails the 0.85 of 1974
  expect_true(isTRUE(idk_pass("andosol_material_idktn", bd(0.87))))
  expect_false(isTRUE(soilKey:::andosol_material_fao74(bd(0.87))$passed))
})

test_that("Andosol Eutrik and Distrik split at 50 % at 25-100 cm", {
  bs <- function(v) idk_with("andosol", bs_pct = c(30, v, v))
  expect_true(isTRUE(idk_pass("fao74_idktn", bs(49), test = "bs_window", lt = 50, top = 25,
                              bottom = 100, mode = "some")))
  expect_false(isTRUE(idk_pass("fao74_idktn", bs(50), test = "bs_window", lt = 50, top = 25,
                               bottom = 100, mode = "some")))
})

test_that("Podsolik and Mediteran split at a base saturation of 35 % (item 4)", {
  expect_identical(idk_codes(idk_with("podsolik", bs_pct = 34))[1L], "P")
  expect_identical(idk_codes(idk_with("podsolik", bs_pct = 35))[1L], "M")
  expect_identical(idk_codes(idk_with("mediteran", bs_pct = 36))[1L], "M")
})

test_that("Latosol and Molisol: clay 40 and 60 %, base saturation 50 % (items 5, 18)", {
  lat <- function(cl) idk_with("latosol", rows = 2:4, clay_pct = rep(cl, 3), sand_pct = rep(82 - cl, 3))
  expect_true(isTRUE(idk_pass("latosol_idktn", lat(41), kind = "latosol")))
  expect_false(isTRUE(idk_pass("latosol_idktn", lat(39), kind = "latosol")))
  mol <- function(cl) idk_with("molisol", rows = 2:4, clay_pct = rep(cl, 3), sand_pct = rep(82 - cl, 3))
  expect_true(isTRUE(idk_pass("latosol_idktn", mol(61), kind = "molisol")))
  expect_false(isTRUE(idk_pass("latosol_idktn", mol(59), kind = "molisol")))
  expect_false(isTRUE(idk_pass("latosol_idktn", idk_with("molisol", rows = 3L, bs_pct = 49),
                               kind = "molisol")))
  # a clear boundary inside the B, or a contact within 150 cm, fails
  expect_false(isTRUE(idk_pass("latosol_idktn", idk_with("latosol", rows = 2L, boundary_distinctness = "clear"),
                               kind = "latosol")))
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
  expect_true(isTRUE(st$passed))
  expect_gt(st$evidence$stock_kg_m2, 12)
  expect_identical(idk_codes(hum), c("B", "Bh"))
  low <- idk_with("kambisol", oc_pct = c(1.5, 0.8, 0.3))
  expect_false(isTRUE(soilKey:::oc_stock_idktn(low)$passed))
  nobd <- idk_with("kambisol", oc_pct = c(2, 1, 0.5), bulk_density_g_cm3 = NA_real_)
  expect_true(is.na(soilKey:::oc_stock_idktn(nobd)$passed))
  expect_identical(idk_codes(nobd), "B")
})

test_that("Grumusol: an irrigated site without recorded cracks is undecided (item 21)", {
  irr <- idk_with("grumusol", cracks_width_cm = NA_real_, cracks_depth_cm = NA_real_,
                  site = list(irrigated = TRUE))
  expect_true(is.na(idk_pass("grumusol_idktn", irr)))
  expect_true(isTRUE(idk_pass("grumusol_idktn", make_id_ktn2014_example("grumusol"))))
  pel <- idk_with("grumusol", rows = 1:2, munsell_chroma_moist = c(1, 1))
  expect_identical(idk_codes(pel), c("V", "Vp"))
})

test_that("Nitosol excludes the ortoksik CEC of the clay of 16 to 24 (item 19)", {
  ort <- idk_with("nitosol", rows = 3:5, cec_cmol = c(12, 12, 11))
  expect_false(identical(idk_codes(ort)[1L], "N"))
  expect_identical(idk_codes(make_id_ktn2014_example("nitosol"))[1L], "N")
})

test_that("Gleisol Hidrik needs the n value (item 36)", {
  expect_identical(idk_codes(idk_with("gleisol", n_value = c(0.8, 0.9, 1))), c("G", "Gw"))
  expect_identical(idk_codes(idk_with("gleisol", n_value = c(0.7, 0.7, 0.7))), c("G", "Ge"))
  expect_identical(idk_codes(idk_with("gleisol", n_value = NA_real_)), "G")
})

test_that("Lateritik: 30 % plinthite and iron concretions; not classified otherwise (items 6, 10)", {
  expect_identical(idk_codes(idk_with("lateritik", ferric_nodules_pct = c(5, 31, 20, 5)))[1L], "C")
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
  expect_true(isTRUE(idk_pass("texture_idktn", make_id_ktn2014_example("regosol"), coarse = TRUE)))
  expect_false(isTRUE(idk_pass("texture_idktn", make_id_ktn2014_example("aluvial"), coarse = TRUE)))
  expect_true(isTRUE(idk_pass("texture_idktn", make_id_ktn2014_example("aluvial"), coarse = FALSE)))
  # the Regosol without its ECEC: Regosol or Arenosol, undecided
  r <- classify_id_ktn2014(idk_with("regosol", ecec_cmol = NA_real_), on_missing = "silent")
  expect_match(r$name, "Regosol \\(R\\), Arenosol \\(Q\\), or not classified")
})

test_that("Arenosol Luvik reads lamellae (item 30)", {
  p <- idk_with("arenosol", lamellae_cumulative_cm = c(NA, NA, 8))
  expect_true(isTRUE(idk_pass("lamellae_idktn", p)))
  expect_false(isTRUE(idk_pass("lamellae_idktn", make_id_ktn2014_example("arenosol"))))
})

test_that("the oxic B reads the CEC of the clay by NH4OAc only, 30 cm thick (item 14)", {
  p <- make_id_ktn2014_example("oksisol")
  expect_true(isTRUE(idk_pass("b_horizon_idktn", p, kind = "oxic_b")))
  hi <- idk_with("oksisol", rows = 2:4, cec_cmol = c(10, 10, 10))
  expect_false(isTRUE(idk_pass("b_horizon_idktn", hi, kind = "oxic_b")))
})

test_that("the B horizons are 25 cm thick (item 14)", {
  thin <- idk_with("kambisol", top_cm = c(0, 20, 44), bottom_cm = c(20, 44, 130))
  expect_false(isTRUE(idk_pass("b_horizon_idktn", thin, kind = "cambic_b")))
  expect_true(isTRUE(idk_pass("b_horizon_idktn", make_id_ktn2014_example("kambisol"), kind = "cambic_b")))
})

test_that("the result names the Jenis in rsg_or_order", {
  r <- classify_id_ktn2014(make_id_ktn2014_example("podsol"), on_missing = "silent")
  expect_s3_class(r, "ClassificationResult")
  expect_identical(r$rsg_or_order, "Podsol")
})
