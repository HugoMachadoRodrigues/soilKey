# v0.9.506 -- the Cuban soil classification (Clasificacion de los Suelos de
# Cuba 2015): agrupamientos, genetic types, subtypes and the computed part
# of the genus (inst/rules/cu2015; readings.yaml, items 1-37). Synthetic
# profiles only: the example makers, profiles just inside and just outside
# each criterion, and the diagnostic-profile formulas of the book.

.cu_set <- function(p, ..., site = list()) {
  p <- p$clone(deep = TRUE)
  h <- data.table::copy(p$horizons)
  a <- list(...)
  for (n in names(a)) {
    v <- a[[n]]
    if (length(v) == 1L) v <- rep(v, nrow(h))
    h[[n]] <- v
  }
  p$horizons <- ensure_horizon_schema(h)
  if (length(site)) p$site <- utils::modifyList(p$site, site)
  p
}
.cu_cls <- function(p) classify_cu2015(p, on_missing = "silent")
.cu_lv <- function(r, level) { l <- r$levels; if (is.null(l) || !any(l$level == level)) NA_character_ else l$code[l$level == level][1L] }

test_that("cu2015 is registered with its rule files", {
  s <- soilkey_systems()
  expect_true("cu2015" %in% s$id)
  r <- load_rules("cu2015")
  expect_length(r$groupings, 15L)
  expect_equal(vapply(r$groupings, function(g) g$code, ""),
               c("15", "14", "12", "10", "9", "8", "11", "1", "2", "3", "4", "5", "6", "7", "13"))
  expect_equal(sum(lengths(r$types)), 40L)
  tb <- soilKey:::.cu_tables()
  expect_length(tb$subtypes, 40L)
  expect_equal(sum(vapply(tb$subtypes, function(t) length(t$list), 0L)), 193L)
  # every adjective a subtype names is defined
  adj <- unique(unlist(lapply(tb$subtypes, function(t) lapply(t$list, function(s) s$adj))))
  expect_true(all(adj %in% names(tb$adjectives)))
  rd <- yaml::read_yaml(system.file("rules", "cu2015", "readings.yaml", package = "soilKey"))$readings
  expect_equal(vapply(rd, function(x) as.integer(x$item), 0L), 1:38)
  expect_equal(as.numeric(soilKey:::.system_get("cu2015")$order), 21)
  expect_true(all(vapply(rd, function(x) all(c("topic", "page", "decided", "reading") %in% names(x)), NA)))
})

test_that("each example keys to its agrupamiento, type, subtype and genus", {
  want <- c(
    tecnosol = "TEU h\u00e1plico, carbonatado",
    antrosol = "Antorg h\u00famico, sin carbonatos y \u00e9utrico",
    histosol = "Histosol S\u00e1prico h\u00eddrico, sin carbonatos",
    halomorfico = "SCHK subacu\u00e1tico, carbonatado",
    gleysol = "Gleysol H\u00famico esl\u00edtico, sin carbonatos",
    vertisol = "VP c\u00e1lcico, medianamente lavado",
    fluvisol = "FL mullido, carbonatado y \u00e9utrico",
    alitico = "ABAR h\u00famico desaturado",
    ferritico = "FRO h\u00famico desaturado",
    ferralitico = "FRR h\u00famico, \u00e9utrico",
    ferralico = "FRCR agrog\u00e9nico, \u00e9utrico",
    fersialitico = "FrsR h\u00e1plico, sin carbonatos y \u00e9utrico",
    pardo = "P mullido, sin carbonatos",
    humico_sialitico = "RN mullido y h\u00famico, carbonatado",
    poco_evolucionado = "AR h\u00e1plico, sin carbonatos y \u00e9utrico")
  grp <- c(tecnosol = "15", antrosol = "14", histosol = "12", halomorfico = "10", gleysol = "9",
           vertisol = "8", fluvisol = "11", alitico = "1", ferritico = "2", ferralitico = "3",
           ferralico = "4", fersialitico = "5", pardo = "6", humico_sialitico = "7", poco_evolucionado = "13")
  for (g in names(want)) {
    r <- .cu_cls(make_cu2015_example(g))
    expect_s3_class(r, "ClassificationResult")
    expect_identical(r$system_id, "cu2015")
    expect_identical(r$name, want[[g]], info = g)
    expect_identical(.cu_lv(r, "groupings"), grp[[g]], info = g)
    expect_true(is.character(r$trace$perfil_diagnostico), info = g)
  }
})

test_that("the main horizon follows the CEC of the clay at 20 and 30 (items 6, 7)", {
  base <- make_cu2015_example("ferralitico")
  # B clay 65 %: CEC 12.9 -> 19.8 cmol/kg clay (ferralitico); 13.0 -> 20 (ferralico)
  r <- .cu_cls(.cu_set(base, cec_cmol = c(14, 11, 12.9, 12.9, 9)))
  expect_identical(.cu_lv(r, "groupings"), "3")
  r <- .cu_cls(.cu_set(base, cec_cmol = c(14, 11, 13, 13, 9)))
  expect_identical(.cu_lv(r, "groupings"), "4")
  # 30 cmol/kg clay is still ferralico; above 30 is neither (no free Fe, red: fersialitico)
  r <- .cu_cls(.cu_set(base, cec_cmol = c(14, 11, 19.5, 19.5, 9)))
  expect_identical(.cu_lv(r, "groupings"), "4")
  r <- .cu_cls(.cu_set(base, cec_cmol = c(14, 11, 19.6, 19.6, 9)))
  expect_identical(.cu_lv(r, "groupings"), "5")
  # CEC missing: the ferralitico is undecided and the name is provisional
  r <- .cu_cls(.cu_set(base, cec_cmol = NA_real_))
  expect_true(any(grepl("groupings:3", r$provisional_because)) || is.na(.cu_lv(r, "groupings")))
  # ferralitico needs blocky or polyhedral structure (decisive)
  m <- soilKey:::.cu_main(.cu_set(base, structure_type = "massive"))
  expect_false(any(m$fral %in% TRUE))
  # a measured 2:1 clay refutes it (confirmatory)
  m <- soilKey:::.cu_main(.cu_set(base, clay_mineralogy = "smectite"))
  expect_false(any(m$fral %in% TRUE))
})

test_that("alitico needs Al saturation above 50 % and pH KCl 4.5 or less (item 8)", {
  base <- make_cu2015_example("alitico")
  r <- .cu_cls(base)
  expect_identical(.cu_lv(r, "types"), "ABAR")
  # Al exactly 50 % of Al + bases fails
  bases <- c(1, 0.3, 0.3, 0.3) + c(0.5, 0.2, 0.2, 0.2) + 0.1 + 0.05
  expect_false(isTRUE(alitico_cu2015(.cu_set(base, al_cmol = bases))$passed))
  expect_true(isTRUE(alitico_cu2015(.cu_set(base, al_cmol = bases * 1.05))$passed))
  expect_false(isTRUE(alitico_cu2015(.cu_set(base, ph_kcl = 4.6))$passed))
  expect_true(isTRUE(alitico_cu2015(.cu_set(base, ph_kcl = 4.5))$passed))
  # all five types need an argilico: without one the name stops at Aliticos
  r <- .cu_cls(.cu_set(base, clay_pct = 35, silt_pct = 20, sand_pct = 45))
  expect_identical(.cu_lv(r, "groupings"), "1")
  expect_true(is.na(.cu_lv(r, "types")))
  expect_true(any(grepl("item 2", r$warnings)))
})

test_that("the colour classes of item 9 decide the types", {
  base <- make_cu2015_example("ferralitico")
  r <- .cu_cls(.cu_set(base, munsell_hue_moist = c("2.5YR", "2.5YR", "7.5YR", "7.5YR", "7.5YR"),
                       munsell_value_moist = c(3, 4, 5, 5, 5), munsell_chroma_moist = c(4, 6, 6, 6, 6)))
  # yellow without an argilico: no FRA type (item 2)
  expect_identical(.cu_lv(r, "groupings"), "3")
  expect_true(is.na(.cu_lv(r, "types")))
  # 7.5YR with chroma 4: no colour class, the ferralitico is undecided
  x <- soilKey:::.cu_x(.cu_set(base, munsell_hue_moist = "7.5YR", munsell_chroma_moist = 4))
  expect_true(all(is.na(soilKey:::.cu_colour(x, 3:4, "amarillo"))))
  # rojo oscuro: value 3 yes, value 4 no
  x <- soilKey:::.cu_x(.cu_set(base, munsell_value_moist = c(3, 3, 3, 4, 4)))
  expect_equal(soilKey:::.cu_colour(x, c(3, 4), "rojo_oscuro"), c(TRUE, FALSE))
})

test_that("fersialitico and sialico: free Fe decides, the colour stands in at grade C (item 11)", {
  fs <- make_cu2015_example("fersialitico")
  r <- .cu_cls(fs)
  expect_identical(.cu_lv(r, "groupings"), "5")
  expect_identical(r$evidence_grade, "A")
  # free/total Fe 75 % (above 60): not fersialitico; not sialico (free Fe above 3)
  r <- .cu_cls(.cu_set(fs, fe_total_pct = c(8, 6, 8.5, NA)))
  expect_false(identical(.cu_lv(r, "groupings"), "5"))
  # without free Fe the red B stands in, flagged, grade C at most
  r <- .cu_cls(.cu_set(fs, fe_dcb_pct = NA_real_, fe_total_pct = NA_real_))
  expect_identical(.cu_lv(r, "groupings"), "5")
  expect_identical(r$evidence_grade, "C")
  expect_true(any(grepl("item 11", r$warnings)))
  pd <- make_cu2015_example("pardo")
  r <- .cu_cls(.cu_set(pd, fe_dcb_pct = NA_real_, fe_total_pct = NA_real_))
  expect_identical(.cu_lv(r, "groupings"), "6")
  expect_identical(r$evidence_grade, "C")
  # the parent rock decides Pardo against Pardo Grisaceo (item 25)
  expect_identical(.cu_lv(.cu_cls(.cu_set(pd, site = list(parent_material = "granite"))), "types"), "PG")
  r <- .cu_cls(.cu_set(pd, site = list(parent_material = NA)))
  expect_identical(.cu_lv(r, "groupings"), "6")
  expect_true(is.na(.cu_lv(r, "types")))
})

test_that("the vertico horizon needs 60 cm with clay above 40 % and slickensides (item 12)", {
  v <- make_cu2015_example("vertisol")
  expect_true(isTRUE(vertisol_cu2015(v)$passed))
  # 59 cm of the vertic rows: fails
  expect_false(isTRUE(vertisol_cu2015(.cu_set(v, top_cm = c(0, 20, 60, 79), bottom_cm = c(20, 60, 79, 150)))$passed))
  # clay 40 % is not above 40
  expect_false(isTRUE(vertisol_cu2015(.cu_set(v, clay_pct = c(55, 40, 40, 50)))$passed))
  # slickensides not recorded: absent
  expect_false(isTRUE(vertisol_cu2015(.cu_set(v, slickensides = NA_character_))$passed))
  # recorded small prisms refute (confirmatory)
  expect_false(isTRUE(vertisol_cu2015(.cu_set(v, ped_size_max_mm = c(30, 50, 50, NA)))$passed))
  # VP / VC by chroma and value of the thickest vertic row
  expect_identical(.cu_lv(.cu_cls(.cu_set(v, munsell_chroma_moist = 3, munsell_value_moist = 3)), "types"), "VC")
})

test_that("the salico thresholds follow the texture (item 13)", {
  s <- make_cu2015_example("halomorfico")
  ok <- function(salt, clay, sand) isTRUE(halomorfico_cu2015(.cu_set(s, soluble_salts_pct = salt,
                 ec_dS_m = NA_real_, clay_pct = clay, sand_pct = sand, silt_pct = 100 - clay - sand,
                 na_cmol = 0.5))$passed)
  expect_false(ok(1.0, 45, 25)); expect_true(ok(1.01, 45, 25))     # clayey: above 1 %
  expect_true(ok(0.8, 32, 35)); expect_false(ok(0.79, 32, 35))     # clay loam: 0.8 % or more
  expect_true(ok(0.61, 5, 85)); expect_false(ok(0.6, 5, 85))       # sand: above 0.6 %
  # EC of 15 dS/m or more
  expect_true(isTRUE(halomorfico_cu2015(.cu_set(s, soluble_salts_pct = NA_real_, ec_dS_m = 15, na_cmol = 0.5))$passed))
  # an EC measured or bounded below 15 dS/m rules the salt route out (item 13)
  expect_false(isTRUE(halomorfico_cu2015(.cu_set(s, soluble_salts_pct = 2, ec_dS_m = 14.9, na_cmol = 0.5))$passed))
  expect_false(isTRUE(halomorfico_cu2015(.cu_set(s, soluble_salts_pct = 2, ec_dS_m = NA_real_,
                                                 ec_max_dS_m = 4, na_cmol = 0.5))$passed))
  # nothing measured: undecided
  expect_true(is.na(halomorfico_cu2015(.cu_set(s, soluble_salts_pct = NA_real_, ec_dS_m = NA_real_,
                                                    na_cmol = NA_real_, ca_cmol = NA_real_))$passed))
})

test_that("histico by organic C and clay; Histosol types by fibre (item 15)", {
  h <- make_cu2015_example("histosol")
  # clay 20 %: 14 % C is the threshold
  expect_true(isTRUE(histosol_cu2015(.cu_set(h, oc_pct = c(14, 14, 2)))$passed))
  expect_false(isTRUE(histosol_cu2015(.cu_set(h, oc_pct = c(13.9, 13.9, 2)))$passed))
  expect_identical(.cu_lv(.cu_cls(.cu_set(h, fiber_content_unrubbed_pct = c(70, 70, NA))), "types"), "HF")
  expect_identical(.cu_lv(.cu_cls(.cu_set(h, fiber_content_unrubbed_pct = c(40, 40, NA))), "types"), "HM")
  # fibre not recorded: no type
  expect_true(is.na(.cu_lv(.cu_cls(.cu_set(h, fiber_content_unrubbed_pct = NA_real_)), "types")))
})

test_that("humus of the A: 4 % OM over 20 cm, 6 % for hiperhumico (item 14)", {
  f <- make_cu2015_example("ferralitico")
  # OM = 1.724 x C: C 2.32 -> 4.0 %, C 2.31 -> 3.98 %
  hu <- function(c1, c2 = c1, bs = 80) soilKey:::.cu_humus(.cu_set(f, oc_pct = c(c1, c2, 0.7, 0.4, 0.2), bs_pct = c(bs, 70, 65, 60, 55)))
  expect_true(isTRUE(hu(2.33)$h)); expect_false(isTRUE(hu(2.31)$h))
  expect_true(isTRUE(hu(3.5)$h1)); expect_false(isTRUE(hu(3.48)$h1))
  expect_true(isTRUE(hu(2.4, bs = 40)$hd)); expect_false(isTRUE(hu(2.4, bs = 40)$h))
  # hiperhumico wins over humico (item 5)
  expect_identical(.cu_cls(.cu_set(f, oc_pct = c(4, 3.8, 0.7, 0.4, 0.2)))$name, "FRR hiperh\u00famico, \u00e9utrico")
})

test_that("the diagnostic-profile cases of the book: FRRL humico, FRRL and FRR agrogenico", {
  f <- .cu_set(make_cu2015_example("ferralitico"), clay_pct = c(35, 38, 55, 55, 50), sand_pct = c(50, 47, 30, 30, 35),
               site = list(groundwater_depth_cm = 400))
  r <- .cu_cls(f)
  expect_identical(.cu_lv(r, "types"), "FRRL")
  expect_identical(r$name, "FRRL h\u00famico, \u00e9utrico")
  expect_match(r$trace$perfil_diagnostico, "^Ah-AB-B1tfral-B2tfral-C$")
  ag <- .cu_set(f, designation = c("Ap", "AB", "B1", "B2", "C"), oc_pct = c(1.2, 0.9, 0.7, 0.4, 0.2),
                structure_type = c("subangular blocky", "subangular blocky", "subangular blocky", "subangular blocky", "massive"),
                structure_size = c("coarse", NA, NA, NA, NA))
  r <- .cu_cls(ag)
  expect_identical(r$name, "FRRL agrog\u00e9nico, \u00e9utrico")
  expect_match(r$trace$perfil_diagnostico, "^Aag-")
  # agrogenico wins over humico (item 5)
  expect_identical(.cu_cls(.cu_set(ag, oc_pct = c(2.6, 1.4, 0.7, 0.4, 0.2)))$name, "FRRL agrog\u00e9nico, \u00e9utrico")
  frr <- .cu_set(make_cu2015_example("ferralitico"), designation = c("Ap", "AB", "B1", "B2", "C"),
                 oc_pct = c(1.2, 0.9, 0.7, 0.4, 0.2), structure_size = c("very coarse", NA, NA, NA, NA),
                 structure_type = c("angular blocky", "subangular blocky", "subangular blocky", "subangular blocky", "massive"))
  r <- .cu_cls(frr)
  expect_identical(r$name, "FRR agrog\u00e9nico, \u00e9utrico")
  expect_identical(r$trace$perfil_diagnostico, "Aag-AB-B1fral-B2fral-C")
  # agrogenico resting on soilKey's 20 mm threshold (item 34): grade C
  r <- .cu_cls(.cu_set(frr, structure_size = NA_character_, ped_size_max_mm = c(25, NA, NA, NA, NA)))
  expect_identical(r$name, "FRR agrog\u00e9nico, \u00e9utrico")
  expect_identical(r$evidence_grade, "C")
  expect_true(any(grepl("item 34", r$warnings)))
  # cultivation without the morphology recorded: agrogenico undecided, no subtype
  r <- .cu_cls(.cu_set(frr, structure_size = NA_character_))
  expect_true(is.na(.cu_lv(r, "subtypes")))
  expect_true(any(grepl("Subtype undecided", r$warnings)))
  # no history recorded: absent, with a note (item 23)
  r <- .cu_cls(.cu_set(frr, designation = c("A", "AB", "B1", "B2", "C")))
  expect_true(any(grepl("item 23", r$warnings)))
})

test_that("the subtype list is closed (item 3) and haplico only where listed", {
  f <- make_cu2015_example("ferralitico")
  # humico and nodular: FRR has no 'humico y nodular ferruginoso'
  r <- .cu_cls(.cu_set(f, ferric_nodules_pct = c(0, 0, 20, 0, 0)))
  expect_identical(r$name, "Ferral\u00edtico Rojo")
  expect_true(any(grepl("not a combination listed", r$warnings)))
  # nodules 10 % and 50 % count, 9 % and 51 % do not (item 21)
  x <- soilKey:::.cu_x(.cu_set(f, ferric_nodules_pct = c(9, 10, 50, 51, 0)))
  expect_equal(soilKey:::.cu_nodular_rows(x), c(FALSE, TRUE, TRUE, FALSE, FALSE))
  # haplico: nothing passes
  r <- .cu_cls(.cu_set(f, oc_pct = c(1.2, 0.9, 0.7, 0.4, 0.2)))
  expect_identical(r$name, "FRR h\u00e1plico, \u00e9utrico")
  # compactado measured: FRR humico y compactado
  r <- .cu_cls(.cu_set(f, penetration_resistance_kpa = c(400, 500, 1600, 900, 900)))
  expect_identical(r$name, "FRR h\u00famico y compactado, \u00e9utrico")
  # compactado not measured: undecided, and it matters
  r <- .cu_cls(.cu_set(f, penetration_resistance_kpa = NA_real_))
  expect_true(is.na(.cu_lv(r, "subtypes")))
})

test_that("genus: carbonate leaching and eutric or dystric at 50 % (items 18, 22, 31)", {
  x <- function(p) soilKey:::.cu_x(p)
  f <- make_cu2015_example("fersialitico")
  expect_identical(soilKey:::.cu_saturation_genus(x(.cu_set(f, bs_pct = c(90, 50, 85, NA)))), "\u00e9utrico")
  expect_identical(soilKey:::.cu_saturation_genus(x(.cu_set(f, bs_pct = c(90, 49.9, 85, NA)))), "d\u00edstrico")
  expect_identical(soilKey:::.cu_carbonate_genus(x(.cu_set(f, caco3_pct = c(2, 0, 0, NA)))), "carbonatado")
  expect_identical(soilKey:::.cu_carbonate_genus(x(.cu_set(f, caco3_pct = c(1, 3, 0, NA)))), "medianamente lavado")
  expect_identical(soilKey:::.cu_carbonate_genus(x(.cu_set(f, caco3_pct = c(0, 0, 5, NA)))), "lavado")
  expect_true(is.na(soilKey:::.cu_carbonate_genus(x(.cu_set(f, caco3_pct = c(0, NA, 0, NA))))))
  # carbonate not measured: the field reaction stands in
  expect_identical(soilKey:::.cu_carbonate_genus(x(.cu_set(f, caco3_pct = NA_real_,
    effervescence_class = c("strong", "none", "none", NA)))), "carbonatado")
})

test_that("gleyic depths 50, 80 and 200 cm (item 16)", {
  g <- make_cu2015_example("gleysol")
  expect_identical(.cu_lv(.cu_cls(g), "groupings"), "9")
  # gley from 60 cm: not a Gleysol
  r <- .cu_cls(.cu_set(g, top_cm = c(0, 60, 90), bottom_cm = c(60, 90, 150)))
  expect_false(identical(.cu_lv(r, "groupings"), "9"))
})

test_that("Poco Evolucionados: Arenosol, Litosol, Protorrendzina by the rock (items 19, 20, 25)", {
  a <- make_cu2015_example("poco_evolucionado")
  expect_identical(.cu_lv(.cu_cls(a), "types"), "AR")
  # loamy sand counts, sandy loam does not
  expect_identical(.cu_lv(.cu_cls(.cu_set(a, clay_pct = 12, silt_pct = 10, sand_pct = 78)), "types"), NA_character_)
  lit <- PedonRecord$new(site = list(id = "lt", parent_material = "andesite", absent_unless_recorded = TRUE),
    horizons = ensure_horizon_schema(data.table::data.table(designation = c("A", "R"), top_cm = c(0, 25),
      bottom_cm = c(25, 60), clay_pct = c(20, NA), silt_pct = c(30, NA), sand_pct = c(50, NA), oc_pct = c(1.5, NA),
      cec_cmol = c(15, NA), bs_pct = c(80, NA), munsell_hue_moist = c("10YR", NA), munsell_value_moist = c(4, NA),
      munsell_chroma_moist = c(3, NA), redoximorphic_features_pct = c(0, NA), soluble_salts_pct = c(0.05, NA),
      ec_dS_m = c(0.3, NA), structure_type = c("granular", NA), caco3_pct = c(0, NA))))
  expect_identical(.cu_lv(.cu_cls(lit), "types"), "LT")
  r <- .cu_cls(.cu_set(lit, site = list(parent_material = "limestone")))
  expect_identical(.cu_lv(r, "types"), "PRD")
  # rock at 50 cm is no lithic contact
  r <- .cu_cls(.cu_set(lit, top_cm = c(0, 50), bottom_cm = c(50, 80)))
  expect_true(is.na(.cu_lv(r, "types")))
})

test_that("missing data rules and the formula as output (items 4, 28)", {
  f <- make_cu2015_example("ferralitico")
  # a diagnostic code in a designation is no proof
  r <- .cu_cls(.cu_set(f, designation = c("Ah", "AB", "B1fral", "B2fral", "Cfral"), cec_cmol = NA_real_))
  expect_false(identical(r$evidence_grade, "A") && identical(.cu_lv(r, "groupings"), "3") &&
                 !length(r$provisional_because))
  # no designations: a warning, and the formula is not written
  r <- .cu_cls(.cu_set(f, designation = NA_character_))
  expect_true(any(grepl("No horizon designations", r$warnings)))
  expect_true(is.na(r$trace$perfil_diagnostico))
})
