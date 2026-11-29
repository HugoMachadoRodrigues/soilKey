# v0.9.449: the fourth change of the SiBCS 2018 audit, the BDsolos loader
# (L1 to L9) and the contrast of the mottles in the caracter redoxico (B23).
# The CaCO3 equivalent and the calhaus are converted from g/kg, the
# electrical conductivity, Ca + Mg, the valor S, the contrast of the mottles
# and the second and third structure are read, the consistence is put in the
# classes of the schema, a range of mottles is read by its lower end, the
# phosphorus keeps its decimal commas, and litter layers measured upward lie
# above the mineral surface.

.l4_csv <- function() {
  q <- function(...) paste0(paste0('"', c(...), '"', collapse = ";"), ";")
  hdr <- q("C\u00f3digo PA", "UF", "Classifica\u00e7\u00e3o Atual",
           "S\u00edmbolo Horizonte", "Profundidade Superior", "Profundidade Inferior",
           "Grau de Desenvolvimento - 1\u00aa Ocorr\u00eancia",
           "Grau de Desenvolvimento - 2\u00aa Ocorr\u00eancia",
           "Tamanho - 1\u00aa Ocorr\u00eancia", "Tamanho - 2\u00aa Ocorr\u00eancia",
           "Forma - 1\u00aa Ocorr\u00eancia", "Forma - 2\u00aa Ocorr\u00eancia",
           "Grau de Consist\u00eancia - Seca", "Grau de Consist\u00eancia - \u00damida",
           "Mosqueado - Quantidade", "Mosqueado - Contraste",
           "Fra\u00e7\u00f5es da Amostra Total - Calhaus (g/Kg)",
           "Complexo Sortivo - Ca + Mg", "Complexo Sortivo - Pot\u00e1ssio",
           "Complexo Sortivo - S\u00f3dio",
           "Complexo Sortivo - Valor S (Ca2+,Mg2+,K+,Na+)",
           "F\u00f3sforo assimil\u00e1vel (mg/kg)", "Condutividade El\u00e9trica",
           "Equivalente de Carbonato de C\u00e1lcio")
  rows <- c(
    q("801", "PE", "x", "O1", "3",  "0",  "", "", "", "", "", "", "", "", "", "", "", "", "", "", "", "", "", ""),
    q("801", "PE", "x", "A",  "0",  "20", "Moderada", "", "Pequena", "", "Granular", "",
      "Dura a muito dura", "Fri\u00e1vel", "Pouca a comum", "Distinto", "150", "2,5", "0,2", "0,1", "2,8", "<1", "0,4", "15"),
    q("801", "PE", "x", "Bt", "20", "80", "Fraca", "Moderada", "Pequena", "M\u00e9dia",
      "Granular", "Blocos subangulares", "Muito dura", "Firme a fri\u00e1vel",
      "Comum:Pouca", "Difuso:Distinto", "0", "", "0,3", "0,1", "4,1", "45,3", "8,2", "160"))
  f <- tempfile(fileext = ".csv")
  writeLines(c("BDsolos", "", hdr, rows), f, useBytes = FALSE)
  f
}

test_that("the loader reads the columns of L1 to L9 and B23", {
  skip_on_cran()
  f <- .l4_csv(); on.exit(unlink(f), add = TRUE)
  p <- suppressMessages(suppressWarnings(load_bdsolos_csv(f, verbose = FALSE)))[[1]]
  h <- p$horizons
  # L7: the litter layer lies above the mineral surface
  expect_equal(h$top_cm, c(-3, 0, 20))
  expect_equal(h$bottom_cm, c(0, 20, 80))
  # L1, L9: g/kg to %
  expect_equal(h$caco3_pct, c(NA, 1.5, 16))
  expect_equal(h$cobbles_stones_wt_pct, c(NA, 15, 0))
  # L2, L4, L8
  expect_equal(h$ec_dS_m, c(NA, 0.4, 8.2))
  expect_equal(h$ca_mg_cmol, c(NA, 2.5, NA))
  expect_equal(h$sum_bases_cmol, c(NA, 2.8, 4.1))
  expect_true(all(is.na(h$ca_cmol)))
  expect_equal(h$p_mehlich1_mg_kg, c(NA, 1, 45.3))
  expect_true(all(is.na(h$p_mehlich3_mg_kg)))
  # L3: the consistence in the classes of the schema, a range by its weaker class
  expect_equal(h$rupture_resistance, c(NA, "hard", "very hard"))
  expect_equal(h$consistence_moist, c(NA, "friable", "friable"))
  # L5: the blocky second structure is the structure of the Bt
  expect_equal(h$structure_type, c(NA, "Granular", "Blocos subangulares"))
  expect_equal(h$structure_grade, c(NA, "Moderada", "Moderada"))
  expect_equal(h$structure_size, c(NA, "Pequena", "M\u00e9dia"))
  # L6: a range of mottles by its lower end; B23: the contrast, one per mottle
  expect_equal(h$redoximorphic_features_pct, c(NA, 1, 10))
  expect_equal(h$mottle_contrast, c(NA, "distinct", "faint; distinct"))
})

test_that("the readers of the loader", {
  skip_on_cran()
  expect_equal(soilKey:::.bdsolos_mosqueado_to_pct(
    c("Comum a abundante", "Abundante:Pouca", "Ausente", NA)), c(10, 30, NA, NA))
  expect_equal(soilKey:::.bdsolos_consistence(
    c("Solta a macia", "Extremamente dura", "xx", NA), "dry"),
    c("loose", "extremely hard", NA, NA))
  expect_equal(soilKey:::.bdsolos_consistence("Muito fri\u00e1vel a firme", "moist"),
               "very friable")
  expect_equal(soilKey:::.bdsolos_number(c("< 4,6", "x", "12")), c(4.6, NA, 12))
  expect_equal(soilKey:::.bdsolos_upward_layers(c(5, 3, 5535), c(3, 0, 55),
                                                c("O1", "O2", "B1tx"))$top,
               c(-5, -3, 5535))
})

.l4p <- function(...) {
  hz <- data.table::data.table(...)
  PedonRecord$new(site = list(id = "l4", country = "BR"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the caracter redoxico reads the contrast of the mottles (B23)", {
  skip_on_cran()
  r <- function(pct, ct) soilKey:::carater_redoxico(.l4p(
    designation = c("A", "Bt"), top_cm = c(0, 20), bottom_cm = c(20, 80),
    redoximorphic_features_pct = c(NA, pct), mottle_contrast = c(NA, ct)))$passed
  expect_true(r(10, "distinct"))
  expect_false(r(10, "faint"))
  expect_true(r(30, "faint"))
  expect_false(r(1, "prominent"))
  # common mottles whose contrast is not recorded: undecided
  expect_true(is.na(r(10, NA)))
  # abundant: any contrast
  expect_true(r(30, NA))
  # no mottles recorded: absent
  expect_false(r(NA, NA))
})

test_that("the sum of bases reads Ca + Mg, the valor S and V x T (L4)", {
  skip_on_cran()
  sb <- function(...) soilKey:::.sibcs_sum_bases(.l4p(top_cm = 0, bottom_cm = 20, ...)$horizons, 1L)
  expect_equal(sb(ca_cmol = 2, mg_cmol = 1, k_cmol = 0.2, na_cmol = 0.1)$value, 3.3)
  expect_equal(sb(ca_mg_cmol = 3, k_cmol = 0.2, na_cmol = 0.1)$source, "ca_mg")
  expect_equal(sb(sum_bases_cmol = 2.4, ca_cmol = 2)$value, 2.4)
  expect_equal(sb(bs_pct = 50, cec_cmol = 8)$value, 4)
  expect_true(is.na(sb(ca_cmol = 2)$value))
  # the caracter eutrico with Ca and Mg determined together
  p <- .l4p(designation = "Bw", top_cm = 20, bottom_cm = 80, ph_h2o = 6,
            ca_mg_cmol = 3, k_cmol = 0.2, na_cmol = 0.1)
  expect_true(soilKey:::carater_eutrico(p)$passed)
})

test_that("only litter layers are read upward, and only the B takes a later structure", {
  skip_on_cran()
  u <- soilKey:::.bdsolos_upward_layers(c(153, 44), c(0, 0), c("BC", "O1"))
  expect_equal(u$top, c(153, -44))
  st <- soilKey:::.bdsolos_structure_occurrences(
    type = c("Granular", "Granular"), grade = c("Moderada", "Fraca"),
    size = c("Pequena", "Pequena"),
    raw = list(structure_type_2_raw = c("Blocos subangulares", "Blocos subangulares"),
               structure_grade_2_raw = c(NA, "Moderada"),
               structure_size_2_raw = c(NA, "M\u00e9dia")),
    designation = c("A1", "Bt"))
  expect_equal(st$type, c("Granular", "Blocos subangulares"))
  expect_equal(st$grade, c("Moderada", "Moderada"))
})

test_that("a histico above the zero of the description is counted from the top of the soil", {
  skip_on_cran()
  p <- .l4p(designation = c("O1", "A", "Cg"), top_cm = c(-44, 0, 20),
            bottom_cm = c(0, 20, 100), oc_pct = c(15, 2, 0.5))
  r <- soilKey:::organossolo(p)
  expect_true(r$passed)
  expect_equal(r$evidence$within_80_cm, 44)
})
