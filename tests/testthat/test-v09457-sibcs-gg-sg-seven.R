# v0.9.457: the ninth change of the SiBCS 2018 audit, the great groups and
# subgroups of the Espodossolos, Gleissolos, Neossolos, Organossolos,
# Planossolos, Plintossolos and Vertissolos (E3 to E28; readings R26 a, R27 a,
# R28 a).

.h9 <- function(designation, top, bottom, ..., site = list()) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = utils::modifyList(list(id = "h9", country = "BR"), site),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the great groups read their own sections (E3, E10 to E12, R26 a)", {
  skip_on_cran()
  g <- .h9(c("A", "Cg1", "Cg2", "Cg3"), c(0, 20, 60, 110), c(20, 60, 110, 150),
           bs_pct = c(70, 30, 30, 80))
  # B and/or C within 100 cm: the two Cg of V 30 make the greater part
  expect_true(soilKey:::distrofico(g, section = "bc_100")$passed)
  l <- .h9(c("A", "R"), c(0, 30), c(30, 40), bs_pct = c(60, NA))
  expect_true(soilKey:::eutrofico(l, section = "all_50")$passed)
  # the Regoliticos read the C within 150 cm, undecided without a C
  r <- .h9(c("A", "Bi"), c(0, 20), c(20, 80), bs_pct = c(60, 60))
  expect_true(is.na(soilKey:::eutrofico(r, section = "c_150")$passed))
  rules <- load_rules("sibcs5")
  rr <- Filter(function(x) x$code == "RRe", rules$grandes_grupos$RR)[[1]]
  expect_equal(rr$tests$all_of[[1]]$eutrofico$section, "c_150")
})

test_that("the Planossolos read the B within 150 cm, or 200 when it begins deeper (E4)", {
  skip_on_cran()
  p <- .h9(c("A", "E", "Btg"), c(0, 60, 160), c(60, 160, 220), bs_pct = c(20, 20, 70))
  sec <- soilKey:::.sibcs_named_section(p, "b_150")
  expect_equal(sec$limit_cm, 200)
  expect_true(soilKey:::eutrofico(p, section = "b_150")$passed)
})

test_that("the Espodossolos great groups read the depth of the B espodico (E5)", {
  skip_on_cran()
  local_mocked_bindings(B_espodico = function(pedon, ...) DiagnosticResult$new(
    name = "B_espodico", passed = TRUE, layers = 3L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  shallow <- .h9(c("A", "E", "Bh"), c(0, 30, 120), c(30, 120, 180))
  deep <- .h9(c("A", "E", "Bh"), c(0, 30, 250), c(30, 250, 300))
  expect_true(soilKey:::carater_espodico_profundo(shallow, min_top_cm = -1, max_top_cm = 200)$passed)
  expect_false(soilKey:::carater_espodico_profundo(shallow)$passed)
  expect_true(soilKey:::carater_espodico_profundo(deep)$passed)
})

test_that("the hydromorphic Espodossolos have the test of their subordem (E6, R28 a)", {
  skip_on_cran()
  local_mocked_bindings(B_espodico = function(pedon, ...) DiagnosticResult$new(
    name = "B_espodico", passed = TRUE, layers = 3L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  mottled <- .h9(c("A", "E", "Bs"), c(0, 20, 60), c(20, 60, 120),
                 redoximorphic_features_pct = c(NA, NA, 10))
  expect_true(soilKey:::carater_hidromorfico(mottled, subordem = "ferri")$passed)
  expect_false(soilKey:::carater_hidromorfico(mottled, subordem = "humi")$passed)
  eg <- .h9(c("A", "Eg", "Bh"), c(0, 20, 60), c(20, 60, 120))
  expect_true(soilKey:::carater_hidromorfico(eg, subordem = "humi")$passed)
})

test_that("the arenicos of the Espodossolos read the texture to the top of the B espodico (E7)", {
  skip_on_cran()
  local_mocked_bindings(B_espodico = function(pedon, ...) DiagnosticResult$new(
    name = "B_espodico", passed = TRUE, layers = 3L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- function(top) .h9(c("A", "E", "Bh"), c(0, 20, top), c(20, top, top + 40),
                         clay_pct = c(3, 2, 6), silt_pct = c(4, 3, 5))
  expect_true(soilKey:::carater_arenico_espodico(p(80))$passed)
  expect_false(soilKey:::carater_arenico_espodico(p(140))$passed)
  expect_true(soilKey:::carater_arenico_espodico(p(140), min_depth_cm = 100,
                                                 max_depth_cm = 200, lower_inclusive = FALSE)$passed)
})

test_that("the Gleissolos cambissolicos read a B layer inside the glei (E9, R27 a)", {
  skip_on_cran()
  local_mocked_bindings(
    horizonte_glei = function(pedon) DiagnosticResult$new(
      name = "horizonte_glei", passed = TRUE, layers = 2:3, evidence = list(),
      missing = character(0), reference = "test"),
    B_textural = function(pedon) DiagnosticResult$new(
      name = "B_textural", passed = FALSE, layers = integer(0), evidence = list(),
      missing = character(0), reference = "test"),
    .package = "soilKey")
  p <- .h9(c("A", "Big", "Cg"), c(0, 20, 50), c(20, 50, 120))
  expect_true(soilKey:::carater_bi_glei(p)$passed)
  q <- .h9(c("A", "Cg1", "Cg2"), c(0, 20, 50), c(20, 50, 120))
  expect_false(soilKey:::carater_bi_glei(q)$passed)
})

test_that("the Gleissolos argissolicos read a B textural with no abrupt change, or a Bi with the carater argiluvico (E9)", {
  skip_on_cran()
  local_mocked_bindings(
    B_textural = function(pedon) DiagnosticResult$new(
      name = "B_textural", passed = TRUE, layers = 2L, evidence = list(),
      missing = character(0), reference = "test"),
    mudanca_textural_abrupta = function(pedon, ...) DiagnosticResult$new(
      name = "mudanca_textural_abrupta", passed = TRUE, layers = 2L, evidence = list(),
      missing = character(0), reference = "test"),
    B_incipiente = function(pedon) DiagnosticResult$new(
      name = "B_incipiente", passed = FALSE, layers = integer(0), evidence = list(),
      missing = character(0), reference = "test"),
    .package = "soilKey")
  p <- .h9(c("A", "Btg"), c(0, 20), c(20, 120))
  expect_false(soilKey:::carater_argissolico_glei(p)$passed)
})

test_that("the Organossolos great groups read the maior parte of 100 cm (E14)", {
  skip_on_cran()
  p <- .h9(c("H1", "H2", "H3"), c(0, 20, 40), c(20, 40, 100),
           oc_pct = c(30, 30, 30), fiber_content_rubbed_pct = c(80, 80, 10),
           pyrophosphate_index = c(NA, NA, 2))
  expect_false(isTRUE(fibrico(p)$passed))
  expect_true(saprico(p)$passed)
})

test_that("the Quartzarenicos Orticos intergrades are reachable (E16)", {
  skip_on_cran()
  lam <- .h9(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 160),
             lamellae_cumulative_cm = c(NA, 6, NA))
  expect_true(soilKey:::carater_lamelas_rq(lam)$passed)
  lat <- .h9(c("A", "C1"), c(0, 30), c(30, 160), clay_pct = c(8, 12),
             silt_pct = c(8, 4), structure_type = c(NA, "Granular"),
             structure_grade = c(NA, "Fraca"))
  expect_true(soilKey:::carater_latossolico_rq(lat)$passed)
})

test_that("the Litolicos Carbonaticos ask no A chernozemico (E18)", {
  skip_on_cran()
  local_mocked_bindings(horizonte_A_chernozemico = function(pedon) DiagnosticResult$new(
    name = "horizonte_A_chernozemico", passed = TRUE, layers = 1L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- .h9(c("A", "Ck", "R"), c(0, 20, 40), c(20, 40, 50), caco3_pct = c(20, 30, NA))
  expect_false(soilKey:::carater_carbonatico_litolico(p)$passed)
})

test_that("the Gleissolos planossolicos read the caracter planico alone (E19)", {
  skip_on_cran()
  local_mocked_bindings(B_planico = function(pedon) DiagnosticResult$new(
    name = "B_planico", passed = TRUE, layers = 2L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- .h9(c("A", "Btg"), c(0, 20), c(20, 120))
  expect_true(soilKey:::carater_planossolico(p)$passed)
  expect_false(isTRUE(soilKey:::carater_planossolico(p, b_planico = FALSE)$passed))
})

test_that("the boundaries of the text: espessarenicos, terricos and tionicos lie beyond (E24)", {
  skip_on_cran()
  p <- .h9(c("A", "E", "Bt"), c(0, 40, 100), c(40, 100, 160), clay_pct = c(5, 6, 30))
  expect_true(soilKey:::carater_arenico(p)$passed)
  expect_false(soilKey:::carater_espessarenico(p)$passed)
  t <- .h9(c("H", "Cg", "H2"), c(0, 40, 70), c(40, 70, 120),
           oc_pct = c(30, 0.5, 30))
  expect_false(soilKey:::carater_terrico(t)$passed)
})

test_that("the Tiomorficos Histicos ask an H histico (E25)", {
  skip_on_cran()
  o <- .h9(c("O", "Cg"), c(0, 30), c(30, 120), oc_pct = c(30, 1))
  h <- .h9(c("H", "Cg"), c(0, 30), c(30, 120), oc_pct = c(30, 1))
  expect_false(soilKey:::horizonte_H_histico(o)$passed)
  expect_true(soilKey:::horizonte_H_histico(h)$passed)
})

test_that("the Planossolos espessos and mesicos ask a francoarenosa or finer layer above the B planico (E26)", {
  skip_on_cran()
  local_mocked_bindings(B_planico = function(pedon) DiagnosticResult$new(
    name = "B_planico", passed = TRUE, layers = 3L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- function(clay) .h9(c("A", "E", "Btg"), c(0, 30, 120), c(30, 120, 180),
                          clay_pct = clay, silt_pct = c(10, 10, 20))
  expect_true(soilKey:::subgrupo_planossolo_espessos(p(c(18, 10, 40)))$passed)
  expect_false(soilKey:::subgrupo_planossolo_espessos(p(c(4, 5, 40)))$passed)
})

test_that("the Regoliticos Psamiticos ask no Cr within 50 cm (E27)", {
  skip_on_cran()
  p <- .h9(c("A", "C", "Cr"), c(0, 20, 40), c(20, 40, 160), clay_pct = c(8, 10, 10))
  expect_true(soilKey:::carater_psamitico(p)$passed)
  expect_false(soilKey:::carater_psamitico(p, no_cr_within_cm = 50)$passed)
})

test_that("the Quartzarenicos Hidromorficos ask the drainage and the colours of the text (E28)", {
  skip_on_cran()
  p <- function(drain, chroma) .h9(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 160),
                                   munsell_hue_moist = c("10YR", "10YR", "10YR"),
                                   munsell_value_moist = c(4, 6, 7),
                                   munsell_chroma_moist = c(2, chroma, 1),
                                   site = list(drainage_class = drain))
  expect_true(soilKey:::carater_hidromorfico_rq(p("Mal drenado", 1))$passed)
  expect_false(soilKey:::carater_hidromorfico_rq(p("Bem drenado", 1))$passed)
  expect_false(soilKey:::carater_hidromorfico_rq(p("Mal drenado", 4))$passed)
})
