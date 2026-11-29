# v0.9.454: the seventh change of the SiBCS 2018 audit, the definitions of
# the orders and the subordens (C10 to C20, E5; readings R1 a, R2 a).

.h7 <- function(designation, top, bottom, ..., site = list()) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = utils::modifyList(list(id = "h7", country = "BR"), site),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the Neossolos Regoliticos ask item (a) or (b) and key before the Quartzarenicos (C10, R1 a)", {
  skip_on_cran()
  rr <- function(cf) .h7(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 160),
                         clay_pct = c(20, 22, 22), silt_pct = c(20, 20, 20),
                         sand_pct = c(60, 58, 58), coarse_fragments_pct = cf)
  expect_true(soilKey:::neossolo_regolitico(rr(c(0, 10, 0)))$passed)
  # no rock fragments: item (a), the weatherable minerals, is not recorded
  expect_true(is.na(soilKey:::neossolo_regolitico(rr(c(0, 0, 0)))$passed))
  rules <- load_rules("sibcs5")
  codes <- vapply(rules$subordens$R, function(x) x$code, "")
  expect_equal(codes, c("RL", "RY", "RR", "RQ"))
  # a sandy profile with gravel in the C is a Regolitico, keyed first
  sandy <- .h7(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 160),
               clay_pct = c(4, 5, 5), silt_pct = c(5, 5, 5), sand_pct = c(91, 90, 90),
               coarse_fragments_pct = c(0, 10, 0))
  expect_equal(run_sibcs_subordem(sandy, "R", rules)$assigned$code, "RR")
})

test_that("a Neossolo with neither item names no subordem and lists the Regoliticos (C10)", {
  skip_on_cran()
  p <- .h7(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 160),
           clay_pct = c(20, 22, 22), silt_pct = c(20, 20, 20),
           sand_pct = c(60, 58, 58), coarse_fragments_pct = c(0, 0, 0),
           oc_pct = c(1, 0.3, 0.2))
  tr <- run_sibcs_subordem(p, "R", load_rules("sibcs5"))$trace
  expect_true(is.na(tr$RR$passed))
  expect_false(tr$RQ$passed)
})

test_that("the Litolicos read the contact within 50 cm (C11)", {
  skip_on_cran()
  deep <- .h7(c("A", "C", "R"), c(0, 30, 80), c(30, 80, 100))
  expect_false(isTRUE(soilKey:::neossolo_litolico(deep)$passed))
  shallow <- .h7(c("A", "C", "R"), c(0, 15, 40), c(15, 40, 60))
  r <- soilKey:::neossolo_litolico(shallow)
  expect_true(r$passed)
  expect_false(r$evidence$inferred)
})

test_that("a description that stops at 50 cm with no B is a Litolico by inference, grade C (C12, R2 a)", {
  skip_on_cran()
  p <- .h7(c("A", "C"), c(0, 20), c(20, 45), clay_pct = c(20, 22),
           silt_pct = c(20, 20), sand_pct = c(60, 58), oc_pct = c(1.5, 0.4),
           bs_pct = c(60, 60), cec_cmol = c(8, 6), ph_h2o = c(6, 6))
  r <- soilKey:::neossolo_litolico(p)
  expect_true(r$passed)
  expect_true(r$evidence$inferred)
  res <- classify_sibcs(p, on_missing = "silent")
  if (identical(res$trace$subordem_assigned$code, "RL")) {
    expect_equal(res$evidence_grade, "C")
    expect_true(any(grepl("by inference", res$warnings)))
  }
})

test_that("the Quartzarenicos ask areia or areia franca in every layer to 150 cm (C13)", {
  skip_on_cran()
  q <- function(silt, clay) .h7(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 160),
                                sand_pct = 100 - silt - clay, silt_pct = silt,
                                clay_pct = clay)
  expect_true(soilKey:::neossolo_quartzarenico(q(c(5, 6, 6), c(4, 5, 6)))$passed)
  # francoarenosa in the C2: silt + 2 clay = 30
  expect_false(soilKey:::neossolo_quartzarenico(q(c(5, 6, 16), c(4, 5, 7)))$passed)
  # a layer with no texture leaves it undecided
  expect_true(is.na(soilKey:::neossolo_quartzarenico(q(c(5, 6, NA), c(4, 5, NA)))$passed))
})

test_that("the Espodossolos subordens read Bh, Bhm, Bs and Bsm, numbered or over other B (C14)", {
  skip_on_cran()
  e <- function(d) .h7(c("A", "E", d, "C"), c(0, 20, 60, 120), c(20, 60, 120, 160))
  expect_true(soilKey:::espodossolo_humiluvico(e("Bh1"))$passed)
  expect_true(soilKey:::espodossolo_humiluvico(e("B2h"))$passed)
  expect_true(soilKey:::espodossolo_humiluvico(e("Bhm"))$passed)
  expect_false(soilKey:::espodossolo_humiluvico(e("Bhs"))$passed)
  expect_true(soilKey:::espodossolo_ferriluvico(e("Bsm"))$passed)
  # a Bh over a Bs is a Humiluvico
  both <- .h7(c("A", "E", "Bh", "Bs"), c(0, 20, 60, 90), c(20, 60, 90, 150))
  expect_true(soilKey:::espodossolo_humiluvico(both)$passed)
})

test_that("the Espodossolos reach 400 cm under A and E thicker than 200 cm (E5)", {
  skip_on_cran()
  p <- .h7(c("A", "E1", "E2", "Bh"), c(0, 30, 120, 250), c(30, 120, 250, 300),
           oc_pct = c(1, 0.2, 0.1, 1.2), clay_pct = c(3, 2, 2, 5),
           silt_pct = c(3, 2, 2, 4))
  r <- soilKey:::espodossolo(p)
  expect_equal(r$evidence$limit_cm, 400)
  expect_true(r$passed)
  q <- .h7(c("A", "Bt", "Bh"), c(0, 30, 250), c(30, 250, 300),
           oc_pct = c(1, 0.4, 1.2), clay_pct = c(10, 30, 5), silt_pct = c(10, 10, 4))
  expect_false(isTRUE(soilKey:::espodossolo(q)$passed))
})

test_that("the Nitossolos step is undecided with no clay in the surface layers (C17, G1)", {
  skip_on_cran()
  r <- soilKey:::nitossolo
  local_mocked_bindings(B_nitico = function(pedon) DiagnosticResult$new(
    name = "B_nitico", passed = TRUE, layers = 2L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- .h7(c("A", "Bt"), c(0, 20), c(20, 120), clay_pct = c(NA, 50))
  expect_true(is.na(r(p)$passed))
  p2 <- .h7(c("A", "Bt"), c(0, 20), c(20, 120), clay_pct = c(30, 50))
  expect_false(r(p2)$passed)
})

test_that("a B textural below the B latossolico does not take out the Latossolos (C18)", {
  skip_on_cran()
  local_mocked_bindings(
    B_latossolico = function(pedon) DiagnosticResult$new(
      name = "B_latossolico", passed = TRUE, layers = 2L,
      evidence = list(), missing = character(0), reference = "test"),
    B_textural = function(pedon) DiagnosticResult$new(
      name = "B_textural", passed = TRUE, layers = 3L,
      evidence = list(), missing = character(0), reference = "test"),
    .package = "soilKey")
  p <- .h7(c("A", "Bw", "Bt"), c(0, 20, 180), c(20, 180, 250))
  expect_true(soilKey:::latossolo(p)$passed)
})

test_that("a diagnostic horizon above the glei takes out the Gleissolos (C19)", {
  skip_on_cran()
  local_mocked_bindings(
    horizonte_glei = function(pedon) DiagnosticResult$new(
      name = "horizonte_glei", passed = TRUE, layers = 3L,
      evidence = list(), missing = character(0), reference = "test"),
    B_textural = function(pedon) DiagnosticResult$new(
      name = "B_textural", passed = TRUE, layers = 2L,
      evidence = list(), missing = character(0), reference = "test"),
    .package = "soilKey")
  p <- .h7(c("A", "Bt", "Btg"), c(0, 15, 40), c(15, 40, 120))
  r <- soilKey:::gleissolo(p)
  expect_false(r$passed)
  expect_true("B_textural" %in% r$evidence$diagnostic_above_glei)
})

test_that("the Chernossolos Rendzicos ask the carbonate in the A or the C with no B of 10 cm (C20)", {
  skip_on_cran()
  ac <- .h7(c("Ah", "Ck"), c(0, 30), c(30, 100), caco3_pct = c(2, 20),
            oc_pct = c(3, 0.5), bs_pct = c(100, 100),
            munsell_value_moist = c(2, 5), munsell_chroma_moist = c(1, 3),
            munsell_value_dry = c(4, 6), structure_grade = c("Moderada", NA))
  expect_true(soilKey:::chernossolo_rendzico(ac)$passed)
  abc <- .h7(c("Ah", "Bk", "Ck"), c(0, 30, 70), c(30, 70, 100),
             caco3_pct = c(2, 8, 20), oc_pct = c(3, 0.8, 0.5),
             bs_pct = c(100, 100, 100), munsell_value_moist = c(2, 4, 5),
             munsell_chroma_moist = c(1, 3, 3), munsell_value_dry = c(4, 5, 6),
             structure_grade = c("Moderada", "Moderada", NA))
  expect_false(soilKey:::chernossolo_rendzico(abc)$passed)
})

test_that("the Cambissolos Histicos and the Organossolos Folicos ask an O histico (C20)", {
  skip_on_cran()
  o <- .h7(c("O", "Bi", "C"), c(0, 25, 60), c(25, 60, 120), oc_pct = c(20, 1, 0.3))
  hh <- .h7(c("H", "Bi", "C"), c(0, 25, 60), c(25, 60, 120), oc_pct = c(20, 1, 0.3))
  expect_true(soilKey:::cambissolo_histico(o)$passed)
  expect_false(soilKey:::cambissolo_histico(hh)$passed)
  fol <- .h7(c("O1", "O2", "R"), c(0, 20, 45), c(20, 45, 60), oc_pct = c(25, 20, NA))
  expect_true(soilKey:::organossolo_folico(fol)$passed)
  # an O layer under the histic carbon is no O histico
  thin <- .h7(c("Oa", "A", "C"), c(0, 5, 30), c(5, 30, 100), oc_pct = c(5, 2, 0.4))
  expect_false(soilKey:::organossolo_folico(thin)$passed)
})

test_that("the Planossolos Natricos read the sodium below the A or E, or within 150 cm with Mg + Na above Ca + H (C20)", {
  skip_on_cran()
  local_mocked_bindings(B_planico = function(pedon) DiagnosticResult$new(
    name = "B_planico", passed = TRUE, layers = 3L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- function(na) .h7(c("A", "E", "Btn", "BC"), c(0, 20, 40, 90), c(20, 40, 90, 140),
                        cec_cmol = c(8, 6, 20, 20), na_cmol = na,
                        ca_cmol = c(3, 2, 8, 8), mg_cmol = c(1, 1, 4, 4),
                        k_cmol = c(0.2, 0.1, 0.3, 0.3), al_cmol = c(0, 0, 0, 0))
  expect_true(soilKey:::planossolo_natrico(p(c(0.1, 0.1, 4, 4)))$passed)
  # the sodium only in the BC, and Mg + Na (5) below Ca + H (8 + 6.7)
  expect_false(soilKey:::planossolo_natrico(p(c(0.1, 0.1, 1, 4)))$passed)
})

test_that("the Plintossolos Argiluvicos accept the carater argiluvico (C20)", {
  skip_on_cran()
  local_mocked_bindings(
    horizonte_plintico = function(pedon) DiagnosticResult$new(
      name = "horizonte_plintico", passed = TRUE, layers = 2L,
      evidence = list(), missing = character(0), reference = "test"),
    B_textural = function(pedon) DiagnosticResult$new(
      name = "B_textural", passed = FALSE, layers = integer(0),
      evidence = list(), missing = character(0), reference = "test"),
    carater_argiluvico = function(pedon, ...) DiagnosticResult$new(
      name = "carater_argiluvico", passed = TRUE, layers = 2L,
      evidence = list(), missing = character(0), reference = "test"),
    .package = "soilKey")
  p <- .h7(c("A", "Bf"), c(0, 20), c(20, 120))
  expect_true(soilKey:::plintossolo_argiluvico(p)$passed)
})

test_that("the Vertissolos Hidromorficos ask the glei within 50 cm, or to 100 cm under grey colours (C20)", {
  skip_on_cran()
  g <- function(top, value) {
    local_mocked_bindings(horizonte_glei = function(pedon) DiagnosticResult$new(
      name = "horizonte_glei", passed = TRUE, layers = 3L, evidence = list(),
      missing = character(0), reference = "test"), .package = "soilKey")
    p <- .h7(c("A", "Biv", "Cg"), c(0, 20, top), c(20, top, 150),
             munsell_hue_moist = c("10YR", "10YR", "5Y"),
             munsell_value_moist = c(value, value, 5),
             munsell_chroma_moist = c(2, 2, 1))
    soilKey:::vertissolo_hidromorfico(p)$passed
  }
  expect_true(g(40, 3))
  expect_true(g(70, 5))
  expect_false(g(70, 3))
  expect_false(g(110, 5))
})

test_that("the Vertissolos Ebanicos read the B and C within 100 cm (C20)", {
  skip_on_cran()
  p <- .h7(c("A", "Cv1", "Cv2"), c(0, 20, 60), c(20, 60, 120),
           munsell_hue_moist = c("10YR", "10YR", "10YR"),
           munsell_value_moist = c(2, 3, 3), munsell_chroma_moist = c(1, 2, 2),
           munsell_value_dry = c(4, 5, 5))
  r <- soilKey:::carater_ebanico(p, section = "b_and_c")
  expect_true(r$passed)
  expect_true(soilKey:::vertissolo_ebanico(p)$passed)
})
