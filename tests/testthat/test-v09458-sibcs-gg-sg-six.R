# v0.9.457: the eighth change of the SiBCS 2018 audit, the great groups and
# subgroups of the Argissolos, Cambissolos, Chernossolos, Latossolos,
# Luvissolos and Nitossolos (D5 to D23; readings R22 a, R23 a, R24 a, R25 a).

.h8 <- function(designation, top, bottom, ...) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = list(id = "h8", country = "BR"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the Nitossolos ferric great groups start at 150 g/kg (D5)", {
  skip_on_cran()
  rules <- load_rules("sibcs5")
  fe <- unlist(lapply(rules$grandes_grupos$NV, function(x) {
    t <- unlist(x$tests, recursive = FALSE)
    vapply(t, function(e) if (!is.null(e$carater_ferrico)) e$carater_ferrico$min_fe2o3_pct %||% NA_real_ else NA_real_, 0)
  }))
  expect_true(all(fe[!is.na(fe)] == 15))
  p <- .h8(c("A", "Bt1", "Bt2"), c(0, 20, 60), c(20, 60, 150),
           fe2o3_sulfuric_pct = c(14, 16, 17))
  expect_true(soilKey:::carater_ferrico(p, min_fe2o3_pct = 15)$passed)
  expect_false(soilKey:::carater_ferrico(p)$passed)
})

test_that("the Latossolos argissolicos read the ratio and/or the morphology (D6, R24 a)", {
  skip_on_cran()
  morph <- .h8(c("A", "BA", "Bw1", "Bw2"), c(0, 20, 40, 100), c(20, 40, 100, 200),
               clay_pct = c(40, 42, 45, 45), silt_pct = c(10, 10, 10, 10),
               structure_type = c(NA, NA, "Blocos subangulares", "Blocos subangulares"),
               structure_grade = c(NA, NA, "Moderada", "Fraca"),
               clay_films_amount = c(NA, NA, "Pouca", NA),
               clay_films_strength = c(NA, NA, "Fraca", NA))
  expect_true(soilKey:::carater_argissolico_lat(morph)$passed)
  ratio <- .h8(c("A", "Bw1", "Bw2"), c(0, 20, 80), c(20, 80, 200),
               clay_pct = c(20, 40, 42), silt_pct = c(10, 10, 10),
               structure_type = c(NA, "Granular", "Granular"),
               structure_grade = c(NA, "Forte", "Forte"))
  expect_true(soilKey:::carater_argissolico_lat(ratio)$passed)
  neither <- .h8(c("A", "Bw1", "Bw2"), c(0, 20, 80), c(20, 80, 200),
                 clay_pct = c(40, 42, 44), silt_pct = c(10, 10, 10),
                 structure_type = c(NA, "Granular", "Granular"),
                 structure_grade = c(NA, "Forte", "Forte"))
  expect_false(soilKey:::carater_argissolico_lat(neither)$passed)
})

test_that("the Cambissolos latossolicos read a latossolic B of activity 17 to 27 (D8, R22 a)", {
  skip_on_cran()
  local_mocked_bindings(.b_latossolico_core = function(pedon, ...) list(
    passed = TRUE, layers = 2L, missing = character(0)), .package = "soilKey")
  p <- function(cec) .h8(c("A", "Bi", "C"), c(0, 20, 90), c(20, 90, 150),
                         clay_pct = c(30, 40, 35), cec_cmol = c(10, cec, 8))
  expect_true(soilKey:::carater_latossolico_camb(p(8))$passed)   # 20 per kg clay
  expect_false(soilKey:::carater_latossolico_camb(p(5))$passed)  # 12.5: a B latossolico
})

test_that("the Nitossolos latossolicos ask the B latossolico below the B nitico (D9)", {
  skip_on_cran()
  local_mocked_bindings(
    B_nitico = function(pedon) DiagnosticResult$new(
      name = "B_nitico", passed = TRUE, layers = 2L, evidence = list(),
      missing = character(0), reference = "test"),
    .b_latossolico_core = function(pedon, ...) list(
      passed = TRUE, layers = 3L, missing = character(0)),
    .package = "soilKey")
  p <- .h8(c("A", "Bt", "Bw"), c(0, 20, 80), c(20, 80, 200))
  expect_true(soilKey:::carater_latossolico_nito(p)$passed)
})

test_that("the cambissolicos read described rock fragments, not the gravel (D11, R23 a)", {
  skip_on_cran()
  gravel <- .h8(c("A", "Bt", "Btg"), c(0, 20, 60), c(20, 60, 140),
                coarse_fragments_pct = c(0, 20, 20))
  expect_false(soilKey:::carater_cambissolico_arg(gravel)$passed)
  rock <- .h8(c("A", "BA", "Btg"), c(0, 20, 60), c(20, 60, 140),
              rock_fragments_described_pct = c(NA, NA, 8))
  r <- soilKey:::carater_cambissolico_arg(rock)
  expect_true(r$passed)
  expect_equal(r$layers, 3L)
  minerals <- .h8(c("A", "Btn"), c(0, 20), c(20, 140),
                  weatherable_minerals_visible_pct = c(NA, 5))
  expect_true(soilKey:::carater_cambissolico_arg(minerals)$passed)
  # Latossolos: below the limits of the B incipiente, within 200 cm
  lat <- .h8(c("A", "Bw1", "Bw2"), c(0, 20, 160), c(20, 160, 220),
             rock_fragments_described_pct = c(NA, NA, 2))
  expect_true(soilKey:::carater_cambissolico_arg(lat, max_depth_cm = 200, any_amount = TRUE)$passed)
  expect_false(soilKey:::carater_cambissolico_arg(lat)$passed)
})

test_that("the plintossolicos count the horizonte plintico, within the depth of the class (D14, D15)", {
  skip_on_cran()
  p <- .h8(c("A", "Bt", "Btf"), c(0, 30, 160), c(30, 160, 200),
           plinthite_pct = c(NA, 6, 20))
  expect_true(soilKey:::carater_plintossolico(p)$passed)
  deep <- .h8(c("A", "Bt", "Btf"), c(0, 30, 170), c(30, 170, 220),
              plinthite_pct = c(NA, NA, 8))
  expect_false(soilKey:::carater_plintossolico(deep)$passed)
  expect_true(soilKey:::carater_plintossolico(deep, max_depth_cm = 200)$passed)
})

test_that("the retraticos of the Latossolos read the first 100 cm of the B (D17)", {
  skip_on_cran()
  p <- .h8(c("A", "Bw1", "Bw2"), c(0, 20, 150), c(20, 150, 200),
           retractile_present = c(NA, NA, TRUE))
  expect_true(soilKey:::carater_retratil(p)$passed)
  expect_false(soilKey:::carater_retratil(p, b_first_100 = TRUE)$passed)
})

test_that("the luvissolicos ask Ta 20 and S 5 in the maior parte of the B (D18)", {
  skip_on_cran()
  p <- function(cec) .h8(c("A", "Bt1", "Bt2"), c(0, 20, 40), c(20, 40, 120),
                         clay_pct = c(20, 40, 40), cec_cmol = cec,
                         ca_cmol = c(3, 4, 4), mg_cmol = c(1, 2, 2),
                         k_cmol = c(0.2, 0.2, 0.2), na_cmol = c(0.1, 0.1, 0.1))
  expect_true(soilKey:::carater_luvissolico(p(c(8, 10, 10)))$passed)
  # the thin Bt1 alone has Ta 20: not the maior parte
  expect_false(soilKey:::carater_luvissolico(p(c(8, 8, 6)))$passed)
})

test_that("the psamiticos read the clay in the maior parte of 150 cm (D19)", {
  skip_on_cran()
  p <- .h8(c("A", "Bw1", "Bw2"), c(0, 30, 100), c(30, 100, 200),
           clay_pct = c(10, 18, 40))
  expect_true(soilKey:::carater_psamitico(p)$passed)
  q <- .h8(c("A", "Bw1", "Bw2"), c(0, 30, 60), c(30, 60, 200),
           clay_pct = c(10, 18, 22))
  expect_false(soilKey:::carater_psamitico(q)$passed)
})

test_that("the nitossolicos ask the structure of the B nitico (D20, R25 a)", {
  skip_on_cran()
  p <- function(st, gr) .h8(c("A", "Bt1", "Bt2"), c(0, 20, 60), c(20, 60, 140),
                            clay_pct = c(20, 40, 45),
                            clay_films_amount = c(NA, "Comum", "Comum"),
                            clay_films_strength = c(NA, "Moderada", "Moderada"),
                            structure_type = c(NA, st, st),
                            structure_grade = c(NA, gr, gr))
  expect_true(soilKey:::carater_nitossolico(p("Blocos subangulares", "Moderada"))$passed)
  expect_false(soilKey:::carater_nitossolico(p("Granular", "Moderada"))$passed)
  expect_true(is.na(soilKey:::carater_nitossolico(p(NA, NA))$passed))
})

test_that("the Palicos count every A, E and B layer of the solum (D21)", {
  skip_on_cran()
  p <- .h8(c("A", "BA", "Btn", "Btg", "BC"), c(0, 15, 30, 60, 90),
           c(15, 30, 60, 90, 130))
  r <- soilKey:::carater_palico(p)
  expect_equal(r$evidence$total_solum_cm, 90)
  expect_true(r$passed)
})

test_that("a contact at 50 cm is within 50 cm, and the lepticos lie deeper (D22)", {
  skip_on_cran()
  p <- .h8(c("A", "Bt", "R"), c(0, 20, 50), c(20, 50, 60))
  expect_true(contato_litico(p, max_depth_cm = 50)$passed)
  expect_false(soilKey:::carater_leptico(p)$passed)
  q <- .h8(c("A", "Bt", "R"), c(0, 20, 60), c(20, 60, 70))
  expect_true(soilKey:::carater_leptico(q)$passed)
})

test_that("the Rendzicos Petrocalcicos ask the horizon within 150 cm (D23)", {
  skip_on_cran()
  local_mocked_bindings(petrocalcic = function(pedon, ...) DiagnosticResult$new(
    name = "petrocalcic", passed = TRUE, layers = 3L, evidence = list(),
    missing = character(0), reference = "test"), .package = "soilKey")
  p <- .h8(c("A", "C", "Ckm"), c(0, 30, 160), c(30, 160, 200))
  expect_true(horizonte_petrocalcico(p)$passed)
  expect_false(horizonte_petrocalcico(p, max_depth_cm = 150)$passed)
})
