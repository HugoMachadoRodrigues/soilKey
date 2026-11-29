# v0.9.447: the third change of the SiBCS 2018 audit. The colour subordens
# read the moist hue on a continuous scale, in the maior parte of the first
# 100 cm of the B (C6, reading R3 a); the Latossolos and Nitossolos Brunos ask
# for the caracter retratil and an A humico or carbon besides the colour of
# the upper half of the B (C7, reading R4 a); the labels give a subordem only
# when they write one of SiBCS 5 (N1, N2, reading R29 a).

.c6 <- function(designation, top, bottom, ...) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = list(id = "c6", country = "BR"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the hue scale grows from red to yellow and reads every hue", {
  skip_on_cran()
  s <- soilKey:::.sibcs_hue_score(c("10R", "2.5YR", "3,5YR", "5YR", "7.5YR",
                                    "10YR", "2.5Y", "N", "x", NA))
  expect_equal(s, c(10, 12.5, 13.5, 15, 17.5, 20, 22.5, NA, NA, NA))
})

test_that("a red hue is not 7,5YR ou mais amarelo", {
  skip_on_cran()
  p <- .c6(c("A", "Bw1", "Bw2"), c(0, 20, 60), c(20, 60, 150),
           munsell_hue_moist = c("5YR", "10R", "10R"),
           munsell_value_moist = c(3, 3, 3), munsell_chroma_moist = c(4, 6, 6))
  expect_false(latossolo_amarelo(p)$passed)
  expect_true(latossolo_vermelho(p)$passed)
})

test_that("the maior parte of the first 100 cm of the B decides, not one layer", {
  skip_on_cran()
  # 30 cm of 7.5YR over 70 cm of 2.5YR inside the section
  p <- .c6(c("A", "Bw1", "Bw2"), c(0, 20, 50), c(20, 50, 180),
           munsell_hue_moist = c("10YR", "7.5YR", "2.5YR"),
           munsell_value_moist = c(3, 4, 3), munsell_chroma_moist = c(3, 6, 6))
  expect_false(latossolo_amarelo(p)$passed)
  expect_true(latossolo_vermelho(p)$passed)
  r <- latossolo_vermelho(p)
  expect_equal(r$evidence$thickness_holding_cm, 70)
  expect_equal(r$evidence$thickness_known_cm, 100)
})

test_that("a B layer with no colour neither helps nor hinders (reading R3 a)", {
  skip_on_cran()
  p <- .c6(c("A", "Bw1", "Bw2"), c(0, 20, 50), c(20, 50, 180),
           munsell_hue_moist = c("10YR", "7.5YR", NA),
           munsell_value_moist = c(3, 4, NA), munsell_chroma_moist = c(3, 6, NA))
  expect_true(latossolo_amarelo(p)$passed)
  q <- .c6(c("A", "Bw1", "Bw2"), c(0, 20, 50), c(20, 50, 180),
           munsell_hue_moist = c("10YR", NA, NA))
  expect_true(is.na(latossolo_amarelo(q)$passed))
  expect_true(is.na(latossolo_vermelho(q)$passed))
})

test_that("an intermediate hue is neither Vermelho nor Amarelo", {
  skip_on_cran()
  p <- .c6(c("A", "Bt1", "Bt2"), c(0, 20, 60), c(20, 60, 150),
           munsell_hue_moist = c("10YR", "3.5YR", "4YR"),
           munsell_value_moist = c(3, 4, 4), munsell_chroma_moist = c(3, 6, 6))
  expect_false(argissolo_vermelho(p)$passed)
  expect_false(argissolo_amarelo(p)$passed)
  expect_false(argissolo_acinzentado(p)$passed)
})

test_that("the Bruno-Acinzentados ask value 3 to 4 and the darkening of the upper B", {
  skip_on_cran()
  b <- function(v1, ...) .c6(c("A", "Bt1", "Bt2"), c(0, 20, 90), c(20, 90, 150),
                             munsell_hue_moist = c("10YR", "7.5YR", "7.5YR"),
                             munsell_value_moist = c(4, v1, 4),
                             munsell_chroma_moist = c(2, 2, 4), ...)
  expect_false(argissolo_bruno_acinzentado(b(2))$passed)
  # dark enough, darker than the layer below, dry colour not recorded
  r <- argissolo_bruno_acinzentado(b(3))
  expect_true(is.na(r$passed))
  expect_true("munsell_value_dry" %in% r$missing)
  # dry value of the darkened B below that of the A
  expect_true(argissolo_bruno_acinzentado(
    b(3, munsell_value_dry = c(6, 4, 6), munsell_chroma_dry = c(2, 2, 4)))$passed)
  # not darker than the A when dry
  expect_false(argissolo_bruno_acinzentado(
    b(3, munsell_value_dry = c(4, 5, 6), munsell_chroma_dry = c(2, 3, 4)))$passed)
})

test_that("the Nitossolos Vermelhos leave the BA out", {
  skip_on_cran()
  p <- .c6(c("A", "BA", "Bt1", "Bt2"), c(0, 20, 70, 100), c(20, 70, 100, 160),
           munsell_hue_moist = c("5YR", "5YR", "2.5YR", "2.5YR"),
           munsell_value_moist = c(3, 3, 3, 3), munsell_chroma_moist = c(4, 6, 6, 6))
  expect_true(nitossolo_vermelho(p)$passed)
  # the same with the BA counted would be a 5YR majority
  expect_false(argissolo_vermelho(p)$passed)
})

test_that("the Brunos need the caracter retratil and an A humico or carbon", {
  skip_on_cran()
  lb <- function(...) .c6(c("A", "Bw1", "Bw2"), c(0, 30, 80), c(30, 80, 200),
                          munsell_hue_moist = c("10YR", "7.5YR", "7.5YR"),
                          munsell_value_moist = c(3, 4, 4),
                          munsell_chroma_moist = c(2, 4, 6),
                          oc_pct = c(3, 1.5, 0.6), ...)
  # colour and carbon, retratil not recorded: not Brunos
  r <- latossolo_bruno(lb())
  expect_false(r$passed)
  expect_true(r$evidence$colour)
  expect_true(r$evidence$carbon_above_10_g_kg)
  # with the retratil, recorded in the field (v0.9.452, R20 a)
  expect_true(latossolo_bruno(lb(retractile_present = c(NA, TRUE, TRUE)))$passed)
  # a red upper B is never brunada
  q <- .c6(c("A", "Bw1", "Bw2"), c(0, 30, 80), c(30, 80, 200),
           munsell_hue_moist = c("10YR", "2.5YR", "2.5YR"),
           munsell_value_moist = c(3, 4, 4), munsell_chroma_moist = c(2, 4, 6),
           oc_pct = c(3, 1.5, 0.6), retractile_present = c(NA, TRUE, TRUE))
  expect_false(latossolo_bruno(q)$passed)
  # the Nitossolos read the carbon to 40 cm only
  expect_true(nitossolo_bruno(.c6(c("A", "Bt1", "Bt2"), c(0, 30, 80), c(30, 80, 200),
    munsell_hue_moist = c("10YR", "7.5YR", "7.5YR"), munsell_value_moist = c(3, 4, 4),
    munsell_chroma_moist = c(2, 4, 6), oc_pct = c(3, 1.5, 0.4),
    retractile_present = c(NA, TRUE, TRUE)))$passed)
})

test_that("the caracter cromico of the Luvissolos is read in the maior parte", {
  skip_on_cran()
  p <- .c6(c("A", "Bt1", "Bt2"), c(0, 20, 40), c(20, 40, 120),
           munsell_hue_moist = c("10YR", "5YR", "10YR"),
           munsell_value_moist = c(3, 4, 3), munsell_chroma_moist = c(2, 6, 3))
  expect_false(luvissolo_cromico(p)$passed)
  q <- .c6(c("A", "Bt1", "Bt2"), c(0, 20, 40), c(20, 40, 120),
           munsell_hue_moist = c("10YR", "10YR", "5YR"),
           munsell_value_moist = c(3, 3, 4), munsell_chroma_moist = c(2, 3, 6))
  expect_true(luvissolo_cromico(q)$passed)
})

test_that("a label gives a subordem only when it writes one of SiBCS 5", {
  skip_on_cran()
  x <- c("ARGISSOLO VERMELHO-AMARELO.", "ARGISSOLO VERMELHO AMARELO Distr\u00f3fico",
         "ESPODOSSOLO FERRIHUMILUVICO", "LUVISSOLO CR\u00d4MICO \u00d3rtico",
         "GLEI POUCO H\u00daMICO", "CAMBISSOLO EUTR\u00d3FICO", "LUVISSOLO HIPOCROMICO",
         "LATOSSOLO")
  expect_equal(normalise_febr_sibcs(x, level = "subordem"),
               c("Argissolos Vermelho-Amarelos", "Argissolos Vermelho-Amarelos",
                 "Espodossolos Ferri-humil\u00favicos", "Luvissolos Cr\u00f4micos",
                 NA, NA, NA, NA))
})
