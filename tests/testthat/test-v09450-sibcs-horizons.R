# v0.9.450: the fifth change of the SiBCS 2018 audit, the diagnostic horizons
# (A1 to A26; readings R6 a, R8 a, R13 a, R14 a, R15 a).

.h5 <- function(designation, top, bottom, ...) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = list(id = "h5", country = "BR"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the A humico sums its sub-horizons, AB included, as Tabela 1 does (A1)", {
  skip_on_cran()
  # the worked example of p. 52: A1 0-31, A2 31-53, AB 53-68
  p <- .h5(c("A1", "A2", "AB", "Bw"), c(0, 31, 53, 68), c(31, 53, 68, 150),
           oc_pct = c(2.06, 1.06, 0.84, 0.4), clay_pct = c(20, 23, 25, 30),
           bs_pct = c(20, 20, 20, 20), munsell_value_moist = c(3, 3, 4, 5),
           munsell_chroma_moist = c(2, 3, 3, 6))
  r <- soilKey:::horizonte_A_humico(p)
  expect_equal(r$evidence$a_layers, 1:3)
  expect_equal(round(r$evidence$argila_media_g_kg, 2), 220.74)
  expect_equal(round(r$evidence$oc_total_g_dm_kg, 2), 99.78)
  expect_true(r$passed)
})

test_that("the A humico has the thickness of the A chernozemico and stays below the histic carbon (A2, A3)", {
  skip_on_cran()
  # 20 cm of A over a solum of 150 cm: 25 cm are asked
  thin <- .h5(c("A", "Bw"), c(0, 20), c(20, 150), oc_pct = c(5, 0.5),
              clay_pct = c(30, 35), bs_pct = c(20, 20),
              munsell_value_moist = c(3, 5), munsell_chroma_moist = c(2, 6))
  expect_false(soilKey:::horizonte_A_humico(thin)$passed)
  # a weighted mean of 80 g/kg is not below the histic minimum (R8 a)
  rich <- .h5(c("A", "Bw"), c(0, 30), c(30, 150), oc_pct = c(8, 0.5),
              clay_pct = c(30, 35), bs_pct = c(20, 20),
              munsell_value_moist = c(2, 5), munsell_chroma_moist = c(2, 6))
  expect_false(soilKey:::horizonte_A_humico(rich)$passed)
})

test_that("an A with 400 g/kg of CaCO3 takes the limits of the carbonate exception (A5)", {
  skip_on_cran()
  a <- function(caco3) .h5(c("A", "C"), c(0, 30), c(30, 100),
                           oc_pct = c(3, 0.5), bs_pct = c(100, 100),
                           caco3_pct = c(caco3, 50), munsell_value_moist = c(4, 6),
                           munsell_chroma_moist = c(2, 3),
                           structure_grade = c("Moderada", NA))
  # moist value 4, no dry value: the exception
  expect_true(soilKey:::horizonte_A_chernozemico(a(45))$passed)
  # without the carbonate, value 4 is too light
  expect_false(soilKey:::horizonte_A_chernozemico(a(10))$passed)
})

test_that("the A antropico asks artefacts and a sub-horizon of 20 cm with Mehlich-1 P (A6)", {
  skip_on_cran()
  p <- function(...) .h5(c("Ap", "A2", "Bw"), c(0, 25, 40), c(25, 40, 120), ...)
  expect_true(soilKey:::horizonte_A_antropico(
    p(artefacts_pct = c(5, 0, NA), p_mehlich1_mg_kg = c(40, 10, 2)))$passed)
  # the phosphorus of a sub-horizon under 20 cm does not count
  expect_false(soilKey:::horizonte_A_antropico(
    p(artefacts_pct = c(5, 0, NA), p_mehlich1_mg_kg = c(10, 40, 2)))$passed)
  # Mehlich-3 is not the extractant of the book
  expect_true(is.na(soilKey:::horizonte_A_antropico(
    p(artefacts_pct = c(5, 0, NA), p_mehlich3_mg_kg = c(40, 10, 2)))$passed))
  # no artefacts recorded: absent, whatever the phosphorus
  expect_false(soilKey:::horizonte_A_antropico(
    p(p_mehlich1_mg_kg = c(40, 10, 2)))$passed)
})

test_that("the A fraco under 5 cm is the whole surface horizon (A7)", {
  skip_on_cran()
  p <- .h5(c("A1", "A2", "Bw"), c(0, 3, 20), c(3, 20, 100),
           oc_pct = c(2, 1.5, 0.5))
  expect_false(isTRUE(soilKey:::horizonte_A_fraco(p)$passed))
  q <- .h5(c("A", "C"), c(0, 4), c(4, 100), oc_pct = c(2, 0.2))
  expect_true(soilKey:::horizonte_A_fraco(q)$passed)
})

test_that("the B textural asks 15 cm where A and B exceed 150 cm (R6 a)", {
  skip_on_cran()
  bt <- function(bottoms) .h5(c("A", "Bt", "BC"), c(0, 50, 60), bottoms,
                              clay_pct = c(10, 30, 25), silt_pct = c(10, 15, 15),
                              boundary_distinctness = c("clear", NA, NA))
  # a Bt of 10 cm with an A of 50 cm: 7.5 cm are enough
  expect_true(B_textural(bt(c(50, 60, 120)))$passed)
  # an A of 145 cm over the 10 cm Bt: 15 cm are asked
  long <- .h5(c("A", "Bt", "BC"), c(0, 145, 155), c(145, 155, 200),
              clay_pct = c(10, 30, 25), silt_pct = c(10, 15, 15),
              boundary_distinctness = c("clear", NA, NA))
  expect_false(B_textural(long)$passed)
})

test_that("the B incipiente asks texture francoarenosa or finer (A10)", {
  skip_on_cran()
  bi <- function(clay, silt) .h5(c("A", "Bw", "C"), c(0, 20, 60), c(20, 60, 120),
                                 clay_pct = c(15, clay, 10), silt_pct = c(15, silt, 10),
                                 munsell_hue_moist = c("10YR", "7.5YR", "10YR"),
                                 munsell_value_moist = c(3, 5, 6),
                                 munsell_chroma_moist = c(2, 6, 4))
  expect_true(B_incipiente(bi(20, 20))$passed)
  expect_false(B_incipiente(bi(5, 5))$passed)
  expect_true(is.na(B_incipiente(bi(NA, NA))$passed))
})

test_that("the B espodico reads a Bh or Bs below any E (R13 a)", {
  skip_on_cran()
  p <- .h5(c("A", "E", "Bh", "C"), c(0, 20, 50, 80), c(20, 50, 80, 150),
           oc_pct = c(1, 0.3, 1.2, 0.2), clay_pct = c(5, 3, 6, 4),
           silt_pct = c(5, 3, 5, 4))
  r <- B_espodico(p)
  expect_true(r$passed)
  expect_equal(r$layers, 3L)
})

test_that("a horizon designated x is a fragipa unless its dry consistence is soft (R14 a)", {
  skip_on_cran()
  f <- function(rr) .h5(c("A", "Bt", "Btx"), c(0, 20, 60), c(20, 60, 120),
                        rupture_resistance = c(NA, NA, rr))
  expect_true(fragipa(f(NA))$passed)
  expect_true(fragipa(f("very hard"))$passed)
  expect_false(fragipa(f("soft"))$passed)
  expect_false(fragipa(.h5(c("A", "Bt"), c(0, 20), c(20, 120)))$passed)
})

test_that("the horizonte concrecionario reads the coarse fragments of a c layer (R15 a)", {
  skip_on_cran()
  p <- .h5(c("A", "Bc", "B"), c(0, 20, 60), c(20, 60, 120),
           coarse_fragments_pct = c(5, 60, 10))
  expect_true(soilKey:::horizonte_concrecionario(p)$passed)
})

test_that("the calcico: 15 cm of adjoining layers, enriched over the layer below (A18)", {
  skip_on_cran()
  p <- .h5(c("A", "Ck1", "Ck2", "C"), c(0, 20, 30, 40), c(20, 30, 40, 100),
           caco3_pct = c(2, 20, 22, 10))
  expect_true(soilKey:::horizonte_calcico(p)$passed)
  # nothing sampled below: the enrichment is undecided
  q <- .h5(c("A", "Ck"), c(0, 20), c(20, 60), caco3_pct = c(2, 20))
  expect_true(is.na(soilKey:::horizonte_calcico(q)$passed))
})

test_that("the E albico, the plintico and the duripa follow the book (A24 to A26)", {
  skip_on_cran()
  e <- .h5(c("A", "E", "Bt"), c(0, 20, 40), c(20, 40, 100),
           munsell_value_moist = c(3, 6, 5), munsell_chroma_moist = c(2, 2, 6))
  expect_true(soilKey:::horizonte_E_albico(e)$passed)
  pl <- .h5(c("A", "Btf", "C"), c(0, 30, 60), c(30, 60, 100),
            plinthite_pct = c(NA, 20, NA))
  expect_true(soilKey:::horizonte_plintico(pl)$passed)
  du <- .h5(c("A", "Bqm"), c(0, 30), c(30, 60))
  expect_true(duripa(du)$passed)
  expect_false(duripa(.h5(c("A", "Bt"), c(0, 30), c(30, 60)))$passed)
})
