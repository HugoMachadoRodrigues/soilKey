# v0.9.451: the sixth change of the SiBCS 2018 audit, the diagnostic
# attributes (B1 to B25; readings R15 a, R16 a, R17 a, R18 a, R19 a, R20 a,
# R21 a).

.h6 <- function(designation, top, bottom, ..., site = list()) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = c(list(id = "h6", country = "BR"), site),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the carater aluminico is read in the maior parte of the first 100 cm of the B (B1)", {
  skip_on_cran()
  # one thin aluminic Bt of 20 cm under 80 cm of non-aluminic B
  p <- .h6(c("A", "Bt1", "Bt2", "BC"), c(0, 20, 40, 120), c(20, 40, 120, 160),
           al_cmol = c(1, 5, 1, 6), bs_pct = c(30, 20, 60, 20),
           ca_cmol = c(1, 0.5, 3, 0.5), mg_cmol = c(0.5, 0.2, 1, 0.2),
           k_cmol = c(0.1, 0.1, 0.1, 0.1), na_cmol = c(0, 0, 0, 0))
  r <- soilKey:::carater_aluminico(p)
  expect_false(r$passed)
  expect_identical(r$name, "carater_aluminico")
  # the BC is outside the section
  expect_false(4L %in% r$layers)
  # the old name still answers
  expect_false(soilKey:::carater_alitico(p)$passed)
  # a V not recorded does not hold up a layer whose Al saturation decides (E4)
  q <- .h6(c("A", "Bt"), c(0, 20), c(20, 150), al_cmol = c(1, 6),
           bs_pct = c(NA, NA), ca_cmol = c(1, 0.5), mg_cmol = c(0.5, 0.2),
           k_cmol = c(0.1, 0.1), na_cmol = c(0, 0))
  expect_true(soilKey:::carater_aluminico(q)$passed)
})

test_that("Tb and Distrofico are tested, not negated: exactly half holds neither (R21 a)", {
  skip_on_cran()
  # two B layers of 50 cm each, one Ta and one Tb, one V high and one low
  p <- .h6(c("A", "Bw1", "Bw2"), c(0, 20, 70), c(20, 70, 120),
           cec_cmol = c(10, 12, 4), clay_pct = c(30, 40, 40),
           silt_pct = c(20, 20, 20), bs_pct = c(40, 60, 30))
  expect_false(soilKey:::atividade_argila_alta(p)$passed)
  expect_false(soilKey:::atividade_argila_baixa(p)$passed)
  expect_false(eutrofico(p)$passed)
  expect_false(distrofico(p)$passed)
  # with the low layer thicker, Tb and Distrofico hold
  q <- .h6(c("A", "Bw1", "Bw2"), c(0, 20, 50), c(20, 50, 120),
           cec_cmol = c(10, 12, 4), clay_pct = c(30, 40, 40),
           silt_pct = c(20, 20, 20), bs_pct = c(40, 60, 30))
  expect_true(soilKey:::atividade_argila_baixa(q)$passed)
  expect_true(distrofico(q)$passed)
})

test_that("the carater eutrico is the maior parte of the layers within 100 cm (B9)", {
  skip_on_cran()
  p <- .h6(c("A", "C1", "C2"), c(0, 10, 40), c(10, 40, 120),
           ph_h2o = c(6.0, 5.0, 5.0), ca_cmol = c(3, 1, 1),
           mg_cmol = c(1, 0.2, 0.2), k_cmol = c(0.2, 0.1, 0.1),
           na_cmol = c(0, 0, 0))
  expect_false(soilKey:::carater_eutrico(p)$passed)
  q <- .h6(c("A", "C1", "C2"), c(0, 10, 40), c(10, 40, 120),
           ph_h2o = c(6.0, 6.0, 6.0), ca_cmol = c(3, 2, 2),
           mg_cmol = c(1, 0.5, 0.5), k_cmol = c(0.2, 0.1, 0.1),
           na_cmol = c(0, 0, 0))
  expect_true(soilKey:::carater_eutrico(q)$passed)
})

test_that("the carater acrico reads S + Al per kg of clay within 150 cm (B3, R17 a)", {
  skip_on_cran()
  # S = V x T / 100 = 0.2; S + Al = 0.3 per 0.6 kg of clay = 0.5 cmolc/kg clay
  p <- .h6(c("A", "Bw1", "Bw2"), c(0, 20, 100), c(20, 100, 200),
           bs_pct = c(20, 10, 10), cec_cmol = c(4, 2, 2),
           al_cmol = c(0.5, 0.1, 0.1), clay_pct = c(50, 60, 60),
           ph_kcl = c(4.2, 5.2, 5.4), ph_h2o = c(4.8, 5.0, 5.1))
  r <- soilKey:::carater_acrico(p)
  expect_true(r$passed)
  expect_identical(r$evidence$layers[["2"]]$s_source, "v_times_t")
  # a layer whose top is at 150 cm or deeper is outside the section
  q <- .h6(c("A", "Bw1", "Bw2"), c(0, 20, 150), c(20, 150, 200),
           bs_pct = c(20, 40, 10), cec_cmol = c(4, 6, 2),
           al_cmol = c(0.5, 0.5, 0.1), clay_pct = c(50, 60, 60),
           ph_kcl = c(4.2, 4.6, 5.4), ph_h2o = c(4.8, 5.0, 5.1))
  expect_false(soilKey:::carater_acrico(q)$passed)
})

test_that("the carater ebanico reads the colours of the text, moist and dry (B4, R18 a)", {
  skip_on_cran()
  black <- function(hue, chroma, dry)
    .h6(c("A", "Bt"), c(0, 30), c(30, 100),
        munsell_hue_moist = c("10YR", hue), munsell_value_moist = c(2, 3),
        munsell_chroma_moist = c(1, chroma), munsell_value_dry = c(3, dry))
  expect_true(soilKey:::carater_ebanico(black("10YR", 2, 5))$passed)
  # reddish hues: chroma 1 or less (preto, cinzento muito escuro)
  expect_false(soilKey:::carater_ebanico(black("5YR", 2, 4))$passed)
  expect_true(soilKey:::carater_ebanico(black("5YR", 1, 4))$passed)
  # the dry colour not recorded leaves it undecided
  expect_true(is.na(soilKey:::carater_ebanico(black("10YR", 2, NA))$passed))
  # the key's test is the character, and no longer asks Ta or V
  expect_true(soilKey:::chernossolo_ebanico(black("10YR", 2, 5))$passed)
  # no B: no error
  r <- soilKey:::chernossolo_ebanico(.h6(c("A", "R"), c(0, 30), c(30, 40)))
  expect_false(r$passed)
})

test_that("the carater rubrico asks moist value 4 or less, dry value one more at most (B5, R18 a)", {
  skip_on_cran()
  rub <- function(v, vd, desg = "Bw")
    .h6(c("A", desg), c(0, 30), c(30, 130), munsell_hue_moist = c("5YR", "2.5YR"),
        munsell_value_moist = c(3, v), munsell_chroma_moist = c(3, 4),
        munsell_value_dry = c(4, vd))
  expect_true(soilKey:::carater_rubrico(rub(4, 5))$passed)
  expect_false(soilKey:::carater_rubrico(rub(4, 6))$passed)
  expect_false(soilKey:::carater_rubrico(rub(5, 5))$passed)
  expect_true(is.na(soilKey:::carater_rubrico(rub(4, NA))$passed))
  expect_false(soilKey:::carater_rubrico(rub(4, 5, "BC"))$passed)
})

test_that("a Cr is no lithic fragmentary contact; the survey's record is (B6, R19 a)", {
  skip_on_cran()
  cr <- .h6(c("A", "C", "Cr"), c(0, 20, 40), c(20, 40, 60))
  expect_false(soilKey:::contato_litico_fragmentario(cr)$passed)
  rec <- .h6(c("A", "C", "Cr"), c(0, 20, 40), c(20, 40, 60),
             site = list(lithic_contact_fragmentary = TRUE))
  r <- soilKey:::contato_litico_fragmentario(rec, max_depth_cm = 50)
  expect_true(r$passed)
  expect_equal(r$evidence$contact_depth_cm, 40)
  expect_false(soilKey:::contato_litico_fragmentario(rec, max_depth_cm = 30)$passed)
})

test_that("the carater espodico needs an h or s designation (B7)", {
  skip_on_cran()
  p <- .h6(c("A", "Bw"), c(0, 20), c(20, 100), oc_pct = c(2, 0.8),
           fe_dcb_pct = c(1, 2))
  expect_false(soilKey:::carater_espodico(p)$passed)
})

test_that("the carater argiluvico is the ratio of 1.4 with the structure, no B textural (B8)", {
  skip_on_cran()
  arg <- function(type, grade)
    .h6(c("A", "Bi"), c(0, 20), c(20, 100), clay_pct = c(20, 30),
        structure_type = c("Granular", type), structure_grade = c("Fraca", grade))
  expect_true(soilKey:::carater_argiluvico(arg("Prismatica", "Fraca"))$passed)
  expect_true(soilKey:::carater_argiluvico(arg("Blocos subangulares", "Moderada"))$passed)
  expect_false(soilKey:::carater_argiluvico(arg("Blocos subangulares", "Fraca"))$passed)
  expect_true(is.na(soilKey:::carater_argiluvico(arg(NA, NA))$passed))
  flat <- .h6(c("A", "Bi"), c(0, 20), c(20, 100), clay_pct = c(25, 30),
              structure_type = c("Granular", "Prismatica"),
              structure_grade = c("Fraca", "Forte"))
  expect_false(soilKey:::carater_argiluvico(flat)$passed)
})

test_that("the carater fluvico takes stratification or irregular carbon, within 150 cm (B10)", {
  skip_on_cran()
  # clay regular, carbon erratic at 110 cm: neither sign before v0.9.451
  p <- .h6(c("A", "C1", "C2", "C3", "C4"), c(0, 20, 60, 110, 130),
           c(20, 60, 110, 130, 160), clay_pct = c(20, 22, 24, 26, 28),
           oc_pct = c(1.5, 0.6, 0.3, 1.0, 0.2))
  expect_true(soilKey:::carater_fluvico(p)$passed)
  expect_false(isTRUE(soilKey:::carater_fluvico(p, max_depth_cm = 100)$passed))
})

test_that("the caracter planico's second path is redoxico above the B with the abrupt change (B11)", {
  skip_on_cran()
  pl <- function(rx, na)
    .h6(c("A", "E", "Bt"), c(0, 20, 40), c(20, 40, 100),
        clay_pct = c(10, 10, 40), boundary_distinctness = c("clear", "abrupt", NA),
        redoximorphic_features_pct = c(NA, rx, NA),
        mottle_contrast = c(NA, "distinct", NA),
        na_cmol = c(0, 0, na), cec_cmol = c(5, 5, 10))
  expect_true(soilKey:::carater_planossolico(pl(10, 0))$passed)
  # the sodic B alone no longer makes it
  expect_false(isTRUE(soilKey:::carater_planossolico(pl(NA, 5))$passed))
})

test_that("the decomposition classes read the pyrophosphate index (B12)", {
  skip_on_cran()
  o <- function(fibre, pyro)
    .h6(c("H1", "H2"), c(0, 30), c(30, 60), oc_pct = c(30, 30),
        fiber_content_rubbed_pct = c(fibre, fibre),
        pyrophosphate_index = c(pyro, pyro))
  expect_true(fibrico(o(50, 5))$passed)
  expect_false(fibrico(o(50, 4))$passed)
  expect_true(hemico(o(50, 4))$passed)
  expect_true(is.na(fibrico(o(50, NA))$passed))
  expect_true(fibrico(o(80, NA))$passed)
  expect_true(saprico(o(10, 3))$passed)
  expect_true(hemico(o(10, 4))$passed)
  expect_false(fibrico(o(10, NA))$passed)
})

test_that("the carater durico is the strong cementation (B14)", {
  skip_on_cran()
  dur <- function(desg) .h6(c("A", "E", desg), c(0, 20, 60), c(20, 60, 90))
  expect_true(soilKey:::carater_durico(dur("Bsm"))$passed)
  expect_true(soilKey:::carater_durico(dur("IIB3tsam"))$passed)
  expect_false(soilKey:::carater_durico(dur("Bkm"))$passed)
  expect_false(soilKey:::carater_durico(dur("2a camada"))$passed)
  weak <- .h6(c("A", "Bt"), c(0, 20), c(20, 90),
              cementation_class = c(NA, "weakly"))
  expect_false(soilKey:::carater_durico(weak)$passed)
  strong <- .h6(c("A", "Bt"), c(0, 20), c(20, 90),
                cementation_class = c(NA, "strongly"))
  expect_true(soilKey:::carater_durico(strong)$passed)
})

test_that("the iron oxides are read in the maior parte of the first 100 cm of the B (B17)", {
  skip_on_cran()
  p <- .h6(c("A", "Bw1", "Bw2"), c(0, 20, 40), c(20, 40, 140),
           fe2o3_sulfuric_pct = c(15, 20, 12))
  expect_false(soilKey:::carater_ferrico(p)$passed)
  q <- .h6(c("A", "Bw1", "Bw2"), c(0, 20, 100), c(20, 100, 140),
           fe2o3_sulfuric_pct = c(15, 20, 12))
  expect_true(soilKey:::carater_ferrico(q)$passed)
})

test_that("the carater vertico counts for the vertissolicos classes (B20)", {
  skip_on_cran()
  p <- .h6(c("A", "Bi"), c(0, 20), c(20, 100), clay_pct = c(30, 40),
           slickensides = c(NA, "Pouca"))
  expect_true(soilKey:::carater_vertico(p)$passed)
  expect_true(soilKey:::carater_vertissolico(p)$passed)
  q <- .h6(c("A", "Bi"), c(0, 20), c(20, 100), clay_pct = c(30, 40))
  expect_false(soilKey:::carater_vertico(q)$passed)
})

test_that("the caracteres concrecionario and litoplintico count for the petroplinticos (B22, R15 a)", {
  skip_on_cran()
  cn <- .h6(c("A", "Bcn", "Bt"), c(0, 20, 30), c(20, 30, 100))
  expect_true(soilKey:::carater_concrecionario(cn)$passed)
  expect_true(soilKey:::carater_petroplintico(cn)$passed)
  rec <- .h6(c("A", "Bt"), c(0, 20), c(20, 100),
             site = list(petroplinthite_present = TRUE))
  expect_true(soilKey:::carater_concrecionario(rec)$passed)
  f <- .h6(c("A", "F", "Bt"), c(0, 20, 25), c(20, 25, 100))
  expect_true(soilKey:::carater_litoplintico(f)$passed)
  none <- .h6(c("A", "Bt"), c(0, 20), c(20, 100))
  expect_false(soilKey:::carater_petroplintico(none)$passed)
})

test_that("plinthite enough for the horizon in too thin a layer is the carater plintico (B24)", {
  skip_on_cran()
  p <- .h6(c("A", "Bt", "Btf", "Bt2"), c(0, 20, 60, 70), c(20, 60, 70, 150),
           plinthite_pct = c(NA, NA, 20, NA))
  expect_true(soilKey:::carater_plintico(p)$passed)
})

test_that("the carater retratil is a field observation (B25, R20 a)", {
  skip_on_cran()
  cole <- .h6(c("A", "Bw"), c(0, 20), c(20, 150), cole_value = c(0.02, 0.09))
  expect_false(soilKey:::carater_retratil(cole)$passed)
  obs <- .h6(c("A", "Bw"), c(0, 20), c(20, 150), retractile_present = c(NA, TRUE))
  expect_true(soilKey:::carater_retratil(obs)$passed)
})

test_that("the carater coeso is read in subsurface horizons of medium or finer texture (B2, R16 a)", {
  skip_on_cran()
  co <- function(desg, clay)
    .h6(c(desg, "Bw"), c(0, 40), c(40, 150), clay_pct = c(clay, 30),
        silt_pct = c(10, 10), rupture_resistance = c("very hard", "slightly hard"),
        consistence_moist = c("friable", "friable"))
  expect_false(soilKey:::carater_coeso(co("A", 30))$passed)
  expect_true(soilKey:::carater_coeso(co("BA", 30))$passed)
  expect_false(soilKey:::carater_coeso(co("BA", 5))$passed)
  # consistence not recorded: absent
  none <- .h6(c("A", "Bw"), c(0, 40), c(40, 150), clay_pct = c(30, 30))
  expect_false(soilKey:::carater_coeso(none)$passed)
})
