# v0.9.455: the tenth change of the SiBCS 2018 audit, the families (F1 to F23;
# readings R30 a to R34 a, R36 a).

.h10 <- function(designation, top, bottom, ...) {
  hz <- data.table::data.table(designation = designation, top_cm = top,
                               bottom_cm = bottom, ...)
  PedonRecord$new(site = list(id = "h10", country = "BR"),
                  horizons = ensure_horizon_schema(hz))
}

test_that("the Neossolos Quartzarenicos take the subgrupamento, not the textural group (F1, R34 a)", {
  skip_on_cran()
  p <- .h10(c("A", "C1", "C2"), c(0, 20, 80), c(20, 80, 200),
            sand_pct = c(92, 93, 93), silt_pct = c(4, 4, 4), clay_pct = c(4, 3, 3))
  f <- classify_sibcs_familia(p, ordem_code = "R",
                              nome_superior = "Neossolos Quartzarenicos Orticos tipicos")
  expect_null(f$grupamento_textural)
  expect_equal(f$subgrupamento_textural$value, "muito_arenosa")
})

test_that("the arenicos and espessarenicos are read on the name (F2)", {
  skip_on_cran()
  p <- .h10(c("A", "E", "Bt"), c(0, 30, 120), c(30, 120, 200),
            sand_pct = c(85, 84, 50), silt_pct = c(8, 9, 15), clay_pct = c(7, 7, 35))
  f <- classify_sibcs_familia(p, ordem_code = "P",
                              nome_superior = "Argissolos Vermelhos Distroficos espessarenicos")
  expect_false(is.null(f$subgrupamento_textural))
})

test_that("the subgrupamento follows the textural classes of the triangle (F3)", {
  skip_on_cran()
  sg <- soilKey:::.familia_subgrupo_classe
  expect_equal(sg(90, 6, 4), "muito_arenosa")
  expect_equal(sg(82, 10, 8), "arenosa-media")
  expect_equal(sg(70, 18, 12), "media-arenosa")
  expect_equal(sg(60, 15, 25), "media-argilosa")
  expect_equal(sg(30, 50, 20), "media-siltosa")
})

test_that("the textural group is binary when the A and E differ from the B and C (F4, R33 a)", {
  skip_on_cran()
  p <- .h10(c("A", "Bt1", "Bt2"), c(0, 30, 80), c(30, 80, 200),
            sand_pct = c(70, 40, 38), silt_pct = c(15, 15, 14), clay_pct = c(15, 45, 48))
  g <- soilKey:::familia_grupamento_textural(p)
  expect_equal(g$value, "média/argilosa")
  expect_equal(soilKey:::.familia_termo("grupamento_textural", g$value),
               "média/argilosa")
})

test_that("esqueletica reads the calhaus, not the gravel (F5, R31 a)", {
  skip_on_cran()
  gravel <- .h10(c("A", "C"), c(0, 30), c(30, 100), coarse_fragments_pct = c(50, 60))
  expect_null(soilKey:::familia_constituicao_esqueletica(gravel)$value)
  stones <- .h10(c("A", "C"), c(0, 30), c(30, 100), cobbles_stones_wt_pct = c(40, 60))
  r <- soilKey:::familia_constituicao_esqueletica(stones)
  expect_equal(r$value, "esquelética")
  expect_true(r$evidence$estimated)
})

test_that("the A moderado is undecided where the surface horizon lacks the data (F6)", {
  skip_on_cran()
  p <- .h10(c("A", "Bw"), c(0, 20), c(20, 150), oc_pct = c(1, 0.5),
            munsell_value_moist = c(4, 5), munsell_chroma_moist = c(3, 6))
  r <- soilKey:::familia_tipo_horizonte_superficial(p)
  expect_null(r$value)
  expect_true("bs_pct" %in% r$missing)
})

test_that("the A antropico comes right after the histico (F7, R30 a)", {
  skip_on_cran()
  p <- .h10(c("Ap", "A2", "Bw"), c(0, 25, 40), c(25, 40, 120),
            artefacts_pct = c(5, 0, NA), p_mehlich1_mg_kg = c(40, 10, 2),
            oc_pct = c(1, 0.8, 0.4), bs_pct = c(60, 60, 50),
            munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(3, 3, 6))
  expect_equal(soilKey:::familia_tipo_horizonte_superficial(p)$value, "antrópico")
})

test_that("the A type, V, alico and iron are left out where the name says them (F8, F9, F11, F18)", {
  skip_on_cran()
  p <- .h10(c("A", "Bw1", "Bw2"), c(0, 30, 80), c(30, 80, 200),
            sand_pct = c(30, 25, 25), silt_pct = c(20, 15, 15), clay_pct = c(50, 60, 60),
            oc_pct = c(3, 1, 0.5), bs_pct = c(20, 20, 20), al_cmol = c(2, 2, 2),
            al_sat_pct = c(70, 70, 70), cec_cmol = c(8, 6, 5),
            fe2o3_sulfuric_pct = c(20, 22, 22),
            munsell_value_moist = c(3, 4, 4), munsell_chroma_moist = c(2, 4, 4))
  f <- classify_sibcs_familia(p, ordem_code = "L",
                              nome_superior = "Latossolos Vermelhos Distroferricos tipicos")
  expect_null(f$saturacao_bases)
  expect_null(f$oxidos_ferro)
  expect_false(is.null(f$saturacao_aluminio))
  g <- classify_sibcs_familia(p, ordem_code = "C",
                              nome_superior = "Cambissolos Haplicos Tb Aluminicos tipicos")
  expect_null(g$saturacao_aluminio)
})

test_that("V is read in the B or C, the activity in the B, not in areia franca (F10, F13, F14, F15)", {
  skip_on_cran()
  p <- .h10(c("A", "Bt1", "Bt2"), c(0, 20, 60), c(20, 60, 150),
            bs_pct = c(80, 30, 30), cec_cmol = c(20, 8, 8),
            clay_pct = c(10, 40, 40), silt_pct = c(10, 20, 20), sand_pct = c(80, 40, 40))
  expect_equal(soilKey:::familia_saturacao_bases(p)$value, "distrófico")
  expect_equal(soilKey:::familia_atividade_argila(p)$value, "Tm")
  sandy <- .h10(c("A", "C"), c(0, 20), c(20, 150), cec_cmol = c(3, 2),
                clay_pct = c(6, 7), silt_pct = c(6, 6), sand_pct = c(88, 87))
  expect_null(soilKey:::familia_atividade_argila(sandy)$value)
  cfg <- soilKey:::.familia_dimensoes_por_ordem()
  expect_false(any(vapply(cfg[c("L", "M", "T", "V")], function(x) isTRUE(x$skip_atividade_argila), NA)))
})

test_that("alico is read in any layer, epi- for the surface (F12, R32 a)", {
  skip_on_cran()
  p <- .h10(c("A", "Bw"), c(0, 20), c(20, 150), al_sat_pct = c(70, 20),
            al_cmol = c(1.2, 0.3))
  expect_equal(soilKey:::familia_saturacao_aluminio(p)$value, "epiálico")
})

test_that("the iron oxides of the Litolicos, and of the Nitossolos from 150 g/kg (F16, F19)", {
  skip_on_cran()
  l <- .h10(c("A", "R"), c(0, 30), c(30, 40), fe2o3_sulfuric_pct = c(10, NA))
  expect_equal(soilKey:::familia_oxidos_ferro(l)$value, "mesoférrico")
  n <- .h10(c("A", "Bt"), c(0, 20), c(20, 150), fe2o3_sulfuric_pct = c(16, 16))
  expect_equal(soilKey:::familia_oxidos_ferro(n, min_ferrico_pct = 15)$value, "férrico")
})

test_that("the andico is for the Cambissolos Histicos and the Organossolos Folicos (F20)", {
  skip_on_cran()
  p <- .h10(c("A", "Bi"), c(0, 30), c(30, 100), clay_pct = c(30, 30), sand_pct = c(40, 40))
  f <- classify_sibcs_familia(p, ordem_code = "C",
                              nome_superior = "Cambissolos Humicos Distroficos tipicos")
  expect_null(f$andico)
})

test_that("the Organossolos read the organic material by its carbon, from the surface (F21)", {
  skip_on_cran()
  p <- .h10(c("A1", "A2", "Cg"), c(0, 60, 120), c(60, 120, 200),
            oc_pct = c(20, 15, 0.5))
  expect_equal(soilKey:::familia_organossolo_espessura(p)$value, "espesso")
  q <- .h10(c("H1", "Cg", "H2"), c(0, 60, 90), c(60, 90, 200), oc_pct = c(20, 0.5, 15))
  expect_null(soilKey:::familia_organossolo_espessura(q)$value)
})

test_that("the clay mineralogy has the Ki/Kr classes of the text only (F22)", {
  skip_on_cran()
  p <- .h10(c("A", "Bt"), c(0, 30), c(30, 150), cec_cmol = c(20, 20),
            clay_pct = c(40, 40))
  expect_null(familia_mineralogia_argila_geral(p)$value)
})

test_that("the concretions take the prefix of their depth (F23)", {
  skip_on_cran()
  p <- .h10(c("A", "Bw", "Bwcn"), c(0, 30, 110), c(30, 110, 180))
  r <- soilKey:::familia_concrecionario(p)
  expect_equal(r$value, "endoconcrecionário")
})

test_that("the lenhosidade has the classes of the stoniness (R36 a)", {
  skip_on_cran()
  p <- .h10(c("H1", "H2"), c(0, 40), c(40, 100), oc_pct = c(30, 30),
            woody_fragments_pct = c(5, 20))
  expect_equal(soilKey:::familia_organossolo_lenhosidade(p)$value, "muito_lenhoso")
})
