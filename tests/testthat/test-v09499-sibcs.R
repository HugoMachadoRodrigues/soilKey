# v0.9.499 (Hugo, 2026-12-09): decisions of the pending sheets B and C (part).
# Items (DECISOES.md numbering): 4, FAO 1974 oxic B internal boundaries not
# recorded; 5, the layers of the Japanese Andosol and humic surface tests;
# 6, 11 and 12, SiBCS B latossolico items (a), (c), (f) and the lamellae of
# the B textural, with the BDsolos loader of "que se desfaz"; 10, SCSJ
# substitutes of the phosphate absorption coefficient. Made-up profiles and
# the package examples.

.p499 <- function(..., site = list(id = "p")) {
  cols <- list(...)
  n <- max(lengths(cols))
  h <- make_empty_horizons(n)
  for (k in names(cols)) data.table::set(h, j = k, value = rep_len(cols[[k]], n))
  suppressWarnings(PedonRecord$new(site = site, horizons = h))
}
.set499 <- function(p, rows, ...) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  a <- list(...)
  for (k in names(a)) {
    v <- h[[k]] %||% rep(NA, nrow(h))
    if (is.character(a[[k]]) && !is.character(v)) v <- as.character(v)
    v[rows] <- a[[k]]
    data.table::set(h, j = k, value = v)
  }
  q$horizons <- h
  q
}

test_that("item 4: FAO 1974 oxic B, no internal boundary recorded in a run of 2+ layers is undecided", {
  skip_on_cran()
  ox <- function(bnd, t1 = 20, ...) {
    base <- list(top_cm = c(0, 20, 20 + t1, 80), bottom_cm = c(20, 20 + t1, 80, 200),
                 designation = c("A", "Bo1", "Bo2", "C"),
                 boundary_distinctness = c("clear", bnd, "gradual", NA),
                 clay_pct = 40, silt_pct = 10, sand_pct = 50, oc_pct = c(1.5, 0.5, 0.4, 0.2),
                 cec_cmol = c(8, 6, 6, 6), ca_cmol = 1.95, mg_cmol = 0.975, k_cmol = 0.4875,
                 na_cmol = 0.4875, al_kcl_cmol = 0, weatherable_minerals_pct = 1, bs_pct = 50)
    a <- list(...); base[names(a)] <- a
    do.call(.p499, base)
  }
  # Bo1 20 cm and Bo2 40 cm: Bo2 alone (40 cm) passes; Bo1 + Bo2 has no
  # boundary recorded and is not needed
  r <- oxic_b_fao74(ox(NA))
  expect_true(isTRUE(r$passed))
  # Bo1 20 cm and Bo2 20 cm (C from 60): neither layer alone reaches 30 cm,
  # the two together have no boundary recorded: undecided in 1974
  p <- ox(NA, top_cm = c(0, 20, 40, 60), bottom_cm = c(20, 40, 60, 200))
  hz <- .f74_hz_oxic(.f74_ctx(p))
  st <- vapply(hz$units, function(u) if (isTRUE(u$status)) "T" else "U", "")
  expect_true(length(st) >= 1L && all(st == "U"))
  expect_true("boundary_distinctness" %in% hz$missing)
  expect_true("oxic_internal_boundaries_not_recorded" %in% hz$flags)
  # recorded gradual: the two together pass
  p2 <- ox("gradual", top_cm = c(0, 20, 40, 60), bottom_cm = c(20, 40, 60, 200))
  expect_true(isTRUE(oxic_b_fao74(p2)$passed))
  # recorded clear: fails as one horizon
  p3 <- ox("clear", top_cm = c(0, 20, 40, 60), bottom_cm = c(20, 40, 60, 200))
  hz3 <- .f74_hz_oxic(.f74_ctx(p3))
  expect_length(hz3$units, 0L)
  # the reading is recorded
  rd <- yaml::read_yaml(system.file("rules", "fao1974", "readings.yaml", package = "soilKey"))$readings
  e <- Filter(function(z) identical(z$topic, "Oxic B of 1974"), rd)[[1L]]
  expect_match(e$reading, "0.9.499", fixed = TRUE)
  expect_match(e$reading, "two or more layers undecided", fixed = TRUE)
})

test_that("item 5: the Japanese Andosol test reports the layers it counted", {
  skip_on_cran()
  p <- make_scsj2017_example("andosol")
  a <- andosols_scsj(p)
  expect_true(isTRUE(a$passed))
  # the C (80-110 cm) has the immature kuroboku feature but lies below 50 cm
  expect_identical(as.integer(a$layers), 1:3)
  pc <- make_cscj2011_example("andosol")
  expect_identical(as.integer(andosols_cscj(pc)$layers), 1:3)
  # a fill of other material under 35 cm: the run under the fill is counted
  h <- list(designation = c("^A", "A1", "A2", "C"), top_cm = c(0, 30, 50, 70),
            bottom_cm = c(30, 50, 70, 100), layer_origin = c("fill", NA, NA, NA),
            oc_pct = c(1, 8, 6, 1), phosphate_absorption_coef = c(500, 2000, 1800, 200),
            munsell_hue_moist = "10YR", munsell_value_moist = c(4, 2, 2, 5),
            munsell_chroma_moist = c(3, 2, 2, 4))
  pf <- PedonRecord$new(site = list(id = "f", country = "JP", designation_system = "scsj",
                                    drainage_class = "well drained", land_use = "forest"),
                        horizons = ensure_horizon_schema(data.table::as.data.table(
                          data.frame(h, stringsAsFactors = FALSE))))
  af <- andosols_scsj(pf)
  if (isTRUE(af$passed)) expect_true(all(c(2L, 3L) %in% af$layers))
  expect_false(4L %in% af$layers)
})

test_that("item 5: the humic surface reports the layers it counted and their thickness", {
  skip_on_cran()
  p <- make_scsj2017_example("andosol")
  r <- humic_surface_scsj(p)
  expect_true(isTRUE(r$passed))
  expect_true(length(r$layers) >= 1L)
  th <- sum(p$horizons$bottom_cm[r$layers] - p$horizons$top_cm[r$layers])
  expect_equal(r$evidence$thickness_cm, th)
  expect_true(r$evidence$thickness_cm >= 25)
  # CSCJ Low-humic reads only the answer
  pc <- make_cscj2011_example("andosol")
  expect_identical(low_humic_cscj(pc)$passed, !humic_surface_scsj(pc)$passed)
})

test_that("item 10: a failing substitute decides only when both are measured", {
  skip_on_cran()
  des <- list(role = c("A", "A", "A", "A", "A"))
  h <- data.frame(phosphate_absorption_coef = NA_real_,
                  phosphate_retention_pct = c(50, 50, NA, 50, 50),
                  al_ox_pct = c(NA, 0.5, 0.5, NA, 0.6), fe_ox_pct = c(NA, 0.4, 0.4, NA, NA),
                  fiber_content_rubbed_pct = NA_real_,
                  active_al_test = c(NA, NA, NA, "2+", NA))
  kb <- .scsj_kuroboku_rows(h, des, rep(5, 5))
  # P retention fails, Alo + 1/2 Feo not measured: undecided (0.9.498: FALSE)
  expect_true(is.na(kb[1L]))
  # both measured and failing: FALSE
  expect_false(kb[2L])
  # Alo + 1/2 Feo fails, P retention not measured: undecided
  expect_true(is.na(kb[3L]))
  # one failing, the other not measured: the field test decides
  expect_true(kb[4L])
  # Alo measured, Feo missing, Alo below 2: Alo + 1/2 Feo unknown
  expect_true(is.na(kb[5L]))
  # the CSCJ reads P retention alone in a layer of volcanic ejecta
  kc <- .scsj_kuroboku_rows(h, des, rep(5, 5), list(ejecta = c(TRUE, FALSE, FALSE, FALSE, FALSE)), "cscj2011")
  expect_false(kc[1L])
  # the immature kuroboku feature: P retention 90 (above its range), Alo +
  # 1/2 Feo not measured: the third criterion falls to the carbon
  hi <- data.frame(phosphate_absorption_coef = NA_real_, phosphate_retention_pct = c(90, 90),
                   al_ox_pct = c(NA, 3), fe_ox_pct = c(NA, 1), coarse_fragments_pct = NA_real_)
  orig <- list(ejecta = c(TRUE, TRUE))
  ik <- .scsj_immature_kuroboku_rows(hi, des, c(NA, NA), orig)
  expect_true(is.na(ik[1L]))
  expect_true(is.na(ik[2L]))  # out of the range by both, carbon not recorded
  ik2 <- .scsj_immature_kuroboku_rows(hi, des, c(1, 1), orig)
  expect_true(is.na(ik2[1L])); expect_false(ik2[2L])
  # the CSCJ: P retention is the only substitute
  ik3 <- .scsj_immature_kuroboku_rows(hi, des, c(1, 1), orig, "cscj2011")
  expect_false(ik3[1L])
  rd <- yaml::read_yaml(system.file("rules", "scsj2017", "readings.yaml", package = "soilKey"))$readings
  e <- Filter(function(z) identical(z$topic, "Kuroboku feature"), rd)[[1L]]
  expect_match(e$reading, "only when both are measured", fixed = TRUE)
})

test_that("items 6 and 12: B latossolico item (a), structure, excludes only what it rules out", {
  skip_on_cran()
  p <- make_latossolo_canonical()
  r <- B_latossolico(p)
  expect_true(isTRUE(r$passed))
  expect_true(all(r$evidence$item_a_structure[r$layers] == "fit"))
  # angular blocks in Bw1 and Bw2: only the BA (30 cm) is left
  q <- .set499(p, 4:5, structure_type = "angular blocky")
  expect_false(isTRUE(B_latossolico(q)$passed))
  # subangular blocks of strong grade are ruled out; a range "moderada a
  # forte" is read by its lower end
  expect_false(isTRUE(B_latossolico(.set499(p, 4:5, structure_grade = "strong"))$passed))
  expect_true(isTRUE(B_latossolico(.set499(p, 4:5, structure_grade = "Moderada a forte"))$passed))
  # granular: medium or larger is ruled out, "pequena a media" is pequena
  g <- .set499(p, 4:5, structure_type = "Granular", structure_grade = "Forte")
  expect_true(isTRUE(B_latossolico(.set499(g, 4:5, structure_size = "Muito pequena"))$passed))
  expect_false(isTRUE(B_latossolico(.set499(g, 4:5, structure_size = "Media"))$passed))
  expect_true(isTRUE(B_latossolico(.set499(g, 4:5, structure_size = "Pequena a media"))$passed))
  # single grain, prismatic and platy are ruled out
  for (ty in c("Grãos simples", "prismatic", "Laminar"))
    expect_false(isTRUE(B_latossolico(.set499(p, 4:5, structure_type = ty))$passed))
  # not recorded, massive and "que se desfaz" pass, flagged
  for (ty in c(NA, "Maciça", "Maciça porosa que se desfaz em Granular")) {
    s <- B_latossolico(.set499(p, 4:5, structure_type = ty, structure_grade = NA_character_,
                               structure_size = NA_character_))
    expect_true(isTRUE(s$passed))
    expect_match(s$notes, "item (a)", fixed = TRUE)
    expect_true(all(s$evidence$item_a_structure[4:5] == "flag"))
  }
  # the canonical name does not change
  expect_match(classify_sibcs(p)$name, "^Latossolos Vermelhos")
})

test_that("item 6: B latossolico item (c), rock structure, a field observation", {
  skip_on_cran()
  p <- make_latossolo_canonical()
  expect_true(isTRUE(B_latossolico(.set499(p, 4:5, rock_structure_pct = 4))$passed))
  expect_false(isTRUE(B_latossolico(.set499(p, 4:5, rock_structure_pct = 5))$passed))
  # saprolite stands in where rock structure is not recorded
  expect_false(isTRUE(B_latossolico(.set499(p, 4:5, saprolite_pct = 20))$passed))
})

test_that("item 11: B latossolico item (f), weatherable minerals tested where recorded, else met with a flag", {
  skip_on_cran()
  p <- make_latossolo_canonical()
  r <- B_latossolico(p)
  # v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 14): the canonical
  # records no rock structure, which the notes now list as assumed (item
  # c); nothing about item (f), whose minerals it records
  expect_false(grepl("item (f)", r$notes, fixed = TRUE))
  expect_match(r$notes, "item (c)", fixed = TRUE)
  expect_false(isTRUE(B_latossolico(.set499(p, 4:5, weatherable_minerals_pct = 4))$passed))
  expect_true(isTRUE(B_latossolico(.set499(p, 4:5, weatherable_minerals_pct = 3.9))$passed))
  expect_false(isTRUE(B_latossolico(.set499(p, 4:5, muscovite_pct = 6))$passed))
  q <- .set499(p, 1:5, weatherable_minerals_pct = NA_real_)
  s <- B_latossolico(q)
  expect_true(isTRUE(s$passed))
  expect_true(all(is.na(s$evidence$item_f_weatherable_minerals[s$layers])))
  expect_match(s$notes, "item (f)", fixed = TRUE)
  expect_match(s$notes, "L21", fixed = TRUE)
})

test_that("item 6: lamellae of 15 cm or more together make a B textural", {
  skip_on_cran()
  sandy <- function(lam) .p499(
    top_cm = c(0, 20, 60, 120), bottom_cm = c(20, 60, 120, 200),
    designation = c("A", "C1", "C2", "C3"), clay_pct = c(6, 5, 5, 5), silt_pct = 3,
    sand_pct = c(91, 92, 92, 92), lamellae_cumulative_cm = lam)
  expect_false(isTRUE(B_textural(sandy(c(NA, NA, NA, NA)))$passed))
  r <- B_textural(sandy(c(NA, 8, 7, NA)))
  expect_true(isTRUE(r$passed))
  expect_identical(as.integer(r$layers), 2:3)
  expect_equal(r$evidence$item_d_lamellae$lamellae_cm, 15)
  expect_false(isTRUE(carater_lamelas_rq(sandy(c(NA, 8, 7, NA)))$passed))
  # fewer than 15 cm: no B textural, the caracter of the Quartzarenicos
  expect_false(isTRUE(B_textural(sandy(c(NA, 8, 6, NA)))$passed))
  expect_true(isTRUE(carater_lamelas_rq(sandy(c(NA, 8, 6, NA)))$passed))
})

test_that("item 12: the BDsolos loader keeps the structure a massive one breaks into", {
  skip_on_cran()
  raw <- list(structure_type_2_raw = c("Granular", "Blocos subangulares", "Granular", NA, "Granular"),
              structure_grade_2_raw = c("Fraca", "Fraca", "Forte", NA, NA),
              structure_size_2_raw = c("Pequena", "Media", "Muito pequena", NA, "Pequena"))
  type <- c("Maciça porosa que se desfaz", "Maciça que se desfaz",
            "Blocos subangulares que se desfaz", "Maciça que se desfaz", "Maciça porosa que se desfaz")
  st <- .bdsolos_structure_occurrences(type, c(NA, NA, "Fraca", NA, "Fraca"),
                                       c(NA, NA, "Media", NA, "Muito pequena"), raw,
                                       designation = c("Bw1", "Bw2", "Bw3", "Bw4", "A"))
  expect_identical(st$type[1L], "Maciça porosa que se desfaz em Granular")
  expect_identical(st$grade[1L], "Fraca"); expect_identical(st$size[1L], "Pequena")
  # a blocky second structure in a B is the structure of the horizon (0.9.449)
  expect_identical(st$type[2L], "Blocos subangulares")
  # not massive: unchanged
  expect_identical(st$type[3L], "Blocos subangulares que se desfaz")
  # nothing recorded after it: unchanged
  expect_identical(st$type[4L], "Maciça que se desfaz")
  # the size of the second where it records one, the first grade kept
  expect_identical(st$type[5L], "Maciça porosa que se desfaz em Granular")
  expect_identical(st$grade[5L], "Fraca"); expect_identical(st$size[5L], "Pequena")
})

test_that("items 6, 11 and 12: the SiBCS readings are recorded", {
  skip_on_cran()
  rd <- yaml::read_yaml(system.file("rules", "sibcs5", "readings.yaml", package = "soilKey"))$readings
  r499 <- Filter(function(e) identical(e$version, "0.9.499"), rd)
  expect_length(r499, 5L)
  expect_true(all(grepl("(Hugo, 2026-12-09)", vapply(r499, `[[`, "", "reading"), fixed = TRUE)))
  expect_true(any(grepl("L21", vapply(r499, `[[`, "", "reading"), fixed = TRUE)))
})
