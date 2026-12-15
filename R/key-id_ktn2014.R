# =============================================================================
# v0.9.518 (Hugo, 2026-12-14, id_ktn2014) -- the Indonesian national soil
# classification, Klasifikasi Tanah Nasional, in its 2014 edition (Subardja
# et al. 2014, Petunjuk Teknis Klasifikasi Tanah Nasional, Edisi-1): the 20
# Jenis Tanah and the 113 Macam Tanah of the key of Lampiran 2 (pp. 26-36).
# Hugo decided on 2026-12-14 to implement the 2014 edition now (sheet item
# 0, option a) rather than wait for the second edition of 2016. The
# readings are in inst/rules/id_ktn2014/readings.yaml; the criteria in
# R/diagnostics-id_ktn2014.R.
# =============================================================================

.IDK_NOT_CLASSIFIED <- "[Not classified in the KTN 2014 (Edisi-1)]"

#' Classify a pedon in the Indonesian national soil classification (KTN 2014)
#'
#' Keys a pedon through the Indonesian national soil classification,
#' \emph{Klasifikasi Tanah Nasional}, as published in its 2014 edition
#' (Subardja et al. 2014, \emph{Petunjuk Teknis Klasifikasi Tanah Nasional,
#' Edisi-1}): the 20 Jenis Tanah (soil kinds) of the key of Lampiran 2, in
#' its order (Organosol, Litosol, Umbrisol, Renzina, Aluvial, Regosol,
#' Grumusol, Arenosol, Andosol, Latosol, Molisol, Kambisol, Gleisol,
#' Nitosol, Podsolik, Mediteran, Planosol, Podsol, Oksisol, Lateritik), and
#' under each its Macam Tanah (113 in all, 116 names with the Litosol,
#' Umbrisol and Renzina, which have none), coded with the symbols of Lampiran 3 (\code{"Bd"}: Kambisol
#' Distrik). The key follows the 2014 edition, not the second edition of
#' 2016, which soilKey does not hold.
#'
#' The key of 2014 copies the FAO-Unesco Legend of 1974 with some numbers of
#' the Keys to Soil Taxonomy, so its criteria are read with soilKey's FAO
#' 1974 readers and the readings Hugo decided for that legend, with the
#' national numbers: 50 cm of organic material for the Organosol, 20 cm to
#' rock for the Litosol, B horizons 25 cm thick (the oxic B 30 cm, its CEC
#' of the clay by NH4OAc), a bulk density below 0.90 for the Andosol, a
#' base saturation of 35 \% between the Podsolik and the Mediteran, the
#' Latosol and Molisol of the national key, and an organic-carbon stock of
#' 12 kg per m2 to 1 m for the Humik units. The decisions taken on
#' 2026-12-09 and 2026-12-14 are recorded in \code{system.file("rules",
#' "id_ktn2014", "readings.yaml", package = "soilKey")}.
#'
#' \strong{Where the name stops.} Each Jenis asks its own criteria; the key
#' has no residual Jenis, so a soil no Jenis takes is \code{"[Not
#' classified in the KTN 2014 (Edisi-1)]"}. A class the data leave
#' undecided stops the name (sheet item 31): an undecided Macam keyed
#' before the one that passed leaves the name at the Jenis; an undecided
#' Jenis keyed before the one that passed leaves the name undecided between
#' them (\code{"[Undecided in the ...: ...]"}). A decision resting on a
#' reader of another system that stands in for an undecided FAO 1974
#' criterion (the USDA or WRB horizons, the WRB andic properties, the
#' rubbed fibre) caps the evidence grade at C.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("id_ktn2014")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"id_ktn2014"}, the deepest class decided in \code{name}, the
#'   Jenis in \code{rsg_or_order}, the classes of each level in
#'   \code{levels} (codes of Lampiran 3), the key trace and
#'   \code{provisional_because}.
#' @references Subardja, D.S., Ritung, S., Anda, M., Sukarman, Suryani, E.
#'   and Subandiono, R.E. (2014). Petunjuk Teknis Klasifikasi Tanah
#'   Nasional. Edisi-1. Balai Besar Penelitian dan Pengembangan Sumberdaya
#'   Lahan Pertanian, Badan Penelitian dan Pengembangan Pertanian, Bogor.
#' @seealso \code{\link{make_id_ktn2014_example}},
#'   \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_id_ktn2014(make_id_ktn2014_example("kambisol"),
#'                            on_missing = "silent")
#' res$name
#' res$levels
#' @export
classify_id_ktn2014 <- function(pedon, rules = NULL,
                                on_missing = c("warn", "silent", "error"),
                                gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  rules <- rules %||% load_rules("id_ktn2014")
  res <- classify_hierarchical("id_ktn2014", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)
  .idk_finish(res, rules, pedon)
}

# The stops, names and grade of a KTN result (items 10, 31): see the
# documentation of classify_id_ktn2014().
.idk_finish <- function(res, rules, pedon) {
  sys <- .system_get("id_ktn2014")
  lv <- res$levels
  named <- is.data.frame(lv) && nrow(lv) > 0L
  j <- if (named) lv$code[lv$level == "jenis"][1L] else NA_character_
  m <- if (named && any(lv$level == "macam")) lv$code[lv$level == "macam"][1L] else NA_character_
  traces <- list(jenis = res$trace$jenis, macam = res$trace$macam)
  und <- .usda_undecided_by_level(traces, list(jenis = if (!is.na(j)) j, macam = if (!is.na(m)) m))
  res$ambiguities <- c(und$ambiguities, .hier_stop_ambiguities(res))
  drop <- "^Provisional: [0-9]+ class|^The name was reached past [0-9]+ undecided class|^No class of the jenis key passed"
  warnings <- res$warnings[!grepl(drop, res$warnings)]
  grade <- compute_evidence_grade(pedon, res$trace$jenis)
  cap <- function(g) if (!is.na(g) && g %in% c("A", "B")) "C" else g
  und_j <- und$by_level$jenis %||% character(0)
  und_m <- und$by_level$macam %||% character(0)
  jname <- function(code) {
    e <- Find(function(z) identical(as.character(z$code), code), rules$jenis)
    as.character(e$name %||% code)
  }

  if (is.na(j)) {
    # item 10: no Jenis passed
    if (length(und_j)) {
      grade <- cap(grade)
      warnings <- c(warnings, sprintf(paste(
        "No Jenis passed and the data leave %d undecided (%s): the soil is one of them or is not",
        "classified in the KTN 2014, which has no residual Jenis (item 10); the evidence grade is",
        "at most C. See $ambiguities and $missing_data."), length(und_j), paste(und_j, collapse = ", ")))
    } else {
      res$name <- .IDK_NOT_CLASSIFIED
      warnings <- c(warnings, sprintf(paste(
        "Not classified: none of the %d Jenis of the KTN 2014 passed, and the key has no residual",
        "Jenis (item 10); see $trace for the test that failed in each."), length(traces$jenis)))
    }
    res$evidence_grade <- grade
    res$warnings <- warnings
    return(res)
  }

  if (length(und_j)) {
    # item 31: an undecided Jenis before the one that passed stops the name
    cand <- c(und_j, j)
    res$name <- sprintf("[Undecided in the %s: %s]", sys$display$en,
                        paste(sprintf("%s (%s)", vapply(cand, jname, ""), cand), collapse = ", "))
    res$levels <- lv[0L, , drop = FALSE]
    res$rsg_or_order <- NA_character_
    res$evidence_grade <- cap(grade)
    res$warnings <- c(warnings, sprintf(paste(
      "The data leave %d Jenis keyed before %s undecided (%s): %s passed on its own criteria, but",
      "it holds only if they fail, so the name stops at the candidates (item 31) and the evidence",
      "grade is at most C. See $ambiguities and $missing_data."),
      length(und_j), j, paste(und_j, collapse = ", "), j))
    return(res)
  }

  if (!is.na(m) && length(und_m)) {
    # item 31: an undecided Macam before the one that passed: the name stops
    # at the Jenis
    res$levels <- lv[lv$level != "macam", , drop = FALSE]
    res$name <- res$levels$name[nrow(res$levels)]
    warnings <- c(warnings, sprintf(paste(
      "The data leave %d Macam keyed before %s undecided (%s): the name stops at the Jenis %s",
      "(item 31). See $ambiguities and $missing_data."),
      length(und_m), m, paste(und_m, collapse = ", "), res$name))
    m <- NA_character_
  } else if (is.na(m) && length(und_m)) {
    warnings <- c(warnings, sprintf(paste(
      "No Macam passed and the data leave %d undecided (%s): the name stops at the Jenis (item",
      "31). See $ambiguities and $missing_data."), length(und_m), paste(und_m, collapse = ", ")))
  }

  # the stand-ins the classes kept rest on (a lower grade)
  rests <- function(level, code, taxa) {
    e <- traces[[level]][[code]]
    if (!is.list(e) || !isTRUE(e$passed)) return(character(0))
    t <- Find(function(z) identical(as.character(z$code), code), taxa %||% list())
    comb <- intersect(names(t$tests %||% list()), .FAO_COMBINATORS)[1L]
    if (is.na(comb)) return(character(0))
    .fao_rests_on(e$evidence, comb, TRUE)
  }
  si <- unique(c(rests("jenis", j, rules$jenis),
                 if (!is.na(m)) rests("macam", m, rules$macam[[j]])))
  if (length(si)) {
    grade <- cap(grade)
    warnings <- c(warnings, sprintf(paste(
      "The name rests on a reader of another system, or a reading of lower grade, standing in for",
      "a criterion the KTN 2014 leaves undecided on these data (%s): the evidence grade is at most",
      "C. See $trace."), paste(si, collapse = ", ")))
  }
  res$evidence_grade <- grade
  res$warnings <- warnings
  res
}


#' Example pedons for the Indonesian Jenis Tanah (KTN 2014)
#'
#' Small, plausible profiles written for the tests and examples, one per
#' Jenis Tanah of the Indonesian national soil classification in its 2014
#' edition (Subardja et al. 2014), each built from the criteria of its Jenis
#' in Lampiran 2 with the properties the key reads. They are not real
#' profiles.
#'
#' @param jenis One of \code{"organosol"}, \code{"litosol"},
#'   \code{"umbrisol"}, \code{"renzina"}, \code{"aluvial"},
#'   \code{"regosol"}, \code{"grumusol"}, \code{"arenosol"},
#'   \code{"andosol"}, \code{"latosol"}, \code{"molisol"},
#'   \code{"kambisol"}, \code{"gleisol"}, \code{"nitosol"},
#'   \code{"podsolik"}, \code{"mediteran"}, \code{"planosol"},
#'   \code{"podsol"}, \code{"oksisol"}, \code{"lateritik"}.
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_id_ktn2014_example("latosol")
#' p$horizons[, c("designation", "top_cm", "bottom_cm", "clay_pct")]
#' @export
make_id_ktn2014_example <- function(jenis = c("organosol", "litosol", "umbrisol", "renzina",
                                              "aluvial", "regosol", "grumusol", "arenosol",
                                              "andosol", "latosol", "molisol", "kambisol",
                                              "gleisol", "nitosol", "podsolik", "mediteran",
                                              "planosol", "podsol", "oksisol", "lateritik")) {
  jenis <- match.arg(jenis)
  mk <- function(h, site = list()) {
    site <- utils::modifyList(list(id = paste0("id_ktn2014-", jenis), country = "ID",
                                   drainage_class = "well drained", parent_material = "granite",
                                   soil_moisture_regime = "udic"), site)
    n <- max(lengths(h))
    base <- list(na_cmol = 0.1, caco3_pct = 0, caso4_pct = 0, ec_dS_m = 0.4,
                 redoximorphic_features_pct = 0, coarse_fragments_pct = 0)
    for (k in setdiff(names(base), names(h))) h[[k]] <- base[[k]]
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    PedonRecord$new(site = site, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  switch(jenis,
    # 70 cm of hemic peat over a gleyed clay (Organosol Hemik)
    organosol = mk(list(
      designation = c("H1", "H2", "Cg"), top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 130),
      oc_pct = c(40, 35, 1), clay_pct = c(NA, NA, 30), silt_pct = c(NA, NA, 40), sand_pct = c(NA, NA, 30),
      bulk_density_g_cm3 = c(0.15, 0.2, 1.4), fiber_content_unrubbed_pct = c(45, 30, NA),
      ph_h2o = c(3.8, 3.9, 5.5), cec_cmol = c(90, 80, 15), bs_pct = c(10, 10, 40),
      munsell_hue_moist = c("10YR", "10YR", "5GY"), munsell_value_moist = c(2, 2, 5),
      munsell_chroma_moist = c(1, 1, 1), redoximorphic_features_pct = c(0, 0, 20)),
      list(drainage_class = "very poorly drained", parent_material = "peat over marine clay")),
    # a loam on granite rock at 15 cm (Litosol)
    litosol = mk(list(
      designation = c("A", "R"), top_cm = c(0, 15), bottom_cm = c(15, 60),
      clay_pct = c(18, NA), silt_pct = c(40, NA), sand_pct = c(42, NA), oc_pct = c(1.5, NA),
      cec_cmol = c(12, NA), bs_pct = c(80, NA), ph_h2o = c(6.5, NA),
      munsell_hue_moist = c("10YR", NA), munsell_value_moist = c(4, NA), munsell_chroma_moist = c(3, NA),
      structure_grade = c("weak", NA), structure_type = c("granular", NA))),
    # a dark acid A, 20 cm, over the weathered granite (Umbrisol)
    umbrisol = mk(list(
      designation = c("A", "C1", "C2"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 130),
      clay_pct = c(18, 18, 17), silt_pct = 40, sand_pct = c(42, 42, 43), oc_pct = c(3, 0.3, 0.2),
      cec_cmol = c(10, 9, 9), ecec_cmol = c(10, 9, 9), bs_pct = c(35, 85, 85), ph_h2o = c(5.5, 6.5, 6.5),
      munsell_hue_moist = "10YR", munsell_value_moist = c(3, 5, 5), munsell_chroma_moist = c(2, 4, 4),
      munsell_value_dry = c(5, 6, 6), structure_grade = c("strong", "structureless", "structureless"),
      structure_type = c("granular", "massive", "massive"), boundary_distinctness = "clear")),
    # a dark A over chalky marl with more than 40 % CaCO3 (Renzina)
    renzina = mk(list(
      designation = c("A", "Ck"), top_cm = c(0, 25), bottom_cm = c(25, 60),
      clay_pct = 18, silt_pct = 40, sand_pct = 42, oc_pct = c(3, 0.4), cec_cmol = c(25, 9),
      bs_pct = c(80, 85), ph_h2o = c(7.6, 8.2), caco3_pct = c(10, 45),
      munsell_hue_moist = "10YR", munsell_value_moist = c(3, 6), munsell_chroma_moist = c(2, 3),
      munsell_value_dry = c(5, 7), structure_grade = c("strong", "structureless"),
      structure_type = c("granular", "massive"), boundary_distinctness = "clear"),
      list(parent_material = "limestone marl")),
    # young stratified river alluvium, loamy (Aluvial Eutrik)
    aluvial = mk(list(
      designation = c("A", "C1", "C2", "C3", "C4"), top_cm = c(0, 15, 40, 70, 100),
      bottom_cm = c(15, 40, 70, 100, 140), clay_pct = c(20, 12, 25, 10, 22),
      silt_pct = c(50, 30, 50, 25, 50), sand_pct = c(30, 58, 25, 65, 28),
      oc_pct = c(1.5, 0.3, 0.9, 0.15, 0.6), cec_cmol = c(14, 8, 16, 6, 14), bs_pct = c(85, 85, 90, 90, 90),
      ph_h2o = 6.5, bulk_density_g_cm3 = 1.35, munsell_hue_moist = "10YR",
      munsell_value_moist = c(4, 5, 4, 5, 4), munsell_chroma_moist = c(3, 4, 3, 4, 3),
      stratification_pattern = c(NA, "stratified", "stratified", "stratified", "stratified"),
      boundary_distinctness = "clear"),
      list(parent_material = "river alluvium")),
    # loose sand with no B and no bleached material (Regosol Eutrik)
    regosol = mk(list(
      designation = c("A", "C1", "C2"), top_cm = c(0, 15, 60), bottom_cm = c(15, 60, 130),
      clay_pct = c(5, 4, 3), silt_pct = c(8, 6, 5), sand_pct = c(87, 90, 92), oc_pct = c(0.8, 0.3, 0.1),
      cec_cmol = c(4, 2, 2), ecec_cmol = c(4, 2, 2), bs_pct = c(70, 70, 70), ph_h2o = 6.5,
      bulk_density_g_cm3 = 1.5,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 4, 4),
      structure_grade = c("weak", "structureless", "structureless"),
      structure_type = c("granular", "single grain", "single grain"), boundary_distinctness = "clear"),
      list(parent_material = "beach sand")),
    # a dark cracking clay (Grumusol)
    grumusol = mk(list(
      designation = c("A", "Bss1", "Bss2", "C"), top_cm = c(0, 25, 60, 110),
      bottom_cm = c(25, 60, 110, 150), clay_pct = c(45, 50, 52, 48), silt_pct = c(30, 28, 28, 30),
      sand_pct = c(25, 22, 20, 22), oc_pct = c(1.4, 0.8, 0.5, 0.3), cec_cmol = c(40, 42, 44, 40),
      bs_pct = c(90, 92, 95, 95), ph_h2o = 7, munsell_hue_moist = "10YR",
      munsell_value_moist = c(3, 3, 4, 5), munsell_chroma_moist = c(2, 2, 2, 3),
      structure_grade = c("strong", "strong", "moderate", "weak"),
      structure_type = c("granular", "wedge-shaped", "angular blocky", "massive"),
      slickensides = c(NA, "many", "common", NA), cracks_width_cm = c(2, 1.5, NA, NA),
      cracks_depth_cm = c(70, 70, NA, NA), boundary_distinctness = "clear"),
      list(parent_material = "marl")),
    # a bleached sand (Arenosol Albik)
    arenosol = mk(list(
      designation = c("A", "E", "C"), top_cm = c(0, 15, 70), bottom_cm = c(15, 70, 150),
      clay_pct = c(4, 3, 3), silt_pct = c(6, 5, 4), sand_pct = c(90, 92, 93), oc_pct = c(0.6, 0.1, 0.1),
      cec_cmol = c(3, 1, 1), bs_pct = c(60, 60, 60), ph_h2o = 6, bulk_density_g_cm3 = 1.5,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6, 6), munsell_chroma_moist = c(2, 2, 4),
      munsell_value_dry = c(6, 8, 7), munsell_chroma_dry = c(2, 1, 4),
      structure_grade = c("weak", "structureless", "structureless"),
      structure_type = c("granular", "single grain", "single grain"), boundary_distinctness = "clear"),
      list(parent_material = "sandstone")),
    # a dark, light and acid volcanic ash soil (Andosol Umbrik)
    andosol = mk(list(
      designation = c("A", "Bw", "C"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 130),
      clay_pct = c(15, 14, 10), silt_pct = 45, sand_pct = c(40, 41, 50), oc_pct = c(6, 2, 0.5),
      cec_cmol = c(30, 25, 15), ecec_cmol = c(30, 25, 15), bs_pct = c(30, 25, 25), ph_h2o = 5.5,
      bulk_density_g_cm3 = c(0.70, 0.75, 0.80), volcanic_glass_pct = 10, phosphate_retention_pct = c(92, 90, 88),
      fe_ox_pct = c(1.5, 1.5, 1.2), al_ox_pct = c(3, 3, 2.5), cec_ph82_cmol = c(35, 30, 20),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 4), munsell_chroma_moist = c(2, 3, 4),
      munsell_value_dry = c(3, 4, 5), munsell_chroma_dry = c(2, 3, 4),
      structure_grade = c("moderate", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"), smeary_consistence = c(TRUE, TRUE, NA),
      boundary_distinctness = "clear"),
      list(parent_material = "volcanic ash")),
    # a deep, red, friable and homogeneous clay on basalt (Latosol Rodik)
    latosol = mk(list(
      designation = c("A", "Bw1", "Bw2", "Bw3"), top_cm = c(0, 20, 70, 130),
      bottom_cm = c(20, 70, 130, 180), clay_pct = c(50, 56, 58, 58), silt_pct = c(20, 18, 17, 17),
      sand_pct = c(30, 26, 25, 25), oc_pct = c(2, 0.9, 0.5, 0.3), cec_cmol = c(16, 15, 15, 15),
      ecec_cmol = c(10, 9, 9, 9), bs_pct = c(30, 25, 25, 25), ph_h2o = 5, bulk_density_g_cm3 = 1.1,
      weatherable_minerals_pct = 5, munsell_hue_moist = c("5YR", "2.5YR", "2.5YR", "2.5YR"),
      munsell_value_moist = c(3, 3, 3, 3), munsell_chroma_moist = c(4, 6, 6, 6),
      munsell_value_dry = c(5, 4, 4, 4), munsell_chroma_dry = c(4, 6, 6, 6),
      structure_grade = c("moderate", "moderate", "moderate", "weak"),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "subangular blocky"),
      consistence_moist = "friable", boundary_distinctness = c("clear", "gradual", "diffuse", NA)),
      list(parent_material = "basalt")),
    # a deep, homogeneous clay with a mollic A and high base saturation
    # (Molisol Kromik)
    molisol = mk(list(
      designation = c("A", "Bw1", "Bw2", "Bw3"), top_cm = c(0, 30, 70, 130),
      bottom_cm = c(30, 70, 130, 180), clay_pct = c(58, 62, 64, 64), silt_pct = c(22, 20, 18, 18),
      sand_pct = c(20, 18, 18, 18), oc_pct = c(2.5, 1, 0.6, 0.3), cec_cmol = c(30, 22, 22, 22),
      ecec_cmol = c(25, 18, 18, 18), bs_pct = c(70, 65, 60, 60), ph_h2o = 6.5, bulk_density_g_cm3 = 1.1,
      weatherable_minerals_pct = 5, munsell_hue_moist = "5YR", munsell_value_moist = c(2, 3, 3, 3),
      munsell_chroma_moist = c(2, 4, 4, 4), munsell_value_dry = c(3, 4, 4, 4),
      munsell_chroma_dry = c(2, 4, 4, 4), structure_grade = c("strong", "moderate", "moderate", "weak"),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "subangular blocky"),
      consistence_moist = "friable", boundary_distinctness = c("clear", "gradual", "diffuse", NA)),
      list(parent_material = "basalt")),
    # a brown loam with a cambic B (Kambisol Kromik)
    kambisol = mk(list(
      designation = c("A", "Bw", "C"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 130),
      clay_pct = c(20, 22, 20), silt_pct = 40, sand_pct = c(40, 38, 40), oc_pct = c(1.2, 0.5, 0.2),
      cec_cmol = c(12, 12, 11), ecec_cmol = c(12, 12, 11), bs_pct = c(70, 70, 75), ph_h2o = 6.5,
      bulk_density_g_cm3 = 1.3, munsell_hue_moist = c("10YR", "7.5YR", "10YR"),
      munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(3, 6, 4),
      structure_grade = c("weak", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"), boundary_distinctness = "clear")),
    # a gleyed loam with groundwater within 50 cm (Gleisol Eutrik)
    gleisol = mk(list(
      designation = c("A", "Bw", "Cg"), top_cm = c(0, 20, 45), bottom_cm = c(20, 45, 130),
      clay_pct = c(25, 28, 30), silt_pct = c(45, 42, 40), sand_pct = 30, oc_pct = c(1.5, 0.5, 0.3),
      cec_cmol = c(18, 18, 19), ecec_cmol = c(18, 18, 19), bs_pct = c(70, 70, 75), ph_h2o = 6.5,
      bulk_density_g_cm3 = 1.4, n_value = c(0.4, 0.4, 0.5), munsell_hue_moist = c("10YR", "7.5YR", "5GY"),
      munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(2, 5, 1),
      redoximorphic_features_pct = c(0, 5, 30),
      structure_grade = c("weak", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"), boundary_distinctness = "clear"),
      list(drainage_class = "poorly drained", parent_material = "marine clay")),
    # a deep red clay with shiny polyhedral peds (Nitosol Rodik)
    nitosol = mk(list(
      designation = c("A", "AB", "Bt1", "Bt2", "Bt3"), top_cm = c(0, 15, 30, 70, 120),
      bottom_cm = c(15, 30, 70, 120, 170), clay_pct = c(40, 48, 60, 62, 58), silt_pct = c(20, 18, 15, 14, 16),
      sand_pct = c(40, 34, 25, 24, 26), oc_pct = c(2, 1.2, 0.6, 0.4, 0.2), cec_cmol = c(14, 15, 18, 18, 17),
      ecec_cmol = c(12, 12, 15, 15, 14), bs_pct = c(40, 35, 30, 30, 30), ph_h2o = 5.2,
      bulk_density_g_cm3 = 1.1, weatherable_minerals_pct = 2, fe_dcb_pct = 9,
      munsell_hue_moist = c("2.5YR", "2.5YR", "10R", "10R", "10R"), munsell_value_moist = 3,
      munsell_chroma_moist = c(4, 4, 6, 6, 6), munsell_value_dry = c(4, 4, 4, 4, 4),
      structure_grade = c("moderate", "strong", "strong", "strong", "moderate"),
      structure_type = c("granular", "angular blocky", "polyhedral", "polyhedral", "polyhedral"),
      clay_films_amount = c(NA, NA, "many", "many", "common"),
      pressure_faces = c(NA, NA, "many", "many", "common"),
      boundary_distinctness = c("gradual", "gradual", "diffuse", "diffuse", NA)),
      list(parent_material = "basalt")),
    # an acid, leached soil with an argillic B (Podsolik Haplik)
    podsolik = mk(list(
      designation = c("A", "AB", "Bt1", "Bt2", "BC"), top_cm = c(0, 15, 35, 70, 110),
      bottom_cm = c(15, 35, 70, 110, 160), clay_pct = c(15, 18, 32, 34, 20), silt_pct = c(35, 35, 30, 28, 32),
      sand_pct = c(50, 47, 38, 38, 48), oc_pct = c(1.2, 0.5, 0.4, 0.3, 0.2),
      cec_cmol = c(8, 7, 9.6, 10.2, 6), ecec_cmol = c(8, 7, 9.6, 10.2, 6), bs_pct = 30, ph_h2o = 5,
      bulk_density_g_cm3 = 1.4, munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 4, 4, 5),
      munsell_chroma_moist = c(3, 3, 4, 4, 4), munsell_value_dry = 6, munsell_chroma_dry = c(3, 3, 4, 4, 4),
      structure_grade = "moderate", structure_type = "subangular blocky",
      clay_films_amount = c(NA, NA, "common", "common", "few"), boundary_distinctness = "gradual")),
    # the same profile with a base saturation of 60 % (Mediteran Haplik)
    mediteran = mk(list(
      designation = c("A", "AB", "Bt1", "Bt2", "BC"), top_cm = c(0, 15, 35, 70, 110),
      bottom_cm = c(15, 35, 70, 110, 160), clay_pct = c(15, 18, 32, 34, 20), silt_pct = c(35, 35, 30, 28, 32),
      sand_pct = c(50, 47, 38, 38, 48), oc_pct = c(1.2, 0.5, 0.4, 0.3, 0.2),
      cec_cmol = c(8, 7, 9.6, 10.2, 6), ecec_cmol = c(8, 7, 9.6, 10.2, 6), bs_pct = 60, ph_h2o = 6.5,
      bulk_density_g_cm3 = 1.4, munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 4, 4, 5),
      munsell_chroma_moist = c(3, 3, 4, 4, 4), munsell_value_dry = 6, munsell_chroma_dry = c(3, 3, 4, 4, 4),
      structure_grade = "moderate", structure_type = "subangular blocky",
      clay_films_amount = c(NA, NA, "common", "common", "few"), boundary_distinctness = "gradual")),
    # a bleached, wet E abruptly over a slowly permeable clay B (Planosol Eutrik)
    planosol = mk(list(
      designation = c("A", "Eg", "Btg", "C"), top_cm = c(0, 15, 40, 90), bottom_cm = c(15, 40, 90, 140),
      clay_pct = c(15, 12, 40, 30), silt_pct = c(40, 40, 30, 35), sand_pct = c(45, 48, 30, 35),
      oc_pct = c(1.2, 0.4, 0.4, 0.2), cec_cmol = c(8, 5, 14, 10), ecec_cmol = c(8, 5, 14, 10),
      bs_pct = c(60, 55, 70, 75), ph_h2o = 6.5, bulk_density_g_cm3 = 1.4,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6, 5, 5), munsell_chroma_moist = c(2, 1, 2, 3),
      munsell_value_dry = c(5, 7, 6, 6), munsell_chroma_dry = c(2, 1, 2, 3),
      structure_grade = c("weak", "weak", "strong", "structureless"),
      structure_type = c("granular", "platy", "prismatic", "massive"),
      clay_films_amount = c(NA, NA, "common", NA), redoximorphic_features_pct = c(0, 10, 15, 0),
      mottle_colors = c(NA, "7.5YR 5/6", "7.5YR 5/8", NA), rh_value = c(NA, 17, NA, NA),
      boundary_distinctness = c("clear", "abrupt", "gradual", NA))),
    # a sandy podzol with a bleached E and a spodic B (Podsol Ortik)
    podsol = mk(list(
      designation = c("A", "E", "Bhs", "Bs", "C"), top_cm = c(0, 10, 30, 45, 80),
      bottom_cm = c(10, 30, 45, 80, 130), clay_pct = c(4, 3, 6, 5, 3), silt_pct = c(8, 7, 8, 8, 5),
      sand_pct = c(88, 90, 86, 87, 92), oc_pct = c(2, 0.4, 2.5, 1, 0.2), cec_cmol = c(6, 1, 5, 3, 0.5),
      ecec_cmol = c(6, 1, 5, 3, 0.5), bs_pct = c(20, 15, 10, 15, 20), ph_h2o = c(4.2, 4.3, 4.5, 4.8, 5),
      bulk_density_g_cm3 = 1.3, fe_dcb_pct = c(0.2, 0.1, 1, 0.8, 0.2), al_dcb_pct = c(0.1, 0.05, 0.8, 0.6, 0.1),
      fe_pyro_pct = c(0.05, 0.02, 0.8, 0.6, 0.05), al_pyro_pct = c(0.05, 0.02, 0.8, 0.6, 0.05),
      cec_ph82_cmol = c(8, 1, 6, 3, 0.5), ignition_redder = TRUE,
      munsell_hue_moist = c("10YR", "10YR", "5YR", "7.5YR", "10YR"), munsell_value_moist = c(3, 6, 3, 4, 6),
      munsell_chroma_moist = c(1, 2, 3, 6, 4), munsell_value_dry = c(4, 7, 4, 5, 7),
      munsell_chroma_dry = c(1, 2, 3, 6, 4),
      structure_grade = c("weak", "structureless", "weak", "weak", "structureless"),
      structure_type = c("granular", "single grain", "subangular blocky", "subangular blocky", "single grain"),
      boundary_distinctness = "clear"),
      list(parent_material = "sandstone")),
    # a deep, red, strongly weathered clay with an oxic B (Oksisol)
    oksisol = mk(list(
      designation = c("A", "Bo1", "Bo2", "Bo3"), top_cm = c(0, 20, 60, 110), bottom_cm = c(20, 60, 110, 180),
      clay_pct = c(45, 55, 58, 58), silt_pct = c(8, 7, 6, 6), sand_pct = c(47, 38, 36, 36),
      oc_pct = c(2, 0.8, 0.5, 0.3), cec_cmol = c(8, 6, 5.5, 5), ecec_cmol = c(8, 6, 5.5, 5),
      bs_pct = c(20, 15, 12, 10), ca_cmol = c(1, 0.5, 0.4, 0.3), mg_cmol = c(0.4, 0.3, 0.2, 0.2),
      k_cmol = 0.1, na_cmol = 0.02, ph_h2o = 4.8, bulk_density_g_cm3 = 1.1,
      water_dispersible_clay_pct = c(20, 2, 1, 1), weatherable_minerals_pct = 1, rock_structure_pct = 0,
      exch_acidity_kcl_cmol = c(1, 0.8, 0.6, 0.5),
      munsell_hue_moist = c("5YR", "2.5YR", "2.5YR", "2.5YR"), munsell_value_moist = 3,
      munsell_chroma_moist = c(3, 6, 6, 6), munsell_value_dry = c(4, 4, 4, 4),
      structure_grade = c("moderate", "weak", "weak", "weak"),
      structure_type = "granular", boundary_distinctness = c("clear", "diffuse", "diffuse", NA))),
    # a loam of iron concretions with no diagnostic B (Lateritik)
    lateritik = mk(list(
      designation = c("A", "Bc1", "Bc2", "C"), top_cm = c(0, 15, 60, 120), bottom_cm = c(15, 60, 120, 160),
      clay_pct = c(20, 22, 22, 22), silt_pct = c(30, 28, 28, 28), sand_pct = c(50, 50, 50, 50),
      oc_pct = c(1.2, 0.4, 0.2, 0.1), cec_cmol = c(8, 6, 6, 6), ecec_cmol = c(8, 6, 6, 6),
      bs_pct = c(30, 30, 30, 30), ph_h2o = 5, bulk_density_g_cm3 = 1.5,
      ferric_nodules_pct = c(5, 45, 35, 10), coarse_fragments_pct = c(5, 45, 35, 10),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5, 5), munsell_chroma_moist = c(3, 4, 4, 4),
      structure_grade = c("weak", "structureless", "structureless", "structureless"),
      structure_type = c("granular", "massive", "massive", "massive"), boundary_distinctness = "clear"))
  )
}
