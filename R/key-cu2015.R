# =============================================================================
# v0.9.506 -- the Cuban soil classification (Clasificacion de los Suelos de
# Cuba 2015, Hernandez Jimenez, Perez Jimenez, Bosch Infante and Castro
# Speck, Ediciones INCA), keyed to its 15 agrupamientos, 40 genetic types,
# 193 subtypes and the part of the genus the data decide. The text gives no
# key: soilKey keys the agrupamientos in an order built from the text's own
# statements of precedence (Hugo, 2026-12-09, item 1). Experimental and
# opt-in: classify_all() runs it only when asked.
# =============================================================================

#' Classify a pedon under the Cuban soil classification (2015)
#'
#' Keys a \code{\link{PedonRecord}} through the Clasificacion de los Suelos
#' de Cuba 2015 (Hernandez Jimenez et al., Ediciones INCA).
#' \strong{Experimental}: this release keys the 15 agrupamientos, their 40
#' genetic types (tipos geneticos), the 193 subtypes of the type tables and
#' of the summary table, and the part of the genus (genero) that the
#' profile data decide: the leaching of carbonates (carbonatado,
#' medianamente lavado, lavado, sin carbonatos) and eutric or dystric. The
#' genera by parent material, the species (especie) and the variety are left
#' out. The names are Spanish, as the text writes them.
#'
#' The text gives no key. soilKey keys the agrupamientos in an order built
#' from the text's own statements of precedence: Tecnosoles, Antrosoles,
#' Histosoles, Halomorficos, Gleysoles, Vertisoles, Fluvisoles, then the
#' soils by their main B horizon (Aliticos, Ferriticos, Ferraliticos,
#' Ferralicos, Fersialiticos, Pardos Sialiticos), the Humico Sialiticos and
#' the Poco Evolucionados last. Within an agrupamiento the types are keyed in
#' the printed order (the Gleysoles: GV, GNF, GH, GFL). A profile that fits no
#' type listed stops at its agrupamiento, and a profile whose adjectives are
#' not a subtype listed stops at its type: no residual class is invented.
#'
#' The main B horizons are read from the CEC of the clay (CEC x 100 / clay,
#' no organic-matter correction), the Al saturation and pH KCl, the iron
#' (free Fe by dithionite, total Fe), the colour of the B and its structure.
#' Where free iron is not measured, the colour of the B stands in for it
#' to separate the fersialitico from the sialico horizon (5YR or redder with
#' a chroma above 3, or 7.5YR and yellower), and the evidence grade is then
#' C at most. The horizon designations are read as hints to place the A, B
#' and C; a diagnostic code written in a designation (fral, frs, sial) is
#' never read as proof. The diagnostic-profile formula of the text (for
#' example \code{Ah-Bfral-Cfral}) is written from the data, in
#' \code{trace$perfil_diagnostico}. The choices where the text is silent
#' are listed in \code{system.file("rules", "cu2015", "readings.yaml",
#' package = "soilKey")}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("cu2015")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"cu2015"}, the deepest class assigned in \code{name}, the
#'   agrupamiento in \code{rsg_or_order}, the classes of each level in
#'   \code{levels} (groupings, types, subtypes, genera), the adjectives
#'   tested in \code{qualifiers$adjectives}, the key trace with the
#'   diagnostic-profile formula in \code{trace$perfil_diagnostico}, and
#'   \code{provisional_because}.
#' @references Hernandez Jimenez, A., Perez Jimenez, J. M., Bosch Infante,
#'   D. and Castro Speck, N. (2015). Clasificacion de los suelos de Cuba
#'   2015. Ediciones INCA, San Jose de las Lajas. ISBN 978-959-7023-77-7.
#' @seealso \code{\link{make_cu2015_example}}, \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_cu2015(make_cu2015_example("ferralitico"), on_missing = "silent")
#' res$name
#' res$levels
#' @export
classify_cu2015 <- function(pedon, rules = NULL,
                            on_missing = c("warn", "silent", "error"),
                            gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (inherits(pedon, "PedonRecord")) {
    if (!all(c("top_cm", "bottom_cm") %in% names(pedon$horizons))) {
      pedon <- pedon$clone(deep = TRUE)
      pedon$horizons <- ensure_horizon_schema(data.table::as.data.table(pedon$horizons))
    }
    pedon <- .classify_apply_gapfill(pedon, gapfill)
  }
  rules <- rules %||% load_rules("cu2015")
  # one memo scope for the key and the subtypes, genus and formula after it
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  res <- classify_hierarchical("cu2015", pedon, rules = rules,
                               on_missing = on_missing, gapfill = FALSE)
  if (!inherits(pedon, "PedonRecord")) return(res)
  lv <- res$levels
  grp <- if (!is.null(lv) && nrow(lv)) lv$code[lv$level == "groupings"][1L] else NA_character_
  has_type <- !is.null(lv) && any(lv$level == "types")
  x <- .cu_x(pedon)
  # v0.9.506 (Hugo, 2026-12-09, cu_2015 item 2): no residual type
  if (!is.na(grp) && !has_type)
    res$warnings <- c(res$warnings, paste(
      "No genetic type of this agrupamiento fits (or the data leave them undecided): the text",
      "provides no other type, so the name stops at the agrupamiento (item 2)."))
  # v0.9.506 (Hugo, 2026-12-09, cu_2015 item 11): the colour standing in for
  # free iron caps the grade at C
  stand_in <- FALSE
  if (grp %in% c("5", "6")) {
    m <- .cu_main(pedon)
    k <- if (grp == "5") "frs" else "sial"
    rows <- which(m[[k]] %in% TRUE)
    stand_in <- length(rows) > 0L && all(m[[paste0(k, "_si")]][rows])
  } else if (grp %in% "10") {
    stand_in <- isTRUE(.cu_natrico(pedon)$stand_in) && !isTRUE(.cu_salico(pedon)$passed)
  }
  if (stand_in) {
    if (!is.na(res$evidence_grade) && res$evidence_grade %in% c("A", "B")) res$evidence_grade <- "C"
    res$warnings <- c(res$warnings, if (grp %in% c("5", "6")) paste(
      "Free iron (fe_dcb_pct) is not measured: the colour of the B stands in for it to tell the",
      "fersialitico from the sialico horizon (item 11), so the evidence grade is at most C.")
      else paste("The exchangeable bases are missing: the ESP stands in for Na on the sum of bases",
                 "(item 13), so the evidence grade is at most C."))
  }
  if (has_type) res <- .cu_add_subtype(res, pedon)
  # v0.9.506 (Hugo, 2026-12-09, cu_2015 item 4): the formula is output
  f <- tryCatch(.cu_formula(pedon, res), error = function(e) NA_character_)
  tr <- res$trace
  tr$perfil_diagnostico <- f
  res$trace <- tr
  if (!is.na(f)) res$warnings <- c(res$warnings, paste0("Diagnostic-profile formula (perfil diagn\u00f3stico): ", f, "."))
  if (!x$designated)
    res$warnings <- c(res$warnings, paste(
      "No horizon designations: the B is read as the mineral rows under the first one, the Poco",
      "Evolucionados (no B) and the Humico Sialiticos (no defined B) are undecided."))
  res
}


#' Example pedons for the Cuban soil classification (2015)
#'
#' Small, plausible profiles written for the tests and examples, one per
#' agrupamiento of the Cuban soil classification of 2015, with
#' designations and the properties the key reads. They are not real
#' profiles.
#'
#' @param grouping One of \code{"tecnosol"}, \code{"antrosol"},
#'   \code{"histosol"}, \code{"halomorfico"}, \code{"gleysol"},
#'   \code{"vertisol"}, \code{"fluvisol"}, \code{"alitico"},
#'   \code{"ferritico"}, \code{"ferralitico"}, \code{"ferralico"},
#'   \code{"fersialitico"}, \code{"pardo"}, \code{"humico_sialitico"},
#'   \code{"poco_evolucionado"}.
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' classify_cu2015(make_cu2015_example("vertisol"), on_missing = "silent")$name
#' @export
make_cu2015_example <- function(grouping = c("tecnosol", "antrosol", "histosol", "halomorfico", "gleysol",
                                             "vertisol", "fluvisol", "alitico", "ferritico", "ferralitico",
                                             "ferralico", "fersialitico", "pardo", "humico_sialitico",
                                             "poco_evolucionado")) {
  grouping <- match.arg(grouping)
  mk <- function(h, site = list()) {
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    base <- list(id = paste0("cu2015-", grouping), country = "CU", designation_system = "fao2006",
                 drainage_class = "well drained", absent_unless_recorded = TRUE)
    PedonRecord$new(site = utils::modifyList(base, site), horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  # a well-drained profile with no redox features, slickensides, nodules
  # or salts, so that only the properties of each example decide
  dry <- list(redoximorphic_features_pct = 0, ec_dS_m = 0.4, soluble_salts_pct = 0.05,
              penetration_resistance_kpa = 400)
  switch(grouping,
    tecnosol = mk(c(list(
      designation = c("A", "B", "C"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 120),
      artefacts_pct = c(30, 25, 0), clay_pct = c(30, 35, 30), silt_pct = 30, sand_pct = c(40, 35, 40),
      oc_pct = c(1.0, 0.5, 0.2), cec_cmol = c(25, 22, 20), bs_pct = 90, caco3_pct = c(3, 2, 1),
      ph_h2o = 7.8, ph_kcl = 7.0, munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5),
      munsell_chroma_moist = 3, structure_type = c("subangular blocky", "subangular blocky", "massive")), dry),
      site = list(parent_material = "urban fill over marl", land_use = "urban")),
    antrosol = mk(c(list(
      designation = c("Ap1", "Ap2", "B", "C"), top_cm = c(0, 15, 35, 70), bottom_cm = c(15, 35, 70, 120),
      anthropic_material = c("organic (compost)", "organic (compost)", NA, NA),
      clay_pct = c(30, 32, 40, 38), silt_pct = 30, sand_pct = c(40, 38, 30, 32),
      oc_pct = c(3.0, 2.8, 0.8, 0.3), cec_cmol = c(35, 33, 30, 28), bs_pct = c(90, 90, 85, 85),
      caco3_pct = 0, ph_h2o = 6.8, ph_kcl = 6.0, munsell_hue_moist = "10YR",
      munsell_value_moist = c(3, 3, 4, 5), munsell_chroma_moist = c(2, 2, 3, 4),
      structure_type = c("granular", "granular", "subangular blocky", "massive"), bulk_density_g_cm3 = 1.1), dry),
      site = list(parent_material = "alluvium", land_use = "vegetable garden (organoponico)")),
    histosol = mk(list(
      designation = c("H1", "H2", "C"), top_cm = c(0, 40, 110), bottom_cm = c(40, 110, 150),
      oc_pct = c(35, 30, 2), clay_pct = c(20, 20, 45), silt_pct = c(30, 30, 30), sand_pct = c(50, 50, 25),
      fiber_content_unrubbed_pct = c(20, 15, NA), caco3_pct = 0, bs_pct = 70, cec_cmol = c(120, 110, 30),
      munsell_hue_moist = c("10YR", "10YR", "5Y"), munsell_value_moist = c(2, 2, 5), munsell_chroma_moist = c(1, 1, 1),
      redoximorphic_features_pct = c(0, 0, 20)),
      site = list(drainage_class = "very poorly drained", groundwater_depth_cm = 10, parent_material = "peat")),
    halomorfico = mk(list(
      designation = c("A", "B", "C"), top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 120),
      clay_pct = 45, silt_pct = 30, sand_pct = 25, oc_pct = c(1.2, 0.6, 0.3),
      soluble_salts_pct = c(2.5, 1.8, 1.2), ec_dS_m = c(30, 22, 16), cec_cmol = 35, bs_pct = 100,
      ca_cmol = c(12, 12, 12), mg_cmol = c(10, 10, 10), k_cmol = 0.5, na_cmol = c(3, 3, 3),
      caco3_pct = c(4, 5, 6), ph_h2o = 8.2, ph_kcl = 7.6, munsell_hue_moist = "10YR",
      munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(2, 3, 3),
      munsell_value_dry = c(5, 6, 6), munsell_chroma_dry = c(2, 3, 3), bulk_density_g_cm3 = 1.3,
      redoximorphic_features_pct = 0, structure_type = c("platy", "subangular blocky", "massive"),
      penetration_resistance_kpa = 400),
      site = list(parent_material = "marine clay", surface_crust_thickness_cm = 1,
                  vegetation = "halophytes", water_table_cm_above_surface = 20)),
    gleysol = mk(list(
      designation = c("Ah", "Bg", "Cg"), top_cm = c(0, 25, 70), bottom_cm = c(25, 70, 130),
      clay_pct = c(45, 50, 50), silt_pct = 30, sand_pct = c(25, 20, 20), oc_pct = c(2.8, 1.0, 0.4),
      cec_cmol = 40, bs_pct = 85, caco3_pct = 0, ph_h2o = 7.0, ph_kcl = 6.2,
      munsell_hue_moist = c("10YR", "5Y", "5GY"), munsell_value_moist = c(3, 5, 5), munsell_chroma_moist = c(1, 1, 1),
      mottle_colors = c(NA, "7.5YR 5/6", "7.5YR 5/6"), redoximorphic_features_pct = c(2, 25, 30),
      structure_type = c("granular", "angular blocky", "massive"), ped_size_max_mm = c(5, 120, NA),
      slickensides = "none", penetration_resistance_kpa = 400, soluble_salts_pct = 0.05, ec_dS_m = 0.3,
      ca_cmol = 20, mg_cmol = 10, k_cmol = 0.5, na_cmol = 0.4),
      site = list(drainage_class = "poorly drained", parent_material = "alluvium", groundwater_depth_cm = 40)),
    vertisol = mk(c(list(
      designation = c("A", "Bv1", "Bv2", "Ck"), top_cm = c(0, 20, 60, 110), bottom_cm = c(20, 60, 110, 150),
      clay_pct = c(55, 60, 60, 50), silt_pct = 25, sand_pct = c(20, 15, 15, 25), oc_pct = c(1.5, 1.0, 0.6, 0.3),
      cec_cmol = c(45, 48, 48, 40), bs_pct = 100, caco3_pct = c(0, 0, 3, 15),
      ph_h2o = 7.6, ph_kcl = 6.8, munsell_hue_moist = "10YR", munsell_value_moist = 2, munsell_chroma_moist = 1,
      munsell_value_dry = 4, munsell_chroma_dry = 1,
      slickensides = c("none", "common", "many", "few"), cracks_width_cm = c(2, 2, 1, 0),
      structure_type = c("angular blocky", "prismatic", "prismatic", "massive"), ped_size_max_mm = c(30, 150, 200, NA),
      plasticity = "very plastic"), dry),
      site = list(parent_material = "calcareous clay sediments")),
    fluvisol = mk(c(list(
      designation = c("A", "C1", "2C2", "3C3"), top_cm = c(0, 20, 45, 80), bottom_cm = c(20, 45, 80, 130),
      munsell_value_dry = c(5, 6, 5, 6), munsell_chroma_dry = c(2, 3, 3, 3),
      clay_pct = c(25, 12, 35, 15), silt_pct = c(40, 30, 40, 25), sand_pct = c(35, 58, 25, 60),
      oc_pct = c(1.6, 0.4, 0.9, 0.2), cec_cmol = c(22, 12, 26, 12), bs_pct = 95, caco3_pct = c(3, 4, 4, 5),
      ph_h2o = 7.9, ph_kcl = 7.1, munsell_hue_moist = "10YR", munsell_value_moist = c(3, 5, 4, 5),
      munsell_chroma_moist = c(2, 3, 3, 3), structure_type = c("granular", "single grain", "massive", "single grain"),
      layer_origin = "fluvial"), dry),
      site = list(parent_material = "alluvium", landform = "floodplain")),
    alitico = mk(c(list(
      designation = c("A", "Bt1", "Bt2", "C"), top_cm = c(0, 15, 50, 100), bottom_cm = c(15, 50, 100, 150),
      clay_pct = c(15, 35, 40, 30), silt_pct = c(20, 20, 20, 25), sand_pct = c(65, 45, 40, 45),
      oc_pct = c(2.5, 0.5, 0.3, 0.2), cec_cmol = c(6, 5.6, 6.4, 5), ca_cmol = c(1, 0.3, 0.3, 0.3),
      mg_cmol = c(0.5, 0.2, 0.2, 0.2), k_cmol = 0.1, na_cmol = 0.05, al_cmol = c(1.2, 2.5, 3.0, 2.5),
      ph_h2o = 4.8, ph_kcl = c(4.2, 4.0, 4.0, 4.1), munsell_hue_moist = c("10YR", "2.5YR", "2.5YR", "5YR"),
      munsell_value_moist = c(4, 4, 4, 5), munsell_chroma_moist = c(3, 6, 6, 6),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "massive")), dry),
      site = list(parent_material = "quartzite and schist")),
    ferritico = mk(c(list(
      designation = c("A", "B1", "B2", "C"), top_cm = c(0, 20, 70, 130), bottom_cm = c(20, 70, 130, 200),
      clay_pct = c(40, 45, 45, 40), silt_pct = 20, sand_pct = c(40, 35, 35, 40),
      oc_pct = c(2.6, 0.6, 0.3, 0.2), cec_cmol = c(6, 4, 3.6, 3), bs_pct = c(40, 35, 35, 30),
      fe2o3_sulfuric_pct = c(45, 58, 62, 60), ph_h2o = 5.8, ph_kcl = 5.6,
      munsell_hue_moist = c("2.5YR", "10R", "10R", "10R"), munsell_value_moist = c(3, 3, 3, 3),
      munsell_chroma_moist = c(4, 6, 6, 6), structure_type = c("granular", "subangular blocky", "subangular blocky", "massive")), dry),
      site = list(parent_material = "serpentinite")),
    ferralitico = mk(c(list(
      designation = c("Ah", "AB", "B1", "B2", "C"), top_cm = c(0, 25, 40, 90, 150), bottom_cm = c(25, 40, 90, 150, 200),
      clay_pct = c(60, 62, 65, 65, 60), silt_pct = 15, sand_pct = c(25, 23, 20, 20, 25),
      oc_pct = c(2.6, 1.4, 0.7, 0.4, 0.2), cec_cmol = c(14, 11, 10.4, 9.8, 9), bs_pct = c(80, 70, 65, 60, 55),
      ph_h2o = 6.4, ph_kcl = 5.6, munsell_hue_moist = c("2.5YR", "2.5YR", "10R", "10R", "10R"),
      munsell_value_moist = c(3, 3, 3, 3, 4), munsell_chroma_moist = c(4, 6, 6, 6, 6),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "subangular blocky", "massive")), dry),
      site = list(parent_material = "limestone")),
    ferralico = mk(c(list(
      designation = c("A", "B1", "B2", "C"), top_cm = c(0, 20, 50, 100), bottom_cm = c(20, 50, 100, 150),
      clay_pct = c(45, 50, 50, 45), silt_pct = 20, sand_pct = c(35, 30, 30, 35),
      oc_pct = c(1.4, 0.6, 0.4, 0.2), cec_cmol = c(14, 12.5, 12.5, 11), bs_pct = c(70, 65, 60, 55),
      ph_h2o = 6.2, ph_kcl = 5.3, munsell_hue_moist = c("5YR", "2.5YR", "2.5YR", "2.5YR"),
      munsell_value_moist = c(4, 4, 4, 5), munsell_chroma_moist = c(4, 6, 6, 6),
      structure_type = c("subangular blocky", "subangular blocky", "subangular blocky", "massive"),
      structure_size = c("coarse", "medium", "medium", NA)), dry),
      site = list(parent_material = "basalt", land_use = "sugar cane")),
    fersialitico = mk(c(list(
      designation = c("A", "B", "C", "R"), top_cm = c(0, 20, 55, 85), bottom_cm = c(20, 55, 85, 120),
      clay_pct = c(40, 45, 40, NA), silt_pct = c(30, 30, 30, NA), sand_pct = c(30, 25, 30, NA),
      oc_pct = c(1.4, 0.6, 0.3, NA), cec_cmol = c(25, 18, 16, NA), bs_pct = c(90, 85, 85, NA),
      fe_dcb_pct = c(4, 4.5, 4, NA), fe_total_pct = c(8, 9, 8.5, NA), caco3_pct = c(0, 0, 0, NA),
      ph_h2o = 6.9, ph_kcl = 6.0, munsell_hue_moist = c("5YR", "2.5YR", "2.5YR", NA),
      munsell_value_moist = c(3, 4, 4, NA), munsell_chroma_moist = c(4, 6, 6, NA),
      munsell_value_dry = c(5, 5, 5, NA), munsell_chroma_dry = c(4, 6, 6, NA),
      structure_type = c("subangular blocky", "subangular blocky", "massive", NA)), dry),
      site = list(parent_material = "andesite")),
    pardo = mk(c(list(
      designation = c("A", "B", "C", "R"), top_cm = c(0, 22, 55, 90), bottom_cm = c(22, 55, 90, 120),
      clay_pct = c(35, 40, 35, NA), silt_pct = c(35, 30, 35, NA), sand_pct = c(30, 30, 30, NA),
      oc_pct = c(2.0, 0.8, 0.3, NA), cec_cmol = c(30, 22, 18, NA), bs_pct = c(95, 90, 90, NA),
      fe_dcb_pct = c(1.5, 1.8, 1.5, NA), fe_total_pct = c(5, 5.5, 5, NA), caco3_pct = c(0, 0, 0, NA),
      p2o5_citric_mg_kg = c(200, 100, 80, NA),
      ph_h2o = 7.0, ph_kcl = 6.1, munsell_hue_moist = c("10YR", "10YR", "10YR", NA),
      munsell_value_moist = c(3, 4, 5, NA), munsell_chroma_moist = c(2, 4, 4, NA),
      munsell_value_dry = c(5, 6, 6, NA), munsell_chroma_dry = c(2, 4, 4, NA),
      structure_type = c("granular", "subangular blocky", "massive", NA)), dry),
      site = list(parent_material = "andesitic tuff")),
    humico_sialitico = mk(c(list(
      designation = c("A1", "A2", "AC", "C", "R"), top_cm = c(0, 15, 30, 45, 60), bottom_cm = c(15, 30, 45, 60, 90),
      clay_pct = c(45, 45, 40, 30, NA), silt_pct = c(30, 30, 30, 30, NA), sand_pct = c(25, 25, 30, 40, NA),
      oc_pct = c(3.5, 2.8, 1.2, 0.5, NA), cec_cmol = c(45, 42, 30, 20, NA), bs_pct = 100,
      caco3_pct = c(12, 14, 30, 50, NA), p2o5_citric_mg_kg = c(300, 200, NA, NA, NA),
      ph_h2o = 7.9, ph_kcl = 7.2, munsell_hue_moist = c("10YR", "10YR", "10YR", "10YR", NA),
      munsell_value_moist = c(2, 2, 3, 6, NA), munsell_chroma_moist = c(1, 1, 2, 3, NA),
      munsell_value_dry = c(4, 4, 5, 7, NA), munsell_chroma_dry = c(1, 1, 2, 3, NA),
      structure_type = c("granular", "granular", "subangular blocky", "massive", NA)), dry),
      site = list(parent_material = "hard limestone")),
    poco_evolucionado = mk(c(list(
      designation = c("A", "AC", "C1", "C2"), top_cm = c(0, 15, 40, 80), bottom_cm = c(15, 40, 80, 140),
      clay_pct = c(6, 5, 4, 3), silt_pct = c(6, 5, 4, 4), sand_pct = c(88, 90, 92, 93),
      oc_pct = c(0.8, 0.4, 0.2, 0.1), cec_cmol = c(4, 3, 2, 2), bs_pct = c(60, 55, 55, 50),
      caco3_pct = 0, coarse_fragments_pct = 2, ph_h2o = 5.8, ph_kcl = 5.0,
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 6, 7), munsell_chroma_moist = c(2, 3, 4, 4),
      structure_type = c("single grain", "single grain", "single grain", "single grain")), dry),
      site = list(parent_material = "quartz sand")))
}
