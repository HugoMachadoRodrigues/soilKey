# =============================================================================
# v0.9.510 (Hugo, 2026-12-09, ie_sis2014) -- the Irish Soil Classification
# (Simo et al. 2014, Irish SIS Final Technical Report 10), keyed to the
# subgroup: the 11 Great Soil Groups of Figure 5 (p. 17) and the 67 codes of
# Table 2 (p. 33). The readings are in inst/rules/ie_sis2014/readings.yaml;
# the criteria in R/diagnostics-ie_sis2014.R.
# =============================================================================


#' Classify a pedon in the Irish Soil Classification (Irish SIS, 2014)
#'
#' Keys a pedon through the Irish Soil Classification of the Irish Soil
#' Information System (Simo et al. 2014, EPA STRIVE Final Technical Report
#' 10): the 11 Great Soil Groups of the key of Figure 5, in the order of
#' Table 1 (01 Ombrotrophic Peat to 11 Brown Earth), and the subgroups of
#' Table 2, coded great group, dominant feature and secondary feature
#' (\code{"11.5.6"}: Humic Calcareous Brown Earths). The eight codes of
#' Table 2 with no text are composed from their features. Soil series are
#' not keyed. Where the text is silent or informal, the readings decided on
#' 2026-12-09 apply, as recorded in \code{system.file("rules", "ie_sis2014",
#' "readings.yaml", package = "soilKey")}.
#'
#' The thresholds are the Irish ones, not those of the WRB: 40 cm of peat
#' within 80 cm for the peat soils, pH 4.0 in CaCl2 (4.5 in water) between
#' ombrotrophic and minerotrophic peat, 30 cm to rock or to 80 \% coarse
#' fragments for the shallow soils, 2.0 \% CaCO3, gleying within 40 cm for
#' the soils influenced by water, pyrophosphate Fe + Al for the Bs, a 7.5 cm
#' histic layer and the humose line of Annex III (OC 3.5 + 0.05 x clay).
#'
#' \strong{Provisional readings (grade C).} The decisions allow some
#' stand-ins only provisionally: oxalate Al + 1/2 Fe, or failing that the
#' designation (Bs, Bh, Bf), in place of pyrophosphate for the Fe and Al
#' accumulation; an O horizon with no organic carbon read as peat; a
#' floodplain landform in place of the parent material. When the name rests
#' on one, the evidence grade is capped at C and a warning names it. The
#' management features of the peat soils (drained, cut-over, industrial
#' extraction) are read from the site (\code{artificially_drained},
#' \code{peat_extraction}, \code{land_use}) and are undecided when not
#' recorded. Declare the Irish horizon notation with
#' \code{site$designation_system = "ie_sis"} to have T (terric), CG and Bf
#' (thin iron pan) read; a letter in brackets, as in Bw(g), is never read as
#' the suffix.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("ie_sis2014")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"ie_sis2014"}, the deepest class decided in \code{name}, the
#'   great group in \code{rsg_or_order}, the classes of each level in
#'   \code{levels} (codes as in Table 2), the key trace and
#'   \code{provisional_because}. Each class asks its own features and the
#'   absence of those keyed before it, so a question left undecided stops
#'   the name at the level above.
#' @references Simo, I., Creamer, R.E., Reidy, B., Jahns, G., Massey, P.,
#'   Hamilton, B., Hannam, J.A., McDonald, E., Sills, P. and Spaargaren, O.
#'   (2014). Irish Soil Information System. Final Technical Report 10. EPA
#'   STRIVE Programme 2007-2013. Environmental Protection Agency, Johnstown
#'   Castle, Wexford.
#' @seealso \code{\link{make_ie_sis2014_example}},
#'   \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_ie_sis2014(make_ie_sis2014_example("brown_earth"),
#'                            on_missing = "silent")
#' res$name
#' res$levels
#' @export
classify_ie_sis2014 <- function(pedon, rules = NULL,
                                on_missing = c("warn", "silent", "error"),
                                gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (inherits(pedon, "PedonRecord")) pedon <- .cssc_prepare_pedon(pedon)
  rules <- rules %||% load_rules("ie_sis2014")
  res <- classify_hierarchical("ie_sis2014", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 items 4, 10, 12): a decision that
  # rests on a provisional stand-in caps the grade at C
  caps <- .ie_trace_field(res$trace, "iesis_caps")
  if (length(caps)) {
    g <- res$evidence_grade
    if (length(g) == 1L && !is.na(g) && g %in% c("A", "B")) res$evidence_grade <- "C"
    res$warnings <- c(res$warnings, paste0("Provisional readings (evidence grade C at most): ",
                                           paste(caps, collapse = "; "), "."))
  }
  notes <- .ie_trace_field(res$trace, "iesis_notes")

  if (inherits(pedon, "PedonRecord")) {
    a <- .ie_analyse_compute(pedon)
    lv <- res$levels
    gg <- if (is.data.frame(lv) && nrow(lv)) lv$code[lv$level == "great_groups"] else character(0)
    sg <- if (is.data.frame(lv) && nrow(lv)) lv$code[lv$level == "subgroups"] else character(0)
    # item 15: the Brown Earth is the residual; say when there is no Bw
    if (identical(gg, "11") && isFALSE(a$brown_earth_bw$value))
      notes <- c(notes, "item 15: Brown Earth reached as the residual of the key, with no Bw designated")
    # item 14: base saturation of the Luvisols, a note only
    if (identical(gg, "10")) notes <- c(notes, grep("base saturation", a$clay_increase$notes, value = TRUE))
    # item 16: features present that the code does not carry
    if (length(gg) && length(sg) && !gg %in% c("01", "02")) {
      feat <- c("1" = "histic", "2" = "gleyic", "3" = if (gg == "06") "stagnic_gw" else "stagnic",
                "5" = "calcareous", "6" = if (gg == "08") "humic_podzol" else "humic",
                "9" = "anthropic")
      used <- strsplit(sub("^[0-9]+\\.", "", sg), ".", fixed = TRUE)[[1L]]
      present <- names(feat)[vapply(feat, function(k) isTRUE(a[[k]]$value), NA)]
      # the gley groups and the Alluvial soils are gleyed by definition
      if (gg %in% c("05", "06", "07")) present <- setdiff(present, "2")
      extra <- setdiff(present, used)
      if (length(extra))
        notes <- c(notes, sprintf("item 16: feature(s) present but not coded in Table 2 for this subgroup: %s",
                                  paste(feat[extra], collapse = ", ")))
    }
    if (identical(gg, "02") && !length(sg) && isTRUE(a$industrial_peat$value))
      notes <- c(notes, "item 28: industrial extraction has no code among the Minerotrophic Peat Soils")
  }
  if (length(notes)) res$warnings <- c(res$warnings, paste0("Note: ", unique(notes), "."))
  res
}


# The provisional readings (or notes) a decision of the key rests on: those
# of the classes assigned and of the classes rejected before them, following
# each block to the tests that decided it.
.ie_trace_field <- function(trace, field) {
  walk <- function(results, passed, comb) {
    out <- character(0)
    for (r in results) {
      if (!is.list(r) || is.na(r$passed %||% NA)) next
      keep <- switch(comb,
        all_of  = if (isFALSE(passed)) isFALSE(r$passed) else TRUE,
        any_of  = if (isTRUE(passed)) isTRUE(r$passed) else TRUE,
        none_of = if (isFALSE(passed)) isTRUE(r$passed) else TRUE,
        TRUE)
      if (!keep) next
      if ((r$test_name %||% "") %in% c("all_of", "any_of", "none_of")) {
        out <- c(out, walk(r$evidence, r$passed, r$test_name))
      } else if (is.list(r$evidence)) {
        out <- c(out, r$evidence[[field]])
      }
    }
    out
  }
  out <- character(0)
  for (lv in names(trace)) for (e in trace[[lv]]) {
    if (!is.list(e) || is.na(e$passed %||% NA)) next
    out <- c(out, walk(e$evidence, e$passed, "all_of"))
  }
  unique(as.character(unlist(out)))
}


#' Example pedons for the Irish Great Soil Groups
#'
#' Small, plausible profiles written for the tests and examples, one per
#' Great Soil Group of the Irish Soil Classification (Simo et al. 2014),
#' with designations in the Irish notation and the properties the key reads,
#' modelled on the group descriptions of the text (pp. 34-43): a natural
#' ombrotrophic blanket peat (01.1.0), a drained minerotrophic fen peat
#' (02.7.0), a humic rendzina on limestone (03.6.0), a histic lithosol
#' (04.1.0), a typical alluvial soil (05.0.0), a humic groundwater gley
#' (06.6.0), a typical surface-water gley in till (07.0.0), a humic podzol
#' (08.6.0), a typical brown podzolic soil (09.0.0), a typical luvisol
#' (10.0.0) and a typical brown earth (11.0.0). They are not real profiles.
#'
#' @param group One of \code{"ombrotrophic"}, \code{"minerotrophic"},
#'   \code{"rendzina"}, \code{"lithosol"}, \code{"alluvial"},
#'   \code{"groundwater_gley"}, \code{"surface_water_gley"},
#'   \code{"podzol"}, \code{"brown_podzolic"}, \code{"luvisol"},
#'   \code{"brown_earth"}.
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_ie_sis2014_example("podzol")
#' p$horizons[, c("designation", "top_cm", "bottom_cm")]
#' @export
make_ie_sis2014_example <- function(group = c("ombrotrophic", "minerotrophic", "rendzina",
                                              "lithosol", "alluvial", "groundwater_gley",
                                              "surface_water_gley", "podzol", "brown_podzolic",
                                              "luvisol", "brown_earth")) {
  group <- match.arg(group)
  mk <- function(h, site) {
    site <- c(list(id = paste0("ie_sis2014-", group), country = "IE",
                   designation_system = "ie_sis"), site)
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    PedonRecord$new(site = site, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  switch(group,
    # a natural blanket peat, rain-fed and very acid (01.1.0)
    ombrotrophic = mk(list(
      designation = c("Of", "Omf", "Oh"), top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 150),
      oc_pct = c(48, 50, 52), ph_cacl2 = c(3.3, 3.4, 3.6), ph_h2o = c(3.9, 4.0, 4.2),
      fiber_content_rubbed_pct = c(60, 35, 10), von_post_index = c(2L, 5L, 8L),
      munsell_hue_moist = "7.5YR", munsell_value_moist = c(3, 2.5, 2), munsell_chroma_moist = c(2, 2, 1)),
      list(parent_material = "blanket peat", land_use = "rough grazing",
           peat_extraction = "none", artificially_drained = FALSE)),
    # a drained fen peat with an earthy cultivated surface (02.7.0)
    minerotrophic = mk(list(
      designation = c("Op", "Oh", "Omf", "2Cg"), top_cm = c(0, 25, 60, 110), bottom_cm = c(25, 60, 110, 140),
      oc_pct = c(38, 45, 47, 1.2), ph_cacl2 = c(5.6, 5.4, 5.8, 7.2),
      fiber_content_rubbed_pct = c(8, 12, 30, NA), clay_pct = c(NA, NA, NA, 25),
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "5Y"), munsell_value_moist = c(2, 2, 2.5, 5),
      munsell_chroma_moist = c(1, 1, 2, 1)),
      list(parent_material = "fen peat over lake marl", land_use = "grassland",
           peat_extraction = "none", artificially_drained = TRUE)),
    # a shallow humic rendzina on limestone (03.6.0)
    rendzina = mk(list(
      designation = c("Ah", "R"), top_cm = c(0, 22), bottom_cm = c(22, 50),
      clay_pct = c(32, NA), oc_pct = c(7.5, NA), caco3_pct = c(12, NA), ph_h2o = c(7.6, NA),
      coarse_fragments_pct = c(20, NA), effervescence_class = c("strong", NA),
      munsell_hue_moist = c("10YR", NA), munsell_value_moist = c(2, NA), munsell_chroma_moist = c(2, NA),
      munsell_value_rubbed = c(2, NA), munsell_chroma_rubbed = c(2, NA)),
      list(parent_material = "limestone", land_use = "grassland")),
    # peat under 40 cm over sandstone, not calcareous (04.1.0)
    lithosol = mk(list(
      designation = c("Oh", "A", "R"), top_cm = c(0, 15, 26), bottom_cm = c(15, 26, 50),
      oc_pct = c(30, 2, NA), clay_pct = c(NA, 15, NA), caco3_pct = c(NA, 0, NA),
      coarse_fragments_pct = c(NA, 40, NA), ph_h2o = c(4.1, 4.6, NA),
      munsell_hue_moist = c("7.5YR", "10YR", NA), munsell_value_moist = c(2, 4, NA),
      munsell_chroma_moist = c(1, 3, NA)),
      list(parent_material = "sandstone", land_use = "rough grazing")),
    # gleyed river alluvium with groundwater (05.0.0)
    alluvial = mk(list(
      designation = c("Ap", "Bg", "Cg"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 110),
      clay_pct = c(25, 28, 22), oc_pct = c(2.5, 0.8, 0.5), caco3_pct = 0,
      munsell_hue_moist = c("10YR", "10YR", "5Y"), munsell_value_moist = c(3, 5, 5),
      munsell_chroma_moist = c(2, 2, 1), redoximorphic_features_pct = c(2, 15, 10),
      redox_segregations_location = c(NA, "ped faces", "pores")),
      list(parent_material = "river alluvium", groundwater_kind = "observed",
           groundwater_depth_cm = 70, land_use = "grassland")),
    # a groundwater gley with a humose topsoil, in till (06.6.0)
    groundwater_gley = mk(list(
      designation = c("Ah", "Bg", "Cg"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100),
      clay_pct = c(30, 20, 15), oc_pct = c(6, 0.7, 0.3), caco3_pct = 0,
      munsell_hue_moist = c("10YR", "10YR", "2.5Y"), munsell_value_moist = c(2, 5, 6),
      munsell_chroma_moist = c(1, 1, 2), munsell_value_rubbed = c(2, NA, NA),
      munsell_chroma_rubbed = c(1, NA, NA), redoximorphic_features_pct = c(0, 15, 10),
      redox_segregations_location = c(NA, "ped faces", "pores")),
      list(parent_material = "glacial till", groundwater_kind = "observed",
           groundwater_depth_cm = 60, land_use = "grassland")),
    # a surface-water gley over a slowly permeable Btg (07.0.0)
    surface_water_gley = mk(list(
      designation = c("Ap", "Btg", "Cg"), top_cm = c(0, 20, 65), bottom_cm = c(20, 65, 110),
      clay_pct = c(24, 36, 30), oc_pct = c(3, 0.6, 0.3), caco3_pct = c(0, 0, 5),
      munsell_hue_moist = c("10YR", "10YR", "2.5Y"), munsell_value_moist = c(4, 5, 5),
      munsell_chroma_moist = c(2, 2, 2), redoximorphic_features_pct = c(5, 25, 15),
      packing_degree = c(NA, "high", "high")),
      list(parent_material = "glacial till of limestone and shale", groundwater_kind = "none observed",
           land_use = "grassland")),
    # a humic podzol in sandstone till (08.6.0)
    podzol = mk(list(
      designation = c("Ah", "Ea", "Bh", "Bs", "C"), top_cm = c(0, 10, 25, 28, 55),
      bottom_cm = c(10, 25, 28, 55, 100),
      clay_pct = c(8, 6, 8, 8, 7), oc_pct = c(8, 1, 3, 1.5, 0.3), caco3_pct = 0,
      fe_pyro_pct = c(0.05, 0.02, 0.5, 0.4, 0.05), al_pyro_pct = c(0.05, 0.02, 0.4, 0.3, 0.05),
      munsell_hue_moist = c("10YR", "10YR", "5YR", "7.5YR", "10YR"),
      munsell_value_moist = c(2, 6, 3, 5, 6), munsell_chroma_moist = c(1, 1, 2, 6, 4),
      redoximorphic_features_pct = 0),
      list(parent_material = "sandstone till", land_use = "forestry")),
    # a brown podzolic soil, no E (09.0.0)
    brown_podzolic = mk(list(
      designation = c("Ap", "Bs", "BC", "C"), top_cm = c(0, 25, 50, 80), bottom_cm = c(25, 50, 80, 110),
      clay_pct = c(18, 10, 9, 8), oc_pct = c(4, 1.5, 0.5, 0.2), caco3_pct = 0,
      fe_pyro_pct = c(0.1, 0.35, 0.1, 0.05), al_pyro_pct = c(0.1, 0.25, 0.1, 0.05),
      munsell_hue_moist = c("10YR", "7.5YR", "10YR", "10YR"), munsell_value_moist = c(4, 5, 5, 6),
      munsell_chroma_moist = c(3, 6, 4, 4), redoximorphic_features_pct = 0),
      list(parent_material = "glacial till of sandstone and shale", land_use = "grassland")),
    # a typical luvisol in limestone till (10.0.0)
    luvisol = mk(list(
      designation = c("Ap", "Eb", "Bt", "C"), top_cm = c(0, 25, 40, 75), bottom_cm = c(25, 40, 75, 110),
      clay_pct = c(18, 16, 26, 22), oc_pct = c(2.8, 0.8, 0.5, 0.2), caco3_pct = c(0, 0, 0, 20),
      bs_pct = c(75, 65, 70, 100), fe_pyro_pct = c(0.1, 0.05, 0.1, 0.02), al_pyro_pct = c(0.05, 0.02, 0.05, 0.01),
      clay_films_amount = c(NA, NA, "common", NA),
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "10YR"), munsell_value_moist = c(4, 5, 4, 5),
      munsell_chroma_moist = c(3, 4, 4, 4), redoximorphic_features_pct = 0),
      list(parent_material = "glacial till of limestone", land_use = "grassland")),
    # a typical brown earth (11.0.0)
    brown_earth = mk(list(
      designation = c("Ap", "Bw", "C"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 100),
      clay_pct = c(22, 23, 20), oc_pct = c(3, 0.8, 0.3), caco3_pct = c(0, 0, 0),
      fe_pyro_pct = c(0.1, 0.15, 0.05), al_pyro_pct = c(0.05, 0.05, 0.02),
      munsell_hue_moist = c("10YR", "10YR", "10YR"), munsell_value_moist = c(3, 4, 5),
      munsell_chroma_moist = c(3, 4, 4), redoximorphic_features_pct = 0),
      list(parent_material = "glacial till of sandstone and shale", land_use = "grassland"))
  )
}
