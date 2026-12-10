# =============================================================================
# v0.9.503 (Hugo, 2026-12-09, at_oebs) -- example profiles of the Austrian soil
# classification (OeBS 2011), one per type, each built from the horizon
# sequence and the criteria of its type text (Heft 79, pp. 33-92) and written
# in the OeBS notation (site$designation_system = "OeBS 2011"). No third-party
# data: the values are chosen to sit inside the limits of the type.
# =============================================================================

#' Example profiles of the Austrian soil classification (OeBS 2011)
#'
#' One synthetic profile per type of the Oesterreichische Bodensystematik
#' 2000 in its revision of 2011, built from the horizon sequence and the
#' criteria of the type text (Heft 79) and written in the OeBS notation,
#' declared in \code{site$designation_system}. Each keys to its type with
#' \code{\link{classify_oebs2011}}.
#'
#' @param type The type, as soilKey's code (the slug of the type name):
#'   \code{"grobmaterial_rohboden"}, \code{"feinmaterial_rohboden"},
#'   \code{"rendzina"}, \code{"kalklehm_rendzina"}, \code{"pararendzina"},
#'   \code{"ranker"}, \code{"tschernosem"}, \code{"paratschernosem"},
#'   \code{"braunerde"}, \code{"parabraunerde"}, \code{"semipodsol"},
#'   \code{"podsol"}, \code{"staupodsol"}, \code{"kalkbraunlehm"},
#'   \code{"kalkrotlehm"}, \code{"farb_substratboden"},
#'   \code{"textur_substratboden"}, \code{"frostmusterboden"},
#'   \code{"kolluvisol"}, \code{"kultur_rohboden"}, \code{"gartenboden"},
#'   \code{"rigolboden"}, \code{"schuettungsboden"}, \code{"deponieboden"},
#'   \code{"typischer_pseudogley"}, \code{"stagnogley"},
#'   \code{"hangpseudogley"}, \code{"haftnaesse_pseudogley"},
#'   \code{"reliktpseudogley"}, \code{"auboden"}, \code{"augley"},
#'   \code{"schwemmboden"}, \code{"rohauboden"}, \code{"gley"},
#'   \code{"nassgley"}, \code{"hanggley"}, \code{"solontschak"},
#'   \code{"solonetz"}, \code{"solontschak_solonetz"}, \code{"hochmoor"},
#'   \code{"niedermoor"}, \code{"anmoor"}, \code{"feuchtschwarzerde"},
#'   \code{"dy"}, \code{"gyttja"} or \code{"sapropel"}.
#' @return A \code{\link{PedonRecord}}.
#' @seealso \code{\link{classify_oebs2011}}.
#' @examples
#' p <- make_oebs2011_example("rendzina")
#' classify_oebs2011(p, on_missing = "silent")$name
#' @export
make_oebs2011_example <- function(type = "braunerde") {
  type <- match.arg(type, .OEBS_EXAMPLE_TYPES)
  site <- list(id = paste0("oebs2011-", type), country = "AT", designation_system = "OeBS 2011")
  H <- function(designation, top, bottom, ...) {
    d <- data.frame(designation = designation, top_cm = top, bottom_cm = bottom, stringsAsFactors = FALSE)
    extra <- list(...)
    for (k in names(extra)) d[[k]] <- rep_len(extra[[k]], nrow(d))
    d
  }
  floor_lfh <- function(l = 2, f = 3, h = 0) {
    th <- c(L = l, F = f, H = h); th <- th[th > 0]
    bot <- cumsum(th); top <- c(0, utils::head(bot, -1L))
    list(d = names(th), top = top, bottom = bot, n = length(th), depth = sum(th))
  }
  # a profile under a forest floor of L, F, H (thicknesses in cm)
  under <- function(fl, designation, top, bottom, ...) {
    m <- H(designation, top + fl$depth, bottom + fl$depth, ...)
    o <- H(fl$d, fl$top, fl$bottom, oc_pct = 40)
    for (k in setdiff(names(m), names(o))) o[[k]] <- NA
    rbind(o[, names(m)], m)
  }
  site_add <- list()
  h <- switch(type,
    grobmaterial_rohboden = { site_add$parent_material <- "granite"
      H(c("Ai", "C"), c(0, 3), c(3, 40), oc_pct = c(0.2, 0.05), coarse_fragments_pct = 70, caco3_pct = 0) },
    feinmaterial_rohboden = H(c("Ai", "C"), c(0, 5), c(5, 80), oc_pct = c(0.3, 0.1), coarse_fragments_pct = 5, caco3_pct = 8),
    rendzina = under(floor_lfh(2, 3), c("Ahb", "Cn"), c(0, 18), c(18, 50), oc_pct = c(6, 0.3),
                     coarse_fragments_pct = c(30, 85), caco3_pct = c(20, 90), carbonate_whole_soil_pct = c(NA, 95)),
    kalklehm_rendzina = H(c("Ahb", "Bv,rel", "Cn"), c(0, 30, 34), c(30, 34, 60), oc_pct = c(5, 0.8, 0.2),
                          munsell_hue_moist = c("10YR", "7.5YR", NA), munsell_value_moist = c(3, 4, NA),
                          munsell_chroma_moist = c(2, 6, NA), carbonate_whole_soil_pct = c(NA, NA, 92), caco3_pct = c(5, 1, 90)),
    pararendzina = { site_add$humus_form <- "mull"
      H(c("Ahb", "Cv"), c(0, 20), c(20, 60), oc_pct = c(3, 0.3), coarse_fragments_pct = 60, caco3_pct = c(8, 25),
        carbonate_whole_soil_pct = c(NA, 30)) },
    ranker = { site_add$parent_material <- "gneiss"
      H(c("Ahb", "C"), c(0, 15), c(15, 50), oc_pct = c(4, 0.2), coarse_fragments_pct = 70, caco3_pct = 0) },
    tschernosem = H(c("A", "AC", "C"), c(0, 50, 70), c(50, 70, 120), oc_pct = c(2.5, 1, 0.2), coarse_fragments_pct = 2,
                    caco3_pct = c(2, 8, 15), carbonate_whole_soil_pct = c(NA, NA, 15),
                    munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 5), munsell_chroma_moist = c(2, 2, 3)),
    paratschernosem = H(c("A", "AC", "C"), c(0, 45, 60), c(45, 60, 110), oc_pct = c(2.5, 1, 0.2), coarse_fragments_pct = 3,
                        caco3_pct = 0, carbonate_whole_soil_pct = c(NA, NA, 0.2),
                        munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 5), munsell_chroma_moist = c(2, 2, 3)),
    braunerde = H(c("A", "Bv", "C"), c(0, 10, 50), c(10, 50, 100), oc_pct = c(4, 0.6, 0.1), caco3_pct = 0,
                  carbonate_whole_soil_pct = c(NA, NA, 0), munsell_hue_moist = c("10YR", "10YR", "2.5Y"),
                  munsell_value_moist = c(3, 5, 6), munsell_chroma_moist = c(2, 6, 3)),
    parabraunerde = H(c("Ap", "Al", "Bt", "C"), c(0, 25, 40, 90), c(25, 40, 90, 130), oc_pct = c(1.8, 0.5, 0.3, 0.1),
                      clay_pct = c(15, 14, 30, 22), clay_films_amount = c(NA, NA, "common", NA), caco3_pct = c(0, 0, 0, 12),
                      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 4, 6), munsell_chroma_moist = c(3, 4, 6, 4)),
    semipodsol = under(floor_lfh(2, 2, 1), c("Ahe", "Bs", "C"), c(0, 8, 40), c(8, 40, 80), oc_pct = c(3, 1, 0.2), caco3_pct = 0),
    podsol = under(floor_lfh(2, 3, 3), c("E", "Bh", "Bs", "C"), c(0, 15, 20, 50), c(15, 20, 50, 90),
                   oc_pct = c(0.8, 4, 1.2, 0.2), caco3_pct = 0),
    staupodsol = under(floor_lfh(2, 3, 3), c("Aegd", "Egd", "Bs", "C"), c(0, 5, 20, 50), c(5, 20, 50, 90),
                       oc_pct = c(2, 0.6, 1, 0.2), caco3_pct = 0),
    kalkbraunlehm = H(c("A", "Bv,rel", "Cn"), c(0, 10, 40), c(10, 40, 60), oc_pct = c(5, 0.7, 0.1),
                      munsell_hue_moist = c("10YR", "10YR", NA), munsell_value_moist = c(3, 4, NA), munsell_chroma_moist = c(2, 6, NA),
                      caco3_pct = c(0, 0, 90), carbonate_whole_soil_pct = c(NA, NA, 92), clay_pct = c(35, 55, NA)),
    kalkrotlehm = H(c("A", "Bv,rel", "Cn"), c(0, 10, 40), c(10, 40, 60), oc_pct = c(4, 0.6, 0.1),
                    munsell_hue_moist = c("7.5YR", "2.5YR", NA), munsell_value_moist = c(3, 4, NA), munsell_chroma_moist = c(3, 6, NA),
                    caco3_pct = c(0, 0, 90), carbonate_whole_soil_pct = c(NA, NA, 92), clay_pct = c(40, 60, NA)),
    farb_substratboden = { site_add$parent_material <- "Werfener Schichten (red shale)"
      H(c("A", "AC", "C"), c(0, 15, 30), c(15, 30, 80), oc_pct = c(2.5, 1, 0.2), caco3_pct = 0) },
    textur_substratboden = { site_add$parent_material <- "Seeton (lake clay)"
      H(c("A", "AC", "C"), c(0, 15, 30), c(15, 30, 100), oc_pct = c(2.5, 1, 0.2), clay_pct = 60, caco3_pct = 5) },
    frostmusterboden = { site_add$patterned_ground <- "stone polygons"
      H(c("Ai", "C"), c(0, 5), c(5, 40), oc_pct = c(0.4, 0.1), coarse_fragments_pct = 60, caco3_pct = 0) },
    kolluvisol = H(c("A", "A", "C"), c(0, 30, 70), c(30, 70, 110), oc_pct = c(2, 1.5, 0.2), coarse_fragments_pct = 5,
                   layer_origin = c("colluvial", "colluvial", NA), caco3_pct = c(3, 4, 10)),
    kultur_rohboden = H(c("Ap", "C"), c(0, 25), c(25, 100), oc_pct = c(0.8, 0.1), coarse_fragments_pct = 5, caco3_pct = c(10, 14),
                        carbonate_whole_soil_pct = c(NA, 14)),
    gartenboden = { site_add$land_use <- "garden"
      H(c("A", "C"), c(0, 60), c(60, 100), oc_pct = c(5, 0.3), caco3_pct = 0) },
    rigolboden = H(c("Arig", "Bv", "C"), c(0, 60, 80), c(60, 80, 110), oc_pct = c(1.5, 0.4, 0.1), caco3_pct = c(2, 0, 0)),
    schuettungsboden = H(c("A", "Ynat", "C"), c(0, 5, 55), c(5, 55, 100), oc_pct = c(2, 0.3, 0.1),
                         layer_origin = c(NA, "mining spoil (Halde)", NA), caco3_pct = 0),
    deponieboden = H(c("A", "Ytec", "C"), c(0, 10, 50), c(10, 50, 100), oc_pct = c(3, 1, 0.1), artefacts_pct = c(0, 80, 0),
                     caco3_pct = c(0, 6, 0)),
    typischer_pseudogley = { site_add$water_regime_oebs <- "wechselfeucht"; site_add$slope_pct <- 2
      H(c("A", "P", "S", "C"), c(0, 15, 40, 90), c(15, 40, 90, 120), oc_pct = c(3, 0.5, 0.3, 0.1),
        redoximorphic_features_pct = c(0, 15, 30, 5), caco3_pct = 0) },
    stagnogley = { site_add$slope_pct <- 1
      H(c("Agd", "P", "S"), c(0, 15, 35), c(15, 35, 90), oc_pct = c(4, 0.6, 0.3), redoximorphic_features_pct = c(10, 30, 40), caco3_pct = 0) },
    hangpseudogley = { site_add$slope_pct <- 20
      H(c("A", "P", "S", "C"), c(0, 10, 25, 80), c(10, 25, 80, 110), oc_pct = c(3, 0.6, 0.3, 0.1), caco3_pct = 0) },
    haftnaesse_pseudogley = { site_add$slope_pct <- 3
      H(c("A", "P", "Bv", "C"), c(0, 15, 40, 70), c(15, 40, 70, 110), oc_pct = c(3, 0.8, 0.3, 0.1), caco3_pct = 0) },
    reliktpseudogley = { site_add$water_regime_oebs <- "m\u00e4\u00dfig wechselfeucht"; site_add$slope_pct <- 2
      H(c("A", "P,rel", "S,rel", "C"), c(0, 15, 40, 90), c(15, 40, 90, 120), oc_pct = c(3, 0.5, 0.3, 0.1),
        nodule_size_max_cm = c(NA, 1.5, 1.2, NA), caco3_pct = 0) },
    auboden = { site_add$landform <- "floodplain"; site_add$flood_frequency <- "occasional"
      H(c("A", "C", "C"), c(0, 20, 60), c(20, 60, 120), oc_pct = c(2.5, 0.4, 0.2), coarse_fragments_pct = c(5, 20, 60),
        coarse_fragments_shape = "rounded", layer_origin = "fluvic", caco3_pct = c(8, 12, 15)) },
    augley = { site_add$landform <- "floodplain"; site_add$flood_frequency <- "occasional"
      H(c("A", "Go", "Gr"), c(0, 20, 60), c(20, 60, 120), oc_pct = c(3, 0.5, 0.2), redoximorphic_features_pct = c(0, 20, 2),
        reduction_colours_pct = c(0, 10, 90), coarse_fragments_shape = "rounded", layer_origin = "fluvic", caco3_pct = 0) },
    schwemmboden = { site_add$landform <- "floodplain"; site_add$flood_frequency <- "frequent"
      H(c("A", "C"), c(0, 15), c(15, 80), oc_pct = c(2, 0.2), coarse_fragments_pct = c(30, 70),
        coarse_fragments_shape = "angular", layer_origin = "fluvic", caco3_pct = 10) },
    rohauboden = { site_add$landform <- "floodplain"; site_add$flood_frequency <- "annual"
      H(c("Ai", "C"), c(0, 5), c(5, 100), oc_pct = c(0.2, 0.05), coarse_fragments_pct = c(10, 50),
        coarse_fragments_shape = "rounded", layer_origin = "fluvic", caco3_pct = 12) },
    gley = { site_add$slope_pct <- 1
      H(c("A", "Go", "Gr"), c(0, 20, 50), c(20, 50, 100), oc_pct = c(3, 0.5, 0.2), redoximorphic_features_pct = c(0, 20, 1),
        reduction_colours_pct = c(0, 20, 90), caco3_pct = 0) },
    nassgley = { site_add$slope_pct <- 0
      H(c("AG", "Gr"), c(0, 20), c(20, 100), oc_pct = c(4, 0.3), redoximorphic_features_pct = c(8, 1),
        reduction_colours_pct = c(60, 95), caco3_pct = 0) },
    hanggley = { site_add$slope_pct <- 20
      H(c("A", "Go", "Gr"), c(0, 15, 35), c(15, 35, 80), oc_pct = c(3, 0.5, 0.2), redoximorphic_features_pct = c(0, 25, 2),
        reduction_colours_pct = c(0, 15, 90), caco3_pct = 0) },
    solontschak = H(c("A,sa", "Go,r", "Gr"), c(0, 20, 60), c(20, 60, 100), oc_pct = c(1.5, 0.3, 0.2),
                    soluble_salts_pct = c(0.8, 0.4, 0.2), ph_h2o = c(8.7, 8.8, 8.6), esp_pct = c(8, 10, 9),
                    cec_cmol = 20, mg_cmol = 3, redoximorphic_features_pct = c(0, 15, 2), reduction_colours_pct = c(0, 60, 90),
                    caco3_pct = 10),
    solonetz = H(c("AE", "Bh", "Go,r", "Gr"), c(0, 15, 40, 80), c(15, 40, 80, 110), oc_pct = c(2, 0.8, 0.3, 0.2),
                 soluble_salts_pct = c(0.1, 0.15, 0.1, 0.1), ec_dS_m = c(1.5, 2, 1.8, 1.5), ph_h2o = c(9.2, 9.5, 9.3, 9),
                 esp_pct = c(20, 30, 25, 20), structure_type = c("platy", "columnar", "massive", "massive"),
                 redoximorphic_features_pct = c(0, 0, 15, 2), reduction_colours_pct = c(0, 0, 60, 90), caco3_pct = c(0, 2, 8, 8)),
    solontschak_solonetz = H(c("A,sa", "Go,r", "Gr"), c(0, 20, 60), c(20, 60, 100), oc_pct = c(1.5, 0.3, 0.2),
                             soluble_salts_pct = c(0.6, 0.4, 0.2), ph_h2o = c(9.3, 9.4, 9), esp_pct = c(25, 30, 20),
                             redoximorphic_features_pct = c(0, 15, 2), reduction_colours_pct = c(0, 60, 90), caco3_pct = 10),
    hochmoor = { site_add$mire_water_supply <- "rainwater"
      H(c("T1", "T2", "C"), c(0, 40, 120), c(40, 120, 140), oc_pct = c(48, 45, 0.5), sphagnum_fibres_pct = c(80, 70, NA)) },
    niedermoor = { site_add$mire_water_supply <- "groundwater"
      H(c("T", "G"), c(0, 60), c(60, 100), oc_pct = c(40, 0.5), peat_moor_type = c("low-moor", NA)) },
    anmoor = H(c("Ag", "Gr"), c(0, 40), c(40, 100), oc_pct = c(9, 0.3), redoximorphic_features_pct = c(5, 1),
               reduction_colours_pct = c(30, 95), caco3_pct = 0),
    feuchtschwarzerde = H(c("A", "Ag", "C,g"), c(0, 25, 50), c(25, 50, 100), oc_pct = c(3, 7, 0.3), coarse_fragments_pct = 2,
                          caco3_pct = c(2, 3, 15), carbonate_whole_soil_pct = c(NA, NA, 20)),
    dy = { site_add$subaqueous <- TRUE
      H(c(NA, NA), c(0, 30), c(30, 60), oc_pct = c(20, 5), layer_origin = c("dy (humic gel mud)", NA)) },
    gyttja = { site_add$subaqueous <- TRUE
      H(c(NA, NA), c(0, 30), c(30, 60), oc_pct = c(8, 3), layer_origin = c("gyttja", NA)) },
    sapropel = { site_add$subaqueous <- TRUE; site_add$sulfide_odour <- TRUE
      H(c(NA, NA), c(0, 30), c(30, 60), oc_pct = c(10, 4), layer_origin = c("sapropel", NA)) }
  )
  # v0.9.503 (Hugo, 2026-12-09, at_oebs follow-up 2): CaSO4 is a measurement;
  # these profiles record it (none) on their C, so the purity of the substrate
  # is decided
  if (type %in% c("pararendzina", "ranker", "tschernosem", "paratschernosem", "braunerde", "feuchtschwarzerde")) {
    h$caso4_pct <- ifelse(grepl("^C", h$designation), 0, NA_real_)
  }
  PedonRecord$new(site = c(site, site_add),
                  horizons = ensure_horizon_schema(data.table::as.data.table(h)))
}

.OEBS_EXAMPLE_TYPES <- c(
  "grobmaterial_rohboden", "feinmaterial_rohboden", "rendzina", "kalklehm_rendzina", "pararendzina", "ranker",
  "tschernosem", "paratschernosem", "braunerde", "parabraunerde", "semipodsol", "podsol", "staupodsol",
  "kalkbraunlehm", "kalkrotlehm", "farb_substratboden", "textur_substratboden", "frostmusterboden",
  "kolluvisol", "kultur_rohboden", "gartenboden", "rigolboden", "schuettungsboden", "deponieboden",
  "typischer_pseudogley", "stagnogley", "hangpseudogley", "haftnaesse_pseudogley", "reliktpseudogley",
  "auboden", "augley", "schwemmboden", "rohauboden", "gley", "nassgley", "hanggley", "solontschak",
  "solonetz", "solontschak_solonetz", "hochmoor", "niedermoor", "anmoor", "feuchtschwarzerde",
  "dy", "gyttja", "sapropel")
