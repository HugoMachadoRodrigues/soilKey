# ================================================================
# Module 3 -- SoilGrids backend
#
# ISRIC SoilGrids 2.0 publishes the dominant WRB Reference Soil Group
# at each ~250 m pixel as a Cloud-Optimized GeoTIFF served over their
# WCS (and via direct COG URLs on https://maps.isric.org/). The
# "MostProbable" raster stores integer codes 0 to 29 and carries a
# category table that names each code with its WRB 2006 Reference Soil
# Group (0 = Acrisols, 1 = Albeluvisols, ..., 29 = Vertisols).
#
# Reference URLs:
#   https://www.isric.org/explore/soilgrids
#   https://www.isric.org/explore/soilgrids/faq-soilgrids
#   https://maps.isric.org/
#   https://files.isric.org/soilgrids/latest/data/wrb/
#
# This file does not embed any remote download in the test path. The
# user supplies either:
#   - a remote URL (passed to terra::rast() -- works for COG / VRT)
#   - a local raster path
#   - or for testing, sets options(soilKey.test_raster = "/tmp/x.tif")
#     and we read that.
#
# The class of each pixel is read from the raster's own category table
# when it has one: the label of each code (a WRB name such as
# "Plinthosols", or a two-letter soilKey code) is translated with
# .soilgrids_wrb_name_codes(). A raster without a category table is read
# through the numeric lookup soilgrids_wrb_lut(), which follows the
# ISRIC legend (v0.9.478).
# ================================================================


#' SoilGrids spatial prior
#'
#' Reads a categorical raster of dominant Reference Soil Groups around
#' the pedon's site, buffers the point in metric coordinates, extracts
#' all pixel values within the buffer, and returns the empirical class
#' frequency as a probability distribution over RSG codes.
#'
#' @section Data source:
#' For real use, pass \code{source_url} pointing at a SoilGrids
#' "MostProbable WRB" GeoTIFF / COG, e.g. one of the regional cuts
#' published at \code{https://files.isric.org/soilgrids/latest/data/wrb/}.
#' For tests, set \code{options(soilKey.test_raster = "/path/to/syn.tif")}
#' to point at a local synthetic raster -- this avoids network access
#' in CI.
#'
#' @section Coordinate handling:
#' We use \code{sf::st_transform} when sf is available; otherwise we
#' fall back to \code{terra::project} on a single-point SpatVector.
#' The buffer is constructed in metric (UTM) coordinates so
#' \code{buffer_m} is in metres regardless of the pedon CRS. The
#' raster itself is queried in its native CRS via terra's automatic
#' reprojection.
#'
#' @param pedon A \code{\link{PedonRecord}} with non-NULL
#'        \code{site$lat} and \code{site$lon}.
#' @param system Classification system; \code{"wrb2022"} (default) maps
#'        SoilGrids integer codes through the WRB lookup table.
#'        \code{"usda"} is reserved for a future SoilGrids-USDA layer.
#' @param buffer_m Buffer radius in metres around the point (default
#'        250 m, i.e. one SoilGrids pixel).
#' @param source_url Optional. A path or URL accepted by
#'        \code{terra::rast}. If NULL, falls back to
#'        \code{getOption("soilKey.test_raster")}.
#' @param n_classes_top Keep only the top N classes by frequency
#'        (default 10). Set to \code{Inf} to keep all.
#' @param lut Optional named character vector mapping raster values to
#'        RSG codes. When \code{NULL} (default), a raster with a category
#'        table is read through the names in that table (WRB names, with
#'        Albeluvisols read as Retisols, or soilKey codes), and a raster
#'        without one through \code{\link{soilgrids_wrb_lut}}. Pass a
#'        custom one if your raster uses other codes.
#' @param ... Reserved for future use.
#' @return A \code{data.table} with columns \code{rsg_code},
#'         \code{probability}.
#' @seealso \code{\link{spatial_prior}}, \code{\link{soilgrids_wrb_lut}}.
#' @export
spatial_prior_soilgrids <- function(pedon,
                                      system        = c("wrb2022", "usda"),
                                      buffer_m      = 250,
                                      source_url    = NULL,
                                      n_classes_top = 10,
                                      lut           = NULL,
                                      ...) {
  system <- match.arg(system)

  if (!requireNamespace("terra", quietly = TRUE)) {
    rlang::abort(
      "Package 'terra' is required for spatial_prior_soilgrids() -- install with install.packages('terra')"
    )
  }

  if (is.null(source_url)) {
    source_url <- getOption("soilKey.test_raster", default = NULL)
  }
  if (is.null(source_url) || !nzchar(source_url)) {
    rlang::abort(paste0(
      "No raster source given. Pass source_url= explicitly, or set ",
      "options(soilKey.test_raster = '/path/to/raster.tif') for testing."
    ))
  }

  rst <- terra::rast(source_url)

  buf <- soilgrids_buffer_vect(pedon, buffer_m = buffer_m)

  # terra::extract on a polygon returns one row per pixel-polygon
  # intersection. raw = TRUE keeps the stored integer codes: on a raster
  # with a category table the default returns the labels as a factor,
  # whose as.numeric() is the position of the label, not its code
  # (v0.9.478).
  ex <- terra::extract(rst, buf, touches = TRUE, raw = TRUE)
  vals <- ex[, ncol(ex)]
  vals <- vals[!is.na(vals)]

  if (length(vals) == 0L) {
    return(data.table::data.table(
      rsg_code    = character(),
      probability = numeric()
    ))
  }

  if (is.null(lut)) lut <- .soilgrids_lut_for(rst, system)

  # Translate integer raster codes to RSG codes via lut. Values that
  # don't appear in the lut are dropped.
  vals_int <- as.integer(round(as.numeric(vals)))
  rsg_chr  <- unname(lut[as.character(vals_int)])
  rsg_chr  <- rsg_chr[!is.na(rsg_chr)]

  if (length(rsg_chr) == 0L) {
    return(data.table::data.table(
      rsg_code    = character(),
      probability = numeric()
    ))
  }

  freq <- table(rsg_chr)
  prior <- data.table::data.table(
    rsg_code    = names(freq),
    probability = as.numeric(freq) / sum(as.numeric(freq))
  )
  prior <- prior[order(-prior$probability), ]
  if (is.finite(n_classes_top) && nrow(prior) > n_classes_top) {
    prior <- prior[seq_len(n_classes_top), ]
  }
  normalize_prior(prior)
}


#' Build a metric-buffered SpatVector around a pedon's site
#'
#' Internal: prefers \code{sf} for the geographic-to-UTM transform if
#' available; otherwise uses terra's own projection machinery. The
#' returned SpatVector is in lon/lat (EPSG:4326) so it can be passed
#' to terra::extract regardless of the raster CRS.
#'
#' @noRd
#' @param pedon A \code{\link{PedonRecord}}.
soilgrids_buffer_vect <- function(pedon, buffer_m = 250) {
  lon <- pedon$site$lon
  lat <- pedon$site$lat
  src_crs <- pedon$site$crs %||% 4326

  utm_crs <- utm_crs_for_point(lon = lon, lat = lat)

  if (requireNamespace("sf", quietly = TRUE)) {
    pt    <- sf::st_sfc(sf::st_point(c(lon, lat)), crs = src_crs)
    pt_m  <- sf::st_transform(pt, utm_crs)
    buf_m <- sf::st_buffer(pt_m, dist = buffer_m)
    buf_g <- sf::st_transform(buf_m, 4326)
    return(terra::vect(buf_g))
  }

  # terra-only fallback
  pt    <- terra::vect(matrix(c(lon, lat), ncol = 2),
                        type = "points",
                        crs  = paste0("EPSG:", src_crs))
  pt_m  <- terra::project(pt, paste0("EPSG:", utm_crs))
  buf_m <- terra::buffer(pt_m, width = buffer_m)
  terra::project(buf_m, "EPSG:4326")
}


#' UTM zone EPSG code for a lon/lat point
#'
#' Picks the appropriate WGS84 UTM zone (32601..32660 northern,
#' 32701..32760 southern) for a single coordinate. Used for metric
#' buffering.
#'
#' @noRd
utm_crs_for_point <- function(lon, lat) {
  zone <- floor((lon + 180) / 6) + 1
  zone <- max(1L, min(60L, as.integer(zone)))
  if (lat >= 0) 32600L + zone else 32700L + zone
}


#' SoilGrids -> WRB code lookup table
#'
#' Maps the integer codes of the SoilGrids 2.0 "MostProbable" WRB layer
#' to soilKey's two-letter RSG codes (the codes used in
#' \code{inst/rules/wrb2022/key.yaml}). The layer has 30 classes, coded
#' 0 to 29 in alphabetical order of their WRB 2006 names, as its own
#' category table gives them. Since v0.9.501 each WRB 2006 group is read
#' as the default WRB 2022 target of the correspondence table
#' (\code{\link{translate_wrb_label}}): Albeluvisols as Retisols (they may
#' also be Stagnosols, Planosols, Umbrisols or Gleysols), every other group
#' as itself. WRB 2022 groups that the layer does not map (Anthrosols,
#' Technosols, Retisols under that name) have no code.
#'
#' \code{\link{spatial_prior_soilgrids}} reads the names in a raster's
#' category table when it has one, and uses this table only for a raster
#' without one. Up to v0.9.477 this table numbered the 32 WRB 2022 groups
#' from 1, so a SoilGrids code read through it fell on the wrong group.
#'
#' @return Named character vector: names are the raster codes
#'         (\code{"0"} to \code{"29"}), values the RSG codes.
#' @export
soilgrids_wrb_lut <- function() {
  # v0.9.501 (Hugo, 2026-12-09, corr follow-up 4): the WRB 2006 codes of the
  # layer go through the default targets of the 2006 correspondence table
  # (AB -> RT) instead of a hard-coded RT.
  lut <- c(
    "0"  = "AC",  # Acrisols
    "1"  = "AB",  # Albeluvisols (WRB 2006); default 2022 target Retisols
    "2"  = "AL",  # Alisols
    "3"  = "AN",  # Andosols
    "4"  = "AR",  # Arenosols
    "5"  = "CL",  # Calcisols
    "6"  = "CM",  # Cambisols
    "7"  = "CH",  # Chernozems
    "8"  = "CR",  # Cryosols
    "9"  = "DU",  # Durisols
    "10" = "FR",  # Ferralsols
    "11" = "FL",  # Fluvisols
    "12" = "GL",  # Gleysols
    "13" = "GY",  # Gypsisols
    "14" = "HS",  # Histosols
    "15" = "KS",  # Kastanozems
    "16" = "LP",  # Leptosols
    "17" = "LX",  # Lixisols
    "18" = "LV",  # Luvisols
    "19" = "NT",  # Nitisols
    "20" = "PH",  # Phaeozems
    "21" = "PL",  # Planosols
    "22" = "PT",  # Plinthosols
    "23" = "PZ",  # Podzols
    "24" = "RG",  # Regosols
    "25" = "SC",  # Solonchaks
    "26" = "SN",  # Solonetz
    "27" = "ST",  # Stagnosols
    "28" = "UM",  # Umbrisols
    "29" = "VR"   # Vertisols
  )
  out <- .wrbc_default_target(lut, "2006")
  stats::setNames(ifelse(is.na(out), lut, out), names(lut))
}


# WRB Reference Soil Group names (WRB 2006 and 2022) -> soilKey codes.
# Albeluvisols read as the default 2022 target of the WRB 2006 table (RT;
# v0.9.501, corr follow-up 4).
.soilgrids_wrb_name_codes <- function() {
  c(acrisols = "AC", albeluvisols = .wrbc_default_target("AB", "2006"), retisols = "RT", alisols = "AL",
    andosols = "AN", anthrosols = "AT", arenosols = "AR", calcisols = "CL",
    cambisols = "CM", chernozems = "CH", cryosols = "CR", durisols = "DU",
    ferralsols = "FR", fluvisols = "FL", gleysols = "GL", gypsisols = "GY",
    histosols = "HS", kastanozems = "KS", leptosols = "LP", lixisols = "LX",
    luvisols = "LV", nitisols = "NT", phaeozems = "PH", planosols = "PL",
    plinthosols = "PT", podzols = "PZ", regosols = "RG", solonchaks = "SC",
    solonetz = "SN", stagnosols = "ST", technosols = "TC", umbrisols = "UM",
    vertisols = "VR")
}


# Lookup from the raster's own codes to soilKey RSG codes. A WRB raster
# with a category table is read through the labels in that table: a WRB
# name, or a soilKey code. A raster without one, or a USDA raster, goes
# through the numeric table of its system.
.soilgrids_lut_for <- function(rst, system = "wrb2022") {
  if (system != "wrb2022") return(soilgrids_usda_lut())
  if (!isTRUE(terra::is.factor(rst)[1L])) return(soilgrids_wrb_lut())
  lev <- terra::levels(rst)[[1L]]
  if (!is.data.frame(lev) || nrow(lev) == 0L || ncol(lev) < 2L)
    return(soilgrids_wrb_lut())
  label <- trimws(as.character(lev[[ncol(lev)]]))
  names_tab <- .soilgrids_wrb_name_codes()
  code <- unname(names_tab[tolower(label)])
  as_code <- is.na(code) & toupper(label) %in% unname(names_tab)
  code[as_code] <- toupper(label[as_code])
  if (all(is.na(code))) {
    rlang::warn(paste0(
      "The raster's category table names no WRB Reference Soil Group; ",
      "reading its codes through soilgrids_wrb_lut()."))
    return(soilgrids_wrb_lut())
  }
  stats::setNames(code, as.character(lev[[1L]]))[!is.na(code)]
}
#' SoilGrids -> USDA Soil Order lookup table (placeholder)
#'
#' Reserved for the future SoilGrids USDA layer. Currently returns the
#' 12 USDA Order codes mapped to integers 1..12.
#'
#' @return Named character vector.
#' @export
soilgrids_usda_lut <- function() {
  c(
    "1"  = "GE",  # Gelisols
    "2"  = "HI",  # Histosols
    "3"  = "SP",  # Spodosols
    "4"  = "AN",  # Andisols
    "5"  = "OX",  # Oxisols
    "6"  = "VE",  # Vertisols
    "7"  = "AR",  # Aridisols
    "8"  = "UL",  # Ultisols
    "9"  = "MO",  # Mollisols
    "10" = "AL",  # Alfisols
    "11" = "IN",  # Inceptisols
    "12" = "EN"   # Entisols
  )
}
