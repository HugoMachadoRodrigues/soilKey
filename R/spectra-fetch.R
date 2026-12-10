# =============================================================================
# Module 4 -- OSSL data acquisition
#
# `download_ossl_subset()` fetches a region-filtered slice of the Open
# Soil Spectral Library (https://soilspectroscopy.org/) and returns it
# in the canonical `ossl_library = list(Xr, Yr)` shape consumed by
# `predict_ossl_mbl()` / `predict_ossl_plsr_local()`. Closes the v0.9.6
# audit gap: until now the only path to real OSSL prediction required
# the user to construct the artefact themselves from raw OSSL exports.
#
# Design:
#   1. Cache under `tools::R_user_dir("soilKey", "cache")` keyed by
#      `(region, properties_hash)` so the network call only happens
#      once per machine.
#   2. Honour `getOption("soilKey.ossl_endpoint")` so a local mirror
#      can be substituted for tests.
#   3. Fail loudly when the network is unavailable (do NOT silently
#      fall back to the synthetic predictor -- that would defeat the
#      whole point of the helper).
#   4. Return a list with the same Xr / Yr columns the rest of the
#      module expects, plus a `metadata` slot recording region, n
#      profiles, snapshot date.
# =============================================================================


#' Download an OSSL subset and return an `ossl_library` artefact
#'
#' Builds a region-filtered subset of the Vis-NIR part of the Open Soil
#' Spectral Library (Sanderman et al. 2024), version 1.2, and returns it
#' in the `list(Xr, Yr, metadata)` shape consumed by
#' \code{\link{predict_ossl_mbl}}, \code{\link{predict_ossl_plsr_local}}
#' and \code{\link{train_pls_from_ossl}}.
#'
#' Since 0.9.475 the subset is built from the three public files of the
#' library (site, laboratory and Vis-NIR spectra: about 200 MB, downloaded
#' once): the prebuilt regional files the function used to fetch were never
#' published. The laboratory columns are mapped to the package's names
#' (\code{clay_pct}, \code{oc_pct}, \code{cec_cmol} ...), the base
#' saturation is the sum of the exchangeable bases over the CEC (at most
#' 100 \%), rows without a spectrum are dropped, and the region is the
#' continent of the site coordinates, read from approximate continental
#' boxes (rows without coordinates are kept only in \code{"global"}).
#' \code{Yr} also carries \code{lat}, \code{lon}, \code{dataset},
#' \code{site_id}, \code{top_cm} and \code{bottom_cm}. The downloaded
#' files are kept in an \code{ossl_v1.2} folder of the cache, and the
#' built subset in \code{ossl_<region>.rds}, so later calls skip both the
#' network and the build. A mirror serving prebuilt subsets can still be
#' used through \code{endpoint}.
#'
#' This function intentionally does \strong{not} fall back to the
#' synthetic predictor on network failure -- a missing OSSL artefact
#' is a real condition that the caller must handle, and silent
#' fallback would make benchmarks meaningless.
#'
#' @param region One of \code{"global"}, \code{"south_america"},
#'        \code{"north_america"}, \code{"europe"}, \code{"africa"},
#'        \code{"asia"}, \code{"oceania"}. Filters the OSSL training
#'        rows by their site coordinates' continent.
#' @param properties Character vector of OSSL property names to keep
#'        in `Yr` (drops other reference columns to keep the artefact
#'        small). Defaults to the WRB-relevant set used by
#'        \code{\link{fill_from_spectra}}.
#' @param wavelengths Integer vector of wavelengths (nm) the returned
#'        \code{Xr} matrix will be interpolated to. Defaults to
#'        Vis-NIR/SWIR (350-2500 nm at 1-nm resolution, 2151
#'        columns).
#' @param endpoint Optional URL of a mirror serving prebuilt subsets, with
#'        \code{\%s} where the region goes (e.g.
#'        \code{"https://my.mirror/ossl_\%s.rds"}); also read from
#'        \code{options(soilKey.ossl_endpoint = ...)}. When neither is
#'        set, the subset is built from the OSSL v1.2 files.
#' @param base_url Where the OSSL v1.2 files are served; defaults to
#'        \code{getOption("soilKey.ossl_base_url")} or the public Soil
#'        Spectroscopy for Global Good bucket.
#' @param open_licence_only If \code{TRUE} (default), keeps only the
#'        datasets released under a Creative Commons licence (the LUCAS
#'        spectra, under the JRC licence agreement, are left out); the
#'        subset is then cached as \code{ossl_<region>.rds}, and as
#'        \code{ossl_<region>_all.rds} otherwise.
#' @param cache_dir Cache directory; defaults to
#'        \code{tools::R_user_dir("soilKey", "cache")}.
#' @param force If \code{TRUE}, re-fetches even when a cached subset
#'        exists.
#' @param verbose If \code{TRUE}, emits a `cli` summary of the fetch.
#' @return A list with elements \code{Xr} (numeric matrix, rows =
#'         training profiles, columns = wavelengths in nm),
#'         \code{Yr} (data.frame with the requested property columns,
#'         rows aligned to \code{Xr}), and \code{metadata} (snapshot
#'         date, region, n profiles, source URL, and the SHA-256 of
#'         the cache file; its \code{source}, \code{"OSSL v1.2"}, and
#'         region are written in the provenance note of every value
#'         predicted with the library). Pass it as the \code{ossl_library}
#'         argument to \code{\link{fill_from_spectra}} or
#'         \code{\link{predict_ossl_mbl}}.
#'
#' @references
#' Sanderman, J., Savage, K., Dangal, S.R.S., Duran, G., Rivard, C.,
#' Cardona, M.T., Sandzhieva, A., Aramian, A. & Safanelli, J.L. (2024).
#' Soil Spectroscopy for Global Good -- the Open Soil Spectral Library
#' (OSSL). \code{https://soilspectroscopy.org/}.
#'
#' @export
download_ossl_subset <- function(region      = c("global", "south_america",
                                                  "north_america", "europe",
                                                  "africa", "asia", "oceania"),
                                  properties = c("clay_pct", "sand_pct",
                                                  "silt_pct", "cec_cmol",
                                                  "bs_pct",   "ph_h2o",
                                                  "oc_pct",   "fe_dcb_pct",
                                                  "caco3_pct"),
                                  wavelengths = 350:2500,
                                  endpoint    = NULL,
                                  cache_dir   = NULL,
                                  force       = FALSE,
                                  verbose     = TRUE,
                                  base_url    = NULL,
                                  open_licence_only = TRUE) {
  region   <- match.arg(region)
  endpoint <- endpoint %||% getOption("soilKey.ossl_endpoint")
  base_url <- base_url %||%
                getOption("soilKey.ossl_base_url",
                          default = "https://storage.googleapis.com/soilspec4gg-public/")
  url <- if (!is.null(endpoint)) sprintf(endpoint, region) else base_url

  if (is.null(cache_dir)) {
    cache_dir <- tools::R_user_dir("soilKey", "cache")
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  cache_file <- file.path(cache_dir, sprintf("ossl_%s%s.rds", region,
                                             if (isTRUE(open_licence_only)) "" else "_all"))

  if (!force && file.exists(cache_file)) {
    if (verbose)
      cli::cli_alert_info("Using cached OSSL subset at {.path {cache_file}}")
    obj <- readRDS(cache_file)
  } else if (is.null(endpoint)) {
    obj <- .ossl_build_v12(region, base_url = base_url, cache_dir = cache_dir,
                           open_licence_only = open_licence_only,
                           force = force, verbose = verbose)
    saveRDS(obj, cache_file)
    if (verbose)
      cli::cli_alert_success("Cached at {.path {cache_file}}")
  } else {
    if (!requireNamespace("utils", quietly = TRUE))
      stop("Package 'utils' is required (very unusual).")
    if (verbose)
      cli::cli_alert_info("Fetching OSSL subset for {.field region}={region} from {.url {url}}")
    tmp <- tempfile(fileext = ".rds")
    on.exit(unlink(tmp), add = TRUE)
    # Actionable failure when the endpoint is unreachable / has moved. The
    # public OSSL mirror has changed before; a 404 returns an HTML body that
    # readRDS cannot parse, so BOTH a download error AND an unparseable payload
    # are treated as the same recoverable condition.
    .ossl_fetch_fail <- function(detail) {
      stop(sprintf(paste0(
        "Could not obtain an OSSL subset from %s\n  %s\n",
        "  The bundled OSSL endpoint may have moved. Options:\n",
        "   - options(soilKey.ossl_endpoint = '<mirror url with %%s>') to point ",
        "at a live mirror;\n",
        "   - build a library from your own data with read_spectral_library();\n",
        "   - for testing, use the bundled synthetic data(ossl_demo_sa)."),
        url, detail), call. = FALSE)
    }
    status <- tryCatch(
      suppressWarnings(utils::download.file(url, tmp, mode = "wb",
                                            quiet = !verbose)),
      error = function(e) .ossl_fetch_fail(conditionMessage(e)))
    if (!identical(as.integer(status), 0L) || !file.exists(tmp) ||
          isTRUE(file.info(tmp)$size == 0))
      .ossl_fetch_fail(sprintf("download returned status %s.", status))
    obj <- tryCatch(readRDS(tmp),
                    error = function(e) .ossl_fetch_fail(
                      paste0("the downloaded file is not a valid .rds ",
                             "(likely an HTTP error page): ",
                             conditionMessage(e))))
    file.copy(tmp, cache_file, overwrite = TRUE)
    if (verbose)
      cli::cli_alert_success("Cached at {.path {cache_file}}")
  }

  # Validate shape.
  if (!is.list(obj) || !all(c("Xr", "Yr") %in% names(obj))) {
    stop("OSSL subset at ", cache_file, " is not a list(Xr, Yr); ",
         "the format may have changed at the source.")
  }
  Xr <- obj$Xr
  Yr <- as.data.frame(obj$Yr)

  # Align Yr to the requested properties (drop unused property columns
  # -- keeps the artefact small and downstream code predictable). We
  # ALSO retain any geographic / metadata columns that downstream
  # workflows (spatial filter, WoSIS spatial-join label inheritance)
  # depend on, even when the user did not list them in `properties`.
  geo_cols <- intersect(c("lat", "lon", "country", "continent",
                            "wrb_rsg", "sibcs_ordem", "usda_order",
                            "profile_code", "site_id", "dataset",
                            "top_cm", "bottom_cm"),
                          names(Yr))
  keep_props <- intersect(properties, names(Yr))
  if (length(keep_props) == 0L && length(geo_cols) == 0L) {
    stop("None of the requested properties or geographic columns ",
         "are present in the OSSL subset.\n",
         "  Requested: ", paste(properties, collapse = ", "), "\n",
         "  Available: ", paste(names(Yr), collapse = ", "))
  }
  Yr <- Yr[, unique(c(keep_props, geo_cols)), drop = FALSE]

  # Interpolate Xr to the requested wavelengths if needed.
  src_wl <- suppressWarnings(as.integer(colnames(Xr)))
  if (any(is.na(src_wl))) src_wl <- seq_len(ncol(Xr))
  if (!identical(as.integer(src_wl), as.integer(wavelengths))) {
    Xr <- .interpolate_spectra(Xr, src_wl, wavelengths)
  }

  metadata <- list(
    region       = region,
    n_profiles   = nrow(Xr),
    properties   = keep_props,
    snapshot     = Sys.Date(),
    source_url   = url,
    ossl_version = if (is.null(endpoint)) "1.2" else NA_character_,
    # v0.9.499 (Hugo, 2026-12-09, item 9): the source named in the provenance
    # note of every value predicted with this library (with its region).
    source       = if (is.null(endpoint)) "OSSL v1.2" else "OSSL",
    open_licence_only = isTRUE(open_licence_only),
    cache_file   = cache_file
  )
  if (verbose) {
    cli::cli_alert_success(
      "OSSL subset ready: {.field region}={region}, {.field n}={nrow(Xr)} profiles, {.field properties}={length(keep_props)}"
    )
  }
  list(Xr = Xr, Yr = Yr, metadata = metadata)
}


#' Clear the soilKey OSSL cache
#'
#' Removes the per-region cache files written by
#' \code{\link{download_ossl_subset}}. Useful when a stale cache is
#' suspected or when disk space is tight.
#'
#' @param region Optional character vector of regions to clear; the
#'        default \code{NULL} clears every cached file under
#'        `tools::R_user_dir("soilKey", "cache")`.
#' @param cache_dir Cache directory (defaults to the soilKey
#'        user-cache dir).
#' @param verbose If \code{TRUE}, prints which files were removed.
#' @return Invisibly, the character vector of files that were
#'         removed.
#' @export
clear_ossl_cache <- function(region    = NULL,
                              cache_dir = NULL,
                              verbose   = TRUE) {
  if (is.null(cache_dir)) {
    cache_dir <- tools::R_user_dir("soilKey", "cache")
  }
  if (!dir.exists(cache_dir)) {
    if (verbose)
      cli::cli_alert_info("Nothing to clear: {.path {cache_dir}} does not exist.")
    return(invisible(character(0)))
  }
  pattern <- if (is.null(region))
                "^ossl_.*\\.rds$"
              else
                sprintf("^ossl_(%s)(_all)?\\.rds$", paste(region, collapse = "|"))
  files <- list.files(cache_dir, pattern = pattern, full.names = TRUE)
  if (length(files) == 0L) {
    if (verbose)
      cli::cli_alert_info("No matching cache files in {.path {cache_dir}}.")
    return(invisible(character(0)))
  }
  removed <- file.remove(files)
  if (verbose) {
    cli::cli_alert_success(
      "Removed {.val {sum(removed)}} cache file(s) from {.path {cache_dir}}"
    )
  }
  invisible(files[removed])
}


# ---------------------------------------------------------------------------
# v0.9.475: building a subset from the OSSL v1.2 files
# ---------------------------------------------------------------------------

# Linear interpolation of every row of a spectral matrix onto a new grid,
# by column weights (one pass for the whole matrix, not one per row); ends
# beyond the source grid take the nearest value, as approx(rule = 2) does.
.interpolate_spectra <- function(X, src_wl, wavelengths) {
  src_wl <- as.numeric(src_wl); wavelengths <- as.numeric(wavelengths)
  o <- order(src_wl); src_wl <- src_wl[o]; X <- X[, o, drop = FALSE]
  xo <- pmin(pmax(wavelengths, src_wl[1L]), src_wl[length(src_wl)])
  i0 <- findInterval(xo, src_wl, rightmost.closed = TRUE)
  i0 <- pmin(pmax(i0, 1L), max(1L, length(src_wl) - 1L))
  i1 <- pmin(i0 + 1L, length(src_wl))
  w  <- ifelse(i1 == i0, 0, (xo - src_wl[i0]) / (src_wl[i1] - src_wl[i0]))
  out <- X[, i0, drop = FALSE] * rep(1 - w, each = nrow(X)) +
         X[, i1, drop = FALSE] * rep(w, each = nrow(X))
  out <- matrix(as.numeric(out), nrow = nrow(X))
  colnames(out) <- as.character(wavelengths)
  rownames(out) <- rownames(X)
  out
}

# The continent of a site, from approximate boxes (enough to split a
# spectral library by region; not a map). NA without coordinates.
.ossl_continent <- function(lat, lon) {
  out <- rep(NA_character_, length(lat))
  ok <- is.finite(lat) & is.finite(lon)
  sa <- ok & lat >= -56 & lat <= 13 & lon >= -82 & lon <= -34
  na <- ok & !sa & lat >= 7 & lon >= -170 & lon <= -50
  eu <- ok & lat >= 35 & lat <= 72 & lon >= -25 & lon <= 45
  af <- ok & !eu & lat >= -35 & lat <= 37 & lon >= -18 & lon <= 52
  oc <- ok & ((lat >= -50 & lat <= 0 & lon >= 110) | (lat >= -50 & lat <= 30 & lon <= -130))
  as <- ok & !eu & !af & !oc & lat >= -11 & lon >= 25
  out[as] <- "asia"; out[af] <- "africa"; out[eu] <- "europe"
  out[oc] <- "oceania"; out[na] <- "north_america"; out[sa] <- "south_america"
  out
}

# Decompress a .gz file to a plain file in chunks (portable; data.table's
# fread needs R.utils to read .gz directly).
.ossl_gunzip <- function(src, dest) {
  inn <- gzfile(src, "rb"); on.exit(close(inn), add = TRUE)
  out <- file(dest, "wb"); on.exit(close(out), add = TRUE)
  repeat {
    b <- readBin(inn, "raw", n = 16L * 1024L * 1024L)
    if (length(b) == 0L) break
    writeBin(b, out)
  }
  invisible(dest)
}

.ossl_fetch_v12 <- function(name, base_url, dir, force, verbose) {
  dest <- file.path(dir, name)
  if (!force && file.exists(dest) && isTRUE(file.info(dest)$size > 0))
    return(dest)
  url <- paste0(sub("/?$", "/", base_url), name)
  if (verbose) cli::cli_alert_info("Downloading {.url {url}}")
  tmp <- paste0(dest, ".part")
  status <- tryCatch(
    suppressWarnings(utils::download.file(url, tmp, mode = "wb", quiet = !verbose)),
    error = function(e) {
      unlink(tmp)
      stop(sprintf(paste0(
        "Could not obtain the OSSL file %s\n  %s\n",
        "  Options: options(soilKey.ossl_base_url = '<mirror of the OSSL v1.2 files>'); ",
        "build a library from your own data with read_spectral_library(); ",
        "for testing, use the bundled synthetic data(ossl_demo_sa)."),
        url, conditionMessage(e)), call. = FALSE)
    })
  if (!identical(as.integer(status), 0L) || !isTRUE(file.info(tmp)$size > 0)) {
    unlink(tmp)
    stop(sprintf("Could not obtain the OSSL file %s (download status %s).",
                 url, status), call. = FALSE)
  }
  file.rename(tmp, dest)
  dest
}

.ossl_read_gz <- function(path, select = NULL) {
  plain <- tempfile(fileext = ".csv")
  on.exit(unlink(plain), add = TRUE)
  .ossl_gunzip(path, plain)
  as.data.frame(data.table::fread(plain, select = select, showProgress = FALSE))
}

.ossl_build_v12 <- function(region, base_url, cache_dir, open_licence_only,
                            force = FALSE, verbose = TRUE) {
  dir <- file.path(cache_dir, "ossl_v1.2")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f_site <- .ossl_fetch_v12("ossl_soilsite_L0_v1.2.csv.gz", base_url, dir, force, verbose)
  f_lab  <- .ossl_fetch_v12("ossl_soillab_L1_v1.2.csv.gz",  base_url, dir, force, verbose)
  f_vis  <- .ossl_fetch_v12("ossl_visnir_L0_v1.2.csv.gz",   base_url, dir, force, verbose)
  if (verbose) cli::cli_alert_info("Building the OSSL v1.2 Vis-NIR subset for {region}")

  key <- c("dataset.code_ascii_txt", "id.layer_uuid_txt")
  site <- .ossl_read_gz(f_site, select = c(key,
    "longitude.point_wgs84_dd", "latitude.point_wgs84_dd",
    "layer.upper.depth_usda_cm", "layer.lower.depth_usda_cm",
    "id.dataset.site_ascii_txt", "dataset.license.title_ascii_txt"))
  labmap <- c(clay_pct = "clay.tot_usda.a334_w.pct", sand_pct = "sand.tot_usda.c60_w.pct",
              silt_pct = "silt.tot_usda.c62_w.pct", cec_cmol = "cec_usda.a723_cmolc.kg",
              ph_h2o = "ph.h2o_usda.a268_index", oc_pct = "oc_usda.c729_w.pct",
              fe_dcb_pct = "fe.dith_usda.a66_w.pct", caco3_pct = "caco3_usda.a54_w.pct")
  bases <- c("ca.ext_usda.a722_cmolc.kg", "mg.ext_usda.a724_cmolc.kg",
             "k.ext_usda.a725_cmolc.kg", "na.ext_usda.a726_cmolc.kg")
  lab <- .ossl_read_gz(f_lab)
  lab <- lab[, intersect(c(key, labmap, bases), names(lab)), drop = FALSE]
  vis <- .ossl_read_gz(f_vis)
  wl_cols <- grep("^scan_visnir\\.[0-9]+_ref$", names(vis), value = TRUE)
  if (!length(wl_cols))
    stop("The OSSL Vis-NIR file has no scan_visnir.<nm>_ref columns; ",
         "its format may have changed at the source.", call. = FALSE)
  X <- as.matrix(vis[, wl_cols, drop = FALSE])
  has_scan <- rowSums(is.finite(X)) > 0L
  ids <- vis[has_scan, key, drop = FALSE]
  X <- X[has_scan, , drop = FALSE]
  rm(vis)

  ids$.row <- seq_len(nrow(ids))
  d <- merge(ids, site[!duplicated(site[key]), , drop = FALSE],
             by = key, all.x = TRUE, sort = FALSE)
  d <- merge(d, lab[!duplicated(lab[key]), , drop = FALSE],
             by = key, all.x = TRUE, sort = FALSE)
  d <- d[order(d$.row), , drop = FALSE]
  lic <- d[["dataset.license.title_ascii_txt"]]
  keep <- if (isTRUE(open_licence_only)) !is.na(lic) & grepl("^CC", lic) else rep(TRUE, nrow(d))
  cont <- .ossl_continent(d[["latitude.point_wgs84_dd"]], d[["longitude.point_wgs84_dd"]])
  if (region != "global") keep <- keep & cont %in% region
  d <- d[keep, , drop = FALSE]; X <- X[keep, , drop = FALSE]

  Yr <- data.frame(row.names = NULL, check.names = FALSE,
                   lapply(labmap, function(col)
                     if (col %in% names(d)) as.numeric(d[[col]]) else rep(NA_real_, nrow(d))))
  if (all(bases %in% names(d))) {
    sb <- Reduce(`+`, lapply(bases, function(col) as.numeric(d[[col]])))
    bs <- 100 * sb / Yr$cec_cmol
    bs[!is.finite(bs) | bs < 0] <- NA_real_
    Yr$bs_pct <- pmin(bs, 100)
  } else Yr$bs_pct <- NA_real_
  Yr$lat <- as.numeric(d[["latitude.point_wgs84_dd"]])
  Yr$lon <- as.numeric(d[["longitude.point_wgs84_dd"]])
  Yr$continent <- cont[keep]
  Yr$dataset <- d[["dataset.code_ascii_txt"]]
  Yr$site_id <- as.character(d[["id.dataset.site_ascii_txt"]])
  Yr$top_cm <- as.numeric(d[["layer.upper.depth_usda_cm"]])
  Yr$bottom_cm <- as.numeric(d[["layer.lower.depth_usda_cm"]])
  colnames(X) <- sub("^scan_visnir\\.([0-9]+)_ref$", "\\1", wl_cols)
  rownames(X) <- d[["id.layer_uuid_txt"]]
  if (nrow(X) == 0L)
    stop(sprintf("The OSSL v1.2 Vis-NIR library has no rows for region '%s'%s.",
                 region, if (isTRUE(open_licence_only)) " under an open licence" else ""),
         call. = FALSE)
  list(Xr = X, Yr = Yr)
}
