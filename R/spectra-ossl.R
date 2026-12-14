# ================================================================
# Module 4 -- OSSL spectra -> PedonRecord gap-filler
#
# Public entry point: fill_from_spectra().
#
# Pipeline:
#   1. Pull pedon$spectra$vnir (rows = horizons, cols = wavelengths).
#   2. Pre-process via preprocess_spectra().
#   3. Dispatch to one of three predictive backends.
#   4. For each (horizon_idx, property) prediction call
#      pedon$add_measurement(..., source = "predicted_spectra"),
#      letting the PedonRecord's authority logic decide whether the
#      predicted value should overwrite an existing cell.
# ================================================================


#' Map a 95\% prediction interval to a [0, 1] confidence score
#'
#' Tightens confidence as the prediction interval narrows relative to
#' the predicted value: \code{confidence = 1 - (PI95_width / |value|) / 4},
#' floored at 0 and capped at 1. When \code{value} is near zero we
#' fall back to an absolute-width heuristic so we never blow up.
#'
#' Properties of the mapping:
#' \itemize{
#'   \item Zero-width interval -> confidence = 1.
#'   \item Interval whose width equals \code{|value| * 4} -> confidence = 0.
#'   \item NA value or NA bounds -> confidence = 0.5 (neutral).
#' }
#'
#' The confidence is relative to the value. The pretrained PLS models of
#' \code{\link{train_pls_from_ossl}} give an interval of the same width to
#' every horizon (see \code{\link{predict.soilKey_pls_model}}), so for one
#' model a low predicted value gets a lower confidence than a high one with
#' the same error; models trained with \code{validation = "none"} give no
#' interval, and their values a confidence of 0.5.
#'
#' @param pi95_low Lower 2.5\% quantile of the prediction.
#' @param pi95_high Upper 97.5\% quantile of the prediction.
#' @param value Optional point prediction. When supplied, normalisation
#'        is by \code{|value|}; otherwise by \code{|midpoint|}.
#' @return Numeric in \code{[0, 1]}.
#'
#' @export
pi_to_confidence <- function(pi95_low, pi95_high, value = NULL) {
  if (length(pi95_low) != length(pi95_high)) {
    rlang::abort("pi_to_confidence(): pi95_low and pi95_high must be same length")
  }
  width <- pi95_high - pi95_low
  if (is.null(value)) {
    value <- (pi95_low + pi95_high) / 2
  }
  abs_v <- abs(value)
  out <- numeric(length(width))
  for (i in seq_along(width)) {
    w <- width[i]
    av <- abs_v[i]
    if (is.na(w) || is.na(av)) {
      out[i] <- 0.5
    } else if (av < .Machine$double.eps) {
      # Anchor on absolute width when the value is essentially zero.
      out[i] <- pmax(0, pmin(1, 1 - w / 4))
    } else {
      out[i] <- pmax(0, pmin(1, 1 - (w / av) / 4))
    }
  }
  out
}


# v0.9.499 (Hugo, 2026-12-09, item 9): the provenance note names the library
# or models that produced the number. Up to 0.9.498 every real prediction was
# written "OSSL/<method>/<region>", whatever the library (a user's own, read
# with read_spectral_library()) and with the `region` argument of
# fill_from_spectra(), which the real backends never use. The label now comes
# from the library's metadata: its `source` (download_ossl_subset() writes
# "OSSL v1.2", read_spectral_library() its `source_label`), else its OSSL
# version (subsets cached before 0.9.499), else "user library"; the region is
# added only when the library records one.
.spectral_source_label <- function(meta) {
  one <- function(v) is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)
  if (!is.list(meta)) return("user library")
  src <- meta[["source"]]
  ver <- meta[["ossl_version"]]
  lab <- if (one(src) && !identical(src, "read_spectral_library")) src
         else if (length(ver) == 1L && !is.na(ver) && nzchar(as.character(ver)))
           paste0("OSSL v", ver)
         else "user library"
  reg <- meta[["region"]]
  if (one(reg)) lab <- paste(lab, reg)
  lab
}

# The label of the model that predicted `prop`: the library it was trained on
# (train_pls_from_ossl() records it from 0.9.499 on), else "user-supplied
# models" (models from elsewhere, or trained before 0.9.499).
# v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 18): every model that reaches
# the pretrained path is the user's: the package ships none, and the OSSL
# models are reached only through the user's call (ossl_models, the option
# soilKey.ossl_models or predict_from_spectra(models = )). Up to 0.9.514 the
# note named only the training library ("OSSL ICRAF-ISRIC/pretrained"), which
# read as a model the OSSL supplies. The note now says it is the user's model
# and, when the model records it, what it was trained on:
# "user model trained on OSSL ICRAF-ISRIC/pretrained", or "user model/pretrained"
# when the model records no library or only "user library". Predictions of
# the memory-based methods, made directly from the library passed in, keep
# the library's label ("OSSL v1.2 europe/mbl").
.spectral_model_label <- function(models, prop) {
  m <- models[[prop]]
  lab <- if (is.list(m)) m[["library_source"]] else NULL
  if (is.null(lab) || length(lab) != 1L || is.na(lab))
    lab <- attr(models, "library_source", exact = TRUE)
  if (is.null(lab) || length(lab) != 1L || is.na(lab) || !nzchar(lab) ||
      identical(lab, "user library"))
    "user model"
  else paste("user model trained on", lab)
}


#' Fill missing soil attributes from spectra via OSSL
#'
#' Given a \code{\link{PedonRecord}} carrying a \code{spectra$vnir}
#' matrix (rows = horizons, columns = wavelengths in nm), pre-processes
#' the spectra, predicts the requested soil properties using the chosen
#' OSSL-backed method, and writes the predictions into the pedon's
#' horizons table via \code{pedon$add_measurement(..., source =
#' "predicted_spectra")}. Each call updates the pedon's provenance log
#' so that downstream classification can derive an evidence grade.
#'
#' By default, predicted values do \strong{not} overwrite measured
#' values (the \code{add_measurement()} authority logic protects them).
#' Setting \code{overwrite = TRUE} forces overwrite of any non-measured
#' value.
#'
#' Each value written carries a provenance note
#' \code{"<source>/<method>; PI95=[low, high]"} (plus \code{"; k=<n>"} for
#' the memory-based methods). \code{<source>} names what produced the
#' number: the library passed as \code{ossl_library} (its
#' \code{metadata$source}, e.g. \code{"OSSL v1.2"} from
#' \code{\link{download_ossl_subset}} or the \code{source_label} of
#' \code{\link{read_spectral_library}}, followed by the library's region
#' when it records one), or, for \code{method = "pretrained"}, the user's
#' model: \code{"user model trained on <library>"} when the model records
#' the library it was trained on (\code{\link{train_pls_from_ossl}} does),
#' and \code{"user model"} otherwise. Every model of the pretrained path is
#' the user's (passed as \code{ossl_models}); soilKey ships none. Without a
#' library or models the note reads \code{"SYNTHETIC/<method>/<region>"}.
#'
#' The 95\% interval is the backend's. For the pretrained PLS models of
#' \code{\link{train_pls_from_ossl}} it is not specific to each sample: it
#' is a normal interval of fixed width, the prediction plus or minus 1.96
#' times the cross-validated RMSE (RMSE_CV) of the model, the same width for
#' every horizon and every spectrum, narrowed only where it is clipped to
#' the physical limits of the property (see
#' \code{\link{predict.soilKey_pls_model}}). The memory-based backends
#' (\code{"mbl"}, \code{"plsr_local"}) build theirs from the standard
#' deviation \code{resemble::mbl()} gives for each sample.
#' \code{\link{pi_to_confidence}} turns the interval into the confidence
#' stored beside the value.
#'
#' @param pedon A \code{\link{PedonRecord}} with a
#'        \code{spectra$vnir} matrix.
#' @param library Currently only \code{"ossl"} is supported.
#' @param region One of \code{"global"}, \code{"south_america"},
#'        \code{"north_america"}, \code{"europe"}, \code{"africa"}.
#'        Used only by the synthetic placeholder (and written in its
#'        note); the real backends use the library or models they are
#'        given, whose own region, if any, is the one written in the
#'        note.
#' @param properties Character vector of OSSL-supported property names
#'        to predict. Default covers the most-requested
#'        WRB/SiBCS-relevant attributes.
#' @param method One of \code{"mbl"}, \code{"plsr_local"},
#'        \code{"pretrained"}.
#' @param preprocess Pre-processing pipeline; passed to
#'        \code{\link{preprocess_spectra}}.
#' @param k_neighbors Number of neighbours for memory-based methods.
#' @param overwrite If \code{FALSE} (default), only fill cells whose
#'        existing provenance is weaker than \code{predicted_spectra}.
#' @param ossl_library Optional OSSL library object (see
#'        \code{\link{predict_ossl_mbl}}). Defaults to
#'        \code{getOption("soilKey.ossl_library")}, so a library set once
#'        reaches every call, including gap-fill from
#'        \code{\link{classify_all}(gapfill = list(method = "spectra"))}.
#'        Without one the predictions are synthetic placeholders.
#' @param ossl_models Optional named list of pretrained models (see
#'        \code{\link{predict_ossl_pretrained}}). Defaults to
#'        \code{getOption("soilKey.ossl_models")}.
#' @param verbose If \code{TRUE}, prints a cli summary.
#' @return The mutated pedon, invisibly. Provenance entries with
#'         \code{source = "predicted_spectra"} are added per
#'         (horizon, property).
#'
#' @seealso \code{\link{preprocess_spectra}}, \code{\link{predict_ossl_mbl}},
#'          \code{\link{predict_ossl_plsr_local}},
#'          \code{\link{predict_ossl_pretrained}},
#'          \code{\link{pi_to_confidence}}.
#'
#' @export
fill_from_spectra <- function(pedon,
                                library     = "ossl",
                                region      = c("global", "south_america",
                                                "north_america", "europe", "africa"),
                                properties  = c("clay_pct", "sand_pct", "silt_pct",
                                                "cec_cmol", "bs_pct", "ph_h2o",
                                                "oc_pct", "fe_dcb_pct", "caco3_pct"),
                                method      = c("mbl", "plsr_local", "pretrained"),
                                preprocess  = "snv+sg1",
                                k_neighbors = 100L,
                                overwrite   = FALSE,
                                ossl_library = getOption("soilKey.ossl_library"),
                                ossl_models  = getOption("soilKey.ossl_models"),
                                verbose     = TRUE) {
  if (!inherits(pedon, "PedonRecord")) {
    rlang::abort("fill_from_spectra(): 'pedon' must be a PedonRecord")
  }
  region <- match.arg(region)
  method <- match.arg(method)
  if (library != "ossl") {
    rlang::abort(sprintf(
      "fill_from_spectra(): library = '%s' not supported; only 'ossl' (v0.4)",
      library
    ))
  }

  if (is.null(pedon$spectra) || is.null(pedon$spectra$vnir)) {
    rlang::abort(
      "fill_from_spectra(): pedon$spectra$vnir is missing. Provide a numeric matrix (rows = horizons, cols = wavelengths)."
    )
  }
  X_raw <- pedon$spectra$vnir
  if (!is.matrix(X_raw)) X_raw <- as.matrix(X_raw)
  if (nrow(X_raw) != nrow(pedon$horizons)) {
    rlang::abort(sprintf(
      "fill_from_spectra(): nrow(spectra) = %d != nrow(horizons) = %d",
      nrow(X_raw), nrow(pedon$horizons)
    ))
  }

  # 1. Pre-process
  X <- preprocess_spectra(X_raw, method = preprocess)

  # 2. Predict
  preds <- switch(
    method,
    mbl        = predict_ossl_mbl(X, properties = properties,
                                    region = region, k = k_neighbors,
                                    ossl_library = ossl_library),
    plsr_local = predict_ossl_plsr_local(X, properties = properties,
                                            region = region, k = k_neighbors,
                                            ossl_library = ossl_library),
    pretrained = predict_ossl_pretrained(X, properties = properties,
                                          region = region,
                                          ossl_models = ossl_models)
  )
  backend <- attr(preds, "backend") %||% "synthetic"

  if (verbose) {
    cli::cli_alert_info(sprintf(
      "fill_from_spectra(): {.field method}={method}, {.field region}={region}, {.field backend}={backend}, predictions={nrow(preds)}"
    ))
    if (identical(backend, "synthetic")) {
      cli::cli_alert_warning(c(
        "Synthetic OSSL backend in use -- predictions are deterministic ",
        "draws within OSSL property ranges, NOT real spectral predictions."
      ))
      cli::cli_alert_info(c(
        "To enable the real path, supply either {.arg ossl_library = list(Xr, Yr)} ",
        "(MBL / PLSR-local) or {.arg ossl_models = list(prop1 = ..., ...)} ",
        "(pretrained). See {.file vignettes/05-spatial-spectra-pipeline.Rmd}."
      ))
    }
  }

  # 3. Merge into pedon (pedon$add_measurement handles overwrite policy)
  #
  # The provenance note names the backend that actually produced the number.
  # Up to v0.9.190 it read "OSSL/..." unconditionally, so a synthetic
  # placeholder was recorded in the ledger as an OSSL prediction -- the one
  # thing a provenance ledger must never do (v0.9.191).
  #
  # v0.9.499 (Hugo, 2026-12-09, item 9): a real prediction names the library
  # or the models it came from (.spectral_source_label()), not "OSSL" and the
  # `region` argument; the synthetic one keeps "SYNTHETIC/<method>/<region>",
  # the region being the one it was drawn for.
  synthetic <- identical(backend, "synthetic")
  lib_label <- if (!synthetic && method != "pretrained")
                 .spectral_source_label(if (is.list(ossl_library)) ossl_library[["metadata"]])
  n_written <- 0L
  n_skipped <- 0L
  for (i in seq_len(nrow(preds))) {
    r <- preds[i, ]
    if (!r$property %in% names(pedon$horizons)) {
      n_skipped <- n_skipped + 1L
      next
    }
    conf <- pi_to_confidence(r$pi95_low, r$pi95_high, r$value)
    tag <- if (synthetic) sprintf("SYNTHETIC/%s/%s", method, region)
           else sprintf("%s/%s",
                        if (method == "pretrained") .spectral_model_label(ossl_models, r$property)
                        else lib_label,
                        method)
    notes <- sprintf(
      "%s; PI95=[%.3g, %.3g]%s",
      tag, r$pi95_low, r$pi95_high,
      if (!is.na(r$n_neighbors)) sprintf("; k=%d", r$n_neighbors) else ""
    )
    before <- nrow(pedon$provenance)
    pedon$add_measurement(
      horizon_idx = r$horizon_idx,
      attribute   = r$property,
      value       = r$value,
      source      = "predicted_spectra",
      confidence  = conf,
      notes       = notes,
      overwrite   = overwrite
    )
    if (nrow(pedon$provenance) > before) n_written <- n_written + 1L
    else                                  n_skipped <- n_skipped + 1L
  }

  if (verbose) {
    cli::cli_alert_success(sprintf(
      "fill_from_spectra(): wrote {n_written} cell(s), skipped {n_skipped} (existing measurements / unknown columns)"
    ))
  }

  # Record which backend ran so callers that suppress `verbose` -- notably the
  # Shiny app -- can still tell the user they got placeholders, instead of
  # reporting a plain success.
  pedon$spectra$gapfill_backend <- backend

  invisible(pedon)
}


#' Canonical schema for an `ossl_library` object
#'
#' \code{\link{predict_ossl_mbl}} and
#' \code{\link{predict_ossl_plsr_local}} take an \code{ossl_library}
#' argument that must be a list with two named elements:
#'
#' \itemize{
#'   \item \code{Xr}: numeric matrix, rows = OSSL training spectra,
#'         columns = wavelengths. Must align (after preprocessing)
#'         with the column space used by the spectra you predict on.
#'   \item \code{Yr}: data.frame keyed by property name (e.g.
#'         \code{clay_pct}, \code{cec_cmol}), one row per training
#'         spectrum.
#' }
#'
#' This function returns an empty template you can populate from a
#' real OSSL extract (e.g. via the \code{ossl-import} Python package
#' or the public S3 mirror at
#' \code{https://storage.googleapis.com/soilspec4gg-public/}).
#'
#' soilKey does \strong{not} bundle OSSL data; until you populate this
#' template with real values, all `predict_ossl_*` calls fall back to
#' the deterministic synthetic predictor (which prints a warning).
#'
#' @param wavelengths Integer vector of wavelengths (default
#'        \code{350:2500} nm for Vis-NIR/SWIR).
#' @param properties Character vector of property column names to seed
#'        the empty \code{Yr} data.frame with.
#' @return A list with \code{Xr} (a 0-row matrix of the right column
#'         dimension) and \code{Yr} (an empty data.frame with the
#'         requested columns).
#' @export
ossl_library_template <- function(wavelengths = 350:2500,
                                    properties  = c("clay_pct", "sand_pct",
                                                     "silt_pct", "cec_cmol",
                                                     "bs_pct",   "ph_h2o",
                                                     "oc_pct",   "fe_dcb_pct",
                                                     "caco3_pct")) {
  Xr <- matrix(numeric(0), nrow = 0, ncol = length(wavelengths))
  colnames(Xr) <- as.character(wavelengths)
  Yr <- as.data.frame(
    setNames(replicate(length(properties),
                          numeric(0), simplify = FALSE),
              properties),
    stringsAsFactors = FALSE
  )
  list(Xr = Xr, Yr = Yr)
}


#' Build a synthetic PedonRecord with attached spectra (testing aid)
#'
#' Generates a small, deterministic \code{\link{PedonRecord}} with
#' \code{n_horizons} horizons and a Vis-NIR spectral matrix
#' (\code{350:2500} nm). Useful for exercising
#' \code{\link{fill_from_spectra}} in tests and vignettes.
#'
#' @param n_horizons Integer number of horizons (default 5).
#' @param wavelengths Integer vector of wavelengths (default
#'        \code{350:2500}).
#' @param seed Integer seed for the RNG used to generate the spectra.
#' @return A \code{\link{PedonRecord}} with a \code{$spectra$vnir}
#'         matrix attached.
#' @export
make_synthetic_pedon_with_spectra <- function(n_horizons  = 5L,
                                                wavelengths = 350:2500,
                                                seed        = 1L) {
  n_horizons  <- as.integer(n_horizons)
  wavelengths <- as.integer(wavelengths)
  set.seed(seed)

  # Generate physically plausible-ish reflectance: a smooth baseline
  # with a few absorption features that vary by horizon.
  base <- 0.25 + 0.0001 * (wavelengths - 350)
  noise <- matrix(rnorm(n_horizons * length(wavelengths), 0, 0.005),
                    nrow = n_horizons)
  feature <- outer(seq_len(n_horizons),
                     wavelengths,
                     function(i, w) 0.08 * exp(-((w - 1400 - 30 * i)^2) / 1e4))
  vnir <- sweep(noise + feature, 2, base, `+`)
  colnames(vnir) <- as.character(wavelengths)

  hz <- data.table::data.table(
    top_cm    = seq.int(0, by = 20, length.out = n_horizons),
    bottom_cm = seq.int(20, by = 20, length.out = n_horizons),
    designation = c("A", paste0("B", seq_len(n_horizons - 1L)))[seq_len(n_horizons)]
  )

  PedonRecord$new(
    site = list(
      id      = "SYNTH-01",
      lat     = -22.5,
      lon     = -43.7,
      crs     = 4326,
      country = "BR"
    ),
    horizons = hz,
    spectra  = list(vnir = vnir,
                      metadata = list(unit = "reflectance",
                                        wavelengths_nm = wavelengths))
  )
}
