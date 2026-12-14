# =============================================================================
# v0.9.62 -- harmonize_to_gsm(): mass-preserving spline harmonisation of
# horizon-level pedon data to GlobalSoilMap (GSM) depth intervals.
#
# Why we need this
# ----------------
# soilKey ingests four datasets (BDsolos, FEBR, KSSL+NASIS, LUCAS) whose
# horizon depths are *irregular* and *dataset-specific*. To pool them
# into a single benchmark (Order accuracy aggregated across all systems),
# every pedon needs to express its chemistry / texture / Munsell on a
# *common* set of depth intervals. The GlobalSoilMap (Arrouays et al.
# 2014) standard is 0-5 / 5-15 / 15-30 / 30-60 / 60-100 / 100-200 cm.
#
# Implementation
# --------------
# Wraps mpspline2::mpspline_tidy() (Bishop et al. 1999 mass-preserving
# spline). For each numeric horizon attribute requested, we splice the
# pedon's irregular intervals onto GSM, preserving the mass under the
# original depth-distribution curve. Categorical attributes
# (designation, Munsell hue) are propagated by depth-overlap mode
# (most-frequent class within each target interval).
# v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 4): a text column gives a
# slice a class only when horizons with a value cover more than half of it.
#
# Input / output
# --------------
# Takes a list of soilKey PedonRecord objects. Returns a NEW list of
# PedonRecord objects whose horizons table has been re-cut on GSM
# intervals; site fields are passed through unchanged.
# =============================================================================


#' Default GlobalSoilMap depth intervals (cm)
#'
#' GSM standard per Arrouays et al. (2014) "GlobalSoilMap: Toward a
#' fine-resolution global grid of soil properties". Boundaries:
#' 0-5, 5-15, 15-30, 30-60, 60-100, 100-200 cm.
#'
#' @export
GSM_DEPTHS <- c(0, 5, 15, 30, 60, 100, 200)


#' Harmonise pedons to GlobalSoilMap depth intervals
#'
#' Runs \code{mpspline2::mpspline_tidy()} on each requested numeric
#' horizon attribute, producing a new PedonRecord per input pedon
#' whose horizons table covers the canonical GSM intervals
#' (\code{\link{GSM_DEPTHS}}). Categorical attributes (designation,
#' Munsell hue) are propagated by mode-over-depth-overlap.
#'
#' @section Why mass-preserving:
#'
#' The Bishop et al. (1999) spline conserves the integral of the
#' attribute over depth: if the original pedon has 30 g/kg OC over
#' 0-15 cm, the harmonised pedon will report 30 g/kg integrated
#' over 0-15 cm (split between 0-5 and 5-15 in proportion to the
#' spline-implied gradient). This is a critical property for
#' benchmark integrity: simple linear interpolation does not
#' preserve mass and biases means upward / downward systematically.
#'
#' @section Categorical handling:
#'
#' \code{designation} and \code{munsell_hue_moist} (and other
#' character columns in the horizon schema) cannot be splined.
#' Instead, for each target GSM interval, we pick the modal value
#' weighted by the depth-overlap fraction with the input horizons.
#' Ties broken by uppermost-input-horizon precedence. Since v0.9.515 a
#' slice gets a class only when the horizons that record a value cover more
#' than half of it; otherwise the slice is \code{NA} (absent for a field
#' observation such as clay films, undecided for a colour or a structure).
#' Among the parts that record a value, the class is the thickness-weighted
#' mode above. "The slice" here is the part of it the profile reaches: the
#' depth of a slice below the deepest horizon (or above the uppermost one) is
#' not counted, as for the numeric attributes, while a gap between horizons
#' counts as depth without a value. So the 100-200 cm slice of a profile
#' whose Bt2 enters it by 5 cm with common clay films and whose C, with no
#' clay films recorded, fills the next 45 cm has no clay films (5 of 50 cm),
#' and a 0-100 cm slice split between two recorded values over 30 cm each
#' and 40 cm with nothing recorded takes the value of the upper one (60 of
#' 100 cm recorded, a tie between the two).
#'
#' @param pedons A list of \code{\link{PedonRecord}} objects.
#' @param attributes Character vector of numeric horizon column names
#'        to harmonise. Default covers the chemistry / texture /
#'        Munsell numeric columns the soilKey diagnostics use.
#' @param depths Numeric vector of GSM depth boundaries (n+1 values
#'        for n intervals). Default \code{\link{GSM_DEPTHS}}.
#' @param lam Smoothing parameter for the spline (default 0.1, per
#'        Bishop et al. 1999 recommendation).
#' @param verbose If \code{TRUE} (default), emits cli progress.
#' @return A list of new \code{\link{PedonRecord}} objects with
#'   harmonised horizons.
#' @references
#' Bishop, T.F.A., McBratney, A.B., Laslett, G.M. (1999). "Modelling
#' soil attribute depth functions with equal-area quadratic smoothing
#' splines." \emph{Geoderma} 91: 27-45.
#'
#' Arrouays, D. et al. (2014). "GlobalSoilMap: Toward a fine-resolution
#' global grid of soil properties." \emph{Advances in Agronomy} 125:
#' 93-134.
#' @seealso \code{mpspline2::mpspline_tidy}, \code{\link{GSM_DEPTHS}}.
#' @export
harmonize_to_gsm <- function(pedons,
                                attributes = c("clay_pct", "silt_pct",
                                                "sand_pct",
                                                "ph_h2o", "oc_pct",
                                                "cec_cmol",
                                                "bs_pct",
                                                "munsell_value_moist",
                                                "munsell_chroma_moist",
                                                "redoximorphic_features_pct"),
                                depths = GSM_DEPTHS,
                                lam = 0.1,
                                verbose = TRUE) {
  if (!requireNamespace("mpspline2", quietly = TRUE)) {
    stop("harmonize_to_gsm(): the 'mpspline2' package is required. ",
         "install.packages('mpspline2').", call. = FALSE)
  }
  if (!is.list(pedons) || length(pedons) == 0L) {
    stop("harmonize_to_gsm(): `pedons` must be a non-empty list.",
         call. = FALSE)
  }
  if (length(depths) < 2L)
    stop("harmonize_to_gsm(): `depths` must have at least 2 boundaries.",
         call. = FALSE)

  out <- vector("list", length(pedons))
  n_failed <- 0L
  for (k in seq_along(pedons)) {
    p <- pedons[[k]]
    hz <- p$horizons
    if (is.null(hz) || nrow(hz) == 0L) {
      n_failed <- n_failed + 1L; next
    }
    # Drop horizons with NA depths (mpspline2 chokes on those).
    keep <- !is.na(hz$top_cm) & !is.na(hz$bottom_cm) &
              hz$bottom_cm > hz$top_cm
    hz <- hz[keep, , drop = FALSE]
    if (nrow(hz) < 2L) {
      # Single horizon: spline degenerates. Replicate the value
      # across all GSM intervals that overlap.
      out[[k]] <- .harmonize_single_horizon(p, hz, depths)
      next
    }
    # Numeric attributes via mpspline_tidy
    new_hz <- .harmonize_numeric_attrs(hz, attributes, depths, lam)
    # Categorical attrs by depth-overlap mode
    char_cols <- setdiff(colnames(hz), c(attributes, "top_cm", "bottom_cm"))
    char_cols <- char_cols[vapply(char_cols, function(c)
                                       is.character(hz[[c]]),
                                     logical(1L))]
    for (col in char_cols) {
      new_hz[[col]] <- .modal_by_overlap(hz[[col]], hz$top_cm,
                                            hz$bottom_cm, depths)
    }
    new_pedon <- p$clone()
    new_pedon$horizons <- ensure_horizon_schema(
      data.table::as.data.table(new_hz))
    new_pedon$provenance <- .harmonize_provenance(new_pedon$horizons)
    out[[k]] <- new_pedon
    if (isTRUE(verbose) && (k %% 100L) == 0L)
      cli::cli_alert_info(sprintf("harmonize_to_gsm: %d / %d done",
                                     k, length(pedons)))
  }
  if (isTRUE(verbose))
    cli::cli_alert_success(sprintf(
      "harmonize_to_gsm: %d / %d harmonised, %d failed",
      length(pedons) - n_failed, length(pedons), n_failed))
  out
}


# --- internal helpers -------------------------------------------------

#' Single-horizon fallback: replicate values across overlapping GSM intervals
#' @noRd
.harmonize_single_horizon <- function(p, hz, depths) {
  if (nrow(hz) == 0L) return(NULL)
  intervals <- data.frame(top_cm    = depths[-length(depths)],
                            bottom_cm = depths[-1L])
  # Keep only intervals overlapping the single horizon
  ov <- intervals$top_cm < hz$bottom_cm[1L] &
          intervals$bottom_cm > hz$top_cm[1L]
  intervals <- intervals[ov, , drop = FALSE]
  if (nrow(intervals) == 0L) return(NULL)
  new_hz <- intervals
  for (col in setdiff(colnames(hz), c("top_cm", "bottom_cm"))) {
    new_hz[[col]] <- rep(hz[[col]][1L], nrow(intervals))
  }
  new_pedon <- p$clone()
  new_pedon$horizons <- ensure_horizon_schema(
    data.table::as.data.table(new_hz))
  new_pedon$provenance <- .harmonize_provenance(new_pedon$horizons)
  new_pedon
}


#' Numeric attributes via mass-preserving spline
#' @noRd
.harmonize_numeric_attrs <- function(hz, attributes, depths, lam) {
  intervals <- data.frame(top_cm    = depths[-length(depths)],
                            bottom_cm = depths[-1L])
  new_hz <- intervals
  SID <- 1L  # single-pedon-at-a-time
  for (attr in attributes) {
    val <- hz[[attr]]
    if (is.null(val) || all(is.na(val))) {
      new_hz[[attr]] <- rep(NA_real_, nrow(intervals))
      next
    }
    df <- data.frame(SID = rep(SID, nrow(hz)),
                      UD = hz$top_cm,
                      LD = hz$bottom_cm,
                      v  = as.numeric(val),
                      stringsAsFactors = FALSE)
    keep <- !is.na(df$v) & !is.na(df$UD) & !is.na(df$LD) &
              df$LD > df$UD
    df <- df[keep, , drop = FALSE]
    if (nrow(df) < 2L) {
      # Cannot splice; replicate or NA.
      new_hz[[attr]] <- rep(if (nrow(df) == 1L) df$v else NA_real_,
                              nrow(intervals))
      next
    }
    names(df)[4L] <- attr
    out <- tryCatch(
      mpspline2::mpspline_tidy(obj = df, var_name = attr,
                                  d = depths, lam = lam),
      error   = function(e) NULL,
      warning = function(w) suppressWarnings(
        mpspline2::mpspline_tidy(obj = df, var_name = attr,
                                    d = depths, lam = lam))
    )
    if (is.null(out) || is.null(out$est_dcm)) {
      new_hz[[attr]] <- rep(NA_real_, nrow(intervals))
      next
    }
    new_hz[[attr]] <- out$est_dcm$SPLINED_VALUE[seq_len(nrow(intervals))]
  }
  new_hz
}


#' Modal categorical value by depth-overlap fraction
#'
#' v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 4): a slice gets a class
#' only when the horizons that record a value cover more than half of the part
#' of the slice the profile reaches; otherwise \code{NA}. Among the recorded
#' parts the class is the thickness-weighted mode. The depth below the deepest
#' horizon (and above the uppermost) is ignored, as for the numeric columns;
#' a gap between horizons counts as depth without a value. A tie between two
#' values goes to the one of the uppermost horizon (item 3).
#' @noRd
.modal_by_overlap <- function(values, top, bottom, depths) {
  intervals_top    <- depths[-length(depths)]
  intervals_bottom <- depths[-1L]
  out <- character(length(intervals_top))
  for (j in seq_along(intervals_top)) {
    it <- intervals_top[j]; ib <- intervals_bottom[j]
    overlap <- pmax(0, pmin(bottom, ib) - pmax(top, it))
    overlap[is.na(overlap)] <- 0
    keep <- overlap > 0 & !is.na(values) & nzchar(values)
    if (!any(keep)) { out[j] <- NA_character_; next }
    vals <- values[keep]; w <- overlap[keep]
    tab <- tapply(w, vals, sum, na.rm = TRUE)
    # v0.9.499 (Hugo, 2026-12-09, item 13): the horizons of the slice with
    # nothing recorded count as one more value, "not recorded" (option G-a of
    # the decision sheet). A field observation not recorded (clay films,
    # mottles) is absent there and a colour or structure undecided, so a value
    # recorded on a small part of the slice no longer covers all of it: the
    # 100-200 cm slice of a profile whose Bt2 enters it by 5 cm and whose C,
    # with no clay films recorded, by 45 cm has no clay films. Depth below the
    # deepest horizon is not counted, as for the numeric columns.
    # v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 4): the v0.9.499 rule
    # above (the leading value against "not recorded") is replaced by one on
    # coverage: the horizons with a value must cover more than half of the
    # slice, the slice being the part of it between the top of the uppermost
    # horizon and the bottom of the deepest (depth outside the profile is not
    # counted, as for the numeric columns; a gap between horizons counts as
    # depth without a value). Otherwise NA. Among the recorded parts the
    # class is still the thickness-weighted mode, ties to the uppermost.
    ok_depth <- !is.na(top) & !is.na(bottom)
    span <- min(ib, max(bottom[ok_depth])) - max(it, min(top[ok_depth]))
    if (!(sum(tab) > span / 2 + 1e-9)) { out[j] <- NA_character_; next }
    lead <- max(tab)
    # v0.9.499 (Hugo, 2026-12-09, item 3): a tie goes to the value of the
    # uppermost horizon, as the documentation says; which.max() over the
    # table gave it to the alphabetically first value.
    tied <- names(tab)[abs(tab - lead) <= 1e-9]
    if (length(tied) > 1L) {
      first_top <- vapply(tied, function(v) min(top[keep][vals == v]), 0)
      out[j] <- tied[which.min(first_top)]
    } else out[j] <- tied
  }
  out
}


# The provenance of a harmonised pedon (v0.9.474): every value of a slice is
# computed from the recorded horizons (a spline, or the value covering most of
# the slice), so it is inferred, not measured, and the evidence grade of a name
# that uses it is C at most. Depths and designations frame the record.
.harmonize_provenance <- function(horizons) {
  cols <- setdiff(names(horizons), .HORIZON_FRAME_COLS)
  rows <- lapply(cols, function(a) {
    i <- which(!is.na(horizons[[a]]))
    if (!length(i)) return(NULL)
    data.table::data.table(horizon_idx = i, attribute = a, source = "inferred_prior",
                           confidence = 0.5, notes = "harmonised to fixed depths")
  })
  out <- data.table::rbindlist(Filter(Negate(is.null), rows))
  if (nrow(out)) out else make_empty_provenance()
}
