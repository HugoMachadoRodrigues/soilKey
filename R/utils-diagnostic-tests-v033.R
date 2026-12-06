# ============================================================================
# v0.3.3 sub-tests: building blocks for the missing WRB 2022 Ch 3.1 / 3.2 /
# 3.3 diagnostics. Every function here follows the canonical sub-test
# contract (.subtest_result with passed / layers / missing / details).
# ============================================================================


#' Robust per-layer column accessor.
#'
#' `h[[col]][i]` returns `NULL` (length 0) when the column is absent
#' from the horizon schema entirely (e.g. older fixtures pre-dating a
#' schema extension). Downstream code then reaches `is.na(NULL)`,
#' which is `logical(0)`, and crashes inside `if (...)`. This helper
#' converts an absent column to `NA` of the requested mode so the
#' "missing" branch in every sub-test is exercised cleanly.
#'
#' Added 2026-04-30 after the canonical-fixture benchmark surfaced
#' five errors of the form "argument is of length zero" coming from
#' `test_numeric_above`, `test_pattern_match`, `test_shrink_swell_cracks`
#' on fixtures whose schema predates v0.3.3 column extensions.
#'
#' @noRd
.col_at <- function(h, column, i, default = NA) {
  v <- h[[column]]
  if (is.null(v)) return(default)
  out <- v[i]
  if (length(out) == 0L) return(default)
  out
}


# ---- generic numeric column tests -------------------------------------------

#' Test that an arbitrary numeric column exceeds a threshold per layer
#'
#' Generic helper: returns the layers where \code{h[[column]] >= threshold}.
#' Used by many of the v0.3.3 diagnostics that boil down to
#' "layer with attribute X above value V".
#'
#' @param h Horizons table.
#' @param column Name of the numeric column to test.
#' @param threshold Minimum value (inclusive).
#' @param candidate_layers Optional layer index restriction.
#' @return Sub-test result list.
#' @noRd
test_numeric_above <- function(h, column, threshold,
                                  candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- .col_at(h, column, i, default = NA_real_)
    if (is.na(val)) { missing <- c(missing, column); undecided <- c(undecided, i); next }
    details[[as.character(i)]] <- list(
      idx = i, value = val, threshold = threshold,
      passed = val >= threshold
    )
    if (val >= threshold) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test that a character column matches a regex per layer
#'
#' @param h Horizons table.
#' @param column Character column name.
#' @param pattern Regex (case-insensitive).
#' @param candidate_layers Optional restriction.
#' @return Sub-test result.
#' @noRd
test_pattern_match <- function(h, column, pattern,
                                  candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- .col_at(h, column, i, default = NA_character_)
    if (is.na(val)) { missing <- c(missing, column); next }
    matched <- grepl(pattern, val, ignore.case = TRUE, perl = TRUE)
    details[[as.character(i)]] <- list(
      idx = i, value = val, pattern = pattern, passed = matched
    )
    if (matched) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that a layer's top is at or below a target depth
#'
#' Inverse of \code{test_top_at_or_above}: returns layers whose top
#' is shallower than or equal to \code{max_top_cm}, i.e. that start within
#' the upper part of the profile.
#'
#' @noRd
test_starts_within <- function(h, max_top_cm,
                                 candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    top <- h$top_cm[i]
    if (is.na(top)) { missing <- c(missing, "top_cm"); next }
    details[[as.character(i)]] <- list(
      idx = i, top_cm = top, max_top_cm = max_top_cm,
      passed = top <= max_top_cm
    )
    if (top <= max_top_cm) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ---- cementation -----------------------------------------------------------

#' Test that a layer is at least moderately cemented
#'
#' Used by petric variants (petrocalcic / petroduric / petrogypsic /
#' petroplinthic). The WRB 2022 ladder is: weakly < moderately <
#' strongly < indurated. Default threshold is "moderately".
#'
#' @param h Horizons table.
#' @param min_class One of "weakly", "moderately", "strongly", "indurated".
#' @param candidate_layers Optional restriction.
#' @noRd
test_cemented <- function(h, min_class = "moderately",
                            candidate_layers = NULL) {
  ladder <- c("none" = 0L, "weakly" = 1L, "moderately" = 2L,
              "strongly" = 3L, "indurated" = 4L)
  if (!min_class %in% names(ladder)) {
    rlang::abort(sprintf("Unknown cementation class: %s", min_class))
  }
  threshold <- ladder[[min_class]]
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$cementation_class[i]
    if (is.na(val)) { missing <- c(missing, "cementation_class"); next }
    rank <- ladder[val] %||% 0L
    if (length(rank) != 1L || is.na(rank)) rank <- 0L
    details[[as.character(i)]] <- list(
      idx = i, class = val, rank = unname(rank),
      threshold = threshold, passed = rank >= threshold
    )
    if (rank >= threshold) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ---- albic horizon (claric eluvial) ----------------------------------------

#' Test for "claric" Munsell colour per layer (WRB 2022 Ch 3.3.4)
#'
#' Claric material is light-coloured fine earth meeting one of the WRB
#' Munsell criteria:
#' \itemize{
#'   \item dry: value \\>= 7 with chroma \\<= 3, OR value \\>= 5 with chroma
#'         \\<= 2;
#'   \item moist: value \\>= 6 with chroma \\<= 4, OR value \\>= 5 with
#'         chroma \\<= 3, OR value \\>= 4 with chroma \\<= 2, OR (hue 5YR or
#'         redder AND value \\>= 4 AND chroma \\<= 3 AND \\>= 25\% of sand /
#'         coarse silt grains uncoated).
#' }
#' v0.3.3 implementation: requires moist Munsell value/chroma to satisfy
#' the four moist alternatives (the dry alternatives are checked when dry
#' Munsell is present); the uncoated-grain check is deferred (treated as
#' satisfied when the colour passes).
#'
#' @noRd
test_claric_munsell <- function(h, candidate_layers = NULL) {
  # v0.9.220: WRB 2022 Ch 3.3.4 asks for BOTH colours, "1. ... a Munsell
  # colour, dry, with one or both of the following ... and 2. ... a Munsell
  # colour, moist, with one or more of the following". Either one used to be
  # enough. A colour that is not recorded makes the layer NA (unless the other
  # one already fails), and the moist path 2.d (hue 5YR or redder, value >= 4,
  # chroma <= 3) also needs >= 25% uncoated sand and coarse silt grains, which
  # soilKey does not record, so on its own it gives NA.
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  status <- logical(0)
  col <- function(v) h[[v]] %||% rep(NA, nrow(h))
  for (i in cl) {
    vm <- col("munsell_value_moist")[i]
    cm <- col("munsell_chroma_moist")[i]
    vd <- col("munsell_value_dry")[i]
    cd <- col("munsell_chroma_dry")[i]
    hu <- col("munsell_hue_moist")[i]
    have_moist <- !is.na(vm) && !is.na(cm)
    have_dry   <- !is.na(vd) && !is.na(cd)
    dry_ok <- if (!have_dry) NA else (vd >= 7 && cd <= 3) || (vd >= 5 && cd <= 2)
    moist_ok <- if (!have_moist) NA
      else if ((vm >= 6 && cm <= 4) || (vm >= 5 && cm <= 3) || (vm >= 4 && cm <= 2)) TRUE
      else if (!is.na(hu) && grepl("^(5YR|2\\.5YR|10R|7\\.5R|5R|2\\.5R)", hu,
                                   ignore.case = TRUE) && vm >= 4 && cm <= 3) NA
      else FALSE
    layer_pass <- .and3(dry_ok, moist_ok)
    if (is.na(layer_pass))
      missing <- c(missing,
                   if (!have_dry) c("munsell_value_dry", "munsell_chroma_dry"),
                   if (!have_moist) c("munsell_value_moist", "munsell_chroma_moist"),
                   if (have_moist && is.na(moist_ok)) "uncoated_grains")
    details[[as.character(i)]] <- list(
      idx = i, moist = c(value = vm, chroma = cm),
      dry = c(value = vd, chroma = cd),
      moist_ok = moist_ok, dry_ok = dry_ok, passed = layer_pass
    )
    status <- c(status, layer_pass)
    if (isTRUE(layer_pass)) passing <- c(passing, i)
  }
  passed <- if (length(passing) > 0L) TRUE
            else if (anyNA(status) || (!length(status) && length(cl))) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = unique(missing), details = details)
}


# ---- shrink-swell cracks ---------------------------------------------------

#' Test for shrink-swell cracks meeting the WRB 2022 Ch 3.2.12 width
#' (>= 0.5 cm when soil is dry)
#'
#' If \code{cracks_width_cm} is missing, the test falls back to
#' designation pattern matching (\code{Bss}, \code{Css}, etc.) and
#' \code{slickensides} >= "common" as proxy evidence.
#'
#' @noRd
test_shrink_swell_cracks <- function(h, min_width_cm = 0.5,
                                        min_depth_cm = 0,
                                        candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    w    <- .col_at(h, "cracks_width_cm", i, default = NA_real_)
    d    <- .col_at(h, "cracks_depth_cm", i, default = NA_real_)
    desg <- .col_at(h, "designation",     i, default = NA_character_)
    sl   <- .col_at(h, "slickensides",    i, default = NA_character_)
    if (!is.na(w)) {
      ok_width <- w >= min_width_cm
      ok_depth <- is.na(d) || d >= min_depth_cm
      layer_pass <- ok_width && ok_depth
      details[[as.character(i)]] <- list(
        idx = i, cracks_width_cm = w, cracks_depth_cm = d,
        threshold_width = min_width_cm, threshold_depth = min_depth_cm,
        path = "measured", passed = layer_pass
      )
    } else if ((!is.na(desg) && grepl("ss|Vss", desg)) ||
               (!is.na(sl) && .amount_at_least(sl, c("common", "many", "continuous")))) {
      layer_pass <- TRUE
      details[[as.character(i)]] <- list(
        idx = i, designation = desg, slickensides = sl,
        path = "designation_proxy", passed = TRUE
      )
    } else {
      missing <- c(missing, "cracks_width_cm")
      next
    }
    if (isTRUE(layer_pass)) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ---- reducing conditions ---------------------------------------------------

#' Test for WRB 2022 reducing conditions (Ch 3.2.10) per layer
#'
#' Reducing conditions show one or more of:
#' \itemize{
#'   \item rH < 20 (we don't carry rH so this is deferred);
#'   \item presence of free Fe2+ (alpha,alpha-dipyridyl test) -- detected via
#'         designation \code{r}, \code{g}, \code{Br}, etc., or via the
#'         \code{redoximorphic_features_pct} >= 5\%;
#'   \item iron sulfide (designation pattern \code{S}, \code{Aj}, \code{Ar});
#'   \item methane (not in schema, deferred).
#' }
#'
#' @noRd
test_reducing_conditions <- function(h, min_redox_pct = 5,
                                        candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    desg <- h$designation[i]
    redox <- h$redoximorphic_features_pct[i]
    sulf  <- h$sulfidic_s_pct[i]
    have_signal <- FALSE; reasons <- character(0)
    # v0.9.312: every suffix is read, not the first only (Apg, Btg, 2Bg,
    # BCg): g (gleying), r (strong reduction) or l (capillary-fringe
    # mottling, FAO 2006), not the old Brazilian "pl" (plinthite). j
    # (jarosite) is no reduction and no iron sulfide (WRB 2022 3.2.10, p. 79).
    if (!is.na(desg) && grepl("^[0-9]*[A-Z]+[a-z0-9]*?(g|r|(?<!p)l)",
                                  desg, perl = TRUE)) {
      have_signal <- TRUE; reasons <- c(reasons, "reduction_designation")
    }
    if (!is.na(redox) && redox >= min_redox_pct) {
      have_signal <- TRUE; reasons <- c(reasons, "redox_features")
    }
    if (!is.na(sulf) && sulf >= 0.01) {
      have_signal <- TRUE; reasons <- c(reasons, "sulfidic_s")
    }
    if (!have_signal && is.na(desg) &&
        is.na(redox) && is.na(sulf)) {
      missing <- c(missing, "redoximorphic_features_pct")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, reasons = reasons, passed = have_signal
    )
    if (have_signal) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ---- vitric / tephric -----------------------------------------------------

#' Test for the andic+vitric Al_ox + 1/2 Fe_ox sum
#'
#' Reuses \code{compute_alfe_ox()} (declared inline below to keep the file
#' self-contained); pass thresholds for andic (>=2.0) or vitric (>=0.4).
#'
#' @noRd
test_alfe_ox_above <- function(h, min_pct,
                                 candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    al <- h$al_ox_pct[i]
    fe <- h$fe_ox_pct[i]
    if (is.na(al) || is.na(fe)) {
      if (is.na(al)) missing <- c(missing, "al_ox_pct")
      if (is.na(fe)) missing <- c(missing, "fe_ox_pct")
      next
    }
    val <- al + 0.5 * fe
    details[[as.character(i)]] <- list(
      idx = i, al_ox_pct = al, fe_ox_pct = fe,
      alfe_ox_pct = val, threshold = min_pct,
      passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ---- desert pavement / yermic -------------------------------------------

#' Test for WRB 2022 Ch 3.2.17 yermic surface signature
#'
#' Coarse surface fragments (\code{desert_pavement_pct}) >= 20\% AND
#' (\code{varnish_pct} >= 10 OR \code{ventifact_pct} >= 10 OR
#' \code{vesicular_pores} \%in\% c("common", "many")) on the surface
#' layer (top_cm <= 5).
#' @noRd
test_yermic_surface <- function(h) {
  surface <- which(!is.na(h$top_cm) & h$top_cm <= 5)
  if (length(surface) == 0L) {
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "top_cm",
                            details = list(reason = "no surface layer")))
  }
  i <- surface[1]
  pavement  <- h$desert_pavement_pct[i]
  varnish   <- h$varnish_pct[i]
  ventifact <- h$ventifact_pct[i]
  vesicular <- h$vesicular_pores[i]
  if (is.na(pavement) && is.na(vesicular)) {
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "desert_pavement_pct",
                            details = list(idx = i)))
  }
  pav_ok <- !is.na(pavement) && pavement >= 20
  acc_ok <- (!is.na(varnish)   && varnish   >= 10) ||
            (!is.na(ventifact) && ventifact >= 10) ||
            (!is.na(vesicular) && vesicular %in% c("common", "many"))
  layer_pass <- pav_ok && acc_ok
  details <- list(
    idx = i, desert_pavement_pct = pavement,
    varnish_pct = varnish, ventifact_pct = ventifact,
    vesicular_pores = vesicular, passed = layer_pass
  )
  .subtest_result(
    passed  = layer_pass,
    layers  = if (layer_pass) i else integer(0),
    missing = character(0),
    details = list(`1` = details)
  )
}


# ---- takyric surface crust -------------------------------------------------

#' Test for WRB 2022 Ch 3.2.15 takyric surface-crust signature
#'
#' Surface mineral crust with: clay-loam-or-finer texture, platy/massive
#' structure, polygonal cracks >= 2 cm deep with spacing <= 20 cm,
#' rupture-resistance \\>= "hard" when dry, plasticity \\>= "moderately
#' plastic" when moist, EC < 4 dS/m OR >= 1 dS/m less than the layer
#' below. v0.3.3 enforces texture + structure + cracks + EC.
#'
#' @noRd
test_takyric_surface <- function(h) {
  surface <- which(!is.na(h$top_cm) & h$top_cm <= 5)
  if (length(surface) == 0L) {
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "top_cm",
                            details = list(reason = "no surface layer")))
  }
  i <- surface[1]
  clay <- h$clay_pct[i]; silt <- h$silt_pct[i]
  struct <- h$structure_grade[i] %||% NA_character_
  type   <- h$structure_type[i]  %||% NA_character_
  cracks_d <- h$cracks_depth_cm[i]
  spacing  <- h$polygonal_cracks_spacing_cm[i]
  ec <- h$ec_dS_m[i]
  if (is.na(clay)) {
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "clay_pct",
                            details = list(idx = i)))
  }
  texture_ok <- !is.na(clay) && clay >= 27 &&
                  (!is.na(silt) && (silt + clay) >= 40)
  struct_ok <- (!is.na(type) && grepl("platy|massive", type,
                                          ignore.case = TRUE))
  cracks_ok <- !is.na(cracks_d) && cracks_d >= 2 &&
                 (is.na(spacing) || spacing <= 20)
  ec_ok <- is.na(ec) || ec < 4
  layer_pass <- texture_ok && struct_ok && cracks_ok && ec_ok
  details <- list(
    idx = i, clay_pct = clay, silt_pct = silt,
    structure_type = type, cracks_depth_cm = cracks_d,
    polygonal_spacing_cm = spacing, ec_dS_m = ec,
    texture_ok = texture_ok, structure_ok = struct_ok,
    cracks_ok = cracks_ok, ec_ok = ec_ok, passed = layer_pass
  )
  .subtest_result(
    passed  = layer_pass,
    layers  = if (layer_pass) i else integer(0),
    missing = character(0),
    details = list(`1` = details)
  )
}


# ---- cambic horizon criterion 3 (evidence of soil formation) ---------------

#' Munsell hue as a continuous position on the red-to-yellow scale.
#'
#' Maps a soil Munsell hue name (e.g. "7.5YR") to a numeric position in
#' Munsell hue units, increasing toward yellow: 2.5R = 0, 5R = 2.5, ...,
#' 10R = 7.5, 2.5YR = 10, ..., 10YR = 17.5, 2.5Y = 20, ..., 10Y = 27.5.
#' Adjacent hue pages differ by 2.5 units. Returns \code{NA} for neutral
#' (N) or unparseable hues. A LOWER value is redder; a HIGHER value is
#' yellower. Used to evaluate "\eqn{\ge} 2.5 units redder/yellower" in
#' WRB 2022 cambic-horizon criterion 3.
#'
#' @param hue Character Munsell hue (single value or vector).
#' @noRd
.munsell_hue_units <- function(hue) {
  one <- function(x) {
    if (is.na(x)) return(NA_real_)
    key <- toupper(gsub("\\s", "", x))
    m <- regmatches(key, regexec("^([0-9.]+)(YR|Y|R)$", key))[[1]]
    if (length(m) != 3L) return(NA_real_)
    num <- suppressWarnings(as.numeric(m[2]))
    if (is.na(num)) return(NA_real_)
    base <- switch(m[3], "R" = 0, "YR" = 10, "Y" = 20, NA_real_)
    if (is.na(base)) return(NA_real_)
    base + (num - 2.5)
  }
  vapply(as.character(hue), one, numeric(1), USE.NAMES = FALSE)
}

#' Test cambic-horizon criterion 3 (evidence of soil formation), WRB 2022 Ch 3.1.5.
#'
#' A layer shows evidence of soil formation if ANY of the following holds,
#' compared with an adjacent layer not separated from it by a lithic
#' discontinuity:
#' \itemize{
#'   \item \strong{3.a} vs the directly underlying layer: hue \eqn{\ge} 2.5
#'         units redder (or yellower if the underlying hue is 5YR or redder);
#'         OR chroma \eqn{\ge} 1 unit higher; OR clay \eqn{\ge} 4\% (absolute)
#'         higher;
#'   \item \strong{3.b} vs any overlying mineral layer \eqn{\ge} 5 cm thick
#'         with no lithic discontinuity in between (since v0.9.412): hue
#'         \eqn{\ge} 2.5 units redder; OR value \eqn{\ge} 1 unit higher; OR
#'         chroma \eqn{\ge} 1 unit higher;
#'   \item \strong{3.c} vs the directly underlying layer: \eqn{\ge} 5\%
#'         (absolute) less calcium carbonate equivalent (carbonate removal);
#'   \item \strong{3.d} Fe-dith \eqn{\ge} 0.1\%, Fe-ox/Fe-dith \eqn{\ge} 0.1,
#'         and hue 2.5YR-2.5Y with chroma > 3.
#' }
#' Simplifications relative to the verbatim text (documented; no schema
#' support): the \eqn{\ge} 90\% exposed-area Munsell qualifier is treated as
#' met by the recorded layer colour; gypsum removal in 3.c is omitted (no
#' gypsum column); the lithic-discontinuity check uses the leading-integer
#' designation convention (e.g. \code{2C}); 3.b's "overlying MINERAL layer"
#' excludes O-designated layers. A layer with no assessable evidence (all
#' relevant adjacency data absent) contributes \code{NA}, not a pass.
#'
#' @param h Horizons table.
#' @param candidate_layers Optional integer layer indices to restrict to.
#' @noRd
test_cambic_soil_formation <- function(h, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  n  <- nrow(h)
  lith_num <- function(i) {
    d <- .col_at(h, "designation", i)
    if (is.na(d)) return(NA_integer_)
    m <- regmatches(d, regexpr("^[0-9]+", d))
    if (length(m) && nzchar(m)) as.integer(m) else 1L
  }
  no_lith_break <- function(i, j) {
    a <- lith_num(i); b <- lith_num(j)
    if (is.na(a) || is.na(b)) return(TRUE)
    a == b
  }
  is_mineral <- function(i) {
    d  <- .col_at(h, "designation", i)
    oc <- .col_at(h, "oc_pct", i)
    !(isTRUE(grepl("^[0-9]*O", as.character(d))) ||
        isTRUE(!is.na(oc) && oc >= 20))
  }
  hue_u <- function(i) .munsell_hue_units(.col_at(h, "munsell_hue_moist", i))

  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    up <- i - 1L; dn <- i + 1L
    ev <- list()

    # --- 3.a vs directly underlying ---
    if (dn <= n && no_lith_break(i, dn)) {
      hi <- hue_u(i); hj <- hue_u(dn)
      if (!is.na(hi) && !is.na(hj))
        ev$a_hue <- if (hj <= 12.5) (hi - hj) >= 2.5 else (hj - hi) >= 2.5
      ci <- .col_at(h, "munsell_chroma_moist", i)
      cj <- .col_at(h, "munsell_chroma_moist", dn)
      if (!is.na(ci) && !is.na(cj)) ev$a_chroma <- (ci - cj) >= 1
      kli <- .col_at(h, "clay_pct", i); klj <- .col_at(h, "clay_pct", dn)
      if (!is.na(kli) && !is.na(klj)) ev$a_clay <- (kli - klj) >= 4
    }
    # --- 3.b vs an overlying mineral layer >= 5 cm ---
    # v0.9.412: WRB 2022 Ch 3.1.5 (p. 39) compares with "an overlying mineral
    # layer, >= 5 cm thick and not separated from the cambic horizon by a
    # lithic discontinuity" (3.a says "the directly underlying layer"): any
    # such layer above counts, not only the next one, so the lower parts of a
    # uniform B are compared with the A. Until v0.9.411 only layer i - 1.
    for (up in rev(seq_len(i - 1L))) {
      if (!all(vapply(seq.int(up, i - 1L), function(k) no_lith_break(k, k + 1L),
                      logical(1)))) break
      if (!is_mineral(up)) next
      thk <- .col_at(h, "bottom_cm", up) - .col_at(h, "top_cm", up)
      if (!is.na(thk) && thk < 5) next
      hi <- hue_u(i); hj <- hue_u(up)
      vi <- .col_at(h, "munsell_value_moist", i)
      vj <- .col_at(h, "munsell_value_moist", up)
      ci <- .col_at(h, "munsell_chroma_moist", i)
      cj <- .col_at(h, "munsell_chroma_moist", up)
      for (b in list(c("b_hue", if (!is.na(hi) && !is.na(hj)) (hj - hi) >= 2.5),
                     c("b_value", if (!is.na(vi) && !is.na(vj)) (vi - vj) >= 1),
                     c("b_chroma", if (!is.na(ci) && !is.na(cj)) (ci - cj) >= 1)))
        if (length(b) == 2L && !isTRUE(ev[[b[1]]]))
          ev[[b[1]]] <- as.logical(b[2])
      if (any(vapply(ev[c("b_hue", "b_value", "b_chroma")], isTRUE, logical(1)))) {
        ev$b_layer <- up; break
      }
    }
    # --- 3.c carbonate removal vs underlying ---
    if (dn <= n && no_lith_break(i, dn)) {
      cai <- .col_at(h, "caco3_pct", i); caj <- .col_at(h, "caco3_pct", dn)
      if (!is.na(cai) && !is.na(caj)) ev$c_caco3 <- (caj - cai) >= 5
    }
    # --- 3.d Fe ---
    fed <- .col_at(h, "fe_dcb_pct", i); feo <- .col_at(h, "fe_ox_pct", i)
    chi <- .col_at(h, "munsell_chroma_moist", i); hui <- hue_u(i)
    if (!is.na(fed) && !is.na(feo) && !is.na(chi) && !is.na(hui))
      ev$d_fe <- fed >= 0.1 && (feo / fed) >= 0.1 &&
                   hui >= 10 && hui <= 20 && chi > 3

    layer_pass <- any(vapply(ev, isTRUE, logical(1)))
    details[[as.character(i)]] <- list(idx = i, evidence = ev,
                                        passed = layer_pass)
    if (isTRUE(layer_pass)) passing <- c(passing, i)
    else if (length(ev) == 0L) missing <- c(missing, "soil_formation_evidence")
  }
  any_evaluable <- any(vapply(details,
                              function(d) length(d$evidence) > 0L, logical(1)))
  passed <- if (length(passing) > 0L) TRUE
            else if (any_evaluable) FALSE
            else if (length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = unique(missing), details = details)
}
