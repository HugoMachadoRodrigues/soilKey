# ================================================================
# WRB 2022 key
#
# Top-level entry points:
#   - run_wrb_key(): consumes a PedonRecord and returns the list of
#                    (assigned RSG, full trace).
#   - classify_wrb2022(): builds the user-facing ClassificationResult
#                          on top of run_wrb_key, including provenance-
#                          aware evidence grade, ambiguities, missing-
#                          data hints, and (eventually) spatial-prior
#                          sanity check.
#
# In v0.1, the key.yaml has only one fully implemented RSG path:
# Ferralsols (via the ferralic diagnostic). The remaining 30 RSGs are
# stubbed with `not_implemented_v01` markers; their tests return NA and
# the engine continues to the next RSG, ultimately falling through to
# the Regosols catch-all.
# ================================================================


#' Run the WRB 2022 key over a pedon
#'
#' Iterates over the RSGs in canonical key order; the first RSG whose
#' tests pass is assigned. RSGs whose tests return NA (stubbed
#' diagnostics or insufficient data) are skipped and recorded in the
#' trace.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set; if NULL, reads
#'        \code{inst/rules/wrb2022/key.yaml}.
#' @return A list with \code{assigned} (the YAML entry for the assigned
#'         RSG) and \code{trace} (one entry per RSG tested, in order).
#' @export
run_wrb_key <- function(pedon, rules = NULL) {
  rules <- rules %||% load_rules("wrb2022")
  run_taxonomic_key(pedon, rules, level_key = "rsgs")
}


#' Classify a pedon under WRB 2022
#'
#' High-level classification entry point. Pre-computes the implemented
#' diagnostic horizons (argic, ferralic, mollic) for transparent
#' reporting, runs the key, and assembles a
#' \code{\link{ClassificationResult}} with the trace, ambiguities,
#' missing-data hints, evidence grade, and (in future) prior sanity
#' check.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param prior Optional spatial prior -- a \code{data.table} with
#'        columns \code{rsg_code} and \code{probability}, typically the
#'        return value of \code{\link{spatial_prior}}. If supplied, the
#'        result records a \code{prior_check} entry from
#'        \code{\link{prior_consistency_check}}; an inconsistent prior
#'        also emits a warning. The deterministic key is NEVER
#'        overridden by the prior.
#' @param prior_threshold Probability below which the prior triggers
#'        an "inconsistent" warning (default 0.01).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}. Behaviour when the trace reports missing
#'        attributes.
#' @param rules Optional pre-loaded rule set.
#' @param strict Logical or \code{NULL}. Controls WRB Tier-3 strict
#'        mode for the per-RSG numerical gates (Vertisols, Andosols,
#'        Gleysols, Planosols, Ferralsols, Chernozems, Kastanozems).
#'        When \code{NULL} (default) the gates follow
#'        \code{getOption("soilKey.rsg_strict", FALSE)}. Passing
#'        \code{TRUE} or \code{FALSE} forces strict mode on or off for
#'        the duration of this call; see the individual RSG-gate help
#'        pages (e.g. \code{\link{ferralsol}}) for the strengthened
#'        thresholds.
#' @param specifiers Logical. When \code{TRUE}, auto-attach WRB 2022
#'        Ch 5 depth specifiers (Epi-/Endo-/Bathy-/Amphi-/Panto-/Kato-)
#'        to depth-anchored qualifiers based on the diagnostic feature's
#'        actual depth -- e.g. a gleyic feature confined to 50--100 cm
#'        yields \code{Endogleyic} instead of \code{Gleyic}. Default
#'        \code{FALSE} keeps the canonical names byte-identical. Surface
#'        / epipedon qualifiers are excluded (their depth is definitional).
#' @param gapfill Opt-in within-pedon depth gap-fill, default \code{FALSE}
#'        (no-op, classification stays byte-identical). \code{TRUE} fills
#'        interior \code{NA} cells of the continuous depth-trending attributes
#'        by linear interpolation from the profile's own measured horizons; a
#'        character vector restricts it to those attributes; a named list is
#'        passed to \code{\link{gapfill_within_pedon}}. Filled cells carry
#'        \code{inferred_prior} provenance, so the evidence grade drops to
#'        \code{"D"}. Runs on a deep copy -- the caller's pedon is never mutated.
#' @return A \code{\link{ClassificationResult}}.
#' @examples
#' pedon <- make_ferralsol_canonical()
#' res <- classify_wrb2022(pedon)
#' res$name
#' @export
classify_wrb2022 <- function(pedon,
                               prior           = NULL,
                               prior_threshold = 0.01,
                               on_missing      = c("warn", "silent", "error"),
                               rules           = NULL,
                               strict          = NULL,
                               specifiers      = FALSE,
                               gapfill         = FALSE) {
  on_missing <- match.arg(on_missing)
  .classify_require_horizons(pedon, "classify_wrb2022")
  # v0.9.400: one memo scope for the length of this call (R/memo.R)
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  rules      <- rules %||% load_rules("wrb2022")

  # Opt-in within-pedon gap-fill (default off => byte-identical). Operates on a
  # deep copy, so the caller's pedon is never mutated; interpolated cells carry
  # "inferred_prior" provenance and drop the evidence grade to "D".
  pedon <- .classify_apply_gapfill(pedon, gapfill)

  # v0.9.474: the key reads the horizons in depth order, whatever the order in
  # which they were entered (a name changed with the order of the rows)
  pedon <- .wrb_depth_order(pedon)

  # Tier-3 strict mode: when the caller passes an explicit value, force
  # the package option for the duration of this call so the YAML-
  # dispatched RSG gates pick it up, then restore it on exit.
  if (!is.null(strict)) {
    old_strict <- getOption("soilKey.rsg_strict")
    options(soilKey.rsg_strict = isTRUE(strict))
    on.exit(options(soilKey.rsg_strict = old_strict), add = TRUE)
  }

  # Pre-compute the implemented diagnostics so we can report which ones
  # passed even when the corresponding RSG test path is not yet wired up.
  diags <- list(
    argic    = tryCatch(argic(pedon),    error = function(e) NULL),
    ferralic = tryCatch(ferralic(pedon), error = function(e) NULL),
    mollic   = tryCatch(mollic(pedon),   error = function(e) NULL)
  )

  key_result <- run_wrb_key(pedon, rules)
  rsg        <- key_result$assigned

  rsg_codes  <- vapply(rules$rsgs, function(r) r$code, character(1))
  is_default <- identical(rsg$code, tail(rsg_codes, 1L))

  name <- compute_v01_classification_name(rsg, diags, is_default = is_default)

  ambiguities  <- find_ambiguities(key_result$trace, current = rsg$code,
                                     diags = diags)
  grade        <- compute_evidence_grade(pedon, key_result$trace)
  missing_data <- collect_missing_attributes(key_result$trace)

  warnings <- character(0)
  if (is.na(grade)) warnings <- c(warnings, .NO_PROPERTIES_WARNING)
  # v0.9.474: a reference soil group reached past an undecided one holds only if
  # that one fails, so the grade is C at most, as in the USDA, FAO, SiBCS and
  # Canadian keys. Up to 0.9.473 the grade came from the provenance alone.
  past <- .wrb_undecided_before(key_result$trace, rsg$code)
  if (length(past) > 0L) {
    if (!is.na(grade) && grade %in% c("A", "B")) grade <- "C"
    warnings <- c(warnings, sprintf(paste0(
      "The name was reached past %d undecided test(s) (%s): it holds only if ",
      "they fail, so it is inferred by elimination and the evidence grade ",
      "is at most C. See $ambiguities and $missing_data."),
      length(past), paste(past, collapse = ", ")))
  }
  # v0.9.512 (Hugo, 2026-12-11, item 13): a Technosol whose criterion 1.b
  # (WRB 2022 Ch 4, p. 97) was decided from the designations, clay not
  # recorded, rests on a designation reading: grade C at most, with a
  # warning, as the designation readings of the other keys are graded.
  if (identical(rsg$code, "TC")) {
    tc_read <- .wrb_tc_designation_reading(key_result$trace[["TC"]])
    if (length(tc_read)) {
      if (!is.na(grade) && grade %in% c("A", "B")) grade <- "C"
      warnings <- c(warnings, paste0(
        "Technosols: criterion 1.b was decided from the designations, as ",
        "clay is not recorded (no B master horizon in the layers with ",
        "artefacts, so no ", paste(names(tc_read), collapse = ", "),
        " horizon there): a designation reading, so the evidence grade is ",
        "at most C (item 13)."))
    }
  }
  if (is_default) {
    passed_diag_names <- names(diags)[vapply(diags, function(d) {
      !is.null(d) && isTRUE(d$passed)
    }, logical(1))]
    if (length(passed_diag_names) > 0L) {
      warnings <- c(warnings, sprintf(
        paste0("Profile keyed to default catch-all (%s). However, the ",
                "following implemented diagnostics PASSED: %s. The RSGs ",
                "that depend on these diagnostics (Acrisols, Lixisols, ",
                "Alisols, Luvisols, Retisols for argic; Chernozems, ",
                "Kastanozems, Phaeozems, Umbrisols for mollic) are scheduled ",
                "for v0.2. The diagnostic functions can be called directly ",
                "for full evidence."),
        rsg$name, paste(passed_diag_names, collapse = ", ")
      ))
    }
  }

  if (length(missing_data) > 0L) {
    msg <- sprintf(
      "%d distinct attribute(s) missing across the key trace -- see $missing_data",
      length(missing_data)
    )
    if (on_missing == "warn") {
      warnings <- c(warnings, msg)
    } else if (on_missing == "error") {
      rlang::abort(msg)
    }
  }

  prior_check <- NULL
  if (!is.null(prior)) {
    prior_check <- prior_consistency_check(
      rsg_code  = rsg$code,
      prior     = prior,
      threshold = prior_threshold
    )
    if (isFALSE(prior_check$consistent)) {
      warnings <- c(warnings, prior_check$note)
    }
  }

  # v0.9: Resolve principal qualifiers for the assigned RSG.
  # v0.9.3.A: also resolve supplementary qualifiers (parenthesised
  # tags -- e.g. "Rhodic Ferralsol (Clayic, Dystric, Humic)"); v0.9.217:
  # the lists and their order follow WRB 2022 Ch 4 and Ch 2.2.
  qual_result <- tryCatch(
    resolve_wrb_qualifiers(pedon, rsg$code, rules, specifiers = specifiers),
    error = function(e) list(principal = character(0),
                              supplementary = character(0),
                              trace = list())
  )
  # v0.9.217: 16 RSGs list no Haplic, so a soil may have no principal
  # qualifier (e.g. no data for the last entry, Dystric/Eutric); it is still
  # named with its supplementary ones. Only when no qualifier at all could be
  # resolved does the bare key name stand.
  full_name <- if (length(qual_result$principal) + length(qual_result$supplementary %||% character(0)) > 0L) {
    format_wrb_name(rsg$name,
                     principal     = qual_result$principal,
                     supplementary = qual_result$supplementary %||% character(0))
  } else {
    name
  }

  # v0.9.413: the principal qualifiers left undecided (Haplic is given when
  # none passed, Hugo) are named in $qualifiers$undecided_principal, and what
  # would decide them joins $missing_data, so the name does not hide them;
  # $ambiguities keeps the reference soil groups that came close.
  und_q <- qual_result$undecided_principal %||% list()
  missing_data <- unique(c(missing_data, unlist(und_q, use.names = FALSE)))

  ClassificationResult$new(
    system         = "WRB 2022",
    name           = full_name,
    rsg_or_order   = rsg$name,
    qualifiers     = list(principal     = qual_result$principal,
                            supplementary = qual_result$supplementary %||% character(0),
                            trace         = qual_result$trace,
                            trace_supplementary = qual_result$trace_supplementary %||% list(),
                            undecided_principal = names(und_q)),
    trace          = key_result$trace,
    ambiguities    = ambiguities,
    missing_data   = missing_data,
    evidence_grade = grade,
    prior_check    = prior_check,
    warnings       = warnings,
    system_id      = "wrb2022",
    # v0.9.522 (Hugo, 2026-12-16, WRB provisional flag): the reference soil
    # groups left undecided before the assigned one ("rsgs:<code>"), as the
    # hierarchical, USDA and FAO keys list them. Up to 0.9.521 the WRB result
    # lowered the grade to C and warned (0.9.474) but left
    # $provisional_because empty, so a name reached past undecided Technosols
    # was not flagged provisional.
    provisional_because = if (length(past)) paste0("rsgs:", past) else character(0)
  )
}


# --------------------------------------------------------- helpers ----

# The pedon with its horizons in depth order (by top, a stable sort; a missing
# top last), on a copy made only when the rows are not in it. The provenance
# follows the rows, so the layer numbers of the trace are in depth order.
.wrb_depth_order <- function(pedon) {
  h <- pedon$horizons
  if (is.null(h) || nrow(h) < 2L) return(pedon)
  ord <- order(h$top_cm, na.last = TRUE, method = "radix")
  if (identical(ord, seq_len(nrow(h)))) return(pedon)
  p <- pedon$clone(deep = TRUE)
  p$horizons <- data.table::as.data.table(as.data.frame(h)[ord, , drop = FALSE])
  pr <- p$provenance
  if (!is.null(pr) && nrow(pr) > 0L) {
    pr <- data.table::copy(pr)
    data.table::set(pr, j = "horizon_idx", value = match(pr$horizon_idx, ord))
    p$provenance <- pr
  }
  p
}

# The codes of the reference soil groups tested before the one assigned whose
# test is undecided.
.wrb_undecided_before <- function(trace, assigned) {
  out <- character(0)
  for (e in trace) {
    if (identical(e$code, assigned)) break
    if (is.list(e) && length(e$passed) == 1L && is.na(e$passed)) out <- c(out, e$code)
  }
  out
}

# v0.9.512 (Hugo, 2026-12-11, item 13): the horizons of Technosols criterion
# 1.b decided from the designations, from the TC entry of the key trace
# (technic_features() evidence$designation_reading); an empty list if none.
.wrb_tc_designation_reading <- function(entry) {
  if (!is.list(entry) || !isTRUE(entry$passed)) return(list())
  for (ev in entry$evidence %||% list()) {
    if (!is.list(ev) || !identical(ev$test_name, "technic_features")) next
    if (!isTRUE(ev$passed)) next
    dr <- ev$evidence$designation_reading
    if (length(dr)) return(dr)
  }
  list()
}

#' Compose the v0.1 classification name with disambiguation hints
#'
#' When the catch-all (Regosols) is assigned but an implemented
#' diagnostic still passed, the name reflects that the true RSG is
#' identifiable in principle but not yet wired to the key.
#'
#' @noRd
compute_v01_classification_name <- function(rsg, diags, is_default) {

  if (!is_default) {
    return(rsg$name)
  }

  if (!is.null(diags$ferralic) && isTRUE(diags$ferralic$passed)) {
    return(paste0(
      "Ferralsol (catch-all path; ferralic diagnostic passed -- ",
      "promote when full Ferralsol path is wired in v0.2)"
    ))
  }
  if (!is.null(diags$argic) && isTRUE(diags$argic$passed)) {
    return(paste0(
      "Argic-RSG, undisambiguated ",
      "(Acrisol/Lixisol/Alisol/Luvisol/Retisol -- v0.2 scope)"
    ))
  }
  if (!is.null(diags$mollic) && isTRUE(diags$mollic$passed)) {
    return(paste0(
      "Mollic-RSG, undisambiguated ",
      "(Chernozem/Kastanozem/Phaeozem -- v0.2 scope)"
    ))
  }

  rsg$name
}
