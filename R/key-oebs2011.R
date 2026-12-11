# =============================================================================
# v0.9.503 (Hugo, 2026-12-09, at_oebs) -- the key of the Austrian soil
# classification, OeBS 2000 in its revision of 2011 (Heft 79), in the couplet
# order of the key of 2002 (Heft 67) rewired to the classes and thresholds of
# 2011 (item 1 a). The dichotomous key is one first-match list of exits
# (inst/rules/oebs2011/key.yaml), each carrying the couplets of its path; the
# exit assigned gives the type, and through it the class and the order; the
# subtypes follow (subtypes/subtypes.yaml). The predicates are in
# R/diagnostics-oebs.R.
# =============================================================================

#' Classify a pedon in the Austrian soil classification (OeBS 2011)
#'
#' Keys a profile in the Austrian soil classification, the
#' Oesterreichische Bodensystematik 2000 in its revision of 2011 (Heft 79 of
#' the Mitteilungen der Oesterreichischen Bodenkundlichen Gesellschaft). The
#' revision prints no key: the order of tests is that of the couplets of the
#' key of 2002 (Heft 67), each rewired to the classes, types and thresholds
#' of 2011 (the 35 differences and the decisions on them are in
#' \code{inst/rules/oebs2011/readings.yaml}). The key returns the type, and
#' with it the class and the order; the subtype follows where its criterion
#' is measured or recorded. The varieties are open lists in the text and are
#' not keyed; the qualifiers the key itself sends profiles to
#' (\code{vergleyt}, \code{pseudovergleyt}, \code{anmoorig}) are in
#' \code{qualifiers$oebs_qualifiers}.
#'
#' Depths count from the top of the mineral soil (the forest floor above it
#' is shifted up; a peat soil counts from the top of its first T). The
#' horizons are read from the OeBS notation when
#' \code{site$designation_system} declares it (\code{"oebs"}, \code{"OeBS
#' 2011"}, \code{"AT"}, \code{"Oesterreichische Bodensystematik"}); other
#' profiles are read through the KA5 horizon recogniser, whose numbers stand
#' in where the OeBS prints none, and such verdicts are provisional. A test
#' the data leave undecided is never read as failed: the name is then
#' reached by elimination (evidence grade C at most), or, when no type
#' passes, the result names the candidates.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional rule set (\code{load_rules("oebs2011")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}}: \code{name} the subtype (or
#'   the type), \code{rsg_or_order} the order, \code{levels} the order,
#'   class, type and subtype, the key trace, and
#'   \code{qualifiers$oebs_horizons} (the horizon read for each layer, with
#'   its depth from the mineral top).
#' @references Nestroy O. et al. (2011). Systematische Gliederung der Boeden
#'   Oesterreichs. Oesterreichische Bodensystematik 2000 in der revidierten
#'   Fassung von 2011. Mitt. Oesterr. Bodenkundl. Ges. 79, Wien.
#'   Wagner J. et al. (2002). Schluessel zur Bestimmung der Boeden
#'   Oesterreichs. Mitt. Oesterr. Bodenkundl. Ges. 67, Wien.
#' @seealso \code{\link{make_oebs2011_example}}, \code{\link{classify_ka5}},
#'   \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_oebs2011(make_oebs2011_example("braunerde"), on_missing = "silent")
#' res$name
#' res$levels
#' @export
classify_oebs2011 <- function(pedon, rules = NULL, on_missing = c("warn", "silent", "error"),
                              gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (!inherits(pedon, "PedonRecord"))
    rlang::abort("classify_oebs2011(): 'pedon' must be a PedonRecord (see PedonRecord$new()).")
  if (!is.null(pedon$horizons) && !all(c("top_cm", "bottom_cm") %in% names(pedon$horizons))) {
    pedon <- pedon$clone(deep = TRUE)
    pedon$horizons <- ensure_horizon_schema(data.table::as.data.table(pedon$horizons))
  }
  pedon <- .classify_apply_gapfill(pedon, gapfill)
  .classify_require_horizons(pedon, "classify_oebs2011")
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  rules <- rules %||% load_rules("oebs2011")
  sys <- .system_get("oebs2011")
  view <- .oebs_make_view(pedon)
  prev <- list(pedon = .oebs_state$pedon, view = .oebs_state$view)
  .oebs_state$pedon <- pedon
  .oebs_state$view <- view
  on.exit({
    .oebs_state$pedon <- prev$pedon
    .oebs_state$view <- prev$view
  }, add = TRUE)

  meta <- .oebs_type_meta(rules)
  r <- .run_level(pedon, rules$key, "types")
  trace <- list(types = r$trace)
  und_types <- unique(vapply(rules$key[match(r$undecided, vapply(rules$key, function(e) e$code, ""))],
                             function(e) e$type, ""))
  rows <- list()
  provisional <- if (length(r$undecided)) paste0("types:", r$undecided) else character(0)
  warnings <- character(0)
  name <- NA_character_
  if (!is.null(r$assigned)) {
    tm <- meta[[r$assigned$type]]
    rows <- list(c("orders", tm$order, tm$order_name), c("classes", tm$class, tm$class_name),
                 c("types", tm$code, tm$name))
    name <- tm$name
    sub <- rules$subtypes[[tm$code]]
    if (length(sub)) {
      rs <- .run_level(pedon, sub, "subtypes")
      trace$subtypes <- rs$trace
      if (!is.null(rs$assigned)) {
        rows[[4L]] <- c("subtypes", rs$assigned$code, rs$assigned$name)
        name <- rs$assigned$name
        if (length(rs$undecided)) provisional <- c(provisional, paste0("subtypes:", rs$undecided))
      } else if (length(rs$undecided)) {
        cand <- vapply(rs$undecided, function(k) rs$trace[[k]]$name, "")
        warnings <- c(warnings, if (length(cand) == 1L)
          sprintf("The subtype of the %s is undecided: %s, or none of the subtypes.", tm$name, cand)
        else sprintf("The subtype of the %s is undecided between %s.", tm$name, paste(cand, collapse = ", ")))
      }
    }
  } else if (length(und_types)) {
    # no exit passed and some are undecided: the candidates, with the class
    # (and order) when they share it (item 15)
    um <- meta[und_types]
    ords <- unique(vapply(um, function(z) z$order, "")); cls <- unique(vapply(um, function(z) z$class, ""))
    if (length(ords) == 1L) rows <- list(c("orders", ords, um[[1L]]$order_name))
    if (length(cls) == 1L) rows <- c(rows, list(c("classes", cls, um[[1L]]$class_name)))
    name <- sprintf("[Undecided in the %s: %s, or not classified]", sys$display$en,
                    paste(sprintf("%s (%s)", vapply(um, function(z) z$name, ""), und_types), collapse = ", "))
  }
  levels <- data.frame(level = vapply(rows, `[`, "", 1L), code = vapply(rows, `[`, "", 2L),
                       name = vapply(rows, `[`, "", 3L), stringsAsFactors = FALSE)

  grade <- compute_evidence_grade(pedon, trace$types)
  by_elim <- (!is.null(r$assigned) && length(r$undecided) > 0L) || (is.null(r$assigned) && length(und_types) > 0L)
  if (by_elim && !is.na(grade) && grade %in% c("A", "B")) grade <- "C"
  # a verdict that rests on a stand-in (the KA5 recogniser, a lithology, a
  # land use) is provisional: grade C at most
  prov_notes <- .oebs_provisional_notes(trace)
  # v0.9.503 (Hugo, 2026-12-09, at_oebs item 12 b): horizons read through the
  # KA5 recogniser stand in for the OeBS ones: the result is provisional
  # v0.9.503 (Hugo, 2026-12-09, at_oebs follow-up 5): only where the decision
  # rests on recognised horizons; an exit decided by site and sediment alone
  # (Dy, Gyttja, Sapropel) keeps its grade
  horizon_free <- !is.null(r$assigned) &&
    all(.oebs_exit_predicates(r$assigned$tests) %in% .OEBS_HORIZON_FREE)
  ka5_cap <- any(view$frame$route == "ka5") && !horizon_free
  if ((length(prov_notes) || ka5_cap) && !is.na(grade) && grade %in% c("A", "B")) grade <- "C"
  missing_data <- collect_missing_attributes(do.call(c, unname(trace)))
  ambiguities <- .hier_ambiguities(trace, c("types", "subtypes"),
                                   list(types = r$assigned$code, subtypes = NULL))

  if (is.na(grade)) warnings <- c(.NO_PROPERTIES_WARNING, warnings)
  if (is.null(r$assigned) && length(und_types)) {
    warnings <- c(warnings, sprintf(paste(
      "No type of the OeBS key passed, and the data leave %d undecided: %s. If they all fail,",
      "the profile is not classified; see $trace and $missing_data."), length(und_types),
      paste(und_types, collapse = ", ")))
  } else if (is.null(r$assigned)) {
    warnings <- c(warnings, "No type of the OeBS key passed, so the profile is not classified; see $trace and $missing_data.")
  }
  if (!is.null(r$assigned) && length(r$undecided))
    warnings <- c(warnings, sprintf(paste0(
      "The name was reached past %d undecided exit(s) of the key (%s): it holds only if ",
      "they fail, so it is inferred by elimination and the evidence grade is at most C."),
      length(r$undecided), paste(r$undecided, collapse = ", ")))
  warnings <- c(warnings, prov_notes, .oebs_provisional_notes(trace, "assumed"))
  # v0.9.512 (Hugo, 2026-12-11, item 16): a salt test decided by one of the
  # two measures alone is reported wherever in the key it was read
  warnings <- c(warnings, .oebs_test_notes(trace, "saline_oebs", "assumed"))
  if (ka5_cap)
    warnings <- c(warnings, paste("Some layers are not written in a declared OeBS notation: their horizons come",
                                  "from the KA5 recogniser, mapped to the OeBS horizons (items 12, 20)."))
  if (length(view$notes)) warnings <- c(warnings, paste0("OeBS notation: ", view$notes, "."))
  if (length(missing_data) > 0L) {
    msg <- sprintf("%d distinct attribute(s) missing across the key trace -- see $missing_data",
                   length(missing_data))
    if (on_missing == "warn") warnings <- c(warnings, msg)
    else if (on_missing == "error") rlang::abort(msg)
  }
  res <- ClassificationResult$new(
    system = sys$display$result %||% sys$display$en,
    name = name,
    rsg_or_order = if (nrow(levels) && levels$level[1L] == "orders") levels$name[1L] else NA_character_,
    qualifiers = list(),
    trace = trace,
    ambiguities = ambiguities,
    missing_data = missing_data,
    evidence_grade = grade,
    prior_check = NULL,
    warnings = unique(warnings),
    system_id = "oebs2011",
    levels = levels,
    provisional_because = provisional
  )
  res$qualifiers <- list(oebs_qualifiers = .oebs_qualifiers(pedon, levels),
                         oebs_horizons = .oebs_horizon_table(view))
  res
}

# The type index: for each type slug its name, class and order.
.oebs_type_meta <- function(rules) {
  out <- list()
  for (o in rules$orders) for (cl in rules$classes[[o$code]]) for (t in rules$types[[cl$code]]) {
    out[[t$code]] <- list(code = t$code, name = t$name, class = cl$code, class_name = cl$name,
                          order = o$code, order_name = o$name, code_2002 = t$code_2002 %||% NA_character_)
  }
  out
}

# Predicates that read no horizon (the site and the sediment named).
.OEBS_HORIZON_FREE <- c("subaqueous_oebs", "sediment_oebs")
.oebs_exit_predicates <- function(tests) {
  if (!is.list(tests)) return(character(0))
  nm <- names(tests)
  out <- character(0)
  for (k in seq_along(tests)) {
    key <- if (is.null(nm)) "" else nm[k]
    if (key %in% c("all_of", "any_of", "none_of") || !nzchar(key)) out <- c(out, .oebs_exit_predicates(tests[[k]]))
    else out <- c(out, key)
  }
  unique(out)
}

# The notes of the predicates that passed on a stand-in.
.oebs_provisional_notes <- function(trace, field = "provisional") {
  walk <- function(ev) unlist(lapply(ev %||% list(), function(z) {
    if (!is.list(z)) return(NULL)
    c(if (isTRUE(z[[field]])) (z$notes %||% sprintf("%s rests on a stand-in", z$test_name %||% "a test")),
      walk(z$evidence))
  }))
  ev <- unlist(lapply(trace, function(level) lapply(level, function(e) {
    if (!isTRUE(e$passed)) return(NULL)
    walk(e$evidence)
  })))
  unique(ev[!is.na(ev) & nzchar(ev)])
}

# The notes of one predicate wherever the key read it (passed or failed
# exits), where the flag `field` is set.
.oebs_test_notes <- function(trace, test, field) {
  walk <- function(ev) unlist(lapply(ev %||% list(), function(z) {
    if (!is.list(z)) return(NULL)
    c(if (identical(z$test_name, test) && isTRUE(z[[field]])) z$notes, walk(z$evidence))
  }))
  ev <- unlist(lapply(trace, function(level) lapply(level, function(e) walk(e$evidence))))
  unique(ev[!is.na(ev) & nzchar(ev)])
}

# The qualifiers the key itself sends profiles to (67 pp. 28-29, 36-37;
# item 13): vergleyt (a G not meeting the Gleye), pseudovergleyt (a P not
# meeting the Pseudogleye), anmoorig (an anmoor horizon of 30 cm or less).
.oebs_qualifiers <- function(pedon, levels) {
  if (!nrow(levels)) return(character(0))
  v <- .oebs_view(pedon)
  cls <- levels$code[levels$level == "classes"]
  out <- character(0)
  hasg <- any(.oebs_rows(v, function(x, i) .oc_has_master(x, "G")) %in% TRUE)
  hasp <- any(.oebs_rows(v, .oc_P) %in% TRUE)
  if (hasg && !any(cls %in% c("gleye", "auboeden", "salzboeden", "moore_anmoore"))) out <- c(out, "vergleyt")
  if (hasp && !any(cls %in% c("pseudogleye"))) out <- c(out, "pseudovergleyt")
  an <- .oebs_anmoor_rows(v)
  if (any(an %in% TRUE) && !identical(levels$code[levels$level == "types"], "anmoor") &&
      !any(levels$code %in% c("hochmoor", "niedermoor")) &&
      !any(grepl("anmoorig", levels$code)))
    out <- c(out, "anmoorig")
  out
}

# The horizon read for each layer.
.oebs_horizon_table <- function(view) {
  fr <- view$frame
  data.frame(layer = fr$idx, designation = fr$designation, top_cm = fr$top, bottom_cm = fr$bottom,
             horizon = vapply(fr$codes, .oebs_codes_label, ""), route = fr$route,
             om_pct = round(fr$om, 2), stringsAsFactors = FALSE)
}
