#' ClassificationResult: structured outcome of running a key
#'
#' Returned by \code{\link{classify_wrb2022}} (and the future
#' \code{classify_sibcs}). Carries the full decision trace — which RSGs
#' were tested, which passed, which failed, which were indeterminate
#' because of missing data — plus the assigned class, qualifiers,
#' ambiguities (RSGs that nearly satisfied), missing data that would
#' refine the result, the provenance-aware evidence grade, and any
#' biogeographical or prior-based warnings.
#'
#' @field system         Character. \code{"WRB 2022"} or \code{"SiBCS 5"}.
#' @field name           Character. Full classification name with
#'                       qualifiers (e.g.
#'                       \code{"Rhodic Ferralsol (Clayic, Dystric, Humic)"}).
#' @field rsg_or_order   Character. Bare RSG (WRB) or order (SiBCS), e.g.
#'                       \code{"Ferralsols"}.
#' @field qualifiers     List. Principal and supplementary qualifiers in
#'                       canonical order.
#' @field trace          List. One element per RSG tested (in key order),
#'                       each with \code{code}, \code{name}, \code{passed},
#'                       \code{evidence}, \code{missing}.
#' @field ambiguities    List. RSGs that came close to passing — useful
#'                       hints for follow-up measurements.
#' @field missing_data   Character vector. Attributes whose measurement
#'                       would refine or resolve the result.
#' @field evidence_grade Character. \code{"A"} (measured), \code{"B"}
#'                       (spectra-predicted), \code{"C"} (VLM-extracted),
#'                       \code{"D"} (prior-inferred, or read by a model
#'                       below confidence 0.5), \code{"E"} (user-assumed), or \code{NA_character_} when no
#'                       horizon carries a soil property (only depths and
#'                       designations; since v0.9.213), so nothing in the
#'                       class was verified.
#' @field prior_check    List or NULL. Result of the spatial-prior sanity
#'                       check (consistent / inconsistent / not run).
#' @field warnings       Character vector. Free-form warnings.
#' @field system_id      Character. Registry id of the system (see
#'                       \code{\link{soilkey_systems}}), e.g.
#'                       \code{"wrb2022"}; since v0.9.265.
#' @field levels         \code{data.frame} with one row per level of the
#'                       key that assigned a class (\code{level},
#'                       \code{code}, \code{name}), top level first; set by
#'                       the generic classifier of ordered keys and
#'                       \code{NULL} for WRB, SiBCS and USDA, whose levels
#'                       are in \code{trace}.
#' @field provisional_because Character vector. In a first-match key a class
#'                       that could not be decided for lack of data, tested
#'                       before the one assigned, makes the assignment
#'                       provisional; these are those classes, as
#'                       \code{"<level>:<code>"}. A level where no class
#'                       passed and none was undecided, so that the name
#'                       stops at the level above, is listed as
#'                       \code{"<level>:none"} (since v0.9.499; also in
#'                       \code{ambiguities}, with code \code{"none"}).
#'                       Empty when the assignment is firm or the classifier
#'                       does not report it.
#' @field phases         Soil phases of the systems that have them (the SCSJ
#'                       2017: temperature, man-made and forest phases; the
#'                       CSCJ 2011: temperature and man-made phases), a
#'                       \code{data.frame} with \code{kind}, \code{code},
#'                       \code{name}, \code{name_native} and \code{basis};
#'                       \code{NULL} otherwise. Since v0.9.324. The
#'                       FAO-Unesco Revised Legend (since v0.9.386) gives
#'                       every phase three-valued, with \code{status},
#'                       \code{present} and \code{criterion}, and the
#'                       classes of the map symbol (\code{\link{classify_fao}}).
#' @field candidates     For the systems that attach a soil to several
#'                       classes rather than key it to one (the French
#'                       Referentiel pedologique 2008, since v0.9.346,
#'                       \code{\link{classify_rp2008}}), every class that
#'                       may attach it: a
#'                       \code{data.frame} with \code{code}, \code{name},
#'                       \code{group}, \code{degree} (simple,
#'                       simple_or_imperfect, imperfect, undecided; fail for
#'                       the nearest classes when nothing attaches),
#'                       \code{rank} (the order of precedence), \code{in_name},
#'                       \code{double_with}, \code{double_possible},
#'                       \code{n_failed}, \code{distance}
#'                       (the size of the failures in tolerance units),
#'                       \code{failed}, \code{imperfect_by},
#'                       \code{undecided_by}, \code{excluded_by} (the
#'                       criteria, joined with "; ") and \code{nearest}.
#'                       \code{NULL} for every other system, and then not
#'                       printed. Since v0.9.340.
#' @field humus_form     The humus form of the French Referentiel pedologique
#'                       2008 (Annex 1; \code{\link{humus_form_rp}}), a
#'                       one-row \code{data.frame} with \code{form},
#'                       \code{name}, \code{type}, \code{label},
#'                       \code{group}, \code{decided}, \code{route},
#'                       \code{candidates}, \code{recorded},
#'                       \code{conflict} and \code{qualifiers}; the whole
#'                       reading is in \code{trace$humus_form}. \code{NULL}
#'                       for every other system. Since v0.9.353.
#'
#' @export
ClassificationResult <- R6::R6Class("ClassificationResult",
  public = list(

    system         = NULL,
    name           = NULL,
    rsg_or_order   = NULL,
    qualifiers     = NULL,
    trace          = NULL,
    ambiguities    = NULL,
    missing_data   = NULL,
    evidence_grade = NULL,
    prior_check    = NULL,
    warnings       = NULL,
    system_id      = NULL,
    levels         = NULL,
    provisional_because = NULL,
    phases         = NULL,
    candidates     = NULL,
    humus_form     = NULL,

    #' @description Build a ClassificationResult.
    #' @param system System name.
    #' @param name Classification name.
    #' @param rsg_or_order RSG (WRB) or order (SiBCS).
    #' @param qualifiers List of qualifier names.
    #' @param trace List of per-RSG test entries.
    #' @param ambiguities List of close-call RSGs.
    #' @param missing_data Character vector.
    #' @param evidence_grade Single character A/B/C/D or NA.
    #' @param prior_check List or NULL.
    #' @param warnings Character vector.
    #' @param system_id Registry id of the system, or NULL.
    #' @param levels Assigned class per level (data.frame), or NULL.
    #' @param provisional_because Character vector of undecided classes
    #'        tested before the assigned ones.
    #' @param candidates The classes that may attach the soil (a
    #'        data.frame), or NULL; since v0.9.340.
    initialize = function(system,
                          name,
                          rsg_or_order   = NA_character_,
                          qualifiers     = list(),
                          trace          = list(),
                          ambiguities    = list(),
                          missing_data   = character(0),
                          evidence_grade = NA_character_,
                          prior_check    = NULL,
                          warnings       = character(0),
                          system_id      = NULL,
                          levels         = NULL,
                          provisional_because = character(0),
                          candidates     = NULL) {
      self$system         <- system
      self$name           <- name
      self$rsg_or_order   <- rsg_or_order
      self$qualifiers     <- qualifiers
      self$trace          <- trace
      self$ambiguities    <- ambiguities
      self$missing_data   <- as.character(missing_data)
      self$evidence_grade <- evidence_grade
      self$prior_check    <- prior_check
      self$warnings       <- as.character(warnings)
      self$system_id      <- system_id
      self$levels         <- levels
      self$provisional_because <- as.character(provisional_because)
      self$candidates <- candidates
    },

    #' @description Pretty-print the result with key trace, ambiguities, and
    #'              warnings.
    #' @param ... Ignored (S3 print signature compatibility).
    print = function(...) {
      cli::cli_h2(sprintf("ClassificationResult (%s)", self$system))
      cli::cli_text("Name: {self$name}")
      if (!is.na(self$rsg_or_order)) {
        cli::cli_text("RSG/Order: {self$rsg_or_order}")
      }
      if (is.data.frame(self$levels) && nrow(self$levels) > 1L) {
        # v0.9.334: the classes of one level together (several subtypes of a
        # type are not one under the other); a class with no code by its name
        lv <- self$levels
        lab <- ifelse(is.na(lv$code), lv$name, sprintf("%s %s", lv$code, lv$name))
        grp <- cumsum(c(TRUE, lv$level[-1L] != lv$level[-nrow(lv)]))
        txt <- paste(vapply(split(lab, grp), paste, "", collapse = ", "), collapse = " > ")
        cli::cli_text("Levels: {txt}")
      }
      # v0.9.499 (Hugo, 2026-12-09, item 8 follow-up): a level that stops
      # ("<level>:none") is a final name, printed apart from the undecided
      # classes
      und <- .hier_undecided(self$provisional_because)
      stp <- setdiff(as.character(self$provisional_because), und)
      if (length(und) > 0L) {
        cli::cli_text("Provisional: undecided before it, {paste(und, collapse = ', ')}")
      }
      if (length(stp) > 0L) {
        cli::cli_text("Stops: no class passed at {paste(sub(':none$', '', stp), collapse = ', ')}")
      }
      if (is.data.frame(self$phases) && nrow(self$phases) > 0L) {
        if ("status" %in% names(self$phases)) {
          # v0.9.386: phases read three-valued (the FAO-Unesco legend), with
          # the classes of the map symbol
          pl <- .fao_phase_print_lines(self$phases)
          for (k in names(pl)) cli::cli_text("{k}: {pl[[k]]}")
        } else {
          cli::cli_text("Phases: {paste(self$phases$name, collapse = '; ')}")
        }
      }
      # v0.9.391: the other edition of the FAO-Unesco legend (Appendix 4 of
      # 1988), a note only
      fel <- tryCatch(.in_report_lang("en", .fao_edition_lines(self)), error = function(e) NULL)
      for (l in fel) cli::cli_text("Other edition: {l}")
      # v0.9.353: the humus form of the RP 2008, beside the name
      if (is.data.frame(self$humus_form) && nrow(self$humus_form) > 0L) {
        hf <- self$humus_form[1L, ]
        txt <- if (!is.na(hf$label)) hf$label else sprintf("undecided (%s)", if (nzchar(hf$candidates)) hf$candidates else "no form read")
        cli::cli_text("Humus form: {txt}")
      }
      # v0.9.340: the classes that may attach the soil, for the systems that
      # are not keys; nothing for the others
      if (.is_alternative_candidates(self$candidates)) {
        # v0.9.373: the class a key reaches when a provisional reading fails
        cd <- self$candidates
        cli::cli_text("Alternative (if the provisional reading of {paste(cd$instead_of, collapse = ', ')} fails): {paste(cd$code, cd$name, collapse = '; ')}")
      } else if (is.data.frame(self$candidates) && nrow(self$candidates) > 0L) {
        cd <- self$candidates
        txt <- paste(sprintf("%s (%s%s)", cd$code, cd$degree,
                             ifelse(cd$in_name, ", in the name", "")), collapse = "; ")
        cli::cli_text("Candidates: {txt}")
      }
      # v0.9.345: the Russian full name and the formula of the type ride in
      # $qualifiers but are no qualifiers; v0.9.347: nor are the Russian
      # species, the undecided ones and the 1977 analogue (a note); v0.9.358:
      # nor the readings of the South African key (za_*), nor the
      # Chinese correlation (v0.9.373)
      ql <- self$qualifiers
      if (!is.null(names(ql))) ql <- ql[!(names(ql) %in% c("name_native", "subtype_native", "type_formula",
                                                         "species_native", "species_undecided", "analogue_1977",
                                                         "correlation_cst", "undecided_principal")) &
                                         !startsWith(names(ql), "za_")]
      # v0.9.409: only names are printed. WRB 2022 keeps the reasoning behind
      # each qualifier in $qualifiers$trace and $trace_supplementary (lists),
      # and HSCS keeps the status of its subtypes and varieties in a table;
      # unlist() spilled both into the line.
      ql <- Filter(function(x) is.character(x) && length(x) > 0, ql)
      if (length(ql) > 0) {
        cli::cli_text("Qualifiers: {paste(unlist(ql), collapse = ', ')}")
      }
      # v0.9.413: WRB principal qualifiers left undecided
      und <- self$qualifiers$undecided_principal
      if (length(und) > 0) {
        cli::cli_text("Undecided principal qualifiers: {paste(und, collapse = ', ')}")
      }
      if (!is.na(self$evidence_grade)) {
        cli::cli_text("Evidence grade: {self$evidence_grade}")
      } else {
        cli::cli_text("Evidence grade: none (no soil property measured)")
      }
      if (!is.null(self$prior_check)) {
        cli::cli_text("Prior check: {self$prior_check$status %||% 'not run'}")
      }
      if (length(self$ambiguities) > 0) {
        cli::cli_h3("Ambiguities")
        for (a in self$ambiguities) {
          cli::cli_text(sprintf("  - %s: %s",
                                 a$rsg_code %||% "?",
                                 a$reason %||% ""))
        }
      }
      if (length(self$missing_data) > 0) {
        cli::cli_h3("Missing data that would refine result")
        cli::cli_text(paste(self$missing_data, collapse = ", "))
      }
      if (length(self$warnings) > 0) {
        cli::cli_h3("Warnings")
        for (w in self$warnings) cli::cli_alert_warning(w)
      }
      cli::cli_h3("Key trace")
      # v0.9.165: the trace is flat for WRB but nested for SiBCS/USDA (phases of
      # candidate steps, assigned records, family attributes, bare labels).
      # .flatten_key_trace() normalises every shape to one ordered table, so the
      # per-step dump no longer produces "?? -- NA" rows (or crashes) for the
      # hierarchical systems. WRB output is unchanged.
      tt <- .flatten_key_trace(self$trace)
      # v0.9.265: count the classes actually tested (for a nested trace,
      # length(trace) counted phases and assigned records), and call them
      # RSGs only for WRB.
      n_tested <- sum(tt$status %in% c("passed", "failed", "undecided"))
      tested_what <- if (identical(self$system_id, "wrb2022") ||
                         (is.null(self$system_id) &&
                          startsWith(self$system %||% "", "WRB"))) "RSGs"
                     else if (identical(self$system_id, "rp2008")) "references"
                     else "classes"
      # v0.9.346: a system that attaches (every class tested, the choice of
      # a name a convention) says so
      if (is.data.frame(self$candidates) && nrow(self$candidates) > 0L &&
          !.is_alternative_candidates(self$candidates))
        cli::cli_text("({n_tested} {tested_what} tested: an attachment, not a key; see $candidates)")
      else
        cli::cli_text("({n_tested} {tested_what} tested before assignment)")
      sym_of <- c(passed = "PASSED", failed = "failed",
                  undecided = "undecided", selected = "assigned", info = "info")
      for (i in seq_len(nrow(tt))) {
        sym    <- sym_of[[tt$status[i]]]
        suffix <- if (tt$n_missing[i] > 0L &&
                      tt$status[i] %in% c("failed", "undecided"))
                    sprintf(" (%d attrs missing)", tt$n_missing[i]) else ""
        cli::cli_text(sprintf("  %2d. %-3s %-14s -- %s%s",
                              i,
                              if (nzchar(tt$code[i])) tt$code[i] else "??",
                              tt$name[i],
                              sym,
                              suffix))
      }
      invisible(self)
    },

    #' @description Compact summary list.
    #' @param ... Ignored (S3 summary signature compatibility).
    summary = function(...) {
      out <- list(
        system         = self$system,
        name           = self$name,
        rsg_or_order   = self$rsg_or_order,
        evidence_grade = self$evidence_grade,
        n_trace_steps  = length(self$trace),
        n_ambiguities  = length(self$ambiguities),
        n_missing      = length(self$missing_data),
        n_warnings     = length(self$warnings)
      )
      # v0.9.340: only for a result that has candidates
      if (is.data.frame(self$candidates) && nrow(self$candidates) > 0L)
        out$n_candidates <- nrow(self$candidates)
      out
    },

    #' @description Render this classification as a self-contained
    #'              report (delegates to the package-level
    #'              \code{\link{report}} generic). HTML output is
    #'              dependency-free; PDF requires \code{rmarkdown}
    #'              and a working LaTeX engine.
    #' @param file Output path. Format is inferred from the
    #'             extension.
    #' @param format One of "html" or "pdf" (defaults to "auto",
    #'               which infers from the extension).
    #' @param pedon Optional \code{PedonRecord} whose horizons /
    #'              provenance are added to the report.
    #' @param ... Forwarded to \code{\link{report_html}} or
    #'            \code{\link{report_pdf}}.
    report = function(file,
                      format = c("auto", "html", "pdf"),
                      pedon  = NULL,
                      ...) {
      format <- match.arg(format)
      report(self, file = file, format = format,
              pedon = pedon, ...)
    }
  )
)

# Candidates that are the alternative of a key's provisional reading
# (v0.9.373, the Chinese Soil Taxonomy), not the classes of an attachment.
.is_alternative_candidates <- function(cd) {
  is.data.frame(cd) && nrow(cd) > 0L && "kind" %in% names(cd) && all(cd$kind %in% "alternative")
}
