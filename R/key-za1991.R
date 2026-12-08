# =============================================================================
# v0.9.358 -- the South African soil classification of 1991, keyed to its 73
# soil forms. The forms are sequences of diagnostic horizons and materials
# (key.yaml), tried in the order of van Huyssteen (2020), which follows the
# book's; the first that holds is the form, an undecided one before it
# makes the result provisional (classify_hierarchical()). The families
# follow in the next part. Experimental and opt-in: classify_all() runs it
# only when asked.
# =============================================================================

#' Classify a pedon under the South African soil classification (1991)
#'
#' Keys a \code{\link{PedonRecord}} to the soil forms of the South African
#' soil classification of 1991 (Soil Classification Working Group, 1991;
#' the "Blue Book"). \strong{Experimental}: the book itself is not available
#' to soilKey; the key is read from its open pages (the AGIS key and form
#' pages, the general rules, the topsoil pages), SASRI (1999) and van
#' Huyssteen (2020). It keys the 73 forms and, since v0.9.359, their 404
#' families.
#'
#' Each layer is read as one of the 30 diagnostic horizons and materials
#' (see \code{\link{identify_horizons}}): from the name written in
#' \code{diagnostic_za} (or in the designations of a profile declared with
#' \code{site$designation_system = "za"}), else by soilKey's tests on the
#' recorded data, three-valued, with WRB numbers standing in, flagged, where
#' no open source gives the book's (the podzol B, the placic pan, the
#' dorbank, the carbonate horizons and the colours of the subsoil). The
#' profile is first read by the general rules: only horizons whose top lies
#' above 1500 mm count; a recent deposit thinner than 500 mm over a buried
#' soil is set aside and the buried soil classified, a thicker one is
#' classified alone (\code{recent_deposit}, else its origin, flagged); a
#' profile with no topsoil whose first horizon is a red or yellow-brown
#' apedal B, a neocarbonate B, a dorbank or a hard plinthic B is read as
#' truncated, an orthic A supplied.
#'
#' A form holds when its horizons are the first of the profile's, in order
#' (layers of no diagnostic horizon skipped), and the horizon that follows
#' is not one that would make another form (Hutton over hard rock is
#' Hutton; Hutton over a soft plinthic B is Bainsvlei). A description that
#' stops above 1500 mm leaves the longer forms undecided, so the shorter
#' one is provisional. When no form passes and some are undecided, the
#' name lists them in the order of the key, provisional (\code{"[Undecided
#' in the South African soil classification (1991): Inanda (Ia), Arcadia
#' (Ar), or not classified]"}, v0.9.402). The 500 mm rules of the form pages are tested too
#' (Valsrivier, Sepane, Swartland, the podzol forms; Witbank, Dundee,
#' Namib over a buried soil). A sequence no form has gives no form, with
#' the nearest forms in the warnings; an orthic A under 100 mm thick over
#' nothing diagnostic is the land class "rock and lithosols" (general
#' rules). Lichtenburg (orthic A, red apedal B, hard plinthic B) is named
#' by van Huyssteen (2020) but not by the AGIS key of 1991: it is keyed,
#' always provisional. The readings soilKey makes where the open sources
#' are silent are in \code{system.file("rules", "za1991", "readings.yaml",
#' package = "soilKey")}.
#'
#' The families (v0.9.359) are read by the 19 family criteria of the book,
#' each on the horizon its family names (the B1 of the red apedal B, the E,
#' the upper G, the layer under the placic pan ...), as the form key
#' identified it: the first family whose classes all hold is the family;
#' with a criterion undecided for lack of data, the result names the
#' families left possible and soilKey's partial code, an "x" for each
#' undecided digit (\code{"Hutton, [Hu1x00]"}). The name follows the
#' identification of the book: the form, the family code and name, and the
#' USDA texture class of the A when its clay, silt and sand are recorded
#' (with the sand grade of \code{sand_grade}): \code{"Hutton, Hu1200
#' Kelvin, sandy loam"}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("za1991")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"za1991"}: the form in \code{rsg_or_order}, the full name
#'   (form, family, texture) in \code{name}, the form and the family in
#'   \code{levels} (with \code{name_en}, soilKey's gloss of the form: the
#'   sequence of its horizons), the family read in
#'   \code{qualifiers$za_family} (its code and name, the partial code of an
#'   undecided family, the texture, and every criterion read: its class, the
#'   layers read, the stand-ins and the attributes missing), the sequence read in
#'   \code{qualifiers$za_sequence} and the identified layers in
#'   \code{qualifiers$za_horizons} (with \code{za_truncated},
#'   \code{za_land_class} and \code{za_nearest} when they apply),
#'   the general rules applied, the stand-ins used and the nearest forms in
#'   \code{warnings}, and \code{provisional_because}.
#' @references Soil Classification Working Group (1991). Soil
#'   classification: a taxonomic system for South Africa. Memoirs on the
#'   Agricultural Natural Resources of South Africa No. 15. Department of
#'   Agricultural Development, Pretoria.
#' @seealso \code{\link{make_za1991_example}}, \code{\link{identify_horizons}},
#'   \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_za1991(make_za1991_example("hutton"), on_missing = "silent")
#' res$name
#' res$qualifiers$za_sequence
#' @export
classify_za1991 <- function(pedon, rules = NULL, on_missing = c("warn", "silent", "error"),
                            gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (!inherits(pedon, "PedonRecord"))
    rlang::abort("classify_za1991(): 'pedon' must be a PedonRecord (see PedonRecord$new()).")
  if (!is.null(pedon$horizons) && !all(c("top_cm", "bottom_cm") %in% names(pedon$horizons))) {
    pedon <- pedon$clone(deep = TRUE)
    pedon$horizons <- ensure_horizon_schema(data.table::as.data.table(pedon$horizons))
  }
  pedon <- .classify_apply_gapfill(pedon, gapfill)
  .classify_require_horizons(pedon, "classify_za1991")
  rules <- rules %||% load_rules("za1991")
  view <- .za_view(pedon)
  prev <- list(view = .za_state$view, pedon = .za_state$pedon)
  .za_state$view <- view
  .za_state$pedon <- pedon
  on.exit({ .za_state$view <- prev$view; .za_state$pedon <- prev$pedon }, add = TRUE)
  res <- classify_hierarchical("za1991", pedon, rules = rules, on_missing = on_missing, gapfill = FALSE)
  .za_result_notes(res, view)
}

# The notes of a result: the sequence read, the general rules applied, the
# stand-ins, Lichtenburg, no form (Q2) and the land class of R6.
.za_result_notes <- function(res, view) {
  seq_txt <- .za_sequence_text(view)
  fr <- view$frame
  notes <- view$notes
  q <- res$qualifiers %||% list()
  q$za_sequence <- seq_txt
  q$za_truncated <- view$truncated
  lv <- res$levels
  form <- if (nrow(lv)) lv$code[1L] else NA_character_
  if (identical(form, "Lc")) {
    res$provisional_because <- unique(c(res$provisional_because, "forms:Lc"))
    notes <- c(notes, paste("Lichtenburg is named by van Huyssteen (2020) but is not in the AGIS key of 1991",
                            "(Hugo's decision Q1): provisional, with no family."))
    # v0.9.495 (Hugo, 2026-12-08, audit C8; decision 9): a provisional form
    # outside the 1991 key has evidence grade C at most (undecided families
    # keep the grade of their form)
    if (isTRUE(res$evidence_grade %in% c("A", "B"))) res$evidence_grade <- "C"
  }
  if (is.na(form)) {
    und <- any(startsWith(res$provisional_because %||% character(0), "forms:"))
    el <- view$elements
    run <- .za_topsoil_layers(view$x)
    lithosol <- !und && length(el) == 1L && identical(el[[1L]]$codes, "OA") && length(run) &&
                isTRUE(sum(view$x$thick[run]) < .za_thv("lithosol_topsoil") / 10)
    if (lithosol) {
      res$name <- "Rock and lithosols (a land class, not a soil form)"
      q$za_land_class <- "rock and lithosols"
      notes <- c(notes, "An orthic A under 100 mm thick over nothing diagnostic: the land class rock and lithosols, not a form (general rules; Q2).")
    } else if (!und) {
      nr <- .za_nearest_forms(view)
      q$za_nearest <- nr
      notes <- c(notes, sprintf("No form of 1991 has the sequence %s (Q2); the nearest: %s.", seq_txt,
                                paste(sprintf("%s (%s, %s)", nr$name, nr$code, nr$sequence), collapse = ", ")))
      # v0.9.495 (Hugo, 2026-12-08, audit A7, C9): a profile no form takes
      # is named so, with its nearest forms, not left with the name NA
      res$name <- sprintf("[Not classified in the South African soil classification (1991): no form has the sequence %s; nearest %s]",
                          seq_txt, paste(sprintf("%s (%s)", nr$name, nr$code), collapse = ", "))
    } else if (isTRUE(grepl(", or not classified]$", res$name)) && isTRUE(.za_always_a_form(view))) {
      # v0.9.495 (Hugo, 2026-12-08, audit A3): "or not classified" only
      # when some completion of the undecided layers gives no form (reading
      # of 0.9.402); when every completion gives one, the name lists the
      # candidates only. The sequences are read; the 500 mm tests of the
      # form pages are not (they choose between forms of one sequence).
      cand <- sub(", or not classified]$", "", sub("^\\[Undecided in the [^:]*: ", "", res$name))
      cand <- sub(", ([^,]*)$", " or \\1", cand)
      res$name <- sprintf("[Undecided in the South African soil classification (1991): %s]", cand)
      notes <- c(notes, "Every completion of the undecided layers gives a form of 1991: one of the candidates holds (A3).")
    }
  }
  tg <- unique(c(view$tags, unlist(fr$tags)))
  si <- sub("^stand_in:", "", grep("^stand_in:", tg, value = TRUE))
  if (length(si)) notes <- c(notes, sprintf("WRB or soilKey stand-ins for numbers of the 1991 book: %s (thresholds.yaml).",
                                            paste(si, collapse = ", ")))
  # v0.9.496 (Hugo, 2026-12-08, za-apedal; text of 1991 not on disk): a
  # layer left undecided by a red hue of chroma 1 or 2 is listed with its
  # colour as the open reading.
  orl <- which(is.na(fr$code) & vapply(fr$tags, function(t) "open_reading:red_chroma" %in% t, NA))
  if (length(orl))
    notes <- c(notes, sprintf(paste("Open reading (Hugo, 2026-12-08, text of 1991 not on disk): layer %s (%s) has a red hue with a moist",
                                    "chroma of 1 or 2; the red apedal B and its alternatives are left undecided until the 1991 text on its colour is checked."),
                              fr$horizon_idx[orl],
                              vapply(fr$horizon_idx[orl], function(i) .za_col_text(.za_colour(view$x, i, "moist")), "")))
  if (any(fr$route %in% "data"))
    notes <- c(notes, "Some layers are not named in the South African notation: their horizons come from soilKey's tests on the data (see identify_horizons(pedon, \"za1991\")).")
  q$za_horizons <- list(open = view$open, truncated = view$truncated, implicit = view$implicit,
                        notes = view$notes, tags = view$tags,
                        frame = fr[, intersect(c("horizon_idx", "designation", "code", "candidates", "route",
                                                 "data_code", "tags", "evidence"), names(fr))])
  res$qualifiers <- q
  # v0.9.359: the family, its partial code and the name of Q23
  if (!is.na(form) && !identical(form, "Lc")) {
    fn <- .za_family_notes(res, view, form)
    res <- fn$res
    notes <- c(notes, fn$notes)
  }
  if (length(notes)) res$warnings <- c(res$warnings, notes)
  res
}

#' Does every completion of the undecided horizons of a view give a form of
#' the key (v0.9.495, audit A3)? TRUE when each completion matches some form
#' (its match TRUE, or NA for a description that stops above 1500 mm),
#' FALSE when one matches none, NA when there are too many completions to
#' enumerate. The 500 mm tests of the form pages are not read.
#' @noRd
.za_always_a_form <- function(view, max_completions = 500L) {
  el <- view$elements
  if (!length(el)) return(FALSE)
  all_codes <- c(.za_tokens(), "")
  opts <- lapply(el, function(e) if (length(e$codes)) e$codes else all_codes)
  if (prod(lengths(opts)) > max_completions) return(NA)
  fs <- .za_forms()
  ix <- rep(1L, length(opts))
  repeat {
    v <- view
    v$elements <- lapply(seq_along(el), function(k) { e <- el[[k]]; e$codes <- opts[[k]][ix[k]]; e })
    hit <- FALSE
    for (f in fs) if (!isFALSE(.za_match_form(v, f)$passed)) { hit <- TRUE; break }
    if (!hit) return(FALSE)
    k <- length(ix)
    while (k > 0L) { if (ix[k] < length(opts[[k]])) { ix[k] <- ix[k] + 1L; break }; ix[k] <- 1L; k <- k - 1L }
    if (k == 0L) break
  }
  TRUE
}
