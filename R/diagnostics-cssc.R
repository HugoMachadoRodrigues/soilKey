# =============================================================================
# v0.9.267 -- diagnostics of the Canadian System of Soil Classification, 3rd
# edition (Soil Classification Working Group 1998), for its Key to Soil Orders
# (Ch 3, pp. 33-34) and the definitions it relies on (Ch 2).
#
# The Canadian keys are written largely in terms of horizon designations ("a
# Bt horizon", "Bm, Btj or Bfj horizons"), whose definitions in Ch 2 are partly
# quantitative. Each diagnostic here therefore reads the measured properties
# first and the surveyor's designations second (decision D12 of the national
# roadmap):
#   * properties decide when they can (podzolic B chemistry, the Bt clay
#     increase, the solonetzic B Ca/Na ratio, the chernozemic A, gley
#     colours), whether they pass or fail;
#   * the designations decide only what the properties leave open, and the
#     evidence records it (route = "designations");
#   * with neither, the result is NA.
# Designations are read in the Canadian notation only when the pedon's
# notation is Canadian (.cssc_notation(): declared, a Canadian site, or no
# sign of the FAO/USDA notation), or through their translation into it when
# the pedon declares the FAO notation (.cssc_from_fao(), v0.9.317); otherwise
# only properties are read.
# Depths in the keys are measured from the mineral surface, which the book
# uses without defining; it is read here as the top of the first mineral
# horizon below any L, F, H or O horizons.
#
# Choices where the text is silent or the key and a chapter differ are written
# in inst/rules/cssc3/readings.yaml. Names carry the _cssc suffix: the
# Canadian Chernozemic, Gleysolic or Luvisolic orders are not WRB's
# chernozem(), gleysol() or luvisol().
# =============================================================================

.CSSC_REF <- "Soil Classification Working Group (1998). The Canadian System of Soil Classification, 3rd ed."

.cssc_ref <- function(where) sprintf("%s %s", .CSSC_REF, where)

# Parsed designations of a pedon, or nothing (as if none were recorded) when
# they are not in the Canadian notation; designations declared in the FAO
# notation are read through their translation (.cssc_from_fao()).
.cssc_parsed <- function(pedon) {
  h <- pedon$horizons
  d <- h$designation %||% rep(NA_character_, nrow(h))
  notation <- .cssc_notation(d, pedon$site)
  parsed <- if (isTRUE(notation$translated)) notation$comps
            else if (notation$ok) .parse_designation_cssc(d)
            else rep(list(list()), nrow(h))
  list(parsed = parsed, notation = notation)
}

# Rows whose designations are read by their master letters only (another
# notation): every row when the notation is not read, the rows a declared FAO
# notation cannot translate, none otherwise. `notation` is the list
# .cssc_notation() returns, or its $ok.
.cssc_raw_rows <- function(notation, n) {
  if (is.list(notation) && !is.null(notation$raw)) return(rep_len(as.logical(notation$raw), n))
  ok <- if (is.list(notation)) notation$ok else notation
  rep(!isTRUE(ok), n)
}

# Horizons of a pedon with their parsed designations and depths below the
# mineral surface. A horizon is organic by its designation (O, L, F, H) or,
# without one, by more than 17 % organic C; anything else is mineral. In
# another notation the masters that mean the same everywhere are read: W
# (water) and R (rock) are never mineral horizons, and an O or H is organic
# unless its organic C says otherwise.
.cssc_horizons <- function(pedon) {
  h <- pedon$horizons
  pp <- .cssc_parsed(pedon)
  parsed <- pp$parsed
  mineral <- .cssc_is_mineral(parsed)
  organic_by_oc <- !is.na(h$oc_pct) & h$oc_pct > 17
  other <- substr(.cssc_other_masters(h$designation %||% rep(NA_character_, nrow(h)),
                                      pp$notation), 1L, 1L)
  mineral <- ifelse(!is.na(mineral), mineral,
             ifelse(other %in% c("W", "R"), FALSE,
             ifelse(other %in% c("O", "H") & is.na(h$oc_pct), FALSE, !organic_by_oc)))
  # the shallowest mineral horizon, whatever the order of the rows
  cand <- which(mineral & !is.na(h$top_cm))
  ms <- if (length(cand) == 0L) NA_real_ else min(h$top_cm[cand])
  list(h = h, parsed = parsed, notation = pp$notation, mineral = mineral,
       ms = ms, top_ms = h$top_cm - ms, bottom_ms = h$bottom_cm - ms,
       thick = h$bottom_cm - h$top_cm,
       desig_known = vapply(parsed, length, integer(1)) > 0L)
}

# Position of a Munsell hue on the hue circle, 0-100 (10R = 10, 5YR = 15,
# 10YR = 20, 10Y = 30, 5GY = 35); RP hues count as redder than R (negative).
.cssc_hue_pos <- function(hue) {
  vapply(as.character(hue), function(x) {
    p <- .munsell_hue_parts(x)
    if (is.na(p$family) || p$family == "N") return(NA_real_)
    off <- c(R = 0, YR = 10, Y = 20, GY = 30, G = 40, BG = 50, B = 60,
             PB = 70, P = 80, RP = -10)[[p$family]]
    off + p$number
  }, numeric(1), USE.NAMES = FALSE)
}

.cssc_is_neutral <- function(hue) {
  toupper(substr(trimws(as.character(hue)), 1, 1)) %in% "N"
}

.cssc_result <- function(name, passed, layers = integer(0), evidence = list(),
                         missing = character(0), where = "", notes = NA_character_) {
  DiagnosticResult$new(name = name, passed = passed, layers = as.integer(layers),
                       evidence = evidence, missing = unique(missing),
                       reference = .cssc_ref(where), notes = notes)
}

# Combine a property route and a designation route (each TRUE/FALSE/NA):
# the properties decide whenever they can, pass or fail; the designations
# decide only what the properties leave open.
.cssc_route <- function(by_props, by_desig) {
  if (isTRUE(by_props)) return(list(passed = TRUE, route = "properties"))
  if (identical(by_props, FALSE)) return(list(passed = FALSE, route = "properties"))
  if (isTRUE(by_desig)) return(list(passed = TRUE, route = "designations"))
  if (identical(by_desig, FALSE)) return(list(passed = FALSE, route = "designations"))
  list(passed = NA, route = "none")
}

# Three-valued any(): TRUE if any is TRUE, NA if none is TRUE and some is NA.
.any3 <- function(x) {
  if (any(x %in% TRUE)) TRUE else if (anyNA(x)) NA else FALSE
}

# Runs of adjacent rows in depth order where `keep` is TRUE; a gap in the
# record (a top below the deepest bottom of the run so far) ends a run.
.cssc_run_groups <- function(x, keep) {
  ord <- order(x$h$top_cm)
  top <- x$h$top_cm; bot <- x$h$bottom_cm
  out <- list(); cur <- integer(0)
  for (i in ord) {
    deepest <- if (length(cur)) suppressWarnings(max(bot[cur], na.rm = TRUE)) else -Inf
    gap <- length(cur) && !is.na(top[i]) && is.finite(deepest) && top[i] > deepest + 0.01
    if (gap) { out[[length(out) + 1L]] <- cur; cur <- integer(0) }
    if (isTRUE(keep[i])) cur <- c(cur, i)
    else { if (length(cur)) out[[length(out) + 1L]] <- cur; cur <- integer(0) }
  }
  if (length(cur)) out[[length(out) + 1L]] <- cur
  out
}

# The depth a run spans (overlapping rows are not counted twice); NA when a
# row has no depth.
.cssc_run_span <- function(x, r) {
  top <- x$h$top_cm[r]; bot <- x$h$bottom_cm[r]
  if (anyNA(top) || anyNA(bot)) NA_real_ else max(bot) - min(top)
}

# Runs of adjacent horizons in depth order, three-valued: TRUE when a run of
# rows that certainly qualify (TRUE in `ok`) is at least `min_cm` thick and
# begins within `max_top_cm` of the mineral surface (any depth when NULL);
# NA when a run of rows that may qualify (TRUE or NA) could be (a row of
# unknown thickness may go on, a run of unknown top may begin there);
# FALSE otherwise. The runs are formed before the depth limit is applied, so
# a run that begins within the limit counts with its parts below it.
# $rows: the rows of the certain runs that pass; $maybe_rows: the rows of
# the runs that may pass. With `need`, a run passes only when it holds one
# of those rows, and may pass when it holds one of them or of `maybe_need`.
.cssc_run_test <- function(x, ok, min_cm, max_top_cm = NULL, need = NULL,
                           maybe_need = integer(0)) {
  top_ok <- function(r) {
    if (is.null(max_top_cm)) return(TRUE)
    t <- x$top_ms[r[1L]]
    if (is.na(t)) NA else t <= max_top_cm
  }
  sure <- .cssc_run_groups(x, ok %in% TRUE)
  pass <- vapply(sure, function(r) {
    th <- .cssc_run_span(x, r); if (is.na(th)) th <- sum(x$thick[r], na.rm = TRUE)
    th >= min_cm && isTRUE(top_ok(r)) && (is.null(need) || any(r %in% need))
  }, logical(1))
  maybe <- .cssc_run_groups(x, !(ok %in% FALSE))
  could <- vapply(maybe, function(r) {
    long <- anyNA(x$thick[r]) || .cssc_run_span(x, r) >= min_cm
    long && !identical(top_ok(r), FALSE) &&
      (is.null(need) || any(r %in% c(need, maybe_need)))
  }, logical(1))
  list(passed = if (any(pass)) TRUE else if (any(could)) NA else FALSE,
       rows = sort(unlist(sure[pass])), maybe_rows = sort(unlist(maybe[could])))
}

# Buried horizons (b) that are not diagnostic of the soil at the surface (audit
# R8): all of them, unless the profile is truncated and the shallowest mineral
# horizon is itself a buried one.
.cssc_not_diagnostic <- function(x) {
  b <- .cssc_buried_rows(x) %in% TRUE
  first <- which(x$mineral & !is.na(x$h$top_cm) & x$h$top_cm <= x$ms + 0.01)
  if (length(first) && all(b[first])) rep(FALSE, length(b)) else b
}

# The Bm status of rows in another notation: a Bw is one (Table 6), any other
# row keeps the status given (NA where it cannot be read).
.cssc_foreign_bw <- function(x, bm) {
  raw <- .cssc_raw_master(x)
  w <- !is.na(raw) & raw == "B" & grepl("w", .cssc_other_suffix(x)) & x$mineral
  bm[w] <- TRUE
  bm
}

# Depth covered by a set of rows, overlapping rows counted once: $cm over the
# rows with both depths, $open when a row lacks one (it may add more).
.cssc_cover <- function(x, rows) {
  rows <- rows[!is.na(rows)]
  top <- x$h$top_cm[rows]; bot <- x$h$bottom_cm[rows]
  ok <- !is.na(top) & !is.na(bot) & bot > top
  open <- any(is.na(top) | is.na(bot))
  if (!any(ok)) return(list(cm = 0, open = open))
  iv <- cbind(top[ok], bot[ok])[order(top[ok]), , drop = FALSE]
  cm <- 0; s0 <- iv[1, 1]; e0 <- iv[1, 2]
  if (nrow(iv) > 1L) for (k in 2:nrow(iv)) {
    if (iv[k, 1] <= e0) e0 <- max(e0, iv[k, 2])
    else { cm <- cm + e0 - s0; s0 <- iv[k, 1]; e0 <- iv[k, 2] }
  }
  list(cm = cm + e0 - s0, open = open)
}

# Rows of every run of adjacent qualifying horizons (TRUE in `ok`, in depth
# order) that is at least `min_cm` thick; a row of unknown thickness adds
# nothing.
.cssc_run_rows_all <- function(x, ok, min_cm) {
  ord <- order(x$h$top_cm); out <- integer(0); cur <- integer(0)
  flush <- function() if (length(cur) && sum(x$thick[cur], na.rm = TRUE) >= min_cm) cur else integer(0)
  for (i in ord) {
    if (isTRUE(ok[i])) cur <- c(cur, i) else { out <- c(out, flush()); cur <- integer(0) }
  }
  sort(c(out, flush()))
}

# Total thickness of runs of adjacent qualifying horizons (TRUE in `ok`);
# returns the largest run and its rows.
.cssc_runs <- function(ok, thick) {
  best <- 0; best_rows <- integer(0); cur <- 0; cur_rows <- integer(0)
  for (i in seq_along(ok)) {
    if (isTRUE(ok[i]) && !is.na(thick[i])) {
      cur <- cur + thick[i]; cur_rows <- c(cur_rows, i)
      if (cur > best) { best <- cur; best_rows <- cur_rows }
    } else {
      cur <- 0; cur_rows <- integer(0)
    }
  }
  list(thickness = best, rows = best_rows)
}


# ---- Bt horizon (Ch 2, p. 15) ----------------------------------------------

#' Bt horizon (CSSC)
#'
#' A B horizon of illuvial clay at least 5 cm thick: by properties, the clay
#' increase over the eluvial horizon above (at least 3 percentage points when
#' that horizon has less than 15 % clay, a ratio of 1.2 between 15 and 40 %,
#' 8 points above 40 %, the limits of USDA's argillic horizon) together with
#' clay films; otherwise a strong t in the designation (Bt, Btg, Bnt; not
#' Btj). The clay-increase test does not apply to a designated Bt with no
#' eluvial horizon above it (a truncated soil, or only an Ap above) or across
#' a lithologic discontinuity, where the book accepts clay skins alone
#' (criterion 5); there the designation decides.
#'
#' Each horizon is decided on its own, by its properties when they decide and
#' otherwise by its designation; adjacent Bt horizons are then added up
#' towards the 5 cm (.cssc_run_test), and a Bt "within" a depth is a run
#' that begins there. By properties a horizon is compared only with the
#' mineral horizons above it; it fails when its clay and the clay of every
#' mineral horizon above are recorded and show no increase, or when its clay
#' films are recorded as absent, and is undecided otherwise. The first
#' mineral horizon has nothing to be compared with. A buried Bt is not one,
#' except in a truncated profile (.cssc_not_diagnostic). In sandy soils (loamy
#' sand or coarser between the Bt layers, within 150 cm) lamellae thinner than
#' 5 cm make a Bt when they add to more than 10 cm in the upper 150 cm
#' (criterion 2).
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_top_cm Upper boundary within this depth below the mineral
#'   surface, or \code{NULL} for any depth.
#' @noRd
bt_horizon_cssc <- function(pedon, max_top_cm = NULL) {
  x <- .cssc_horizons(pedon); h <- x$h; n <- nrow(h)
  raw <- .cssc_raw_master(x); osfx <- .cssc_other_suffix(x)
  # a B by designation (in another notation by its master letter), or a
  # horizon with no designation; organic layers are not
  is_b <- .cssc_is(x$parsed, "B")
  is_b <- ifelse(!is.na(is_b), is_b, ifelse(!is.na(raw), raw == "B", NA))
  b_or_unknown <- (is.na(is_b) | is_b) & x$mineral & !.cssc_not_diagnostic(x)
  films <- tolower(trimws(as.character(h$clay_films_amount)))
  has_films <- ifelse(is.na(films) | !nzchar(films), NA,
                      !films %in% c("none", "absent", "0", "no"))
  # the clay increase over the eluvial horizon above (Ch 2, p. 15, criterion
  # 1), with USDA's argillic limits; a horizon is compared only with mineral
  # horizons above it
  clay <- h$clay_pct
  eluvial <- (.cssc_is(x$parsed, "A", "e", "any") %in% TRUE) | (raw %in% "E")
  undesignated <- !x$desig_known & is.na(raw)
  above_of <- function(i) which(x$mineral & !is.na(h$bottom_cm) & !is.na(h$top_cm[i]) &
                                  h$bottom_cm <= h$top_cm[i] + 0.01)
  increase <- function(above, here) {
    if (above < 15) here - above >= 3 else if (above < 40) here / above >= 1.2
    else here - above >= 8
  }
  props <- vapply(seq_len(n), function(i) {
    if (!b_or_unknown[i]) return(FALSE)
    if (identical(has_films[i], FALSE)) return(FALSE)
    above <- above_of(i)
    if (length(above) == 0L) return(FALSE)
    # the horizon it is compared with is the eluvial one (or one that may be
    # eluvial); with none designated, any mineral horizon above. The limits
    # only get harder as that clay rises, so the lowest clay recorded decides
    # a pass, and a fail once every such clay is recorded.
    ref <- above[eluvial[above] | undesignated[above]]
    if (length(ref) == 0L) ref <- above
    if (is.na(clay[i])) return(NA)
    known <- ref[!is.na(clay[ref])]
    if (length(known) == 0L) return(NA)
    if (increase(min(clay[known]), clay[i])) has_films[i]
    else if (length(known) == length(ref)) FALSE else NA
  }, logical(1))
  # by designation: a strong t on a B (Bt, Btg, Bnt; not Btj); in another
  # notation, where t also means illuvial clay, a B carrying a t; a horizon
  # with no designation may be one
  bt <- .cssc_is(x$parsed, "B", "t", weak = "no")
  bt <- ifelse(!is.na(bt), bt, ifelse(!is.na(raw), raw == "B" & grepl("t", osfx), NA))
  bt[!x$mineral | .cssc_not_diagnostic(x)] <- FALSE
  known <- x$desig_known | !is.na(raw)
  # criterion 5: a designated Bt with no eluvial horizon above it, or across
  # a discontinuity, is not put to the clay-increase test; the clay skins it
  # then rests on must not be recorded as absent
  roman <- vapply(x$parsed, function(cmp) if (length(cmp)) cmp[[1]]$roman else "", "")
  # in another notation a discontinuity is an Arabic number before the master
  other_disc <- sub("^([0-9]*).*$", "\\1", trimws(as.character(h$designation)))
  roman <- ifelse(x$desig_known, roman, ifelse(is.na(other_disc), "", other_disc))
  # (a discontinuity between the eluvial horizon and the Bt: no eluvial
  # horizon above in the Bt's own material)
  for (r in which(bt %in% TRUE)) {
    above <- which(!is.na(h$bottom_cm) & h$bottom_cm <= h$top_cm[r] + 0.01)
    elu <- above[eluvial[above]]
    if (!any(roman[elu] == roman[r]) && !identical(has_films[r], FALSE)) props[r] <- NA
  }
  # each horizon by its properties when they decide, otherwise by its designation
  row <- ifelse(!is.na(props), props, bt)
  rt <- .cssc_run_test(x, row, 5, max_top_cm)
  lam <- if (isTRUE(rt$passed)) NULL else .cssc_lamellae(x, row, max_top_cm)
  if (!is.null(lam)) {
    if (isTRUE(lam$passed)) { rt$passed <- TRUE; rt$rows <- lam$rows }
    else rt$passed <- NA
  }
  by_props <- .cssc_run_test(x, props, 5, max_top_cm)$passed
  by_desig <- if (!any(known)) NA else .cssc_run_test(x, bt, 5, max_top_cm)$passed
  label <- function(src) if (!length(src) || all(src)) "properties"
                        else if (!any(src)) "designations" else "properties+designations"
  route <- if (is.na(rt$passed)) "none"
           else if (isTRUE(rt$passed)) label(!is.na(props[rt$rows]))
           else label(!is.na(props[b_or_unknown]))
  miss <- if (is.na(rt$passed)) c("clay_pct", "clay_films_amount", "designation")
          else character(0)
  .cssc_result("bt_horizon_cssc", rt$passed, rt$rows,
               list(route = route, by_properties = by_props,
                    by_designations = by_desig, notation = x$notation$why,
                    maybe_rows = setdiff(rt$maybe_rows, rt$rows),
                    by_properties_rows = props, rows_status = row,
                    lamellae = isTRUE(lam$passed)),
               miss, "Ch 2, p. 15 (suffix t); Ch 3 key, p. 34")
}

# Clay lamellae (Ch 2, p. 15, criterion 2): two or more separate runs of
# certain Bt rows that add to more than 10 cm in the upper 150 cm of the
# mineral soil, the first within max_top_cm when there is one, in a sandy
# soil: the other mineral horizons down to 150 cm are loamy sand or coarser
# (silt + 2 x clay of 30 % or less). NULL when there are no such lamellae;
# $passed TRUE, or NA when no texture is recorded.
.cssc_lamellae <- function(x, row, max_top_cm = NULL) {
  in150 <- x$mineral & !is.na(x$top_ms) & x$top_ms < 150
  r <- which(row %in% TRUE & in150 & !is.na(x$bottom_ms))
  if (length(r) < 2L) return(NULL)
  if (!is.null(max_top_cm) && min(x$top_ms[r]) > max_top_cm) return(NULL)
  runs <- Filter(length, .cssc_run_groups(x, seq_along(row) %in% r))
  # the depth the lamellae cover, clipped at 150 cm, a band recorded twice
  # counted once
  iv <- cbind(x$top_ms[r], pmin(x$bottom_ms[r], 150))
  iv <- iv[iv[, 2] > iv[, 1], , drop = FALSE]
  iv <- iv[order(iv[, 1]), , drop = FALSE]
  cm <- 0
  if (nrow(iv)) {
    s0 <- iv[1, 1]; e0 <- iv[1, 2]
    if (nrow(iv) > 1L) for (k in 2:nrow(iv)) {
      if (iv[k, 1] <= e0) e0 <- max(e0, iv[k, 2])
      else { cm <- cm + e0 - s0; s0 <- iv[k, 1]; e0 <- iv[k, 2] }
    }
    cm <- cm + e0 - s0
  }
  if (length(runs) < 2L || cm <= 10) return(NULL)
  other <- which(in150 & !(row %in% TRUE))
  sand <- x$h$sand_pct[other]; clay <- x$h$clay_pct[other]
  coarse <- 100 - sand + clay <= 30          # silt + 2 x clay
  coarse <- coarse[!is.na(coarse)]
  if (!length(coarse)) return(list(passed = NA, rows = r))
  if (all(coarse)) list(passed = TRUE, rows = r) else NULL
}



# ---- Podzolic B horizon (Ch 2, pp. 13-14, 17) -------------------------------

# Per-layer reading of podzolic B material (Ch 2, pp. 13-14 and 17), used by
# the Podzolic order and its great groups. By properties: bh, bhf and bf are
# the Bh, Bhf and Bf chemistries with the colour of the definition, on B
# horizons (or horizons without a designation), each TRUE, FALSE or NA;
# any = podzolic B material of either kind. By designations: strong h, hf or
# f suffixes on B horizons.
.cssc_podzolic_layers <- function(x) {
  h <- x$h
  is_b <- .cssc_is(x$parsed, "B")
  # in another notation the master letter tells a B from an A, E, C or O;
  # organic layers are never podzolic B material
  raw <- .cssc_raw_master(x)
  is_b <- ifelse(!is.na(is_b), is_b, ifelse(!is.na(raw), raw == "B", NA))
  buried <- .cssc_not_diagnostic(x)
  b_or_unknown <- (is.na(is_b) | is_b) & x$mineral & !buried
  oc <- h$oc_pct; fe <- h$fe_pyro_pct; al <- h$al_pyro_pct; clay <- h$clay_pct
  val <- h$munsell_value_moist; chr <- h$munsell_chroma_moist
  pos <- .cssc_hue_pos(h$munsell_hue_moist)
  # sands: 85 % sand or more; with no sand recorded, clay above 15 % rules them
  # out and the limit (0.4 or 0.6 % Al + Fe) is otherwise open
  sands <- ifelse(!is.na(h$sand_pct), h$sand_pct >= 85,
                  ifelse(!is.na(clay) & clay > 15, FALSE, NA))
  # colour: black, or 10YR or redder with chroma > 3 or value <= 3
  black <- !is.na(val) & !is.na(chr) & val <= 2.5 & chr <= 2
  colour <- ifelse(black, TRUE,
            ifelse(is.na(pos) | is.na(val) | is.na(chr), NA,
                   pos <= 20 & (chr > 3 | val <= 3)))
  # A chemistry is decided when all its values are recorded; before that only
  # a pyrophosphate value that fails decides it (audit R3: a low or high
  # organic C alone leaves the designation to decide).
  # Bh chemistry (three-valued), with moist value and chroma <= 3 (Ch 10)
  bh <- ifelse(!is.na(fe) & fe >= 0.3, FALSE, ifelse(is.na(oc) | is.na(fe), NA,
               oc > 1 & fe < 0.3 & (fe == 0 | oc / fe >= 20)))
  bh <- ifelse(bh %in% TRUE & !is.na(val) & !is.na(chr), val <= 3 & chr <= 3,
               ifelse(bh %in% TRUE, NA, bh))
  # Bf/Bhf chemistry (three-valued); the last limit has three choices in Ch 10
  # (p. 108): Fe of 0.3 % or more, C / Fe below 20, or value or chroma above 3
  # (read here, else a B could be neither a Bh nor a Bf)
  alfe <- al + fe
  alfe_ok <- ifelse(alfe >= 0.6, TRUE, ifelse(alfe < 0.4, FALSE, sands))
  light <- .cssc_or3v(val > 3, chr > 3)
  fe_ok <- .cssc_or3v(fe >= 0.3 | (fe > 0 & oc / fe < 20), light)
  bf <- ifelse(alfe_ok %in% FALSE, FALSE,
        ifelse(is.na(oc) | is.na(fe) | is.na(al) | is.na(clay), NA,
               .cssc_and3v(.cssc_and3v(oc > 0.5 & (clay == 0 | alfe / clay > 0.05), alfe_ok),
                           fe_ok)))
  # by designation: strong h, hf or f on a B; in another notation a Bs or Bh
  # (any podzolic kind, but not the Bh or Bhf of the great groups)
  osfx <- .cssc_other_suffix(x)
  oth <- ifelse(!is.na(raw), raw == "B" & !is.na(osfx) & grepl("[sh]", gsub("ss|se", "", osfx)), NA)
  d_any <- .cssc_is(x$parsed, "B", "h", "no") | .cssc_is(x$parsed, "B", "hf", "no") |
           .cssc_is(x$parsed, "B", "f", "no")
  d_any <- ifelse(!is.na(d_any), d_any, oth)
  # the colour rules a designated Bh, Bhf or Bf out only once its chemistry is
  # known (audit R2: Ch 10 waives it for B that meet the chemical limits)
  layer <- function(chem) {
    off <- colour %in% FALSE & !(is.na(chem) & d_any %in% TRUE)
    ifelse(!b_or_unknown, FALSE,
           ifelse(chem %in% FALSE | off, FALSE,
                  ifelse(chem %in% TRUE & colour %in% TRUE, TRUE, NA)))
  }
  chem_any <- ifelse(bh %in% TRUE | bf %in% TRUE, TRUE,
                     ifelse(is.na(bh) | is.na(bf), NA, FALSE))
  # the chemistry a designated horizon is put to is that of its letter, so a
  # pyrophosphate value that fails decides a Bf, Bhf or Bh
  is_f <- .cssc_or3v(.cssc_is(x$parsed, "B", "f", "no"), .cssc_is(x$parsed, "B", "hf", "no"))
  is_h <- .cssc_is(x$parsed, "B", "h", "no")
  chem_any[is_f %in% TRUE & bf %in% FALSE & !(bh %in% TRUE)] <- FALSE
  chem_any[is_h %in% TRUE & bh %in% FALSE & !(bf %in% TRUE)] <- FALSE
  bhf_chem <- ifelse(bf %in% TRUE, ifelse(is.na(oc), NA, oc > 5), bf)
  diag <- function(d) { d[buried] <- FALSE; d }
  list(any = layer(chem_any), bh = layer(bh), bhf = layer(bhf_chem),
       d_any = diag(d_any),
       d_bh = diag(.cssc_is(x$parsed, "B", "h", "no")),
       d_bhf = diag(.cssc_is(x$parsed, "B", "hf", "no")))
}

# At least `min_cm` of one kind of podzolic material (props_kind and
# desig_kind name elements of .cssc_podzolic_layers()), properties first.
.cssc_podzolic_run <- function(x, props_kind, desig_kind, min_cm = 10) {
  L <- .cssc_podzolic_layers(x)
  ok <- L[[props_kind]]
  # by designation; a mineral horizon with no designation may be one
  dk <- L[[desig_kind]]
  dk[!x$mineral] <- FALSE
  # each layer by its chemistry and colour when they decide, otherwise by its
  # designation; then adjacent layers are added up (.cssc_run_test)
  row <- ifelse(!is.na(ok), ok, dk)
  rt <- .cssc_run_test(x, row, min_cm)
  pt <- .cssc_run_test(x, ok, min_cm)
  known <- x$desig_known | !is.na(.cssc_raw_master(x))
  by_desig <- if (!any(known)) NA else .cssc_run_test(x, dk, min_cm)$passed
  src <- !is.na(ok[if (isTRUE(rt$passed)) rt$rows else which(x$mineral)])
  route <- if (is.na(rt$passed)) "none"
           else if (!length(src) || all(src)) "properties"
           else if (!any(src)) "designations" else "properties+designations"
  run <- .cssc_runs(ok %in% TRUE, ifelse(is.na(x$thick), 0, x$thick))
  drun <- .cssc_runs(dk %in% TRUE, ifelse(is.na(x$thick), 0, x$thick))
  list(passed = rt$passed, route = route, by_props = pt$passed,
       by_desig = by_desig, rows = rt$rows,
       thickness_properties = run$thickness, thickness_designations = drun$thickness)
}

#' Podzolic B horizon (CSSC)
#'
#' At least 10 cm of Bh, Bhf or Bf material. By properties, each layer meets
#' one of the two chemistries of p. 17: Bh (organic C > 1 %, pyrophosphate Fe
#' < 0.3 %, organic C / pyrophosphate Fe >= 20, moist value and chroma <= 3)
#' or Bf/Bhf (organic C > 0.5 %, pyrophosphate Al + Fe >= 0.6 %, or 0.4 % in
#' sands, (Al + Fe) / clay > 0.05, and pyrophosphate Fe >= 0.3 % or organic C
#' / pyrophosphate Fe < 20), with the moist colour of the definition: black,
#' or hue 10YR or redder with chroma above 3 or value 3 or less. Otherwise
#' strong h, hf or f suffixes on B horizons totalling 10 cm.
#' @noRd
podzolic_b_cssc <- function(pedon) {
  x <- .cssc_horizons(pedon)
  r <- .cssc_podzolic_run(x, "any", "d_any")
  miss <- if (is.na(r$passed)) c("oc_pct", "fe_pyro_pct", "al_pyro_pct", "clay_pct",
                                 "munsell_value_moist", "designation")
          else character(0)
  .cssc_result("podzolic_b_cssc", r$passed, r$rows,
               list(route = r$route, by_properties = r$by_props,
                    by_designations = r$by_desig, notation = x$notation$why,
                    thickness_properties = r$thickness_properties,
                    thickness_designations = r$thickness_designations),
               miss, "Ch 2, pp. 13-14 and 17; Ch 10, p. 108")
}


# ---- Solonetzic B horizon (Ch 2, p. 17) -------------------------------------

#' Solonetzic B horizon (CSSC)
#'
#' A B horizon with exchangeable Ca / Na <= 10, prismatic or columnar
#' structure and a hard to extremely hard dry consistence; otherwise a strong
#' n in a B designation (Bn, Bnt). Each mineral B horizon (or horizon with no
#' designation) is decided on its own, by its properties when they decide and
#' otherwise by its designation; a moist consistence says nothing of the dry
#' one, and a buried B is not one (.cssc_not_diagnostic).
#' @noRd
solonetzic_b_cssc <- function(pedon) {
  x <- .cssc_horizons(pedon); h <- x$h
  raw <- .cssc_raw_master(x)
  is_b <- .cssc_is(x$parsed, "B")
  is_b <- ifelse(!is.na(is_b), is_b, ifelse(!is.na(raw), raw == "B", NA))
  # the first mineral horizon with no designation stands for the A
  surface <- !x$desig_known & is.na(raw) & !is.na(x$top_ms) & abs(x$top_ms) < 0.01
  can_be <- !(is_b %in% FALSE) & x$mineral & !.cssc_not_diagnostic(x) & !surface
  ratio <- ifelse(!is.na(h$na_cmol) & h$na_cmol > 0 & !is.na(h$ca_cmol),
                  h$ca_cmol / h$na_cmol,
                  ifelse(!is.na(h$na_cmol) & h$na_cmol == 0, Inf, NA_real_))
  st <- tolower(as.character(h$structure_type))
  prism <- ifelse(is.na(h$structure_type), NA, grepl("prism|column", st))
  # the dry classes only (a moist "firm" leaves the dry consistence open)
  rr <- tolower(trimws(as.character(h$rupture_resistance)))
  hard <- ifelse(rr %in% c("hard", "very hard", "extremely hard", "rigid", "very rigid"), TRUE,
          ifelse(rr %in% c("loose", "soft", "slightly hard", "moderately hard"), FALSE, NA))
  ok <- ifelse(!can_be, FALSE,
        ifelse((!is.na(ratio) & ratio > 10) | prism %in% FALSE | hard %in% FALSE, FALSE,
        ifelse(!is.na(ratio) & prism %in% TRUE & hard %in% TRUE, TRUE, NA)))
  bn <- .cssc_is(x$parsed, "B", "n", weak = "no")
  # in another notation n on a B means the same (Table 6: Bn = Bn)
  bn <- ifelse(!is.na(bn), bn, ifelse(!is.na(raw) & raw == "B",
                                      grepl("n", .cssc_other_suffix(x)), bn))
  bn[!can_be] <- FALSE
  row <- ifelse(!is.na(ok), ok, bn)
  passed <- .any3(row)
  src <- !is.na(ok[if (isTRUE(passed)) which(row %in% TRUE) else which(can_be)])
  route <- if (is.na(passed)) "none" else if (!length(src) || any(src) && all(src)) "properties"
           else if (!any(src)) "designations" else "properties+designations"
  .cssc_result("solonetzic_b_cssc", passed, which(row %in% TRUE),
               list(route = route, by_properties = .any3(ok),
                    by_designations = if (!any(x$desig_known)) NA else any(bn %in% TRUE),
                    notation = x$notation$why, ca_na_ratio = ratio, rows_status = row),
               if (is.na(passed)) c("ca_cmol", "na_cmol", "structure_type",
                                    "rupture_resistance", "designation")
               else character(0),
               "Ch 2, p. 17; Ch 12, p. 122")
}


# ---- Vertic and slickenside horizons (Ch 2, pp. 15-17; Ch 13, p. 131) -------

#' Vertic and slickenside horizons (CSSC Vertisolic order)
#'
#' A vertic horizon (a strong v in a designation; the book gives no
#' measurable limit) and a slickenside horizon (ss in a designation, or
#' common, many or continuous slickensides: more than two) whose top lies
#' within \code{max_top_cm} of the mineral surface. Slickensides recorded as
#' absent or few on every horizon within that depth rule the order out even
#' without designations. The FAO notation has no letter for the vertic
#' horizon, so a B or BC translated from it leaves the v open.
#' @noRd
vertisolic_cssc <- function(pedon, max_top_cm = 100) {
  x <- .cssc_horizons(pedon); h <- x$h
  in_depth <- !is.na(x$top_ms) & x$top_ms <= max_top_cm
  vert <- .cssc_has_suffix(x$parsed, "v", weak = "no")
  ss_desig <- .cssc_has_suffix(x$parsed, "ss", weak = "any") %in% TRUE
  sl <- tolower(trimws(as.character(h$slickensides)))
  ss_prop <- ifelse(is.na(h$slickensides), NA, sl %in% c("common", "many", "continuous"))
  ss_here <- ifelse(ss_desig, TRUE, ss_prop)
  has_ss <- .any3(ss_here[in_depth])
  # the FAO notation has no letter for the vertic horizon: a translated B or
  # BC leaves it open (NA)
  has_v <- if (any(vert %in% TRUE)) TRUE
           else if (!any(x$desig_known) || anyNA(vert[x$desig_known])) NA else FALSE
  passed <- if (identical(has_ss, FALSE) || identical(has_v, FALSE)) FALSE
            else if (isTRUE(has_ss) && isTRUE(has_v)) TRUE else NA
  .cssc_result("vertisolic_cssc", passed,
               which((vert %in% TRUE) | (ss_here %in% TRUE & in_depth)),
               list(route = if (any(ss_prop %in% TRUE)) "properties+designations"
                            else "designations",
                    notation = x$notation$why,
                    vertic_horizon = has_v, slickenside_horizon = has_ss),
               if (is.na(passed)) c("designation", "slickensides") else character(0),
               "Ch 2, pp. 15-17; Ch 3 key, p. 34; Ch 13, p. 131")
}


# ---- Gleying (Ch 3 key E, p. 34; Ch 7, p. 81) -------------------------------

# Gley colours per layer (Ch 3 key E, p. 34), TRUE, FALSE or NA, on every
# layer whatever its depth or kind; see gleying_cssc() for the clauses.
.cssc_gley_colours <- function(h) {
  neutral <- .cssc_is_neutral(h$munsell_hue_moist)
  pos <- .cssc_hue_pos(h$munsell_hue_moist)
  chroma <- ifelse(neutral & is.na(h$munsell_chroma_moist), 0, h$munsell_chroma_moist)
  value <- h$munsell_value_moist
  contrast <- tolower(trimws(as.character(h$mottle_contrast)))
  redox <- h$redoximorphic_features_pct
  mottles_known_absent <- (!is.na(redox) & redox == 0) | contrast %in% c("none", "absent")
  prominent <- ifelse(contrast %in% "prominent", TRUE,
               ifelse(contrast %in% c("faint", "distinct") | mottles_known_absent, FALSE, NA))
  dist_prom <- ifelse(contrast %in% c("distinct", "prominent"), TRUE,
               ifelse(contrast %in% "faint" | mottles_known_absent, FALSE, NA))
  red <- !is.na(pos) & pos <= 15
  colour_known <- (neutral | !is.na(pos)) & !is.na(chroma)
  clause <- function(cond, extra = TRUE) ifelse(cond %in% FALSE, FALSE,
                                         ifelse(cond %in% TRUE, extra, NA))
  a <- clause((neutral | (!red & !is.na(pos))) & chroma <= 1,
              ifelse(is.na(value), NA, value >= 4))
  b <- clause(!is.na(pos) & pos >= 17.5 & pos <= 20 & chroma <= 2, prominent)
  cc <- clause(!is.na(pos) & pos > 20 & pos <= 30 & chroma <= 3, prominent)
  d <- !is.na(pos) & pos > 30
  rr <- clause(red, ifelse(is.na(redox), NA, redox >= 2) & dist_prom)
  out <- ifelse(!colour_known, NA,
                ifelse(a %in% TRUE | b %in% TRUE | cc %in% TRUE | d | rr %in% TRUE, TRUE,
                       ifelse(is.na(a) | is.na(b) | is.na(cc) | is.na(rr), NA, FALSE)))
  # rows gleyed by clause a alone (chroma 1 or less, no mottles needed), and
  # among them those another clause may still pass (mottles unknown)
  a_only <- out %in% TRUE & a %in% TRUE & !(b %in% TRUE) & !(cc %in% TRUE) &
            !d & !(rr %in% TRUE)
  attr(out, "a_only") <- a_only
  attr(out, "others_open") <- a_only & (is.na(b) | is.na(cc) | is.na(rr))
  out
}

# Gley colours of each horizon with the proviso of clause a: chromas of 1 or
# less count only "in materials that develop higher chromas under oxidizing
# conditions" (Ch 3 key E, p. 34), which the colour alone cannot show. A
# horizon gleyed by clause a alone is therefore gleyed when its designation
# says so (a strong g, in the Canadian notation or another one) and not when
# it is designated without one: the describer has judged whether its low
# chroma comes from reduction or from the material (a pale calcareous C, a
# grey parent material). With no designation it is gleyed, unless it holds
# carbonates (2 % CaCO3 or more, whose pale colours need not come from
# reduction), and then undecided. A horizon designated without g whose
# mottles are unknown stays undecided: prominent mottles would pass clause b
# or c whatever its designation.
.cssc_gley_by_colour <- function(x) {
  h <- x$h
  col <- .cssc_gley_colours(h)
  a_only <- attr(col, "a_only")
  g_can <- .cssc_has_suffix(x$parsed, "g", weak = "no")
  osfx <- .cssc_other_suffix(x)
  g_oth <- ifelse(!is.na(osfx), grepl("g", osfx), NA)
  g <- ifelse(!is.na(g_can), g_can, g_oth)
  calcareous <- !is.na(h$caco3_pct) & h$caco3_pct >= 2
  open <- attr(col, "others_open")
  out <- as.logical(col)
  out[a_only] <- ifelse(g[a_only] %in% TRUE, TRUE,
                 ifelse(g[a_only] %in% FALSE, ifelse(open[a_only], NA, FALSE),
                 ifelse(calcareous[a_only], NA, TRUE)))
  out
}

#' Gleysolic gleying features (CSSC)
#'
#' A horizon whose upper boundary is within \code{max_top_cm} of the mineral
#' surface, other than an Ah, Ap or Ae (as Ch 7 specifies; an
#' Ae or E over 20 cm thick reaching below 60 cm still counts; an
#' undesignated surface horizon is taken for the A; when the surface A is
#' more than 50 cm thick, the mineral horizon right below it is tested
#' instead), whose moist colours show reduction: chroma <= 1 in a grey matrix
#' (value 4 or more) of a material that develops higher chromas when oxidised
#' (\code{.cssc_gley_by_colour}); or, in hues 10YR and 7.5YR, chroma <= 2 with
#' prominent mottles; or, in hues yellower than 10YR, chroma <= 3 with
#' prominent mottles; or a hue bluer than 10Y; or, in red materials (hue 5YR
#' or redder), distinct or prominent mottles covering at least 2 \%. A
#' neutral hue (N) has chroma 0. Unknown colours or mottle contrast leave a
#' horizon undecided by its colours; such a horizon is then read from its own
#' designation (a strong g or gf), and stays undecided when it has none.
#'
#' In a soil with a Bt horizon within 50 cm (a Luvisolic soil), the gley
#' colours must be in the Bt: Ch 7 (p. 83) classifies such a soil as a Luvic
#' Gleysol when they occur in the Btg within 50 cm, and as a Gleyed subgroup of
#' the Luvisolic order when they occur only in the Aeg or below 50 cm. A
#' gleyed run of horizons that holds part of the Bt is enough. A soil with a
#' solonetzic B (a Bn or Bnt) is left out of this rule: Ch 7 (p. 83) places
#' it in the Gleysolic order by its gleying. When the Bt is undecided, each
#' way its undecided horizons may go is tried (\code{.cssc_gley_bt_open}).
#' @noRd
gleying_cssc <- function(pedon, max_top_cm = 50) {
  gr <- .cssc_gley_rows(pedon, max_top_cm)
  x <- gr$x
  n <- nrow(x$h)
  if (gr$thick_a) {
    # a surface A over 50 cm thick: the run must begin with the horizon below it
    b <- gr$below
    after <- if (is.na(b)) rep(FALSE, n)
             else seq_len(n) == b | (gr$eligible & !is.na(x$h$top_cm) & x$h$top_cm > x$h$top_cm[b])
    lim <- if (is.na(b)) max_top_cm else x$top_ms[b]
  } else {
    after <- gr$eligible
    lim <- max_top_cm
  }
  ok <- ifelse(after, gr$row, FALSE)
  # runs of gleyed horizons whose top is within the limit; no minimum
  # thickness (Ch 7's 10 cm is not in the key, and the depth recorded for the
  # deepest horizon is often only the sampling depth)
  ok_props <- ifelse(after, gr$gley, FALSE)
  none <- list(passed = NA, rows = integer(0))
  # the Luvisolic note of Ch 7 (p. 83): with a Bt within 50 cm, the gley
  # colours must be in it; a soil with a solonetzic B (Bn, Bnt) is Gleysolic
  # by its gleying wherever it is (the Solonetzic note, p. 83)
  bt50 <- sz <- NULL
  if (!identical(.cssc_run_test(x, ok, 0, lim)$passed, FALSE) ||
      !identical(.cssc_run_test(x, ok_props, 0, lim)$passed, FALSE)) {
    bt50 <- bt_horizon_cssc(pedon, max_top_cm = 50)
    if (!identical(bt50$passed, FALSE)) sz <- solonetzic_b_cssc(pedon)
  }
  decide <- function(okv) {
    general <- .cssc_run_test(x, okv, 0, lim)
    if (identical(general$passed, FALSE) || is.null(bt50) || identical(bt50$passed, FALSE))
      return(general)
    in_bt <- if (isTRUE(bt50$passed)) {
               .cssc_run_test(x, okv, 0, lim, need = bt50$layers,
                              maybe_need = bt50$evidence$maybe_rows %||% integer(0))
             } else .cssc_gley_bt_open(x, okv, lim, general, bt50)
    if (is.null(sz) || isTRUE(sz$passed)) general
    else if (identical(sz$passed, FALSE)) in_bt
    else if (identical(in_bt$passed, general$passed)) general
    else none
  }
  res <- decide(ok)
  passed <- res$passed
  gl <- if (isTRUE(passed)) res$rows else which(ok %in% TRUE)
  by_props <- decide(ok_props)$passed
  tested <- after & !is.na(x$top_ms) & x$top_ms <= lim
  route <- if (isTRUE(passed)) {
             if (any(gr$gley[gl] %in% TRUE)) "properties" else "designations"
           } else if (identical(passed, FALSE)) {
             if (all(!is.na(gr$gley[tested]))) "properties" else "designations"
           } else "none"
  .cssc_result("gleying_cssc", passed, gl,
               list(route = route, by_properties = by_props,
                    bt_within_50 = if (is.null(bt50)) NA else bt50$passed,
                    solonetzic_b = if (is.null(sz)) NA else sz$passed,
                    notation = x$notation$why),
               if (is.na(passed)) c("munsell_hue_moist", "munsell_chroma_moist",
                                    "munsell_value_moist", "mottle_contrast",
                                    "designation", "clay_pct")
               else character(0),
               "Ch 3 key E, p. 34; Ch 7, pp. 81-83")
}

# The Bt rule of gleying_cssc() when the Bt itself is undecided: each way
# its undecided horizons may go is tried (up to 2^max_open of them) and the
# gleying is decided only when every way agrees; with more undecided
# horizons, it passes only if no run that may be a Bt (5 cm or more from
# within 50 cm) lies outside the gleyed runs that pass, and is undecided
# otherwise.
.cssc_gley_bt_open <- function(x, ok, lim, general, bt50, max_open = 10L) {
  status <- bt50$evidence$rows_status
  none <- list(passed = NA, rows = integer(0))
  if (is.null(status)) return(none)
  open <- which(is.na(status))
  if (length(open) > max_open) {
    outside <- ifelse(seq_along(status) %in% general$rows, FALSE, status)
    if (isTRUE(general$passed) && identical(.cssc_run_test(x, outside, 5, 50)$passed, FALSE))
      return(general)
    return(none)
  }
  out <- NULL
  for (k in seq_len(2^length(open)) - 1L) {
    s <- status
    s[open] <- bitwAnd(k, as.integer(2^(seq_along(open) - 1L))) > 0L
    bt <- .cssc_run_test(x, s, 5, 50)
    # with the Bt's own thickness or top unknown, there may be no Bt, or any
    # run that may be one may be it
    rs <- if (identical(bt$passed, FALSE)) list(general)
          else if (isTRUE(bt$passed)) list(.cssc_run_test(x, ok, 0, lim, need = bt$rows))
          else c(list(general),
                 lapply(Filter(function(r) any(r %in% bt$maybe_rows),
                               .cssc_run_groups(x, s %in% TRUE)),
                        function(r) .cssc_run_test(x, ok, 0, lim, need = r)))
    for (r in rs) {
      if (is.na(r$passed)) return(none)
      if (is.null(out)) out <- r
      else if (!identical(out$passed, r$passed)) return(none)
    }
  }
  out
}

# The horizons gleying_cssc() tests and, for each, whether it is gleyed: by
# its colours when they decide, otherwise by its own designation (a strong g
# or gf, when it is designated), otherwise NA. Deciding horizon by horizon
# keeps a horizon with no data from being read as not gleyed, and a horizon
# with unknown colours from overriding measured ones elsewhere.
.cssc_gley_rows <- function(pedon, max_top_cm = 50) {
  x <- .cssc_horizons(pedon); h <- x$h
  d <- trimws(as.character(h$designation %||% rep(NA_character_, nrow(h))))
  other_full <- .cssc_other_masters(d, x$notation)
  other <- substr(other_full, 1L, 1L)
  other[nchar(other_full) > 1L] <- NA_character_   # transitions (AB, BC) are neither
  # buried horizons (b), in the Canadian notation or another one
  buried <- (.cssc_has_suffix(x$parsed, "b", weak = "any") %in% TRUE) |
            (!is.na(other_full) & grepl("^[0-9]*[A-Z]+[a-z0-9]*b", .cssc_other_case(d)))
  # an FAO A translated with its h open is an Ah or an Ap all the same (it is
  # not an E)
  ahp <- ((.cssc_is(x$parsed, "A", "h", "any") | .cssc_is(x$parsed, "A", "p", "any")) %in% TRUE) |
         .cssc_a_h_open(x$parsed)
  ae  <- (.cssc_is(x$parsed, "A", "e", "any") %in% TRUE) | (other %in% "E")
  # an Ae (or an E) more than 20 cm thick reaching below 60 cm is tested
  deep_ae <- ae & !is.na(x$thick) & x$thick > 20 & !is.na(x$bottom_ms) & x$bottom_ms > 60
  excluded <- ahp | (ae & !deep_ae) | (other %in% "A")
  # a surface horizon with no designation stands for the A
  undesignated <- !x$desig_known & is.na(other_full)
  surface_undes <- x$mineral & undesignated & !is.na(x$top_ms) & abs(x$top_ms) < 0.01
  excluded <- excluded | surface_undes
  # the surface A (adjacent Ah and Ap horizons from the mineral surface, an A
  # in another notation, or the undesignated surface horizon taken for it; a
  # buried A does not count): when it is more than 50 cm thick, the mineral
  # horizon right below it is tested instead, whatever it is (Ch 7, p. 81),
  # a gap in the record allowed
  a_row <- ((ahp | other %in% "A") & !buried) | surface_undes
  ord <- order(h$top_cm)
  a_cm <- 0; a_base <- x$ms
  if (!is.na(x$ms)) {
    for (i in ord) {
      if (is.na(h$top_cm[i]) || h$top_cm[i] < x$ms - 0.01 || !x$mineral[i]) next
      if (!a_row[i] || !isTRUE(abs(h$top_cm[i] - a_base) < 0.01) || is.na(h$bottom_cm[i])) break
      a_cm <- a_cm + x$thick[i]; a_base <- h$bottom_cm[i]
    }
  }
  in_depth <- !is.na(x$top_ms) & x$top_ms <= max_top_cm
  eligible <- !excluded & x$mineral
  cand <- in_depth & eligible
  below <- NA_integer_
  if (a_cm > 50) {
    nxt <- which(x$mineral & !is.na(h$top_cm) & h$top_cm >= a_base - 0.01)
    below <- if (length(nxt)) nxt[which.min(h$top_cm[nxt])] else NA_integer_
    cand <- seq_len(nrow(h)) %in% below
  }
  gley <- .cssc_gley_by_colour(x)
  g <- .cssc_has_suffix(x$parsed, "g", weak = "no")
  # the key reads the colours of ped surfaces, and of the matrix only where
  # peds are lacking (p. 34); a record does not say which it holds, so a
  # colour that fails leaves a strong g open and the g decides (audit R1)
  gley[g %in% TRUE & gley %in% FALSE] <- NA
  row <- ifelse(!is.na(gley), gley, ifelse(x$desig_known, g %in% TRUE, NA))
  list(x = x, cand = cand, eligible = eligible, thick_a = a_cm > 50, below = below,
       gley = gley, g = g, row = row)
}



# ---- Organic order (Ch 3 key B, pp. 33-34) ----------------------------------

# Master letters of designations written in another notation (FAO/USDA),
# which the Canadian reading leaves aside; callers read only the masters
# that mean the same in every notation. All NA when the designations are
# read as Canadian.
# A designation written all in capitals in another notation ("BHS", "2BT1",
# "AP") is read as its master and lowercase suffixes ("Bhs", "2Bt1", "Ap");
# a transition (two of A, B, C, E) keeps both letters ("BCT" is "BCt", "BC"
# stays "BC").
.cssc_other_case <- function(d) {
  core <- gsub("[^A-Za-z]", "", sub("/.*$", "", d))
  caps <- !is.na(d) & nchar(core) > 1L & !grepl("[a-z]", core)
  d[caps] <- vapply(d[caps], function(s) {
    i <- regexpr("[A-Z]", s)
    # a Roman numeral before a master (IIC, IIIBT) is a discontinuity
    i <- i + attr(regexpr("^(IX|IV|V?I{0,3})(?=[ABCEHORLFW])", substring(s, i), perl = TRUE),
                  "match.length") * grepl("^(IX|IV|V?I{1,3}|V)(?=[ABCEHORLFW])", substring(s, i), perl = TRUE)
    k <- if (grepl("^[ABCE][ABCE]", substring(s, i))) i + 1L else i
    paste0(substr(s, 1L, k), tolower(substring(s, k + 1L)))
  }, character(1))
  d
}

.cssc_other_masters <- function(designation, notation) {
  n <- length(designation)
  raw <- .cssc_raw_rows(notation, n)
  if (!any(raw)) return(rep(NA_character_, n))
  d <- .cssc_other_case(trimws(as.character(designation)))
  d <- sub("^[0-9]+", "", sub("/.*$", "", d))
  # a Roman numeral before the master (IIC)
  d <- sub("^(IX|IV|V?I{1,3}|V)(?=[ABCEHORLFW])", "", d, perl = TRUE)
  m <- regmatches(d, regexec("^([A-Z]+)", d))
  vapply(seq_len(n), function(i) {
    if (!raw[i] || is.na(d[i]) || length(m[[i]]) < 2L) NA_character_ else m[[i]][2L]
  }, character(1))
}

# Kinds of layers for the Organic order and its great groups. Organic: more
# than 17 % organic C or, without organic C, an O, L, F or H designation in
# the Canadian notation. Rock (R) and water (W). In another notation, an A,
# B, C or E master is mineral, R rock and W water (L there is a limnic layer
# and is not read as folic).
.cssc_layer_kinds <- function(h, pp) {
  parsed <- pp$parsed
  master_in <- function(set) vapply(parsed, function(comps) {
    if (length(comps) == 0L) return(NA)
    any(vapply(comps, function(cmp)
      all(strsplit(cmp$master, "")[[1]] %in% set), logical(1)))
  }, logical(1))
  other <- .cssc_other_masters(h$designation %||% rep(NA_character_, nrow(h)),
                               pp$notation)
  rock <- (master_in("R") %in% TRUE) | (other %in% "R")
  water <- (master_in("W") %in% TRUE) | (other %in% "W")
  o_desig <- master_in(c("O", "L", "F", "H"))
  o_desig[is.na(o_desig) & (substr(other, 1L, 1L) %in% c("A", "B", "C", "E") | rock | water)] <- FALSE
  list(organic = ifelse(!is.na(h$oc_pct), h$oc_pct > 17, o_desig),
       folic = master_in(c("L", "F", "H")) %in% TRUE, rock = rock, water = water)
}

#' Organic soil (CSSC Key to Soil Orders, item B)
#'
#' Option 1: organic horizons (organic C > 17 %, or O, L, F, H designations)
#' from the surface to 60 cm when the surface layer is fibric (rubbed fibre
#' >= 40 % or, unmeasured, an Of; bulk density below 0.075 g/cm3), to 40 cm
#' when it is mesic or humic; folic material (L, F, H) to more than 40 cm, or
#' at least 10 cm when a lithic contact (R) follows, any mineral layer between
#' them being thinner than 20 cm and less than half the folic thickness. A
#' folic surface layer lying directly on an O horizon is litter over peat:
#' the peat limits then apply too, to the organic material from the top of
#' that O horizon, whose kind is the surface kind. Option 2, only
#' when a mineral layer starts within 40 cm of the surface: more than 40 cm
#' of organic material in the upper 80 cm, and at least 40 cm of it under a
#' surface mineral layer when there is one. A layer of unknown organic status
#' leaves the order undecided when it could change the answer.
#' @noRd
organic_soil_cssc <- function(pedon) {
  h <- pedon$horizons
  if (nrow(h) == 0L) return(.cssc_result("organic_soil_cssc", FALSE, where = "Ch 3, p. 33"))
  pp <- .cssc_parsed(pedon); parsed <- pp$parsed
  lk <- .cssc_layer_kinds(h, pp)
  organic <- lk$organic; folic <- lk$folic; rock <- lk$rock
  thick <- h$bottom_cm - h$top_cm
  top0 <- min(h$top_cm, na.rm = TRUE)
  ord <- order(h$top_cm)
  ord <- ord[!is.na(h$top_cm[ord])]
  if (length(ord) == 0L) return(.cssc_result("organic_soil_cssc", NA,
                                             missing = "top_cm", where = "Ch 3, p. 33"))
  s <- ord[1L]
  # where continuous organic material starting at position k0 ends; with
  # accept, layers of unknown organic status continue it
  col_end <- function(k0, accept) {
    depth <- h$top_cm[ord[k0]]
    for (k in seq.int(k0, length(ord))) {
      i <- ord[k]
      ok <- isTRUE(organic[i]) || (accept && is.na(organic[i]))
      if (!ok || !isTRUE(h$top_cm[i] <= depth + 0.01)) break
      # an organic layer with no bottom depth may go on indefinitely
      if (is.na(h$bottom_cm[i])) return(if (accept) Inf else depth)
      depth <- max(depth, h$bottom_cm[i])
    }
    depth
  }
  cont <- col_end(1L, FALSE) - top0
  surf_folic <- isTRUE(folic[s])
  # the peat surface layer: the surface horizon, or the layer right under a
  # folic (L, F, H) surface layer when it may be peat (litter over peat)
  n_folic <- sum(cumprod(folic[ord]))
  peat_k <- if (!surf_folic) 1L
            else if (n_folic < length(ord) && !(organic[ord[n_folic + 1L]] %in% FALSE) &&
                     !folic[ord[n_folic + 1L]]) n_folic + 1L
            else NA_integer_
  peat_row <- if (is.na(peat_k)) NA_integer_ else ord[peat_k]
  # the kind of surface organic material (Ch 3, p. 33): measured rubbed fibre
  # first, then the designation, then the bulk density
  surf_fibric <- NA
  if (!is.na(peat_row)) {
    fib <- h$fiber_content_rubbed_pct[peat_row]; bd <- h$bulk_density_g_cm3[peat_row]
    surf_fibric <- if (!is.na(fib)) fib >= 40
                   else if (.cssc_is(parsed[peat_row], "O", "f", "any") %in% TRUE) TRUE
                   else if (.cssc_is(parsed[peat_row], "O", "m", "any") %in% TRUE ||
                            .cssc_is(parsed[peat_row], "O", "h", "any") %in% TRUE) FALSE
                   else if (!is.na(bd)) bd < 0.075 else NA
    if (isTRUE(surf_fibric) && !is.na(bd) && bd >= 0.075) surf_fibric <- FALSE
  }
  peat_test <- function(cm) {
    if (is.na(cm)) return(NA)
    need <- if (isTRUE(surf_fibric)) 60 else if (identical(surf_fibric, FALSE)) 40
            else if (cm >= 60) 60 else if (cm < 40) 40 else NA
    if (is.na(need)) NA else cm >= need
  }
  by_peat <- if (is.na(peat_k)) FALSE else {
    from <- h$top_cm[peat_row]
    lo <- peat_test(col_end(peat_k, FALSE) - from)
    # an open organic layer is read as possibly organic all the way down
    hi_end <- col_end(peat_k, TRUE)
    hi <- if (is.infinite(hi_end)) peat_test(1e6) else peat_test(hi_end - from)
    if (identical(lo, hi)) lo else NA
  }
  # option 1
  b1 <- if (identical(organic[s], FALSE)) FALSE
        else if (surf_folic) {
          # with Canadian designations, an undesignated layer that may be
          # organic can continue the folic run (it may be an F or H)
          desig <- vapply(parsed, length, integer(1)) > 0L
          may_folic <- folic | (!desig & !(organic %in% FALSE) & !rock & !lk$water)
          n_hi <- if (any(desig)) sum(cumprod(may_folic[ord])) else n_folic
          by_run <- function(n_run) {
            folic_cm <- sum(thick[ord[seq_len(n_run)]])
            mineral_cm <- 0; on_rock <- FALSE; unknown_between <- FALSE
            for (i in ord[seq_along(ord) > n_run]) {
              if (rock[i]) { on_rock <- TRUE; break }
              if (identical(organic[i], FALSE)) mineral_cm <- mineral_cm + thick[i]
              else if (is.na(organic[i])) {
                unknown_between <- TRUE; mineral_cm <- mineral_cm + thick[i]
              } else break
            }
            over_rock <- function(rock_here) {
              if (!rock_here) return(FALSE)
              .and3(folic_cm >= 10,
                    .any3(c(mineral_cm == 0, mineral_cm < 20 && folic_cm > 2 * mineral_cm)))
            }
            lo <- .any3(c(folic_cm > 40, over_rock(on_rock && !unknown_between)))
            hi <- .any3(c(folic_cm > 40, over_rock(on_rock)))
            if (identical(lo, hi)) lo else NA
          }
          f_lo <- by_run(n_folic); f_hi <- by_run(n_hi)
          by_folic <- if (identical(f_lo, f_hi)) f_lo else NA
          if (isTRUE(by_folic) || isTRUE(by_peat)) TRUE
          else if (is.na(by_folic) || is.na(by_peat)) NA else FALSE
        } else by_peat
  # option 2: a mineral layer within 40 cm of the surface
  mineral_within_40 <- any(organic %in% FALSE & !is.na(h$top_cm) & h$top_cm - top0 <= 40)
  in80 <- pmax(0, pmin(h$bottom_cm, top0 + 80) - pmax(h$top_cm, top0))
  # a layer with no bottom depth may fill the rest of the upper 80 cm
  open80 <- ifelse(is.na(in80) & !is.na(h$top_cm) & h$top_cm < top0 + 80,
                   top0 + 80 - pmax(h$top_cm, top0), 0)
  in80[is.na(in80)] <- 0
  org80 <- sum(in80[organic %in% TRUE])
  org80_hi <- org80 + sum(open80[!(organic %in% FALSE)]) + sum(in80[is.na(organic)])
  # 2a (a mineral layer at the surface): the layer is every mineral horizon
  # down to the first organic one, thinner than 40 cm, and the organic horizons
  # below it total 40 cm, whatever lies between them; nothing more is asked
  # (audit R27). 2b (mineral layers below an organic surface): organic material
  # in more than 40 of the upper 80 cm.
  at_surface <- identical(organic[s], FALSE)
  b2 <- if (at_surface) {
    cover <- 0; k <- 1L
    while (k <= length(ord) && identical(organic[ord[k]], FALSE)) { cover <- cover + thick[ord[k]]; k <- k + 1L }
    below <- ord[seq_along(ord) >= k]
    org_below <- organic[below] %in% TRUE
    sure_cm <- sum(thick[below][org_below], na.rm = TRUE)
    maybe_cm <- if (anyNA(thick[below][!(organic[below] %in% FALSE)])) Inf
                else sum(thick[below][!(organic[below] %in% FALSE)])
    # an unknown layer below the cover may be mineral and extend it
    cover_hi <- 0; j <- 1L
    while (j <= length(ord) && !isTRUE(organic[ord[j]])) { cover_hi <- cover_hi + thick[ord[j]]; j <- j + 1L }
    if (is.na(cover)) (if (length(below) == 0L) FALSE else NA)
    else if (cover >= 40) FALSE
    else if (sure_cm >= 40) (if (isTRUE(cover_hi < 40)) TRUE else NA)
    else if (maybe_cm >= 40) NA else FALSE
  } else .and3(mineral_within_40,
               if (org80 > 40) TRUE else if (org80_hi > 40) NA else FALSE)
  unknown <- all(is.na(organic))
  passed <- if (isTRUE(b1) || isTRUE(b2)) TRUE
            else if (unknown || is.na(b1) || is.na(b2)) NA else FALSE
  .cssc_result("organic_soil_cssc", passed, which(organic %in% TRUE),
               list(route = if (any(!is.na(h$oc_pct))) "properties" else "designations",
                    notation = pp$notation$why,
                    organic_from_surface_cm = cont, organic_in_upper_80_cm = org80,
                    surface_fibric = surf_fibric, surface_folic = surf_folic),
               if (is.na(passed)) c("oc_pct", "designation", "fiber_content_rubbed_pct",
                                    "bulk_density_g_cm3") else character(0),
               "Ch 3 key B, pp. 33-34; Ch 2, pp. 17-20; Ch 9, p. 97")
}


# ---- Cryosolic order (Ch 3 key A, p. 33) ------------------------------------

#' Permafrost for the Cryosolic order (CSSC)
#'
#' Permafrost (a horizon at or below 0 C, or a z suffix in the Canadian
#' notation) within 100 cm of the surface, or within 200 cm when the pedon is
#' strongly cryoturbated (a y suffix). As in USDA's
#' \code{permafrost_within_usda()}, the absence of any sign of permafrost is
#' read as none, with \code{permafrost_temp_C} listed as missing.
#' @noRd
cryosolic_cssc <- function(pedon) {
  h <- pedon$horizons
  pp <- .cssc_parsed(pedon)
  z <- .cssc_has_suffix(pp$parsed, "z", weak = "any") %in% TRUE
  y <- any(.cssc_has_suffix(pp$parsed, "y", weak = "any") %in% TRUE)
  frozen <- (!is.na(h$permafrost_temp_C) & h$permafrost_temp_C <= 0) | z
  limit <- if (y) 200 else 100
  rows <- which(frozen & !is.na(h$top_cm) & h$top_cm - min(h$top_cm, na.rm = TRUE) <= limit)
  .cssc_result("cryosolic_cssc", length(rows) > 0L, rows,
               list(route = if (any(!is.na(h$permafrost_temp_C))) "properties" else "designations",
                    notation = pp$notation$why, cryoturbated = y, depth_limit_cm = limit),
               if (all(is.na(h$permafrost_temp_C)) && length(rows) == 0L)
                 "permafrost_temp_C" else character(0),
               "Ch 3 key A, p. 33; Ch 2, p. 16 (y, z); Ch 6, p. 73")
}


# ---- Chernozemic A horizon (Ch 2, p. 16) -------------------------------------

# Soil climate of the chernozemic A (criterion 7): mean annual soil
# temperature >= 0 C and a moisture subclass drier than humid. Read from the
# site fields mean_annual_soil_temp_C and soil_moisture_subclass (CSSC
# vocabulary, Table 4, p. 143; the aquic subclasses belong to a separate
# scale and leave the criterion undecided); failing those, approximated from
# the USDA soil_temperature_regime (pergelic or gelic fails) and
# soil_moisture_regime (aridic, torric, ustic or xeric passes; perudic fails;
# udic and aquic, which straddle the Canadian subhumid-humid limit or lie on
# the other scale, leave it undecided).
.cssc_chernozemic_climate <- function(site) {
  t <- suppressWarnings(as.numeric(site$mean_annual_soil_temp_C %||% NA)[1L])
  temp_ok <- if (!is.na(t)) t >= 0 else {
    r <- tolower(as.character(site$soil_temperature_regime %||% NA)[1L])
    if (is.na(r)) NA else if (grepl("pergelic|gelic", r)) FALSE else TRUE
  }
  m <- gsub("[^a-z]", "", tolower(as.character(site$soil_moisture_subclass %||% NA)[1L]))
  if (!is.na(m) && !nzchar(m)) m <- NA_character_
  moist_ok <- if (!is.na(m)) {
    if (m %in% c("subhumid", "semiarid", "subarid", "arid")) TRUE
    else if (m %in% c("humid", "perhumid")) FALSE else NA
  } else {
    r <- tolower(as.character(site$soil_moisture_regime %||% NA)[1L])
    if (is.na(r)) NA
    else if (grepl("arid|torric|ustic|xeric", r)) TRUE
    else if (grepl("perudic", r)) FALSE else NA
  }
  list(passed = if (identical(temp_ok, FALSE) || identical(moist_ok, FALSE)) FALSE
                else if (isTRUE(temp_ok) && isTRUE(moist_ok)) TRUE else NA,
       temperature = temp_ok, moisture = moist_ok)
}

# Exchange data of the chernozemic A as read by criterion 6: negative
# amounts and pH values outside 0-14 are no data, and the KCl-extractable Al
# stands in for the exchangeable Al.
.cssc_exchange <- function(h, rows) {
  nonneg <- function(v) ifelse(!is.na(v) & v >= 0, v, NA_real_)
  ph <- function(v) ifelse(!is.na(v) & v > 0 & v <= 14, v, NA_real_)
  col <- function(nm) h[[nm]][rows] %||% rep(NA_real_, length(rows))
  al <- nonneg(col("al_cmol"))
  list(ca = nonneg(col("ca_cmol")), mg = nonneg(col("mg_cmol")), k = nonneg(col("k_cmol")),
       na = nonneg(col("na_cmol")), al = ifelse(is.na(al), nonneg(col("al_kcl_cmol")), al),
       ecec = nonneg(col("ecec_cmol")), cec = nonneg(col("cec_cmol")),
       bs = nonneg(col("bs_pct")), cacl2 = ph(col("ph_cacl2")), h2o = ph(col("ph_h2o")))
}

# Base saturation by a neutral (unbuffered) salt, the measure criterion 6 of
# the chernozemic A names (Ch 2, p. 16), as a range per horizon: $lo and $hi
# bound the value; a horizon with nothing that bounds it is NA and, as for
# the other properties of the A, left out of the mean.
#   * The sum of Ca, Mg, K and Na over the effective CEC (ecec_cmol) is the
#     value; with a base missing it is a lower bound.
#   * The sum of the four bases over that sum plus the exchangeable Al
#     (al_cmol, or al_kcl_cmol) is an upper bound (the exchangeable H is
#     left out); with nothing else, the lower bound is 0.
#   * The base saturation at pH 7 (bs_pct, or the bases over cec_cmol, a
#     CEC buffered at pH 7, whichever is higher) is a lower bound: the CEC
#     at the soil's own pH, below 7, is smaller.
#   * A pH (CaCl2) of 5.5 or more, or without it a pH in water of 6.0 or
#     more, places it above 80 %: the book reads a high base saturation from
#     that pH (Ch 4), and exchangeable Al, the acidity an unbuffered salt
#     extracts, is negligible there.
# Bounds that contradict each other, like the bad values .cssc_exchange()
# drops, are read as no data.
.cssc_bs_neutral_salt <- function(h, rows) {
  if (length(rows) == 0L) return(list(lo = numeric(0), hi = numeric(0)))
  e <- .cssc_exchange(h, rows)
  b <- cbind(e$ca, e$mg, e$k, e$na)
  n_known <- rowSums(!is.na(b))
  sb <- ifelse(n_known > 0L, rowSums(b, na.rm = TRUE), NA_real_)
  all_b <- n_known == 4L
  ecec <- e$ecec; cec <- e$cec; al <- e$al
  e_ecec <- ifelse(!is.na(sb) & !is.na(ecec) & ecec > 0, pmin(100 * sb / ecec, 100), NA_real_)
  exact <- all_b & !is.na(e_ecec)
  e_al <- ifelse(all_b & !is.na(al) & sb + al > 0, 100 * sb / (sb + al), NA_real_)
  bs_cec <- ifelse(!is.na(sb) & !is.na(cec) & cec > 0, 100 * sb / cec, NA_real_)
  bs7 <- suppressWarnings(pmax(e$bs, bs_cec, na.rm = TRUE))
  bs7 <- pmin(bs7, 100)
  cacl2 <- e$cacl2; w <- e$h2o
  ph_high <- ifelse(!is.na(cacl2), cacl2 >= 5.5, !is.na(w) & w >= 6.0)
  lo_cand <- cbind(e_ecec, bs7, ifelse(ph_high, 80 + 1e-6, NA_real_))
  lo <- suppressWarnings(apply(lo_cand, 1L, function(v) if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)))
  hi <- ifelse(!is.na(e_al), e_al, 100)
  lo <- ifelse(is.na(lo) & !is.na(e_al), 0, lo)
  lo <- ifelse(exact, e_ecec, lo); hi <- ifelse(exact, e_ecec, hi)
  # contradictory data are read as no data
  conflict <- !is.na(lo) & lo > hi
  lo[conflict] <- NA_real_
  hi[is.na(lo)] <- NA_real_
  list(lo = unname(lo), hi = unname(hi))
}

#' Chernozemic A horizon (CSSC)
#'
#' The Ah, Ahe or Ap at the mineral surface (or the uppermost mineral horizon
#' when there are no designations) meeting the seven criteria of Ch 2, p. 16:
#' at least 10 cm thick; dry value < 5.5, moist value < 3.5 and moist chroma <
#' 3.5; at least one value unit darker than the parent material (the IC: the
#' lowest C of the first material, when its colour is recorded); organic C
#' 1-17 % and C:N < 17; base saturation (neutral salt) > 80 % with Ca the
#' dominant cation (\code{.cssc_bs_neutral_salt}: measured on the effective
#' CEC, or bounded from below by the base saturation at pH 7 or by the pH and
#' from above by the bases over the bases plus the exchangeable Al);
#' not massive and hard nor single-grained when that is recorded; and a soil
#' climate of at least 0 C and drier than humid.
#' @noRd
chernozemic_a_cssc <- function(pedon) {
  x <- .cssc_horizons(pedon); h <- x$h
  if (is.na(x$ms)) return(.cssc_result("chernozemic_a_cssc", NA,
                                       missing = c("designation", "oc_pct"),
                                       where = "Ch 2, p. 16"))
  ahp <- .cssc_is(x$parsed, "A", "h", "any") | .cssc_is(x$parsed, "A", "p", "any")
  # a buried A (b) is not part of it, as for the surface A (audit A17)
  ahp[.cssc_buried_rows(x)] <- FALSE
  ord <- order(h$top_cm)
  rows <- integer(0); depth <- x$ms
  for (i in ord) {
    if (is.na(h$top_cm[i]) || h$top_cm[i] < x$ms) next
    a_here <- if (is.na(ahp[i])) length(rows) == 0L else ahp[i]
    if (isTRUE(a_here) && isTRUE(abs(h$top_cm[i] - depth) < 0.01)) {
      rows <- c(rows, i); depth <- h$bottom_cm[i]
    } else break
  }
  if (length(rows) == 0L) {
    return(.cssc_result("chernozemic_a_cssc", if (!any(x$desig_known)) NA else FALSE,
                        evidence = list(route = "designations",
                                        reason = "no Ah, Ahe or Ap at the mineral surface"),
                        missing = if (!any(x$desig_known)) "designation" else character(0),
                        where = "Ch 2, p. 16"))
  }
  # thickness-weighted means; a horizon with no bottom (the deepest) has an
  # unknown weight, so the criteria are read with it weighing nothing and
  # weighing everything, and decided only where both agree
  w0 <- pmax(0, x$thick[rows]); open_a <- anyNA(w0)
  thick <- sum(w0, na.rm = TRUE)
  # the parent material: the lowest C of the first material (IC), not a IIC
  is_c <- .cssc_is(x$parsed, "C", weak = "any")
  # in another notation, a C master with no discontinuity before it (an
  # Arabic number, or a Roman one other than I)
  d_oth <- trimws(as.character(h$designation))
  disc <- grepl("^[0-9]", d_oth) | grepl("^(II|III|IV|V|VI|VII|VIII|IX|X)[A-Z]", d_oth)
  is_c <- ifelse(!is.na(is_c), is_c, .cssc_raw_master(x) %in% "C" & !disc)
  roman <- vapply(x$parsed, function(cmp) if (length(cmp)) cmp[[1]]$roman else "", "")
  ic <- which(is_c %in% TRUE & roman %in% c("", "I"))
  ic <- if (length(ic)) ic[length(ic)] else NA_integer_
  st <- tolower(as.character(h$structure_type[rows]))
  rr <- tolower(as.character(h$rupture_resistance[rows]))
  # each threshold is read on its own (a mean moves monotonically between the
  # two weights), then the criteria join them three-valued
  bsn <- .cssc_bs_neutral_salt(h, rows)
  ex <- .cssc_exchange(h, rows)
  atoms <- function(w) {
    wmean <- function(v) { ok <- !is.na(v) & w > 0
      if (!any(ok)) NA_real_ else sum(v[ok] * w[ok]) / sum(w[ok]) }
    lt <- function(a, b) if (is.na(a) || is.na(b)) NA else a < b
    val_dry <- wmean(h$munsell_value_dry[rows]); val_moist <- wmean(h$munsell_value_moist[rows])
    chr_moist <- wmean(h$munsell_chroma_moist[rows])
    oc <- wmean(h$oc_pct[rows]); n <- wmean(h$n_total_pct[rows])
    bs_lo <- wmean(bsn$lo); bs_hi <- wmean(bsn$hi); ca <- wmean(ex$ca)
    others <- c(mg = wmean(ex$mg), k = wmean(ex$k), na = wmean(ex$na), al = wmean(ex$al))
    pv <- if (is.na(ic)) NA_real_ else h$munsell_value_moist[ic]
    # part of the A with no dry value may hold any: a range (audit R30)
    c(list(vd = if (anyNA(h$munsell_value_dry[rows])) NA else lt(val_dry, 5.5), vm = lt(val_moist, 3.5), cm = lt(chr_moist, 3.5),
           darker = if (is.na(pv) || is.na(val_moist)) NA else val_moist <= pv - 1,
           oc_lo = if (is.na(oc)) NA else oc >= 1, oc_hi = if (is.na(oc)) NA else oc <= 17,
           cn = if (is.na(oc) || is.na(n) || n <= 0) NA else oc / n < 17,
           bs = if (is.na(bs_lo)) NA else if (bs_lo > 80) TRUE
                else if (bs_hi <= 80) FALSE else NA),
      # Ca the dominant cation: undecided without Ca or Mg (audit R29); K, Na
      # and Al not recorded are read as not above it
      Map(function(o, nm) if (is.na(ca) || (is.na(o) && nm == "mg")) NA
                          else if (is.na(o)) TRUE else ca >= o, others, names(others)))
  }
  at <- if (!open_a) atoms(w0) else {
    light <- ifelse(is.na(w0), 0, w0); heavy <- ifelse(is.na(w0), 1e6, w0)
    ab <- atoms(heavy)
    if (sum(light) == 0) ab else Map(function(a, b) if (identical(a, b)) a else NA, atoms(light), ab)
  }
  pc <- list(
    colour = .and3(at$vd, at$vm, at$cm),
    darker_than_parent = at$darker,
    organic_c = .and3(at$oc_lo, at$oc_hi),
    c_to_n = at$cn,
    base_saturation = .and3(at$bs, at$mg, at$k, at$na, at$al))
  crit <- c(list(thickness = if (thick >= 10) TRUE else if (open_a) NA else FALSE),
            pc,
            list(not_massive_or_loose = !any(grepl("single", st)) &&
                   !any(grepl("massive", st) & rr %in% c("hard", "very hard", "extremely hard")),
                 climate = .cssc_chernozemic_climate(pedon$site)$passed))
  vals <- unlist(crit)
  passed <- if (any(vals %in% FALSE)) FALSE else if (all(vals %in% TRUE)) TRUE else NA
  miss <- c(colour = "munsell_value_dry", organic_c = "oc_pct", c_to_n = "n_total_pct",
            base_saturation = "ecec_cmol / bs_pct / ph_cacl2",
            climate = "site$mean_annual_soil_temp_C / site$soil_moisture_subclass")
  .cssc_result("chernozemic_a_cssc", passed, rows,
               c(list(route = "properties", notation = x$notation$why,
                      thickness_cm = thick), crit),
               if (is.na(passed)) unname(miss[intersect(names(crit)[is.na(vals)], names(miss))])
               else character(0),
               "Ch 2, p. 16; Ch 5, pp. 61-62")
}

#' The Ae conditions of the Chernozemic order (CSSC key G, p. 34)
#'
#' Every Ae or Aej (not an Ahe) must meet one of: an Aej with a dry value
#' below 5 (G.2); an Ae or Aej thinner than the Ah or Ap above it that does
#' not look eluviated (G.3); an Ae or Aej no more than 5 cm thick under an
#' Ahe (G.4). No Ae at all also passes (G.1). An Aej with no dry value that
#' meets neither G.3 nor G.4 leaves the test undecided. Read from the
#' designations; in another notation an E (not a buried one) is read as an Ae
#' of unknown strength under the A horizons above it: G.3 passes it, a dry
#' value of 5 or more fails it (as an Ae or as an Aej), and anything else
#' leaves it undecided. A declared FAO notation is translated: its E is an Ae
#' (Table 6) whose strength the FAO notation cannot write, read in the same
#' way, and an FAO A written without h or p, which may be an Ah, leaves G.3
#' undecided where it would decide it.
#' @noRd
chernozemic_ae_cssc <- function(pedon) {
  x <- .cssc_horizons(pedon); h <- x$h
  raw <- .cssc_raw_master(x)
  if (!any(x$desig_known) && all(is.na(raw))) {
    return(.cssc_result("chernozemic_ae_cssc", NA, missing = "designation",
                        where = "Ch 3 key G, p. 34"))
  }
  thick <- x$thick
  above_of <- function(i) which(!is.na(h$bottom_cm) & h$bottom_cm <= h$top_cm[i] + 0.01)
  if (!any(x$desig_known)) {
    buried <- grepl("^[0-9]*[A-Z]+[a-z0-9]*b", .cssc_other_case(trimws(as.character(h$designation))))
    a_rows_o <- raw %in% "A" & !buried
    ae_rows <- which(raw %in% "E" & !buried)
    each <- vapply(ae_rows, function(i) {
      a_above <- above_of(i)[a_rows_o[above_of(i)]]
      if (length(a_above) > 0L && !is.na(thick[i]) && !anyNA(thick[a_above]) &&
          thick[i] < sum(thick[a_above])) return(TRUE)
      if (length(a_above) > 0L && (is.na(thick[i]) || anyNA(thick[a_above]))) return(NA)
      dv <- h$munsell_value_dry[i]
      if (!is.na(dv) && dv >= 5) FALSE else NA
    }, logical(1))
  } else {
    has_h <- .cssc_is(x$parsed, "A", "h", "any") %in% TRUE
    ae_any <- (.cssc_is(x$parsed, "A", "e", "any") %in% TRUE) & !has_h
    # NA: an E translated from the FAO notation, which may be an Aej
    ae_weak <- ifelse(ae_any, .cssc_is(x$parsed, "A", "e", "yes"), FALSE)
    ahe <- .cssc_is(x$parsed, "A", c("h", "e"), "any") %in% TRUE
    ahp_plain <- (has_h | .cssc_is(x$parsed, "A", "p", "any") %in% TRUE) & !ahe
    # an FAO A translated with its h open may be the Ah of G.3
    a_open <- .cssc_a_h_open(x$parsed)
    ae_rows <- which(ae_any)
    # thinner than the A above it, NA where a thickness is not known (audit A18)
    thinner <- function(i, rows) {
      if (length(rows) == 0L) return(FALSE)
      if (is.na(thick[i]) || anyNA(thick[rows])) NA else thick[i] < sum(thick[rows])
    }
    each <- vapply(ae_rows, function(i) {
      above <- above_of(i)
      g3 <- thinner(i, above[ahp_plain[above]])
      g3_maybe <- thinner(i, above[(ahp_plain | a_open)[above]])
      g4 <- if (!any(ahe[above])) FALSE else if (is.na(thick[i])) NA else thick[i] <= 5
      if (isTRUE(g3) || isTRUE(g4)) return(TRUE)
      dv <- h$munsell_value_dry[i]
      res <- if (isTRUE(ae_weak[i])) { if (is.na(dv)) NA else dv < 5 }
             else if (is.na(ae_weak[i])) { if (!is.na(dv) && dv >= 5) FALSE else NA }
             else FALSE
      if (identical(res, FALSE) && (isTRUE(g3_maybe) || is.na(g3_maybe) || is.na(g3) || is.na(g4))) NA else res
    }, logical(1))
  }
  passed <- if (length(ae_rows) == 0L) TRUE
            else if (any(each %in% FALSE)) FALSE
            else if (all(each %in% TRUE)) TRUE else NA
  .cssc_result("chernozemic_ae_cssc", passed, ae_rows,
               list(route = "designations", notation = x$notation$why,
                    ae_horizons = ae_rows),
               if (is.na(passed)) c("munsell_value_dry", "designation") else character(0),
               "Ch 3 key G, p. 34")
}


# ---- Brunisolic order (Ch 3 key I, p. 34) -----------------------------------

#' Brunisolic B horizons (CSSC key I)
#'
#' Bm, Btj or Bfj horizons at least 5 cm thick in all, or a Bf thinner than
#' 10 cm; read from the designations (the book defines these horizons by
#' alteration and weak illuviation, without measurable limits). A B
#' translated from the FAO notation whose m is left open (a plain B, a Bk),
#' or a Bt or Bs that may be the Btj or Bfj the FAO notation cannot write,
#' leaves the test undecided when it could decide it.
#' @noRd
brunisolic_b_cssc <- function(pedon) {
  x <- .cssc_horizons(pedon)
  off <- .cssc_not_diagnostic(x)
  is_b <- function(...) { v <- .cssc_is(x$parsed, "B", ...); v[off] <- FALSE; v }
  bm  <- is_b("m", "any")
  # a Bw in another notation is a Bm (Table 6)
  bm <- .cssc_foreign_bw(x, bm); bm[off] <- FALSE
  btj <- is_b("t", "yes")
  bfj <- .cssc_or3v(is_b("f", "yes"), is_b("hf", "yes"))
  bf  <- .cssc_or3v(is_b("f", "no"), is_b("hf", "no"))
  # a strong suffix its limits refuse is its weak form (Ch 2, pp. 13-14; pedon
  # X, p. 22; audit G3): a Bt that misses the clay increase is a Btj, a Bf or
  # Bhf refused by its chemistry or colour a Bfj, a Bg that did not make the
  # soil Gleysolic a Bmgj
  bt_row <- bt_horizon_cssc(pedon)$evidence$rows_status
  btj[(is_b("t", "no") %in% TRUE) & (bt_row %in% FALSE)] <- TRUE
  refused <- (bf %in% TRUE) & (.cssc_podzolic_layers(x)$any %in% FALSE)
  bfj[refused] <- TRUE; bf[refused] <- FALSE
  bm[is_b("g", "any") %in% TRUE] <- TRUE
  weak_b <- (bm %in% TRUE) | (btj %in% TRUE) | (bfj %in% TRUE)
  # a designated B that may be a Bm: an FAO B translated with its m open
  maybe_b <- x$desig_known & x$mineral & !off & !weak_b & (is.na(bm) | is.na(btj) | is.na(bfj))
  # depth covered (overlapping rows once); the deepest horizon with no bottom
  # may go on
  cw <- .cssc_cover(x, which(weak_b)); cb <- .cssc_cover(x, which(bf %in% TRUE))
  cm <- .cssc_cover(x, which(weak_b | maybe_b))
  t_weak <- cw$cm; t_bf <- cb$cm
  open_weak <- cw$open || (any(maybe_b) && (cm$open || cm$cm >= 5)); open_bf <- cb$open
  passed <- if (t_weak >= 5 || (t_bf > 0 && t_bf < 10 && !open_bf)) TRUE
            else if (open_weak || (open_bf && t_bf < 10) || !any(x$desig_known)) NA else FALSE
  .cssc_result("brunisolic_b_cssc", passed, which(weak_b | (bf %in% TRUE)),
               list(route = "designations", notation = x$notation$why,
                    bm_btj_bfj_cm = t_weak, bf_cm = t_bf),
               if (is.na(passed)) "designation" else character(0),
               "Ch 3 key I, p. 34; Ch 2, p. 14")
}
