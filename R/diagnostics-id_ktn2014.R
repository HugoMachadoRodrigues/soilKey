# =============================================================================
# v0.9.518 (Hugo, 2026-12-14, id_ktn2014) -- the criteria of the Indonesian
# national soil classification, Klasifikasi Tanah Nasional, in its 2014
# edition (Subardja et al. 2014, Petunjuk Teknis Klasifikasi Tanah Nasional,
# Edisi-1, BBSDLP Bogor; "KTN"). Pages are the printed pages of the 2014
# text (PDF page minus 10). The readings are those of the decision sheet
# (novos_sistemas/leituras/id_ktn2014/sheet.md, items 0-32, accepted by
# Hugo on 2026-12-09; item 0 settled on 2026-12-14 for the 2014 edition),
# recorded in inst/rules/id_ktn2014/readings.yaml.
#
# The key of Lampiran 2 is, almost word for word, the key of the FAO-Unesco
# Legend of 1974 with some numbers of the Keys to Soil Taxonomy, so the
# criteria are read with soilKey's FAO 1974 readers (R/diagnostics-fao74.R,
# R/key-fao74.R) and the readings Hugo decided for that legend (item 1),
# called through fao74_idktn(), and with the national numbers where the
# text changes them:
#   * the Organosol: 50 cm of H horizon in place of 40 (item 12);
#   * the B horizons: 25 cm or more thick (p. 9; argillic, natric, cambic),
#     the oxic B 30 cm with its CEC of the clay of 16 or less read by
#     NH4OAc only (item 14);
#   * the Andosol: a bulk density below 0.90 (item 17);
#   * Podsolik and Mediteran split at a base saturation of 35 % (item 4);
#   * Latosol and Molisol, national classes (items 5, 18);
#   * Humik: an organic-carbon stock of 12 kg per m2 to 1 m (item 20);
#   * Ortoksik, Kandik, Oksik: the CEC of the clay by NH4OAc (items 14, 25).
# Every predicate here ends in _idktn (the namespace of the registry) and
# returns a DiagnosticResult with passed TRUE / FALSE / NA and, when NA, the
# attributes that would decide it. The stand-ins of the FAO 1974 readers
# (a USDA or WRB reader deciding where the 1974 one is undecided) travel in
# evidence$stand_in and cap the evidence grade at C (classify_id_ktn2014()).
# =============================================================================

.IDK_PAGE <- "Subardja et al. (2014), Petunjuk Teknis Klasifikasi Tanah Nasional, Edisi-1"
.IDK_B_KINDS <- c("argillic_b", "natric_b", "cambic_b", "spodic_b", "oxic_b")

# A national result: `value` three-valued, `layers` in the context's order.
.idk_result <- function(x, id, value, page, layers = integer(0), missing = character(0),
                        flags = character(0), notes = character(0), evidence = list(),
                        stand_in = character(0)) {
  value <- if (length(value) == 1L) as.logical(value) else NA
  if (x$n && all(is.na(x$top) | is.na(x$bot))) {
    value <- NA
    missing <- c("top_cm", "bottom_cm", missing)
  }
  flags <- unique(as.character(flags[!is.na(flags) & nzchar(flags)]))
  stand_in <- unique(as.character(unlist(stand_in)))
  stand_in <- stand_in[!is.na(stand_in) & nzchar(stand_in)]
  layers <- sort(unique(as.integer(layers[!is.na(layers)])))
  DiagnosticResult$new(
    name = paste0(id, "_idktn"),
    passed = value,
    layers = x$idx[layers],
    evidence = c(evidence, list(edition = "KTN 2014", page = page, flags = flags,
                                stand_in = stand_in, lower_grade = length(stand_in) > 0L)),
    missing = if (is.na(value)) unique(as.character(missing)) else character(0),
    reference = sprintf("%s, p. %s", .IDK_PAGE, page),
    notes = if (length(c(notes, flags))) paste(unique(c(notes, flags)), collapse = "; ") else NA_character_)
}


# --- the FAO 1974 readers -------------------------------------------------------------

#' A criterion of the FAO-Unesco Legend (1974) read for the Indonesian key
#'
#' The Indonesian key of 2014 copies the FAO-Unesco Legend of 1974 for most
#' of its tests (sheet item 1): this predicate runs the FAO 1974 reader
#' named \code{test} (\code{<test>_fao74()}) with the other arguments, so
#' that the rule files of \code{id_ktn2014} call it with the system's own
#' suffix. \code{test_kind} is passed as the \code{test} argument of
#' \code{slow_horizon_fao74()}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param test The FAO 1974 reader, without its suffix (\code{"plinthite"}).
#' @param ... Its arguments.
#' @return The reader's \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
fao74_idktn <- function(pedon, test, ...) {
  args <- list(...)
  if (!is.null(args$test_kind)) { args$test <- args$test_kind; args$test_kind <- NULL }
  fn <- get(paste0(test, "_fao74"), envir = asNamespace("soilKey"), mode = "function")
  do.call(fn, c(list(pedon), args))
}


# --- the B horizons of the national key (p. 9; items 7, 14, 16) -----------------------

# The candidate units of a diagnostic B of the national key, starting within
# 125 cm: the FAO 1974 units, held to the thickness of p. 9 (B horizons 25
# cm or more; the oxic B 30 cm, already in its reader); the oxic B read
# without the NH4Cl retention of 1974 (item 14: the CEC of the clay of 16 or
# less by NH4OAc is the national criterion); the spodic B of 1974 with no
# cementation asked (item 16).
.idk_b_units <- function(x, kind) {
  .f88_memo(x, paste0("idk_b_", kind), function() {
    r <- .idk_hz(x, kind)
    Filter(function(u) !is.na(u$top) && u$top <= 125, r$units)
  })
}

# v0.9.519 (Hugo, 2026-12-15, id_ktn2014): sure units with a layer that has
# no designation become undecided, and the designation is reported missing.
.idk_undesignated_na <- function(x, r) {
  nod <- is.na(x$master) | !nzchar(trimws(x$master))
  hit <- FALSE
  r$units <- lapply(r$units, function(u) {
    if (isTRUE(u$status) && any(nod[u$layers])) { u$status <- NA; hit <<- TRUE }
    u
  })
  if (hit) r$missing <- unique(c(r$missing, "designation"))
  r
}

.idk_hz <- function(x, kind) {
  .f88_memo(x, paste0("idk_hz_", kind), function() {
    thick <- function(r, min) {
      r$units <- Filter(function(u) {
        th <- u$bottom - u$top
        is.na(th) || th >= min
      }, r$units)
      r
    }
    switch(kind,
      # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 14): B horizons 25 cm or
      # more thick (p. 9)
      argillic_b = thick(.f74_hz_argillic_natric(x, natric = FALSE), 25),
      natric_b = thick(.f74_hz_argillic_natric(x, natric = TRUE), 25),
      # v0.9.519 (Hugo, 2026-12-15, id_ktn2014): a cambic B made of layers
      # with no designation is undecided, not sure (an unrecorded letter
      # does not say the layer is a B rather than a C)
      cambic_b = .idk_undesignated_na(x, thick(.f74_hz_cambic(x), 25)),
      # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 16): the spodic B of
      # 1974, the cementation of p. 10 not asked
      spodic_b = .f88_hz_spodic_b(x),
      oxic_b = .idk_hz_oxic(x))
  })
}

# v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 14): the oxic B (p. 10: 30 cm
# or more, no clear clay increase, CEC of the clay of 16 or less): the FAO
# 1974 oxic B (74 p. 27) without its item 2 (the NH4+ retained from NH4Cl or
# the effective CEC, which the national text does not ask); the CEC of the
# clay by NH4OAc (cec_cmol), its other items and the readings of 1974
# (boundaries, weatherable minerals, sub-runs) kept.
.idk_hz_oxic <- function(x) {
  .f88_memo(x, "idk_oxic", function() {
    if (!x$n) return(list(units = list()))
    base <- .f74_hz_oxic(x)
    cr <- base$evidence$criteria
    ok <- .f88_unburied(x, .f88_and(.f88_b_layer(x), .f88_not(cr$excluded), cr$cec,
                                     cr$primary_minerals, cr$texture, cr$rock_structure))
    bd <- .field_term(.fao_col(x$h, "boundary_distinctness", "character"))
    inner_b <- function(r) {
      b <- bd[r$layers[-length(r$layers)]]
      b[!is.na(b) & nzchar(b)]
    }
    units <- .f74_subrun_units(x, ok, function(r) {
      if (r$thickness < 30) return(FALSE)
      b <- inner_b(r)
      if (!length(b)) return(if (length(r$layers) > 1L) NA else TRUE)
      sum(grepl("abrupt|clear|clara", b)) <= length(b) / 2
    })
    miss <- setdiff(base$missing, c("cec_cmol (cec_method nh4cl)", "al_kcl_cmol"))
    list(units = units, missing = unique(c(miss, if (anyNA(ok)) "cec_cmol")),
         flags = unique(c(base$flags, "oxic_b_cec_by_nh4oac_only_item14")),
         evidence = list(criteria = cr))
  })
}

# The DiagnosticResult of a national B horizon (the FAO 1974 result maker,
# with the stand-ins Hugo accepted for 1974 when the national answer is
# undecided).
.idk_hz_result <- function(x, kind, max_top_cm = 125) {
  r <- .idk_hz(x, kind)
  .f74_result(x, kind, r, max_top_cm)
}

# The B of `kind` a Jenis gate accepted: the uppermost sure unit, or, when
# the national reader passes only through a stand-in, the stand-in's layers
# (as .f74_gate_b()).
.idk_gate_b <- function(x, kind) {
  .f88_memo(x, paste0("idk_gate_b_", kind), function() {
    r <- .idk_hz_result(x, kind)
    if (!isTRUE(r$passed)) return(list(passed = r$passed, layers = integer(0), stand_in = character(0),
                                       flags = character(0), missing = r$missing))
    si <- .f74_si(r)
    sure <- Filter(function(u) isTRUE(u$status), .idk_b_units(x, kind))
    if (length(sure)) {
      o <- order(vapply(sure, function(z) z$top, 0), -lengths(lapply(sure, `[[`, "layers")))
      L <- sure[[o[1L]]]$layers
      fl <- character(0)
    } else {
      L <- match(r$layers, x$idx)
      L <- L[!is.na(L)]
      fl <- sprintf("%s_by_stand_in", kind)
    }
    L <- L[order(x$top[L])]
    if (!length(L)) return(list(passed = NA, layers = integer(0), stand_in = si, flags = fl,
                                missing = "diagnostic_b"))
    list(passed = TRUE, layers = L, stand_in = si, flags = fl, missing = character(0))
  })
}

# v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 7): of two diagnostic B
# horizons starting within 125 cm the upper one decides (the reading of 1974
# and 1988, 74 p. 32): FALSE when another B surely starts above the B of
# `kind`, NA when an undecided one does.
.idk_upper_b <- function(x, kind) {
  mine <- .idk_b_units(x, kind)
  if (!length(mine)) return(list(value = TRUE, above = character(0), undecided = character(0)))
  tops <- function(u, sure) vapply(Filter(function(z) identical(isTRUE(z$status), sure), u),
                                   function(z) z$top, 0)
  ts <- tops(mine, TRUE)
  t0 <- if (length(ts)) min(ts) else min(vapply(mine, function(z) z$top, 0))
  above <- character(0); und <- character(0)
  for (k in setdiff(.IDK_B_KINDS, kind)) {
    u <- .idk_b_units(x, k)
    if (any(tops(u, TRUE) < t0)) above <- c(above, k)
    else if (any(tops(u, FALSE) < t0)) und <- c(und, k)
  }
  list(value = if (length(above)) FALSE else if (length(und)) NA else TRUE,
       above = above, undecided = und, top = t0)
}

#' A diagnostic B horizon of the Indonesian key
#'
#' The argillic, natric, cambic, spodic or oxic B of the national key of 2014
#' (p. 9-10, read on the FAO 1974 readers; sheet items 7, 14, 16), within
#' 125 cm and, with \code{upper = TRUE}, the uppermost diagnostic B (item
#' 7).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind One of \code{"argillic_b"}, \code{"natric_b"},
#'   \code{"cambic_b"}, \code{"spodic_b"}, \code{"oxic_b"}.
#' @param upper Whether the B must be the uppermost diagnostic B.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
b_horizon_idktn <- function(pedon, kind = .IDK_B_KINDS, upper = TRUE) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- "9-10"
  if (!x$n) return(.idk_result(x, "b_horizon", FALSE, pg))
  r <- .idk_hz_result(x, kind)
  up <- if (isTRUE(upper) && !isFALSE(r$passed)) .idk_upper_b(x, kind) else list(value = TRUE)
  value <- .fao_and(r$passed, up$value)
  .idk_result(x, "b_horizon", value, pg, layers = match(r$layers, x$idx),
              missing = c(r$missing, if (is.na(up$value)) "diagnostic_b_above"),
              flags = r$evidence$flags, stand_in = if (!isFALSE(value)) .f74_si(r),
              notes = c(if (length(up$above)) sprintf("%s lies above the %s and decides (item 7)",
                                                      paste(up$above, collapse = ", "), kind),
                        if (length(up$undecided)) sprintf("undecided above the %s: %s", kind,
                                                          paste(up$undecided, collapse = ", "))),
              evidence = list(kind = kind, reader = r$passed, upper = up$value))
}

#' No diagnostic horizon other than those allowed, in the Indonesian key
#'
#' As \code{only_horizons_fao74()}, with the national B horizons (items 7,
#' 14, 16) in place of those of 1974.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param allowed Horizon ids (as the FAO 1974 table; \code{"a_horizon"}
#'   for any A).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
only_horizons_idktn <- function(pedon, allowed = character(0)) {
  x <- .f74_ctx(pedon)
  pg <- "26-30"
  allowed <- as.character(unlist(allowed))
  if ("a_horizon" %in% allowed) allowed <- c(allowed, "mollic_a", "umbric_a", "ochric_a")
  others <- setdiff(setdiff(.F74_HZ$id, "h_horizon"), allowed)
  res <- lapply(others, function(id) {
    if (id %in% .IDK_B_KINDS) .idk_hz_result(x, id)
    # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 45): the A horizons of p. 9
    else if (id %in% c("mollic_a", "umbric_a", "ochric_a")) dark_a_idktn(pedon, sub("_a$", "", id))
    else get(paste0(id, "_fao74"), mode = "function")(pedon)
  })
  names(res) <- others
  st <- vapply(res, function(r) { p <- r$passed; if (length(p) == 1L) as.logical(p) else NA }, NA)
  present <- names(st)[st %in% TRUE]
  undecided <- names(st)[is.na(st)]
  value <- if (length(present)) FALSE else if (length(undecided)) NA else TRUE
  lay <- unlist(lapply(res[present], function(r) .f88_ctx_rows(x, r)))
  si <- if (length(present)) do.call(.f74_si_any, unname(res[present])) else do.call(.f74_si, unname(res))
  .idk_result(x, "only_horizons", value, pg, layers = lay %||% integer(0), stand_in = si,
              missing = unique(unlist(lapply(res[undecided], function(r) r$missing))),
              notes = c(if (length(present)) sprintf("other diagnostic horizons present: %s", paste(present, collapse = ", ")),
                        if (length(undecided)) sprintf("undecided: %s", paste(undecided, collapse = ", "))),
              evidence = list(allowed = allowed, present = present, undecided = undecided))
}


# --- H Organosol (p. 26; items 12, 28) --------------------------------------------------

#' The Organosol of the Indonesian key
#'
#' v0.9.518 (item 12): the Histosols gate of the FAO 1974 legend
#' (\code{histosols_gate_fao74()}, its H horizon and readings) with the
#' national thickness: 50 cm or more of H horizon from the surface or
#' cumulative within the upper 80 cm (60 cm when mainly sphagnum or moss, or
#' with a bulk density below 0.1), thinner over rock or fragmental material.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
organosol_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "26"
  if (!x$n) return(.idk_result(x, "organosol", FALSE, pg))
  org <- .f74_h_v(x)
  hd <- !is.na(x$master) & grepl("^H", x$master) & !x$rock
  use <- is.na(org) & hd
  org[use] <- TRUE
  sph <- .f88_num(x, "sphagnum_fibres_pct"); bd <- .f88_num(x, "bulk_density_g_cm3")
  light <- (!is.na(sph) & sph >= 75) | (!is.na(bd) & bd < 0.1)
  cf <- .f88_num(x, "coarse_fragments_pct")
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 12): the thickness of a
  # peat (a layer known to be organic) is unknown when its bottom is open,
  # or when it is the deepest layer described and no rock lies under it
  # (the peat may go on). In the maybe pass such a layer reaches 80 cm and
  # beyond, so the soil is FALSE only when the peat is known to stop.
  last <- which(!is.na(x$top))
  last <- if (length(last)) last[which.max(x$top[last])] else NA_integer_
  open_bot <- function(o) {
    b <- x$bot
    op <- o & !x$rock & !is.na(x$top) & is.na(b)
    if (!is.na(last) && o[last] && !x$rock[last]) op[last] <- TRUE
    b[op] <- Inf
    b
  }
  # the run of layers from the first layer down, each starting where the
  # one above ends
  run_from_top <- function(o, b) {
    first <- which(!is.na(x$top))[1L]
    if (is.na(first) || !o[first] || is.na(b[first])) return(0)
    j <- first
    while (j < x$n && o[j + 1L] && !is.na(x$top[j + 1L]) && !is.na(b[j + 1L]) &&
           abs(x$top[j + 1L] - b[j]) <= 0.5) j <- j + 1L
    b[j] - x$top[first]
  }
  test <- function(o, b = x$bot) {
    th <- pmax(b - x$top, 0); th[is.na(th)] <- 0
    # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 12): 50 cm (p. 26), not
    # the 40 cm of 1974
    need <- if (any(light & o)) 60 else 50
    a <- run_from_top(o, b) >= need
    cum <- sum(pmax(pmin(b, 80) - pmax(x$top, 0), 0)[o & !is.na(x$top) & !is.na(b)])
    b2 <- cum >= need
    base <- which(x$rock | (!is.na(cf) & cf >= 90 & o))[1L]
    c <- !is.na(base) && base > 1L && isTRUE(x$top[base] > 0) && all(o[seq_len(base - 1L)]) &&
      sum(th[seq_len(base - 1L)]) > 20
    list(any = a || b2 || c, a = a, b = b2, c = c, cum = cum, need = need)
  }
  sure <- test(org %in% TRUE)
  mo <- !(org %in% FALSE)
  maybe <- test(mo, open_bot(org %in% TRUE))
  value <- if (sure$any) TRUE else if (maybe$any) NA else FALSE
  open_flag <- is.na(value) && !test(mo)$any
  lay <- which(org %in% TRUE)
  .idk_result(x, "organosol", value, pg,
              layers = if (isTRUE(value)) lay else which(!(org %in% FALSE)),
              missing = c("oc_pct", "clay_pct", "drainage_class", if (open_flag) "bottom_cm"),
              flags = c(if (any(use[lay])) "h_horizon_from_designation", "om_from_oc_x1.724",
                        if (isTRUE(sure$c) && !sure$a && !sure$b) "h_horizon_on_rock_thinner",
                        if (open_flag) "organic_layer_open_at_the_base"),
              evidence = list(h_cm_within_80 = sure$cum, thickness_needed_cm = sure$need,
                              from_surface = sure$a, cumulative = sure$b, on_rock = sure$c))
}

#' Fibric or hemic material dominant in an Organosol
#'
#' v0.9.518 (item 28): the organic layers within 80 cm; the unrubbed fibre
#' (\code{fiber_content_unrubbed_pct}) above 75 \% is fibric, 15 to 75 \%
#' hemic, below 15 \% sapric (Table 2, p. 14); where only the rubbed fibre
#' is recorded, the bands of the Keys to Soil Taxonomy (40 \% or more
#' fibric, below 17 \% sapric), flagged. Dominant: more than half of the
#' organic material within 80 cm. Fibre not recorded: undecided.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind \code{"fibric"} or \code{"hemic"}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
organic_material_idktn <- function(pedon, kind = c("fibric", "hemic")) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- "14, 26"
  if (!x$n) return(.idk_result(x, "organic_material", FALSE, pg))
  org <- .f74_h_v(x)
  hd <- !is.na(x$master) & grepl("^(H|O)", x$master) & !x$rock
  org[is.na(org) & hd] <- TRUE
  fu <- .f88_num(x, "fiber_content_unrubbed_pct"); fr <- .f88_num(x, "fiber_content_rubbed_pct")
  cls <- ifelse(!is.na(fu), ifelse(fu > 75, "fibric", ifelse(fu >= 15, "hemic", "sapric")),
                ifelse(!is.na(fr), ifelse(fr >= 40, "fibric", ifelse(fr >= 17, "hemic", "sapric")),
                       NA_character_))
  rubbed <- is.na(fu) & !is.na(fr)
  ov <- pmax(pmin(x$bot, 80) - pmax(x$top, 0), 0)
  ov[is.na(ov)] <- 0
  sel <- org %in% TRUE & ov > 0
  tot <- sum(ov[sel])
  lo <- sum(ov[sel & cls %in% kind])
  hi <- lo + sum(ov[sel & is.na(cls)])
  value <- if (tot <= 0) FALSE else if (lo > tot / 2) TRUE else if (hi <= tot / 2) FALSE else NA
  .idk_result(x, "organic_material", value, pg, layers = which(sel & cls %in% kind),
              missing = c("fiber_content_unrubbed_pct"),
              flags = if (any(rubbed & sel)) "rubbed_fibre_kst_bands_item28",
              # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 28): a decision
              # resting on the rubbed fibre caps the grade at C
              stand_in = if (any(rubbed & sel)) "fiber_content_rubbed_kst_bands",
              evidence = list(kind = kind, organic_cm = tot, kind_cm = lo,
                              rubbed_fibre_used = any(rubbed & sel)))
}


# --- A, R Aluvial and Regosol: the texture at 25-100 cm (item 9) -------------------------

#' The texture of the Aluvial and the Regosol
#'
#' v0.9.518 (items 8, 9): sand or loamy sand (USDA classes S and LS) in every
#' mineral layer at 25-100 cm from the top of the mineral soil (to the rock
#' where shallower) is coarse, the Regosol's texture (p. 27); the Aluvial
#' asks the complement (finer than loamy sand, Lampiran 1 and Table 1), so
#' that no soil falls between the two.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param coarse \code{TRUE} for the Regosol, \code{FALSE} for the Aluvial.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
texture_idktn <- function(pedon, coarse = TRUE) {
  x <- .f74_ctx(pedon)
  pg <- "26-27"
  if (!x$n) return(.idk_result(x, "texture", FALSE, pg))
  ho <- .f74_ho(x) | (.f74_organic(x)$value %in% TRUE)
  m <- which(!ho & !x$rock & !is.na(x$top))[1L]
  if (is.na(m)) return(.idk_result(x, "texture", FALSE, pg, notes = "no mineral soil"))
  m0 <- x$top[m]
  tex <- .fao_texture_usda(x$h)
  v <- ifelse(is.na(tex), NA, tex %in% c("S", "LS"))
  w <- .fao_in_window(x$h, v, m0 + 25, m0 + 100, "throughout", subset = !ho)
  value <- if (isTRUE(coarse)) w$value else .f88_not(w$value)
  .idk_result(x, "texture", value, pg, layers = w$layers %||% integer(0),
              missing = c(w$missing, if (is.na(value)) c("clay_pct", "sand_pct", "silt_pct")),
              flags = w$flags, notes = w$note,
              evidence = list(coarse = coarse, mineral_top_cm = m0))
}


# --- V Grumusol (p. 27; item 21) -----------------------------------------------------------

#' The Grumusol of the Indonesian key
#'
#' v0.9.518 (item 21): the Vertisols gate of 1974 (\code{vertisols_gate_fao74()});
#' where it passes only because the site is irrigated and no cracks are
#' recorded, the gate is undecided, not met ("if not irrigated", p. 27).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
grumusol_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "27"
  if (!x$n) return(.idk_result(x, "grumusol", FALSE, pg))
  r <- vertisols_gate_fao74(pedon)
  fl <- r$evidence$flags
  value <- r$passed
  waived <- "cracks_waived_irrigated" %in% fl
  if (isTRUE(value) && waived) value <- NA
  .idk_result(x, "grumusol", value, pg, layers = .f88_ctx_rows(x, r),
              missing = c(r$missing, if (waived) c("cracks_width_cm", "cracks_depth_cm")),
              flags = fl,
              notes = if (waived) "irrigated site without recorded cracks: undecided (item 21)",
              evidence = r$evidence[c("clay_mixed_20cm", "clay_30_to_50cm", "cracks", "gilgai",
                                      "slickensides_wedges_or_gilgai")])
}


# --- T Andosol (p. 28; items 17, 23) -----------------------------------------------------

#' The Andosol material of the Indonesian key
#'
#' v0.9.518 (item 17): \code{andosol_material_fao74()} with a bulk density
#' below 0.90 (the number of the Keys to Soil Taxonomy, p. 28) in place of
#' 0.85; when that reading is undecided, the WRB andic properties
#' (\code{andic_properties()}) stand in for it, flagged, as the FAO 1974
#' readers do.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param depth The depth from the top of the mineral soil (35 cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
andosol_material_idktn <- function(pedon, depth = 35) {
  x <- .f74_ctx(pedon)
  pg <- "28"
  if (!x$n) return(.idk_result(x, "andosol_material", FALSE, pg))
  ho <- .f74_ho(x) | (.f74_organic(x)$value %in% TRUE)
  m <- which(!ho & !x$rock & !is.na(x$top))[1L]
  if (is.na(m)) return(.idk_result(x, "andosol_material", FALSE, pg, notes = "no mineral soil"))
  m0 <- x$top[m]
  a74 <- .f74_amorphous_v(x)
  mk <- a74$evidence$marks
  other <- .f88_or(mk$cec82, mk$naf, mk$water15, mk$oc, mk$dta)
  bd <- .f88_num(x, "bulk_density_g_cm3")
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 17): 0.90 (p. 28)
  a <- .f88_pr_clean(x, .f88_and(.f88_cmp(bd, "<", 0.90), other))
  gl <- .f88_num(x, "volcanic_glass_pct"); pf <- .f88_num(x, "pyroclastic_fragments_pct")
  volc_re <- "volcan|tephr|\\bash|pumic|cinder|scoria|lava|andesit|dacit|rhyolit|obsidian|tuff|ignimbrit|pyroclast|cinza|vulkan"
  pm <- .f88_site(x, "parent_material")
  pm_volc <- !is.na(pm) && grepl(volc_re, .field_term(as.character(pm)))
  lo <- .f88_chr(x, "layer_origin")
  volc <- pm_volc | (!is.na(lo) & grepl(volc_re, lo)) | (!is.na(pf) & pf > 0)
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 17): more than 60 % (L2
  # p. 28), where 1974 has 60 % or more
  vit <- ifelse(!is.na(gl), gl > 60, ifelse(!is.na(pf), pf > 60, NA))
  vit[is.na(vit) & !volc] <- FALSE
  v <- .f88_or(a, vit)
  ab <- is.na(v) & !volc
  v[ab] <- FALSE
  v[x$rock] <- FALSE
  w <- .fao_in_window(x$h, v, m0, m0 + depth, "throughout", subset = !ho)
  value <- w$value
  si <- character(0); flags <- c(w$flags, if (any(ab)) "andosol_material_absent_no_volcanic_material")
  miss <- c(w$missing, if (is.na(value)) c("bulk_density_g_cm3", a74$missing, "volcanic_glass_pct"))
  if (is.na(value)) {
    an <- tryCatch(andic_properties(pedon), error = function(e) NULL)
    if (!is.null(an) && inherits(an, "DiagnosticResult") && !is.na(an$passed)) {
      va <- rep(FALSE, x$n)
      va[match(as.integer(an$layers), x$idx)[!is.na(match(as.integer(an$layers), x$idx))]] <- TRUE
      v2 <- ifelse(is.na(v), va, v)
      w2 <- .fao_in_window(x$h, v2, m0, m0 + depth, "throughout", subset = !ho)
      if (!is.na(w2$value)) {
        value <- w2$value; si <- "andic_properties"; miss <- character(0)
        flags <- c(flags, "stand_in_andic_properties")
      }
    }
  }
  .idk_result(x, "andosol_material", value, pg, layers = w$layers %||% integer(0),
              missing = miss, flags = flags, stand_in = si,
              evidence = list(mineral_top_cm = m0, depth = depth, bulk_density_limit = 0.90))
}

# Dark colour of a layer (item 23): moist value and chroma at most `lim`.
.idk_dark <- function(x, lim) {
  col <- .f88_colours(x)
  .f88_and(.f88_cmp(col$vm, "<=", lim), .f88_cmp(col$cm, "<=", lim))
}

#' The Melanik unit of the Andosols
#'
#' v0.9.518 (item 23, option a): black or dark layers (moist value and chroma
#' 2 or less, the colour of the melanic epipedon of the Keys to Soil
#' Taxonomy), the first starting at the surface or within 30 cm, 30 cm or
#' more cumulative within 40 cm from its top, with a thickness-weighted OC
#' of 6 \% or more; and OC of 4 \% or more in every layer at 25-100 cm, as
#' printed (p. 28).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
melanic_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "28"
  if (!x$n) return(.idk_result(x, "melanic", FALSE, pg))
  dk <- .idk_dark(x, 2)
  oc <- .f88_num(x, "oc_pct")
  ok <- !x$rock & !is.na(x$top) & !is.na(x$bot)
  start <- function(d) which(d %in% TRUE & ok & x$top <= 30)[1L]
  layer_test <- function(d) {
    i <- start(d)
    if (is.na(i)) return(FALSE)
    t0 <- x$top[i]
    ov <- pmax(pmin(x$bot, t0 + 40) - pmax(x$top, t0), 0)
    sel <- d %in% TRUE & ok & ov > 0
    if (sum(ov[sel]) < 30) return(FALSE)
    if (anyNA(oc[sel])) return(NA)
    sum(oc[sel] * ov[sel]) / sum(ov[sel]) >= 6
  }
  sure <- layer_test(dk %in% TRUE)
  maybe <- layer_test(!(dk %in% FALSE))
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 23): FALSE only when no
  # layer of unknown colour lies within 70 cm (a start at 30 cm or less plus
  # the 40 cm window), since a completion of the colours may move the start
  c1 <- if (isTRUE(sure)) TRUE
        else if (isFALSE(maybe) && !any(is.na(dk) & ok & x$top < 70)) FALSE else NA
  w <- .fao_in_window(x$h, .f88_cmp(oc, ">=", 4), 25, 100, "throughout")
  value <- .fao_and(c1, w$value)
  .idk_result(x, "melanic", value, pg, layers = which(dk %in% TRUE & ok & x$top <= 70),
              missing = c(if (is.na(c1)) c("munsell_value_moist", "munsell_chroma_moist", "oc_pct"),
                          if (is.na(w$value)) c("oc_pct", w$missing)),
              evidence = list(dark_layers = c1, oc4_25_100 = w$value))
}

#' The Taptik unit of the Andosols
#'
#' v0.9.518 (item 23, option b): a buried black or dark layer (moist value
#' and chroma 3 or less) 10 cm or more thick with OC above 3 \%, starting
#' between 25 and 100 cm (p. 29).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
thaptic_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "29"
  if (!x$n) return(.idk_result(x, "thaptic", FALSE, pg))
  oc <- .f88_num(x, "oc_pct")
  v <- .f88_and(.idk_dark(x, 3), .f88_cmp(oc, ">", 3))
  inw <- !x$rock & !is.na(x$top) & x$top >= 25 & x$top < 100
  v[!inw] <- FALSE
  runs <- function(s) .f88_run_list(x, s)
  thick <- function(rs) any(vapply(rs, function(r) r$thickness >= 10, NA))
  value <- if (thick(runs(v %in% TRUE))) TRUE else if (thick(runs(!(v %in% FALSE)))) NA else FALSE
  .idk_result(x, "thaptic", value, pg, layers = which(v %in% TRUE),
              missing = c("munsell_value_moist", "munsell_chroma_moist", "oc_pct"))
}


# --- L Latosol, D Molisol (pp. 29-30; items 5, 18) ----------------------------------------

# The B of a Jenis without a diagnostic B of its own (Arenosol, Latosol,
# Molisol, Lateritik): the national cambic B where it passes; else the
# layers designated B (not rock) starting within `to_cm`; else the mineral
# layers below the A, flagged.
.idk_any_b <- function(x, to_cm = 125) {
  g <- .idk_gate_b(x, "cambic_b")
  if (isTRUE(g$passed) && length(g$layers)) {
    L <- g$layers[!is.na(x$top[g$layers]) & x$top[g$layers] <= to_cm]
    if (length(L)) return(list(layers = L, flags = g$flags, stand_in = g$stand_in))
  }
  bd <- which(!is.na(x$master) & grepl("^B", x$master) & !x$rock & !is.na(x$top) & x$top <= to_cm)
  if (length(bd)) return(list(layers = bd, flags = "b_from_designation", stand_in = character(0)))
  a <- .f88_a_run(x)
  if (!is.null(a) && isTRUE(a$undesignated)) {
    # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 38): the A runs through
    # undesignated layers, so where it ends is not known; the candidates are
    # the mineral layers below the surface layer, and the B among them is
    # undecided
    L <- which(seq_len(x$n) > a$first & !x$rock & !.f74_ho(x) & !is.na(x$top) & x$top <= to_cm &
                 !(!is.na(x$master) & grepl("^(A|E|C)", x$master)))
    return(list(layers = L, flags = if (length(L)) "b_unknown_no_designations",
                stand_in = character(0), undecided = length(L) > 0L))
  }
  first <- if (is.null(a)) 1L else max(a$layers) + 1L
  L <- which(seq_len(x$n) >= first & !x$rock & !.f74_ho(x) & !is.na(x$top) & x$top <= to_cm &
               !(!is.na(x$master) & grepl("^(A|E|C)", x$master)))
  list(layers = L, flags = if (length(L)) "b_read_as_the_layers_below_the_a", stand_in = character(0))
}

# A Macam test over a B that is not known (.idk_any_b() with no
# designations) is read over the candidate layers: a test that some layer
# passes keeps FALSE and leaves TRUE undecided; a test that every layer
# passes keeps TRUE and leaves FALSE undecided.
.idk_b_unknown <- function(value, b, mode = c("some", "every")) {
  mode <- match.arg(mode)
  if (!isTRUE(b$undecided) || is.na(value)) return(value)
  if (mode == "some" && isFALSE(value)) FALSE
  else if (mode == "every" && isTRUE(value)) TRUE
  else NA
}

#' The Latosol or Molisol criteria of the Indonesian key
#'
#' v0.9.518 (item 18, soilKey's reading accepted by Hugo; item 5 for the
#' Molisol): in the B (the cambic B, else the layers designated B, else
#' those below the A) within 125 cm: clay 40 \% (Molisol 60 \%) or more in
#' every layer; granular, crumb or subangular blocky structure and a friable
#' or very friable moist consistence over most of its thickness;
#' homogeneous colour (moist hues on the same or adjacent Munsell pages,
#' value and chroma each within 1 unit); internal boundaries gradual or
#' diffuse; base saturation below 50 \% in some layer (Molisol: 50 \% or
#' more in every layer); and deep (no lithic or paralithic contact within
#' 150 cm). The volcanic origin of Table 1 is not tested. The exclusions
#' (only horizons, plinthite, vertic properties) are in the key file.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind \code{"latosol"} or \code{"molisol"}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
latosol_idktn <- function(pedon, kind = c("latosol", "molisol")) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- if (kind == "latosol") "29" else "30"
  if (!x$n) return(.idk_result(x, kind, FALSE, pg))
  b <- .idk_any_b(x, 125)
  L <- b$layers
  if (!length(L)) return(.idk_result(x, kind, FALSE, pg, notes = "no B horizon"))
  clay <- .f88_num(x, "clay_pct")
  lim <- if (kind == "latosol") 40 else 60
  ct <- contact_idktn(pedon, max_top_cm = 150)
  c_deep <- .f88_not(ct$passed)
  if (isTRUE(b$undecided)) {
    # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 38): no designations, so
    # the boundary of the A and the B is unknown; FALSE only when no layer
    # below the surface layer has the clay the B needs
    c_any <- .f88_any(.f88_cmp(clay[L], ">=", lim))
    value <- .fao_and(if (isFALSE(c_any)) FALSE else NA, c_deep)
    return(.idk_result(x, kind, value, pg, layers = L,
                       missing = if (is.na(value)) c("designation", "clay_pct"),
                       flags = b$flags, notes = "no designations: the B is not known"))
  }
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 38): a layer with an open
  # bottom weighs to the top of the next layer, or to 125 cm when it is the
  # last one
  bb <- x$bot[L]
  for (k in which(is.na(bb))) {
    nx <- which(!is.na(x$top) & x$top > x$top[L[k]])
    bb[k] <- if (length(nx)) min(x$top[nx]) else 125
  }
  th <- pmax(pmin(bb, 125) - x$top[L], 0); th[is.na(th)] <- 0
  most <- function(v) {
    lo <- sum(th[v %in% TRUE]); hi <- lo + sum(th[is.na(v)])
    if (sum(th) <= 0) return(if (all(v %in% FALSE)) FALSE else NA)
    if (lo > sum(th) / 2) TRUE else if (hi <= sum(th) / 2) FALSE else NA
  }
  c_clay <- .f88_all(.f88_cmp(clay[L], ">=", lim))
  st <- .f88_chr(x, "structure_type")
  st_ok <- ifelse(is.na(st), NA, grepl("granul|crumb|subangular|sub-angular|remah|gumpal", st) &
                    !grepl("^angular", st))
  c_struct <- most(st_ok[L])
  cs <- .f88_chr(x, "consistence_moist")
  cs_ok <- ifelse(is.na(cs), NA, grepl("friable|gembur", cs) & !grepl("firm", cs))
  c_cons <- most(cs_ok[L])
  col <- .f88_colours(x)
  hr <- .fao_hue_rank(col$hue[L]); vm <- col$vm[L]; cm <- col$cm[L]
  c_col <- if (anyNA(hr) || anyNA(vm) || anyNA(cm)) NA else
    (max(hr) - min(hr) <= 2.5) && (max(vm) - min(vm) <= 1) && (max(cm) - min(cm) <= 1)
  bdist <- .field_term(.fao_col(x$h, "boundary_distinctness", "character"))
  inner <- if (length(L) > 1L) L[-length(L)] else integer(0)
  c_bound <- if (!length(inner)) TRUE else {
    bi <- bdist[inner]
    if (any(!is.na(bi) & grepl("abrupt|clear|sharp|very abrupt", bi))) FALSE
    else if (anyNA(bi) || any(!nzchar(bi))) NA else TRUE
  }
  bs <- .f88_bs(x)$value
  c_bs <- if (kind == "latosol") .f88_any(.f88_cmp(bs[L], "<", 50)) else .f88_all(.f88_cmp(bs[L], ">=", 50))
  value <- .fao_and(c_clay, c_struct, c_cons, c_col, c_bound, c_bs, c_deep)
  miss <- c(if (is.na(c_clay)) "clay_pct", if (is.na(c_struct)) "structure_type",
            if (is.na(c_cons)) "consistence_moist",
            if (is.na(c_col)) c("munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist"),
            if (is.na(c_bound)) "boundary_distinctness", if (is.na(c_bs)) "bs_pct")
  .idk_result(x, kind, value, pg, layers = L, missing = miss, flags = b$flags, stand_in = b$stand_in,
              evidence = list(kind = kind, clay = c_clay, structure = c_struct, consistence = c_cons,
                              homogeneous_colour = c_col, diffuse_boundaries = c_bound,
                              base_saturation = c_bs, deep = c_deep))
}


# --- shared unit criteria -----------------------------------------------------------------

# --- the A horizons of the national key (p. 9; item 45) ------------------------------------

#' The mollic, umbric or ochric A of the Indonesian key
#'
#' v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 45): the numbers of p. 9 in
#' place of those of 1974. The A is the run of layers designated A (or
#' undesignated) from the first mineral layer (\code{.f88_a_run()}); its
#' dark part is the run of those layers from the top with a moist value and
#' chroma of 3 or less. Mollic: that dark part 18 cm or more thick (no solum
#' rule), thickness-weighted OC 2.5 \% or more, or 0.6 points or more above
#' the C horizon, and base saturation (NH4OAc) 50 \% or more; umbric: OC
#' above 2.5 \% (or 0.6 points above the C) and base saturation below 50 \%.
#' The structure and consistence test of 1974 is kept (not massive and hard;
#' for the umbric A not where the soil never dries). The C horizon is the
#' first layer designated C below the A, else the deepest mineral layer
#' described below it, flagged; none described leaves that route undecided.
#' Ochric: an A that is neither. \code{max_cm} asks the dark part to be no
#' thicker (the Umbrisol, 25 cm).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind \code{"mollic"}, \code{"umbric"} or \code{"ochric"}.
#' @param max_cm The largest thickness (cm), or \code{NULL}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
dark_a_idktn <- function(pedon, kind = c("mollic", "umbric", "ochric"), max_cm = NULL) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- "9"
  id <- paste0(kind, "_a")
  if (!x$n) return(.idk_result(x, id, FALSE, pg))
  a <- .f88_a_run(x)
  if (is.null(a)) return(.idk_result(x, id, FALSE, pg, notes = "no A horizon at the surface"))
  if (kind == "ochric") {
    mo <- dark_a_idktn(pedon, "mollic"); um <- dark_a_idktn(pedon, "umbric")
    value <- .f88_not(.f88_or(mo$passed, um$passed))
    return(.idk_result(x, id, value, pg, layers = a$layers,
                       missing = if (is.na(value)) unique(c(mo$missing, um$missing)),
                       flags = if (a$undesignated) "a_horizon_partly_undesignated",
                       evidence = list(mollic = mo$passed, umbric = um$passed)))
  }
  umbric <- kind == "umbric"
  col <- .f88_colours(x)
  dark <- .f88_and(.f88_cmp(col$vm, "<=", 3), .f88_cmp(col$cm, "<=", 3))
  oc <- .f88_num(x, "oc_pct")
  bs <- .f88_bs(x)$value
  mh <- .f88_massive_hard(x)
  flags <- c(if (a$undesignated) "a_horizon_partly_undesignated")
  if (umbric && .f74_always_moist(x)) {
    mh <- rep(FALSE, x$n); flags <- c(flags, "umbric_always_moist_no_consistence_restriction")
  }
  # the dark part: the sure run (dark), then the layers of unknown colour
  # that may extend it
  L <- a$layers
  sure <- integer(0); maybe <- integer(0); stop_sure <- FALSE
  for (i in L) {
    if (isFALSE(dark[i]) || is.na(x$bot[i])) break
    maybe <- c(maybe, i)
    if (isTRUE(dark[i]) && !stop_sure) sure <- c(sure, i) else stop_sure <- TRUE
  }
  if (!length(maybe)) return(.idk_result(x, id, FALSE, pg, layers = integer(0), flags = flags,
                                         notes = "the A is not dark (moist value or chroma above 3)"))
  wmean <- function(v, lay) {
    w <- x$bot[lay] - x$top[lay]
    if (anyNA(v[lay]) || sum(w) <= 0) NA_real_ else sum(v[lay] * w) / sum(w)
  }
  # the C horizon below the A
  below <- which(seq_len(x$n) > max(L) & !x$rock & !is.na(x$top) & !.f74_ho(x))
  cdes <- below[!is.na(x$master[below]) & grepl("^C", x$master[below])]
  cref <- if (length(cdes)) cdes[1L] else if (length(below)) below[length(below)] else NA_integer_
  c_flag <- if (!length(cdes) && !is.na(cref)) "c_horizon_read_as_the_deepest_layer"
  c_oc <- if (is.na(cref)) NA_real_ else oc[cref]
  status <- function(lay) {
    T <- x$bot[lay[length(lay)]] - x$top[lay[1L]]
    th <- T >= 18 && (is.null(max_cm) || T <= max_cm)
    o <- wmean(oc, lay)
    oc_abs <- if (umbric) .f88_cmp(o, ">", 2.5) else .f88_cmp(o, ">=", 2.5)
    oc_c <- .f88_cmp(o - c_oc, ">=", 0.6)
    b <- wmean(bs, lay)
    bs_ok <- if (umbric) .f88_cmp(b, "<", 50) else .f88_cmp(b, ">=", 50)
    st <- !any(mh[lay] %in% TRUE)
    .f88_and(th, .f88_or(oc_abs, oc_c), bs_ok, st)
  }
  # the dark part may end after the sure run or after any layer of unknown
  # colour that follows it: each end is a case, and the answer is known
  # when every case agrees
  ks <- seq.int(max(length(sure), 1L), length(maybe))
  sts <- vapply(ks, function(k) status(maybe[seq_len(k)]), NA)
  if (!length(sure)) sts <- c(sts, FALSE)
  value <- if (all(sts %in% TRUE)) TRUE else if (all(sts %in% FALSE)) FALSE else NA
  lay <- if (isTRUE(value)) sure else maybe
  ev_o <- wmean(oc, lay)
  .idk_result(x, id, value, pg, layers = if (isFALSE(value)) integer(0) else lay,
              missing = if (is.na(value)) c("munsell_value_moist", "munsell_chroma_moist", "oc_pct", "bs_pct"),
              flags = c(flags, c_flag),
              evidence = list(thickness_cm = x$bot[lay[length(lay)]] - x$top[lay[1L]], oc = ev_o,
                              oc_c = c_oc, bs = wmean(bs, lay), max_cm = max_cm))
}

#' Plinthite of the Indonesian key
#'
#' v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 46): iron concretions and
#' gravel above 5 \% by volume (p. 10, Plintik): \code{plinthite_pct} plus
#' \code{ferric_nodules_pct} above \code{gt} in a layer (not rock) starting
#' within \code{max_top_cm}. Field observations: neither recorded, absent;
#' a v suffix with no amount recorded, undecided.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_top_cm The depth (cm).
#' @param gt The volume (\%).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
plinthite_idktn <- function(pedon, max_top_cm = 125, gt = 5) {
  x <- .f74_ctx(pedon)
  pg <- "10"
  if (!x$n) return(.idk_result(x, "plinthite", FALSE, pg))
  p <- .f88_num(x, "plinthite_pct"); f <- .f88_num(x, "ferric_nodules_pct")
  tot <- ifelse(is.na(p) & is.na(f), NA_real_, ifelse(is.na(p), 0, p) + ifelse(is.na(f), 0, f))
  suf <- ifelse(is.na(x$desg), NA_character_, sub("^[0-9]*[A-Z]+(/[A-Z]+)?", "", x$desg))
  mark <- !is.na(suf) & grepl("v", suf)
  v <- ifelse(!is.na(tot), tot > gt, ifelse(mark, NA, FALSE))
  v[x$rock | is.na(x$top) | x$top > max_top_cm] <- FALSE
  value <- .f88_any(v)
  .idk_result(x, "plinthite", value, pg, layers = which(v %in% TRUE | is.na(v)),
              missing = c("plinthite_pct", "ferric_nodules_pct"),
              flags = c(if (all(is.na(tot))) "plinthite_not_recorded_absent",
                        if (anyNA(v)) "plinthite_suffix_without_amount"),
              evidence = list(gt = gt, max_top_cm = max_top_cm))
}

#' Weatherable minerals of the Nitosol
#'
#' v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 43): weatherable minerals of
#' \code{min_pct} \% or more within \code{max_top_cm} cm
#' (\code{weatherable_minerals_fao74()}). Not measured: read as below the
#' limit (FALSE), noted and capped at grade C, unless the profile shows signs
#' of little-weathered material, which leave it undecided: weatherable
#' minerals recorded in some layer (measured or seen), volcanic material
#' (parent material, layer origin, glass or pyroclastic fragments), a young
#' parent material (recent alluvium, colluvium, tephra), or a CEC of the
#' clay (NH4OAc) above 24 in a layer below the A within that depth.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_pct The limit (\%).
#' @param max_top_cm The depth (cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
weatherable_idktn <- function(pedon, min_pct = 10, max_top_cm = 50) {
  x <- .f74_ctx(pedon)
  pg <- "32"
  if (!x$n) return(.idk_result(x, "weatherable", FALSE, pg))
  r <- weatherable_minerals_fao74(pedon, min_pct = min_pct, max_top_cm = max_top_cm)
  if (!is.na(r$passed))
    return(.idk_result(x, "weatherable", r$passed, pg, layers = .f88_ctx_rows(x, r),
                       evidence = list(min_pct = min_pct, max_top_cm = max_top_cm, measured = TRUE)))
  wm <- .f88_num(x, "weatherable_minerals_pct"); wv <- .f88_num(x, "weatherable_minerals_visible_pct")
  rec <- any(!is.na(wm)) || any(!is.na(wv) & wv > 0)
  volc_re <- "volcan|tephr|\\bash|pumic|cinder|scoria|andesit|dacit|rhyolit|obsidian|tuff|ignimbrit|pyroclast|vulkan"
  young_re <- "recent|young|holocen|alluvi|colluvi|tephr|baru|muda"
  pm <- .f88_site(x, "parent_material")
  pmt <- if (is.na(pm)) "" else .field_term(as.character(pm))
  lo <- .f88_chr(x, "layer_origin")
  gl <- .f88_num(x, "volcanic_glass_pct"); pf <- .f88_num(x, "pyroclastic_fragments_pct")
  volc <- grepl(volc_re, pmt) || any(!is.na(lo) & grepl(volc_re, lo)) ||
    any(!is.na(gl) & gl > 0) || any(!is.na(pf) & pf > 0)
  young <- grepl(young_re, pmt) || any(!is.na(lo) & grepl(young_re, lo))
  a <- .f88_a_run(x)
  sub <- which(!x$rock & !is.na(x$top) & x$top < max_top_cm &
                 !(seq_len(x$n) %in% (if (is.null(a)) integer(0) else a$layers)))
  cc <- .fao_cec_clay(x$h, "nh4oac")$value
  high <- any(!is.na(cc[sub]) & cc[sub] > 24)
  signs <- c(recorded = rec, volcanic = volc, young_parent_material = young, cec_clay_above_24 = high)
  if (any(signs)) {
    return(.idk_result(x, "weatherable", NA, pg, missing = "weatherable_minerals_pct",
                       notes = sprintf("weatherable minerals not measured, signs of little-weathered material: %s",
                                       paste(names(signs)[signs], collapse = ", ")),
                       evidence = list(min_pct = min_pct, max_top_cm = max_top_cm, signs = signs)))
  }
  .idk_result(x, "weatherable", FALSE, pg, stand_in = "weatherable_minerals_unmeasured_read_low",
              flags = "weatherable_minerals_not_measured_read_below_limit",
              notes = "weatherable minerals not measured and no sign of little-weathered material: read as below the limit (grade C)",
              evidence = list(min_pct = min_pct, max_top_cm = max_top_cm, signs = signs))
}

#' Vertic properties of the Indonesian key
#'
#' v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 42): cracks wider than 1 cm
#' to a depth of 50 cm (p. 10), measured from the soil surface and with no
#' B horizon asked: \code{cracks_width_cm} above 1 in a layer that starts
#' above 50 cm, with the cracks reaching 50 cm (\code{cracks_depth_cm} 50 or
#' more where recorded, else the base of the cracked layers below that
#' layer). Cracks not recorded: absent, flagged; cracks wider than 1 cm
#' whose depth cannot be told: undecided.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
vertic_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "10"
  if (!x$n) return(.idk_result(x, "vertic", FALSE, pg))
  cw <- .f88_num(x, "cracks_width_cm"); cd <- .f88_num(x, "cracks_depth_cm")
  cr <- !is.na(cw) & cw > 1 & !x$rock & !is.na(x$top)
  start <- which(cr & x$top < 50)
  reach <- vapply(start, function(i) {
    if (!is.na(cd[i])) return(cd[i] >= 50)
    j <- i
    while (j < x$n && cr[j + 1L] && !is.na(x$bot[j]) && abs(x$top[j + 1L] - x$bot[j]) <= 0.5) j <- j + 1L
    if (!is.na(x$bot[j]) && x$bot[j] >= 50) TRUE else if (is.na(x$bot[j])) NA else FALSE
  }, NA)
  value <- if (any(reach %in% TRUE)) TRUE else if (anyNA(reach)) NA else FALSE
  .idk_result(x, "vertic", value, pg, layers = start[!(reach %in% FALSE)],
              missing = if (is.na(value)) c("cracks_depth_cm", "bottom_cm"),
              flags = if (all(is.na(cw))) "cracks_not_recorded_absent",
              evidence = list(width_gt_cm = 1, depth_cm = 50))
}

#' Hydromorphic properties in a depth window
#'
#' v0.9.518 (items 13, 24): the hydromorphic properties of 1974
#' (\code{hydromorphic_properties_fao74()}, per layer) in some layer that
#' overlaps \code{top}-\code{bottom} cm ("within 50-100 cm", the Gleik units).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param top,bottom The window (cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
hydromorphic_idktn <- function(pedon, top = 50, bottom = 100) {
  x <- .f74_ctx(pedon)
  pg <- "26-36"
  if (!x$n) return(.idk_result(x, "hydromorphic", FALSE, pg))
  h <- hydromorphic_properties_fao74(pedon, max_top_cm = bottom)
  v <- .f88_values(h, x$n)
  si <- character(0)
  # a stand-in decided the 1974 reader: its layers
  if (length(h$evidence$stand_in) && !is.na(h$passed)) {
    v <- rep(FALSE, x$n)
    p <- match(as.integer(h$layers), x$idx)
    v[p[!is.na(p)]] <- TRUE
    si <- h$evidence$stand_in
  }
  w <- .fao_in_window(x$h, v, top, bottom, "some")
  .idk_result(x, "hydromorphic", w$value, pg, layers = w$layers %||% integer(0),
              missing = c(w$missing, if (is.na(w$value)) h$missing),
              flags = c(w$flags, h$evidence$flags), stand_in = if (!isFALSE(w$value)) si,
              evidence = list(window = c(top, bottom)))
}

#' The organic-carbon stock of the Humik units
#'
#' v0.9.518 (item 20): 12 kg of organic carbon per m2 or more (printed
#' "kg/m3"; a stock over 1 m2) to 1 m or to a hard layer shallower than
#' that, litter excluded: the sum over the mineral and organic layers (not
#' a surface O of litter, designated Oi or L) of OC / 100 x bulk density x
#' thickness x (1 - coarse fragments / 100) x 10. A layer without OC or
#' bulk density leaves the stock undecided unless the layers recorded
#' already reach the line; no pedotransfer.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min The line (kg per m2).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
oc_stock_idktn <- function(pedon, min = 12) {
  x <- .f74_ctx(pedon)
  pg <- "27, 30-36"
  if (!x$n) return(.idk_result(x, "oc_stock", FALSE, pg))
  oc <- .f88_num(x, "oc_pct"); bd <- .f88_num(x, "bulk_density_g_cm3")
  cf <- .f88_num(x, "coarse_fragments_pct"); cf[is.na(cf)] <- 0
  rtop <- suppressWarnings(min(x$top[x$rock], na.rm = TRUE))
  base <- if (is.finite(rtop) && rtop < 100) rtop else 100
  litter <- !is.na(x$desg) & grepl("^(Oi|L)", x$desg) & !is.na(x$top) & x$top == min(x$top, na.rm = TRUE)
  ov <- pmax(pmin(x$bot, base) - pmax(x$top, 0), 0); ov[is.na(ov)] <- 0
  use <- ov > 0 & !x$rock & !litter
  s <- oc / 100 * bd * ov * (1 - cf / 100) * 10
  lo <- sum(s[use & !is.na(s)])
  und <- any(use & is.na(s))
  covered <- .fao_window(x$h, 0, base)$filled
  value <- if (lo >= min) TRUE else if (und || !covered) NA else FALSE
  .idk_result(x, "oc_stock", value, pg, layers = which(use),
              missing = c(if (any(use & is.na(bd))) "bulk_density_g_cm3", if (any(use & is.na(oc))) "oc_pct",
                          if (!covered) "bottom_cm"),
              evidence = list(stock_kg_m2 = round(lo, 2), to_cm = base, min = min,
                              complete = !und && covered))
}

#' A lithic or paralithic contact
#'
#' v0.9.518 (soilKey's reading): continuous hard rock (an R layer, the rock
#' reader of the FAO legends) or a paralithic layer (a Cr designation, or
#' weathered rock recorded as such) starting within \code{max_top_cm} cm. A
#' contact is a field observation: not recorded, absent.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_top_cm The depth (cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
contact_idktn <- function(pedon, max_top_cm = 50) {
  x <- .f74_ctx(pedon)
  pg <- "29-36"
  if (!x$n) return(.idk_result(x, "contact", FALSE, pg))
  cr <- !is.na(x$desg) & grepl("^[0-9]*Cr", x$desg)
  hit <- which((x$rock | cr) & !is.na(x$top) & x$top <= max_top_cm)
  .idk_result(x, "contact", length(hit) > 0L, pg, layers = hit,
              flags = if (any(cr[hit] & !x$rock[hit])) "paralithic_from_designation_Cr",
              evidence = list(max_top_cm = max_top_cm))
}

# The layers of the B a Macam reads (the B the Jenis accepted): for a
# diagnostic kind, the gate B (.idk_gate_b()), held to `to_cm`; any_b: the
# B of .idk_any_b(). Returns layers, flags, stand-ins.
.idk_macam_b <- function(x, kind, to_cm = 125) {
  if (kind == "any_b") return(.idk_any_b(x, to_cm))
  g <- .idk_gate_b(x, kind)
  if (isTRUE(g$passed)) {
    L <- g$layers[!is.na(x$top[g$layers]) & x$top[g$layers] <= to_cm]
    return(list(layers = L, flags = g$flags, stand_in = g$stand_in))
  }
  .idk_any_b(x, to_cm)
}

#' Base saturation in the B of a Macam
#'
#' Base saturation (NH4OAc) below \code{lt} \% in some layer of the B the
#' Jenis accepted, starting within \code{to_cm} cm (\code{mode = "some"}),
#' or \code{ge} \% or more in every one of them (\code{mode = "all"}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind The B: \code{"argillic_b"}, \code{"cambic_b"},
#'   \code{"oxic_b"}, \code{"spodic_b"} or \code{"any_b"}.
#' @param lt,ge The limits.
#' @param to_cm The depth (cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
b_bs_idktn <- function(pedon, kind = c("argillic_b", "cambic_b", "oxic_b", "spodic_b", "any_b"),
                       lt = NULL, ge = NULL, to_cm = 125) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- "31-36"
  if (!x$n) return(.idk_result(x, "b_bs", FALSE, pg))
  b <- .idk_macam_b(x, kind, to_cm)
  L <- b$layers
  if (!length(L)) return(.idk_result(x, "b_bs", FALSE, pg, notes = sprintf("no %s", kind)))
  bs <- .f88_bs(x)
  value <- if (!is.null(lt)) .f88_any(.f88_cmp(bs$value[L], "<", lt))
           else .f88_all(.f88_cmp(bs$value[L], ">=", ge))
  value <- .idk_b_unknown(value, b, if (!is.null(lt)) "some" else "every")
  .idk_result(x, "b_bs", value, pg, layers = L, missing = "bs_pct",
              flags = c(b$flags, .f88_flags(bs$flags, L)), stand_in = b$stand_in,
              evidence = list(kind = kind, lt = lt, ge = ge, to_cm = to_cm, bs = bs$value[L]))
}

#' The CEC of the clay in the B of a Macam
#'
#' v0.9.518 (items 14, 25): the CEC by NH4OAc (\code{cec_cmol}) x 100 / clay
#' (p. 13, no correction for organic carbon) below \code{lt} (and, with
#' \code{ge}, at least \code{ge}: the ortoksik band of 16 to 24) in some
#' layer of the B starting within \code{to_cm} cm. The NH4Cl footnotes of
#' the Kandik and Ortoksik units are not tested (item 25).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind The B (as \code{b_bs_idktn()}).
#' @param lt,ge The limits (cmol(+) per kg clay).
#' @param to_cm The depth (cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
b_cec_clay_idktn <- function(pedon, kind = c("argillic_b", "cambic_b", "oxic_b", "spodic_b", "any_b"),
                             lt = 24, ge = NULL, to_cm = 125) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- "13, 28-35"
  if (!x$n) return(.idk_result(x, "b_cec_clay", FALSE, pg))
  b <- .idk_macam_b(x, kind, to_cm)
  L <- b$layers
  if (!length(L)) return(.idk_result(x, "b_cec_clay", FALSE, pg, notes = sprintf("no %s", kind)))
  cc <- .fao_cec_clay(x$h, "nh4oac")
  m <- .fao_cec_method(x$h)
  val <- cc$value
  val[!is.na(m) & m == "nh4cl"] <- NA_real_
  v <- .f88_cmpr(val, "<", lt)
  if (!is.null(ge)) v <- .f88_and(v, .f88_cmpr(val, ">=", ge))
  value <- .idk_b_unknown(.f88_any(v[L]), b, "some")
  .idk_result(x, "b_cec_clay", value, pg, layers = L[v[L] %in% TRUE],
              missing = c("cec_cmol", "clay_pct"),
              flags = c(b$flags, .f88_flags(cc$flags, L)), stand_in = b$stand_in,
              evidence = list(kind = kind, lt = lt, ge = ge, cec_clay = round(val[L], 1)))
}

#' The Akrik units: an acric CEC in the B
#'
#' The CEC by NH4Cl of 1.5 me per 100 g clay or less
#' (\code{acric_cec_fao74()}) in some layer of the B within \code{to_cm} cm
#' (Oksisol Akrik, Lateritik Akrik, pp. 35-36).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind The B (as \code{b_bs_idktn()}).
#' @param to_cm The depth (cm).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
b_acric_idktn <- function(pedon, kind = c("oxic_b", "any_b"), to_cm = 125) {
  kind <- match.arg(kind)
  x <- .f74_ctx(pedon)
  pg <- "35-36"
  if (!x$n) return(.idk_result(x, "b_acric", FALSE, pg))
  b <- .idk_macam_b(x, kind, to_cm)
  L <- b$layers
  if (!length(L)) return(.idk_result(x, "b_acric", FALSE, pg, notes = sprintf("no %s", kind)))
  r <- acric_cec_fao74(pedon)
  v <- .f88_values(r, x$n)
  value <- .idk_b_unknown(.f88_any(v[L]), b, "some")
  .idk_result(x, "b_acric", value, pg, layers = L[v[L] %in% TRUE], missing = r$missing,
              flags = c(b$flags, r$evidence$flags), stand_in = b$stand_in,
              evidence = list(kind = kind, to_cm = to_cm))
}

#' The colour of the B in the Rodik and Kromik units
#'
#' v0.9.518 (item 22, option a): the rubbed moist colour ("the soil mixed";
#' the moist colour where no rubbed colour is recorded, flagged) of every
#' layer of the B the Jenis accepted, within 125 cm, as the FAO 1974
#' readings of the Rhodic and Chromic units: rhodic, a hue redder than 5YR,
#' a moist value below 4 and a dry value no more than one unit above it (a
#' dry value not recorded leaves it undecided); chromic, a hue of 7.5YR with
#' a chroma above 4, or a hue redder than 7.5YR; red_hue (Lateritik Rodik,
#' p. 36), a hue redder than 5YR.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param kind The B (as \code{b_bs_idktn()}).
#' @param colour \code{"rhodic"}, \code{"chromic"} or \code{"red_hue"}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
b_colour_idktn <- function(pedon, kind = c("argillic_b", "cambic_b", "oxic_b", "spodic_b", "any_b"),
                           colour = c("rhodic", "chromic", "red_hue")) {
  kind <- match.arg(kind); colour <- match.arg(colour)
  x <- .f74_ctx(pedon)
  pg <- "29-36"
  if (!x$n) return(.idk_result(x, "b_colour", FALSE, pg))
  b <- .idk_macam_b(x, kind, 125)
  L <- b$layers
  if (!length(L)) return(.idk_result(x, "b_colour", FALSE, pg, notes = sprintf("no %s", kind)))
  rb <- .fao_colour_rubbed(x$h)
  col <- .f88_colours(x)
  hue <- rb$hue; val <- rb$value; chr <- rb$chroma
  v <- switch(colour,
    rhodic = .f88_and(.fao_hue_cmp(hue, "5YR", "redder"), .f88_cmp(val, "<", 4),
                      .f88_cmp(col$vd - val, "<=", 1)),
    chromic = {
      eq <- .fao_hue_rank(hue) == .fao_hue_rank("7.5YR")
      .f88_or(.f88_and(eq, .f88_cmp(chr, ">", 4)), .fao_hue_cmp(hue, "7.5YR", "redder"))
    },
    red_hue = .fao_hue_cmp(hue, "5YR", "redder"))
  value <- .idk_b_unknown(.f88_all(v[L]), b, "every")
  .idk_result(x, "b_colour", value, pg, layers = L,
              missing = c("munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist",
                          if (colour == "rhodic") "munsell_value_dry"),
              flags = c(b$flags, .f88_flags(rb$flags, L),
                        if (colour == "rhodic" && any(is.na(col$vd[L]))) "dry_value_not_recorded"),
              stand_in = b$stand_in,
              evidence = list(kind = kind, colour = colour, hue = hue[L], value = val[L], chroma = chr[L]))
}

#' Clay lamellae (Arenosol Luvik)
#'
#' v0.9.518 (item 30, option a): \code{lamellae_cumulative_cm} recorded above
#' 0, or a layer designated with lamellae (E&Bt, "lam") or a Bt under 5 cm
#' thick (Table 2: thin layers under 5 cm) with more clay measured than the
#' layer above; within 125 cm. Not recorded: absent.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
lamellae_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "16, 28"
  if (!x$n) return(.idk_result(x, "lamellae", FALSE, pg))
  lc <- .f88_num(x, "lamellae_cumulative_cm")
  clay <- .f88_num(x, "clay_pct")
  th <- x$bot - x$top
  ld <- !is.na(x$desg) & (grepl("&B|lam", x$desg) | (grepl("^[0-9]*Bt", x$desg) & !is.na(th) & th < 5))
  up <- c(NA_real_, clay[-x$n])
  more <- .f88_cmp(clay - up, ">", 0)
  ok <- !x$rock & !is.na(x$top) & x$top <= 125
  rec <- ok & !is.na(lc) & lc > 0
  des <- ok & ld
  value <- if (any(rec) || any(des & more %in% TRUE)) TRUE else if (any(des & is.na(more))) NA else FALSE
  .idk_result(x, "lamellae", value, pg, layers = which(rec | des),
              missing = if (is.na(value)) "clay_pct",
              flags = c(if (any(des)) "lamellae_from_designation",
                        if (!any(rec | des)) "lamellae_not_recorded_absent"))
}

#' An albic horizon bordering the argillic B or a fragipan
#'
#' The exclusion of the Podsolik and Mediteran (pp. 32-33): an albic E (the
#' FAO 1974 reader) whose base is the top of the argillic B, or that lies
#' directly on a fragipan (a layer designated with x), and that meets the
#' conditions of the Planosol (p. 34; \code{planosols_gate_fao74()}): item
#' 39 as Hugo decided it on 2026-12-14.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
albic_border_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "32-33"
  if (!x$n) return(.idk_result(x, "albic_border", FALSE, pg))
  ae <- .f88_hz_albic_e(x)$units
  if (!length(ae)) return(.idk_result(x, "albic_border", FALSE, pg, notes = "no albic E"))
  ar <- .idk_b_units(x, "argillic_b")
  frag <- !is.na(x$desg) & grepl("^[0-9]*[A-Z]+[a-z0-9]*x", x$desg)
  out <- vapply(ae, function(u) {
    k <- max(u$layers) + 1L
    if (k > x$n) return(FALSE)
    on_ar <- any(vapply(ar, function(a) a$layers[1L] == k, NA))
    und_ar <- any(vapply(ar, function(a) a$layers[1L] == k && is.na(a$status), NA))
    hit <- (on_ar && !und_ar) || frag[k]
    if (hit) { if (isTRUE(u$status)) TRUE else NA }
    else if (und_ar) NA else FALSE
  }, NA)
  border <- .f88_any(out)
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 39): the albic E excludes
  # only when it meets the Planosol's conditions (an abrupt textural change
  # or a fragipan under it, hydromorphic properties in it): the Planosol gate
  pl <- if (isFALSE(border)) NULL else planosols_gate_fao74(pedon)
  value <- if (is.null(pl)) FALSE else .fao_and(border, pl$passed)
  .idk_result(x, "albic_border", value, pg,
              layers = unlist(lapply(ae[!(out %in% FALSE)], `[[`, "layers")) %||% integer(0),
              missing = c("munsell_value_moist", "munsell_value_dry", "clay_pct", if (!is.null(pl)) pl$missing),
              stand_in = if (!is.null(pl) && !isFALSE(value)) .f74_si(pl),
              evidence = list(albic_on_argillic_or_fragipan = border,
                              planosol_conditions = if (!is.null(pl)) pl$passed))
}

#' Gleisol Hidrik: always water-saturated and unripe
#'
#' v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 36): a Gleisol always
#' saturated with water and unripe (p. 31). Permanent saturation is a field
#' observation: a peraquic moisture regime, 360 days or more of saturation
#' (\code{water_saturation_days}), a water table at or above the surface, or
#' a very poorly drained site; not recorded, absent (noted). Unripe: the n
#' value above 0.7 in some layer within 50 cm; with no n value, a measured
#' bulk density of 0.6 or less within 50 cm (the field water content above
#' 100 \% of p. 31 has no column; so low a density in a mineral Gleisol
#' implies it); neither recorded, not unripe, unless a ripening class of the
#' Dutch notation (\code{ripening_class_nl}) records unripe mud, which leaves
#' it undecided.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
hydric_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "31"
  if (!x$n) return(.idk_result(x, "hydric", FALSE, pg))
  # permanent saturation
  smr <- .f88_site(x, "soil_moisture_regime")
  dr <- .f88_site(x, "drainage_class")
  wsd <- .f88_num(x, "water_saturation_days")
  wt <- .f88_site(x, "water_table_cm_above_surface")
  sat <- (!is.na(smr) && grepl("peraquic", tolower(as.character(smr)))) ||
    any(!is.na(wsd) & wsd >= 360) ||
    (!is.na(wt) && suppressWarnings(as.numeric(wt)) >= 0) ||
    (!is.na(dr) && grepl("^very poorly|muito mal", tolower(as.character(dr))))
  if (!isTRUE(sat))
    return(.idk_result(x, "hydric", FALSE, pg, flags = "permanent_saturation_not_recorded_absent",
                       notes = "permanent saturation is a field observation: not recorded, absent"))
  w50 <- which(!x$rock & !is.na(x$top) & x$top < 50)
  nv <- .f88_num(x, "n_value")
  bd <- .f88_num(x, "bulk_density_g_cm3")
  rc <- .f88_chr(x, "ripening_class_nl")
  if (any(!is.na(nv[w50]))) {
    value <- .f88_any(.f88_cmp(nv[w50], ">", 0.7))
    how <- "n_value"
  } else if (any(!is.na(bd[w50]))) {
    value <- .f88_any(.f88_cmp(bd[w50], "<=", 0.6))
    how <- "bulk_density"
  } else if (any(!is.na(rc[w50]) & grepl("ongerijpt|unripe", rc[w50]))) {
    value <- NA; how <- "ripening_class_unripe"
  } else {
    value <- FALSE; how <- "nothing_recorded"
  }
  .idk_result(x, "hydric", value, pg, layers = w50,
              missing = c("n_value", "bulk_density_g_cm3"),
              flags = c(if (how == "bulk_density") "unripe_read_from_bulk_density",
                        if (how == "nothing_recorded") "unripeness_not_recorded_absent"),
              evidence = list(saturated = sat, read_from = how))
}

#' Gleisol Molik: a mollic A with base saturation above 50 \%
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param gt The limit.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
mollic_bs_idktn <- function(pedon, gt = 50) {
  x <- .f74_ctx(pedon)
  pg <- "31"
  if (!x$n) return(.idk_result(x, "mollic_bs", FALSE, pg))
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 45): the mollic A of p. 9
  mo <- dark_a_idktn(pedon, "mollic")
  if (isFALSE(mo$passed)) return(.idk_result(x, "mollic_bs", FALSE, pg, notes = "no mollic A"))
  L <- .f88_ctx_rows(x, mo)
  if (!length(L)) { a <- .f88_a_run(x); L <- if (is.null(a)) integer(0) else a$layers }
  bs <- .f88_bs(x)$value
  b <- if (length(L)) .f88_all(.f88_cmp(bs[L], ">", gt)) else NA
  value <- .fao_and(mo$passed, b)
  .idk_result(x, "mollic_bs", value, pg, layers = L,
              missing = c(mo$missing, if (is.na(b)) "bs_pct"))
}

#' Gleisol Fluvik: stratification or irregular organic matter
#'
#' Stratified by different deposition, or an irregular organic-matter
#' content in the profile (p. 31): the readings of the recent alluvial
#' deposits of 1974 (\code{recent_alluvial_deposits_fao74()}), its
#' irregular organic carbon, or a \code{stratification_pattern} recorded
#' within 125 cm; no origin asked, and the flooding of the site is not read
#' (it is not stratification).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
fluvic_idktn <- function(pedon) {
  x <- .f74_ctx(pedon)
  pg <- "31"
  if (!x$n) return(.idk_result(x, "fluvic", FALSE, pg))
  r <- recent_alluvial_deposits_fao74(pedon)
  ev <- r$evidence
  # v0.9.518 (Hugo, 2026-12-14, id_ktn2014 item 37): the stratification
  # recorded in the profile (within 125 cm), not the flooding of the site
  w <- .fao_window(x$h, 0, 125)
  sp <- .f88_chr(x, "stratification_pattern")[w$layers]
  strat <- any(!is.na(sp) & !(sp %in% c("none", "no", "absent")))
  value <- .fao_or(ev$om_irregular, strat)
  .idk_result(x, "fluvic", value, pg, missing = "oc_pct",
              flags = if (!any(!is.na(sp))) "stratification_not_recorded_absent",
              evidence = list(om_irregular = ev$om_irregular, stratified = strat))
}


# --- C Lateritik (p. 36; item 6) ----------------------------------------------------------

#' The Lateritik of the Indonesian key
#'
#' v0.9.518 (item 6, the printed order): a layer of the B (any layer below
#' the A, not C or rock) starting within 125 cm with \code{min_pct} \% or
#' more by volume of plinthite and iron concretions together
#' (\code{plinthite_pct} plus \code{ferric_nodules_pct}). Field
#' observations: neither recorded, none; a v or c suffix with no amount
#' recorded leaves it undecided.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_pct The volume (\%).
#' @return A \code{\link{DiagnosticResult}}.
#' @keywords internal
#' @noRd
lateritik_idktn <- function(pedon, min_pct = 30) {
  x <- .f74_ctx(pedon)
  pg <- "36"
  if (!x$n) return(.idk_result(x, "lateritik", FALSE, pg))
  p <- .f88_num(x, "plinthite_pct"); f <- .f88_num(x, "ferric_nodules_pct")
  tot <- ifelse(is.na(p) & is.na(f), NA_real_, ifelse(is.na(p), 0, p) + ifelse(is.na(f), 0, f))
  suf <- ifelse(is.na(x$desg), NA_character_, sub("^[0-9]*[A-Z]+(/[A-Z]+)?", "", x$desg))
  mark <- !is.na(suf) & grepl("[vc]", suf)
  v <- ifelse(!is.na(tot), tot >= min_pct, ifelse(mark, NA, FALSE))
  sub <- .f88_b_layer(x) & !is.na(x$top) & x$top <= 125
  v[!sub] <- FALSE
  value <- .f88_any(v)
  .idk_result(x, "lateritik", value, pg, layers = which(v %in% TRUE | is.na(v)),
              missing = c("plinthite_pct", "ferric_nodules_pct"),
              flags = if (any(is.na(v))) "plinthite_or_concretions_suffix_without_amount",
              evidence = list(min_pct = min_pct))
}
