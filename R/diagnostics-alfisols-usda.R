# =============================================================
# USDA Soil Taxonomy 13ed -- Alfisols helpers (Cap 5, pp 73-115)
# =============================================================
#
# Alfisols are soils with an argillic, kandic, or natric horizon (or a
# fragipan with thick clay films) that are not Ultisols or Mollisols; the
# order key itself has no base-saturation test (KST 13th ed., p. 70).
# =============================================================


#' Alfisol Order qualifier
#' Pass when argillic OR kandic horizon present + BS >= 35\% in some part.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
alfisol_qualifying_usda <- function(pedon) {
  ar <- argillic_or_kandic_usda(pedon, max_top_cm = 200)
  if (!isTRUE(ar$passed)) {
    return(DiagnosticResult$new(
      name = "alfisol_qualifying_usda", passed = FALSE,
      layers = integer(0),
      evidence = list(reason = "no argillic or kandic"),
      missing = ar$missing,
      reference = "Soil Survey Staff (2022), KST 13ed, Ch. 5"
    ))
  }
  h <- pedon$horizons
  cand <- which(!is.na(h$top_cm) & h$top_cm < 200)
  bs <- h$bs_pct[cand]
  miss <- if (all(is.na(bs))) "bs_pct" else character(0)
  high_bs <- any(!is.na(bs) & bs >= 35)
  passed <- isTRUE(high_bs)
  DiagnosticResult$new(
    name = "alfisol_qualifying_usda", passed = passed,
    layers = ar$layers,
    evidence = list(argic_or_kandic = ar, high_bs = high_bs),
    missing = miss,
    reference = "Soil Survey Staff (2022), KST 13ed, Ch. 5"
  )
}


#' Aqualf Suborder qualifier (aquic conditions in argillic Alfisol).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
aqualf_qualifying_usda <- function(pedon) {
  res <- aquic_conditions_usda(pedon, max_top_cm = 50)
  res$name <- "aqualf_qualifying_usda"
  res
}


#' Glossic horizon (Glossaqualfs, Glossocryalfs, Glossudalfs, Fraglossudalfs)
#'
#' v0.9.465: the glossic horizon of the KST (13th ed., Ch. 3, p. 25), a
#' horizon 5 cm or more thick, formed by the degradation of an argillic,
#' kandic or natric horizon, made of an eluvial part of albic materials (15 to
#' 85\% of its volume) and an illuvial part, remnants of the argillic, kandic
#' or natric horizon. Read as
#' \itemize{
#'   \item layers recorded as the glossic horizon: designations E/B or B/E
#'     (with suffixes and discontinuities, e.g. E/Bt, 2Bt/E; A2/B, B/A2 in the
#'     older notation) or the word "glossic", or an \code{albic_materials_pct}
#'     (else \code{tongue_vol_pct}) of 15 to 85\%; a share recorded outside
#'     that range rules the layer out;
#'   \item whose eluvial part is albic materials (KST p. 32, read with the
#'     colour of \code{.usda_albic_status()}): the colour of an E/B layer or
#'     of the E horizon above it, the colour of that E horizon for a B/E layer
#'     (whose recorded colour is that of the B part); a recorded
#'     \code{albic_materials_pct} of 15 to 85\% is albic materials as such;
#'   \item 5 cm or more thick (contiguous layers), at the top of or within an
#'     argillic, kandic or natric horizon.
#' }
#' Tongues are a field observation: a profile whose designations are recorded
#' and show no glossic layer has none (\code{FALSE}). The result is \code{NA}
#' when no designation is recorded, or when the colour of the eluvial part or
#' the argillic, kandic or natric horizon is undecided. Until v0.9.464 it
#' passed on the WRB albic horizon (claric colours) in any layer above the top
#' of the argillic horizon, so a pale E over a Bt with no tongues made a
#' Glossudalf once its dry colour was known.
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}}: \code{layers} the layers of the
#'   glossic horizon; \code{evidence} the candidate layers, the reading of
#'   their eluvial part, the thickness and the argillic, kandic or natric
#'   horizon.
#' @noRd
glossic_subgroup_usda <- function(pedon) {
  ref <- "Soil Survey Staff (2022), KST 13th ed., Ch. 3, glossic horizon (p. 25)"
  h <- pedon$horizons
  n <- nrow(h)
  out <- function(passed, layers = integer(0), ev = list(), miss = character(0))
    DiagnosticResult$new(name = "glossic_subgroup_usda", passed = passed,
                         layers = layers, evidence = ev,
                         missing = if (isTRUE(passed) || isFALSE(passed)) character(0) else unique(miss),
                         reference = ref)
  if (!n) return(out(FALSE, ev = list(reason = "no horizons")))
  hz <- .sga_hz(pedon, "akn")
  if (isFALSE(hz$passed))
    return(out(FALSE, ev = list(reason = "no argillic, kandic or natric horizon")))

  # candidate layers: designations and recorded shares of albic materials
  raw <- .sga_chr(h, "designation")
  d <- .desg_master(raw, site = pedon$site)
  core <- sub("^\\^?[0-9]*", "", d)
  no_desg <- is.na(core) | !nzchar(trimws(core))
  eb <- !no_desg & grepl("^(E[a-z0-9']*/B|B[a-z0-9']*/(E|A2))", core)
  word <- !is.na(raw) & grepl("glossic", tolower(raw))
  amp <- .sga_num(h, "albic_materials_pct")
  share <- ifelse(is.na(amp), .sga_num(h, "tongue_vol_pct"), amp)
  share_ok <- !is.na(share) & .kst_round(share) >= 15 & .kst_round(share) <= 85
  cand <- (eb | word | share_ok) & !is.na(h$top_cm)
  cand[!is.na(share) & !share_ok] <- FALSE

  # the eluvial part: albic materials
  col <- .usda_albic_status(pedon)$colour
  is_e <- !no_desg & grepl("^E", core)
  el <- rep(NA, n)
  for (i in which(cand)) {
    if (!is.na(amp[i]) && share_ok[i]) { el[i] <- TRUE; next }
    up <- which(is_e & !is.na(h$top_cm) & h$top_cm < h$top_cm[i])
    e_up <- if (length(up)) col[up[which.max(h$top_cm[up])]] else NA
    e_dom <- (eb[i] && grepl("^E", core[i])) || (word[i] && is_e[i]) || (!eb[i] && !word[i])
    el[i] <- if (e_dom) .usda_or3(col[i], e_up) else e_up
  }

  # at the top of or within the argillic, kandic or natric horizon
  bot <- ifelse(is.na(h$bottom_cm), h$top_cm + 1, h$bottom_cm)
  near <- if (isTRUE(hz$passed)) cand & h$top_cm < hz$bottom & bot >= hz$top - 1e-6
          else cand
  G <- which(near & el %in% TRUE)
  M <- which(near & is.na(el))
  thk <- .sga_run_thickness(h, G)
  thk_max <- .sga_run_thickness(h, sort(c(G, M)))
  ev <- list(candidate_layers = which(cand), eluvial_albic = el[cand],
             glossic_thickness_cm = thk, horizon = hz$kind)
  colours <- c("munsell_value_moist", "munsell_value_dry",
               "munsell_chroma_moist", "munsell_chroma_dry")
  if (isTRUE(hz$passed) && thk >= 5 - 1e-6) return(out(TRUE, G, ev))
  if (thk_max >= 5 - 1e-6)
    return(out(NA, ev = ev, miss = c(if (length(M)) colours, hz$missing)))
  # no glossic layer: decided when the designations are recorded
  zone <- if (isTRUE(hz$passed)) which(!is.na(h$top_cm) & h$top_cm < hz$bottom)
          else which(!is.na(h$top_cm))
  if (any(no_desg[zone] & is.na(share[zone])))
    return(out(NA, ev = ev, miss = c("designation", "albic_materials_pct")))
  out(FALSE, ev = ev)
}


#' Ferric Subgroup helper (Ferrudalfs)
#'
#' v0.9.420 (audit item G3): the Ferrudalfs of the KST (13th ed., p. 86), a
#' glossic horizon and, in the argillic or kandic horizon, discrete nodules
#' 2.5 to 30 cm across, enriched with iron, with exteriors redder or of
#' higher chroma than the interiors. Read as \code{glossic_subgroup_usda()}
#' and \code{ferric_nodules_pct} above 0 in the argillic or kandic horizon;
#' the nodules are a field observation, absent when not recorded. Until
#' v0.9.419 it passed on Fe-DCB of 4\% or more in any B horizon.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
ferric_subgroup_usda <- function(pedon) {
  h <- pedon$horizons
  gl <- glossic_subgroup_usda(pedon)
  ar <- argillic_usda(pedon)
  ka <- kandic_horizon_usda(pedon)
  L <- unique(c(if (isTRUE(ar$passed)) ar$layers, if (isTRUE(ka$passed)) ka$layers))
  nod <- h$ferric_nodules_pct %||% rep(NA_real_, nrow(h))
  has_nod <- length(L) > 0L && any(!is.na(nod[L]) & nod[L] > 0)
  nodules <- if (has_nod) TRUE else if (length(L)) FALSE
             else if (isFALSE(.usda_or3(ar$passed, ka$passed))) FALSE else NA
  passed <- .and3(gl$passed, nodules)
  DiagnosticResult$new(
    name = "ferric_subgroup_usda", passed = passed,
    layers = if (isTRUE(passed)) L[!is.na(nod[L]) & nod[L] > 0] else integer(0),
    evidence = list(glossic = gl, iron_nodules = nodules),
    missing = if (is.na(passed)) unique(c(gl$missing, ar$missing, ka$missing)) else character(0),
    reference = "Soil Survey Staff (2022), KST 13th ed., Ch. 5, Ferrudalfs (p. 86)"
  )
}


#' Ultic Subgroup helper: argillic or kandic (any BS).
#'
#' v0.9.420 (audit item G4): with \code{alfisol = TRUE}, the Ultic subgroups
#' of the Alfisols (e.g. Ultic Paleustalfs, KST 13th ed., p. 109): an
#' argillic horizon (the kandic horizon when there is no argillic one) with a
#' base saturation (by sum of cations; NH4OAc stands in where it is not
#' recorded, audit reading L18) of less than 75\% throughout. The default
#' keeps the earlier reading (argillic or kandic horizon), which the
#' Spodosol, Mollisol and Andisol subgroups use.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param alfisol The reading of the Alfisol subgroups.
#' @noRd
ultic_subgroup_usda <- function(pedon, alfisol = FALSE) {
  if (!isTRUE(alfisol)) {
    res <- argillic_or_kandic_usda(pedon, max_top_cm = 200)
    res$name <- "ultic_subgroup_usda"
    return(res)
  }
  hz <- argillic_usda(pedon)
  if (!isTRUE(hz$passed)) {
    ka <- kandic_horizon_usda(pedon)
    if (isTRUE(ka$passed)) hz <- ka
    else hz$passed <- .usda_or3(hz$passed, ka$passed)
  }
  b <- .bs_sum_cations_usda(pedon)
  passed <- if (!isTRUE(hz$passed)) hz$passed else {
    bs <- b$bs[hz$layers]
    if (any(!is.na(bs) & .kst_round(bs) >= 75)) FALSE else if (anyNA(bs)) NA else TRUE
  }
  DiagnosticResult$new(
    name = "ultic_subgroup_usda", passed = passed,
    layers = if (isTRUE(passed)) hz$layers else integer(0),
    evidence = list(horizon = hz$name, base_saturation = if (isTRUE(hz$passed)) b$bs[hz$layers],
                    source = if (isTRUE(hz$passed)) unique(b$source[hz$layers])),
    missing = if (is.na(passed)) unique(c(hz$missing, "bs_pct")) else character(0),
    reference = "Soil Survey Staff (2022), KST 13th ed., Ch. 5, Ultic subgroups of the Alfisols"
  )
}
