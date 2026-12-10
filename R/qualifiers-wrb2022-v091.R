# ============================================================================
# WRB 2022 (4th ed.) -- Qualifiers Bloco A (v0.9.1).
#
# Adds the principal qualifiers required to fully wire the canonical
# Ch 4 lists for the first 5 RSGs of the key:
#
#   HS  Histosols    AT  Anthrosols   TC  Technosols
#   CR  Cryosols     LP  Leptosols
#
# Every function returns a DiagnosticResult, follows the .q_presence
# / DiagnosticResult$new contract, and is restricted to the canonical
# reference depth defined in WRB 2022 Ch 5.
#
# Where the WRB criterion needs a schema column not yet present in
# horizon_column_spec(), v0.9.1 uses the same proxy idiom already used
# by the v0.3.3 material diagnostics (e.g. limnic_material, solimovic_
# material): a designation- or site-pattern fallback, with an explicit
# `notes` annotation so the trace makes the proxy visible. Hard
# diagnostics (independent schema columns + lab-grade tests) are
# scheduled for v0.9.2 alongside the supplementary qualifiers.
# ============================================================================


# ---------- MATERIAL-BASED PRINCIPAL QUALIFIERS -----------------------------

#' Calcaric qualifier (ca): calcaric material in a layer >= 30 cm thick within
#' 100 cm, or in the major part above a shallow limiting layer; no calcic or
#' petrocalcic horizon.
#'
#' v0.9.316: WRB 2022 Ch 5 (p. 129), "having calcaric material in a layer,
#' >= 30 cm thick and within 100 cm of the mineral soil surface, or in the
#' major part between the mineral soil surface and a limiting layer starting
#' < 60 cm from the mineral soil surface; and not having a calcic or a
#' petrocalcic horizon starting <= 100 cm from the mineral soil surface".
#' Before v0.9.316 any horizon with >= 2% CaCO3 starting <= 100 cm passed (the
#' Bt2 of 88-107 cm of ISRIC's ZW005, of which 12 cm lie within 100 cm). The
#' layer is made of adjoining horizons of calcaric material
#' (.wrb_calcaric_status(): CaCO3, else the HCl reaction, Ch 3.3.3, p. 86);
#' the 30 cm are counted within 100 cm of the mineral soil surface (deeper
#' parts would make it Bathycalcaric, Ch 2.3.1, rule 6). An undecided calcic
#' horizon leaves Calcaric undecided.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_calcaric <- function(pedon) {
  h <- pedon$horizons
  ref <- "WRB (2022) Ch 5, Calcaric (p. 129); calcaric material, Ch 3.3.3 (p. 86)"
  ms <- .q_mineral_surface_cm(h)
  if (is.na(ms))
    return(DiagnosticResult$new(name = "Calcaric", passed = NA, layers = integer(0),
                                evidence = list(), missing = "caco3_pct", reference = ref))
  st <- .wrb_calcaric_status(h)
  lim <- tryCatch(.barrier_top_cm(pedon), error = function(e) NA_real_)
  to <- if (!is.na(lim) && lim < ms + 100) max(lim, ms) else ms + 100
  a <- if (to - ms >= 30) .q_run_tristate(h, st, 30, from = ms, to = to)
       else list(passed = FALSE, layers = integer(0))
  b <- if (is.na(lim) || lim - ms >= 60 || lim <= ms) FALSE else {
    yes <- .q_layers_thickness(h, which(st %in% TRUE), ms, lim)
    may <- .q_layers_thickness(h, which(!(st %in% FALSE)), ms, lim)
    if (yes > (lim - ms) / 2) TRUE else if (may <= (lim - ms) / 2) FALSE else NA
  }
  x <- c(a$passed, b)
  material <- if (any(x %in% TRUE)) TRUE else if (anyNA(x)) NA else FALSE
  # not a calcic or petrocalcic horizon starting <= 100 cm
  excl <- lapply(list(calcic = calcic, petrocalcic = petrocalcic),
                 function(f) tryCatch(f(pedon), error = function(e) NULL))
  # v0.9.413: an undecided horizon is no obstacle when no layer starting
  # <= 100 cm can hold its >= 15% CaCO3 (Ch 3.1.4, p. 37; 3.1.24, p. 56): the
  # layer is measured below 15%, or not measured and described as
  # non-calcareous. Until v0.9.413 a petrocalcic horizon undecided at 105 cm
  # (ISRIC's ES019) or a calcic one at 130 cm (PE009) left Calcaric undecided
  ca <- h$caco3_pct %||% rep(NA_real_, nrow(h))
  eff0 <- .wrb_field_noncalcareous(h)
  could <- !is.na(h$top_cm) & h$top_cm - ms <= 100 &
    ((!is.na(ca) & ca >= 15) | (is.na(ca) & !eff0))
  ex_state <- vapply(excl, function(d) {
    if (is.null(d)) return(NA)
    if (is.na(d$passed)) return(if (any(could)) NA else FALSE)
    if (!isTRUE(d$passed)) return(FALSE)
    top <- suppressWarnings(min(h$top_cm[d$layers], na.rm = TRUE))
    is.finite(top) && top - ms <= 100
  }, logical(1))
  excluded <- if (any(ex_state %in% TRUE)) TRUE else if (anyNA(ex_state)) NA else FALSE
  passed <- if (isFALSE(material) || isTRUE(excluded)) FALSE
            else if (isTRUE(material) && isFALSE(excluded)) TRUE else NA
  win <- !is.na(h$top_cm) & !is.na(h$bottom_cm) & h$bottom_cm > ms & h$top_cm < ms + 100
  DiagnosticResult$new(
    name = "Calcaric", passed = passed,
    layers = if (isTRUE(passed)) which(st %in% TRUE & win) else integer(0),
    evidence = list(calcaric_status = st, calcaric_layer_cm = a$thickness,
                    limiting_layer_cm = lim, calcic = excl$calcic,
                    petrocalcic = excl$petrocalcic),
    missing = if (is.na(passed))
                unique(c(if (is.na(material)) c("caco3_pct", "effervescence_class"),
                         if (is.na(excluded)) unlist(lapply(excl, function(d) d$missing))))
              else character(0),
    reference = ref)
}

#' Dolomitic qualifier (do): dolomitic material in upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_dolomitic <- function(pedon) .q_presence("Dolomitic", .wrb_dolomitic_material(pedon), 100, pedon)

# v0.9.413: dolomitic material is told by its effervescence with heated 1 M
# HCl (WRB 2022 Ch 3.3.5, p. 87), a field test (Annex 1, p. 200: a spoon of
# soil heated with a lighter); not recorded, it is absent, unless a
# designation names dolomite (dolomitic_material() reads it)
.wrb_dolomitic_material <- function(pedon) {
  dm <- dolomitic_material(pedon)
  .wrb_field_decided(dm, !isTRUE(dm$evidence$proxy$passed),
                     "effervescence with heated HCl not recorded")
}

#' Gypsiric qualifier (gc): gypsiric material >= 25 cm in upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_gypsiric <- function(pedon) .q_presence("Gypsiric", gypsiric_material(pedon), 100, pedon)

#' Tephric qualifier (tf): tephric material >= 30 cm in upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_tephric <- function(pedon) .q_presence("Tephric", tephric_material(pedon), 100, pedon)

#' Limnic qualifier (lm): limnic material (lacustrine / marine subaquatic
#' deposits) anywhere in the profile.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_limnic <- function(pedon) {
  lm <- limnic_material(pedon)
  DiagnosticResult$new(
    name = "Limnic", passed = isTRUE(lm$passed),
    layers = if (isTRUE(lm$passed)) lm$layers else integer(0),
    evidence = list(limnic = lm),
    missing = lm$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Limnic"
  )
}

#' Solimovic qualifier (sv): solimovic material (mass-movement deposits).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_solimovic <- function(pedon) {
  sv <- solimovic_material(pedon)
  DiagnosticResult$new(
    name = "Solimovic", passed = isTRUE(sv$passed),
    layers = if (isTRUE(sv$passed)) sv$layers else integer(0),
    evidence = list(solimovic = sv),
    missing = sv$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Solimovic"
  )
}

#' Ornithic qualifier (oc): ornithogenic material (bird-influenced topsoil)
#' in the upper 50 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_ornithic <- function(pedon) .q_presence("Ornithic", ornithogenic_material(pedon), 50, pedon)

#' Sulfidic qualifier (sf): hyper- OR hyposulfidic material in upper 100 cm
#' (the WRB Sulfidic qualifier covers either acidification class).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_sulfidic <- function(pedon) {
  hyper <- hypersulfidic_material(pedon)
  hypo  <- hyposulfidic_material(pedon)
  layers <- union(hyper$layers %||% integer(0), hypo$layers %||% integer(0))
  in_upper <- intersect(layers, .in_upper(pedon, 100))
  passed <- (isTRUE(hyper$passed) || isTRUE(hypo$passed)) && length(in_upper) > 0L
  DiagnosticResult$new(
    name = "Sulfidic", passed = passed,
    layers = if (passed) in_upper else integer(0),
    evidence = list(hypersulfidic = hyper, hyposulfidic = hypo),
    missing = unique(c(hyper$missing, hypo$missing)),
    reference = "WRB (2022) Ch 5, Sulfidic"
  )
}

#' Mulmic qualifier (mm): a layer of mulmic material >= 10 cm thick starting
#' at the mineral soil surface (WRB 2022 Ch 5, p. 141).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_mulmic <- function(pedon) {
  # v0.9.411: WRB 2022 Ch 5 (p. 141): "having a layer, >= 10 cm thick,
  # consisting of mulmic material and starting at the mineral soil surface".
  # Until v0.9.410 any mulmic layer starting <= 100 cm, of any thickness.
  mm <- mulmic_material(pedon)
  h <- pedon$horizons
  ms <- .q_mineral_surface_cm(h)
  run_cm <- function(ly) {
    r <- Filter(function(r) !is.na(ms) && abs(r$top - ms) <= 1, .q_layer_runs(h, ly))
    if (length(r)) r[[1L]]$bottom - r[[1L]]$top else 0
  }
  st <- mm$evidence$layer_status %||% rep(NA, nrow(h))
  yes <- which(st %in% TRUE)
  passed <- if (run_cm(yes) >= 10) TRUE
            else if (run_cm(which(!st %in% FALSE)) >= 10) NA
            else FALSE
  DiagnosticResult$new(
    name = "Mulmic", passed = passed,
    layers = if (isTRUE(passed)) yes else integer(0),
    evidence = list(base = mm, mineral_surface_cm = ms),
    missing = if (is.na(passed)) mm$missing %||% character(0) else character(0),
    reference = "WRB (2022) Ch 5, Mulmic (p. 141)")
}


# ---------- ANTHROPOGENIC-HORIZON PRINCIPAL QUALIFIERS ----------------------

#' Hortic qualifier (ht): hortic horizon (long-cultivated dark surface).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_hortic <- function(pedon) {
  # v0.9.413: the hortic horizon asks >= 25% animal pores, coprolites or other
  # traces of animal activity (WRB 2022 Ch 3.1.16, p. 48, criterion 5), a field
  # observation: with no surface layer recorded so, it is absent
  h <- pedon$horizons
  w <- h$worm_holes_pct %||% rep(NA_real_, nrow(h))
  top <- !is.na(h$top_cm) & h$top_cm <= 20
  no_fauna <- any(top) && all(!is.na(w[top]) & w[top] < 25)
  .q_presence("Hortic", .wrb_field_decided(hortic(pedon), no_fauna,
                                          "animal activity < 25% (Ch 3.1.16, criterion 5)"), 50, pedon)
}

#' Irragric qualifier (ir): irragric horizon (irrigation-deposited surface).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_irragric   <- function(pedon) .q_presence("Irragric",   irragric(pedon),   50, pedon)

#' Plaggic qualifier (pa): plaggic horizon (sod-amended surface).
#'
#' v0.9.2.C: thin wrapper around the v0.3.3 \code{\link{plaggic}}
#' diagnostic now that the anthropic-evidence gate (P / artefacts /
#' Apl-family designation) lives inside the diagnostic itself. The
#' v0.9.1 qualifier-side gate is therefore retired.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_plaggic <- function(pedon) {
  # v0.9.413: the plaggic horizon shows evidence that the land surface has been
  # raised (WRB 2022 Ch 3.1.29, p. 60, criterion 6), a field observation the
  # schema does not record: absent unless a designation names plaggen
  d <- as.character(pedon$horizons$designation %||% character(0))
  .q_presence("Plaggic", .wrb_field_decided(plaggic(pedon),
                                           !any(grepl("^Apl|plagg", d, ignore.case = TRUE)),
                                           "raised land surface (criterion 6) not recorded"), 50, pedon)
}

#' Pretic qualifier (pt): pretic (pre-Columbian Amerindian dark earth) horizon.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_pretic     <- function(pedon) .q_presence("Pretic",     pretic(pedon),     100, pedon)

#' Terric qualifier (te): terric horizon (anthropogenic added mineral
#' material on top of cultivated land).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_terric     <- function(pedon) .q_presence("Terric",     terric(pedon),     50, pedon)

#' Hydragric qualifier (hg): hydragric horizon (puddled-rice subsurface).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_hydragric  <- function(pedon) .q_presence("Hydragric",  hydragric(pedon),  100, pedon)

#' Anthraquic qualifier (aq): anthraquic horizon (puddled-rice surface).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
# v0.9.496 (Hugo, 2026-12-08, wrbpaddy): WRB 2022 Ch 5 (p. 128) reads
# "having an anthraquic horizon and no hydragric horizon"; the hydragric
# horizon was not read (the Hydragric/Anthraquic order of the lists hid it
# only where Hydragric passed).
qual_anthraquic <- function(pedon) {
  r <- .q_presence("Anthraquic", anthraquic(pedon), 50, pedon)
  if (isFALSE(r$passed)) return(r)
  hg <- hydragric(pedon)
  if (isTRUE(hg$passed)) {
    r$passed <- FALSE; r$layers <- integer(0)
  } else if (is.na(hg$passed)) {
    r$passed <- NA; r$layers <- integer(0)
    r$missing <- unique(c(r$missing, hg$missing))
  }
  r$evidence$hydragric <- hg
  r
}


# ---------- TECHNIC-FAMILY PRINCIPAL QUALIFIERS -----------------------------
# WRB 2022 Ch 5 (p. 148): Technic, ">= 10% (by volume, weighted average,
# related to the whole soil) artefacts in the upper 100 cm from the soil
# surface or to a limiting layer, whichever is shallower".
# Hyperartefactic / Urbic / Spolic / Garbic / Ekranic / Linic are
# semantic refinements: they check the artefact subtype.
# Only `artefacts_pct` and `artefacts_urbic_pct` are first-class schema
# columns today; the rest fall back to a designation-pattern proxy.

#' Technic qualifier (te): >= 10\% artefacts (weighted average) in the
#' upper 100 cm or to a limiting layer, whichever is shallower.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_pct Threshold in \% (10; Hypertechnic would be 20 and
#'   Prototechnic 5, with the same wording).
#' @noRd
qual_technic <- function(pedon, min_pct = 10) {
  # v0.9.500 (Hugo, 2026-12-09): the qualifier as worded in WRB 2022 Ch 5
  # (p. 148): >= 10% artefacts, weighted average, in the upper 100 cm or to
  # a limiting layer, whichever is shallower. Until v0.9.499 it was the WRB
  # 2014/2015 reading: >= 20%, or a geomembrane starting <= 100 cm, or
  # technic hard material starting <= 5 cm. The 2022 definition names neither
  # of the last two, so they are no longer paths of their own: technic hard
  # material is a limiting layer and ends the window (a soil with it near
  # the surface keys to Technosols by item 2 and takes Ekranic), and a
  # geomembrane counts only through the artefacts recorded in its layer.
  # Artefacts not recorded are read as none, as in technic_features(); the
  # layers so read are named in `notes`.
  h <- pedon$horizons
  n <- nrow(h)
  top <- suppressWarnings(as.numeric(h$top_cm %||% rep(NA_real_, n)))
  lim <- tryCatch(.wrb_limiting_layers(pedon), error = function(e) integer(0))
  lim <- lim[!is.na(top[lim])]
  win_bottom <- min(100, if (length(lim)) min(top[lim]) else Inf)
  art <- suppressWarnings(as.numeric(h$artefacts_pct %||% rep(NA_real_, n)))
  read_absent <- which(is.na(art) & !is.na(top) & top < win_bottom)
  art[is.na(art)] <- 0
  hf <- data.table::copy(h)
  hf$artefacts_pct <- art
  t <- if (win_bottom > 0)
    test_artefacts_concentration(hf, min_pct = min_pct, max_top_cm = win_bottom)
    else .subtest_result(passed = FALSE, layers = integer(0),
                         details = list(reason = "limiting layer at the soil surface"))
  passed <- t$passed
  DiagnosticResult$new(
    name = "Technic", passed = passed,
    layers = if (isTRUE(passed)) t$layers else integer(0),
    evidence = list(artefacts = t, window_cm = c(0, win_bottom),
                    limiting_layers = lim, min_pct = min_pct),
    missing = t$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Technic (p. 148)",
    notes = if (length(read_absent))
      paste0("Not recorded, read as absent (artefacts are a field observation; ",
             "Hugo, 2026-12-09): artefacts_pct in layer(s) ",
             paste(read_absent, collapse = ","))
      else character(0)
  )
}

# v0.9.500 (Hugo, 2026-12-09): the subqualifiers of Technic given in WRB 2022
# Ch 5 (p. 148), with the wording of Technic and other thresholds.
# Hypertechnic (>= 20 %) fulfils every criterion of Technic, so it is an
# optional subqualifier (Ch 2.3, rule 1, p. 26) and may replace Technic
# (.wrb_optional_subqualifiers). Prototechnic (>= 5 %) deviates from it, so
# it is a mandatory subqualifier (Ch 2.3, rule 3; Ch 2.3.2, p. 29): it takes
# the place of Technic, which is a supplementary qualifier in every list of
# Ch 4 ("Technic/Kalaic"), where Technic does not apply.

#' Hypertechnic subqualifier (jt): >= 20\% artefacts (weighted average) in
#' the upper 100 cm or to a limiting layer, whichever is shallower.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_hypertechnic <- function(pedon) {
  r <- qual_technic(pedon, min_pct = 20)
  r$name <- "Hypertechnic"
  r$reference <- "WRB (2022) Ch 5, Hypertechnic (p. 148)"
  r
}

#' Prototechnic subqualifier (qt): >= 5\% artefacts (weighted average) in
#' the upper 100 cm or to a limiting layer, whichever is shallower.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_prototechnic <- function(pedon) {
  r <- qual_technic(pedon, min_pct = 5)
  r$name <- "Prototechnic"
  r$reference <- "WRB (2022) Ch 5, Prototechnic (p. 148)"
  r
}

#' Hyperartefactic qualifier (yr): >= 80\% artefacts (any type) in the
#' upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_hyperartefactic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Hyperartefactic", passed = NA,
            layers = integer(0), evidence = list(),
            missing = "artefacts_pct",
            reference = "WRB (2022) Ch 5, Hyperartefactic"))
  art <- h$artefacts_pct[layers]
  passed <- any(!is.na(art) & art >= 80)
  DiagnosticResult$new(
    name = "Hyperartefactic", passed = passed,
    layers = layers[which(!is.na(art) & art >= 80)],
    evidence = list(artefacts_pct = art),
    missing = if (any(is.na(art))) "artefacts_pct" else character(0),
    reference = "WRB (2022) Ch 5, Hyperartefactic"
  )
}

#' Urbic qualifier (ub): >= 20\% urbic artefacts (rubble, refuse) in the
#' upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_urbic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Urbic", passed = NA,
            layers = integer(0), evidence = list(),
            missing = "artefacts_urbic_pct",
            reference = "WRB (2022) Ch 5, Urbic"))
  ub <- h$artefacts_urbic_pct[layers]
  proxy <- grepl("^C?u(rb)?|urbic|rubble", h$designation[layers], ignore.case = TRUE)
  proxy[is.na(proxy)] <- FALSE
  ok <- (!is.na(ub) & ub >= 20) | proxy
  ok_layers <- layers[ok]
  # v0.9.142: WRB 2022 (Ch 5, p.150) Urbic requires the qualifying layer to be
  # >= 20 cm thick (within 100 cm). Sum the thickness of the qualifying layers.
  thick <- if (length(ok_layers))
             sum(h$bottom_cm[ok_layers] - h$top_cm[ok_layers], na.rm = TRUE)
           else 0
  passed <- length(ok_layers) > 0L && thick >= 20
  DiagnosticResult$new(
    name = "Urbic", passed = passed,
    layers = if (passed) ok_layers else integer(0),
    evidence = list(artefacts_urbic_pct = ub, designation_proxy = proxy,
                    thickness_cm = thick),
    missing = if (all(is.na(ub))) "artefacts_urbic_pct" else character(0),
    reference = "WRB (2022) Ch 5, Urbic",
    notes = "v0.9.142: + >= 20 cm thickness; designation fallback when artefacts_urbic_pct missing"
  )
}

#' Spolic qualifier (sp): >= 20\% mineral spoil artefacts (mining /
#' industrial-process slag) in the upper 100 cm. v0.9.1 proxy: designation
#' pattern (\code{Cspol|spoil|slag|mine}) or \code{rock_origin == "spoil"}.
#' Hard schema column \code{artefacts_spolic_pct} scheduled for v0.9.2.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_spolic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Spolic", passed = FALSE,
            layers = integer(0), evidence = list(),
            missing = character(0),
            reference = "WRB (2022) Ch 5, Spolic"))
  d <- h$designation[layers]
  ro <- h$rock_origin[layers]
  proxy <- (grepl("Cspol|spoil|slag|^mine|spolic", d, ignore.case = TRUE) |
              grepl("spoil|tailing|slag", ro, ignore.case = TRUE))
  proxy[is.na(proxy)] <- FALSE
  passed <- any(proxy)
  DiagnosticResult$new(
    name = "Spolic", passed = passed,
    layers = layers[proxy],
    evidence = list(designation = d, rock_origin = ro),
    missing = character(0),
    reference = "WRB (2022) Ch 5, Spolic",
    notes = "v0.9.1: designation/rock_origin proxy; artefacts_spolic_pct in v0.9.2"
  )
}

#' Garbic qualifier (ga): >= 20\% organic-waste artefacts (landfill
#' refuse) in the upper 100 cm. v0.9.1 proxy: designation pattern
#' (\code{Cgarb|garb|landfill|refuse}). Hard schema column
#' \code{artefacts_garbic_pct} scheduled for v0.9.2.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_garbic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Garbic", passed = FALSE,
            layers = integer(0), evidence = list(),
            missing = character(0),
            reference = "WRB (2022) Ch 5, Garbic"))
  d <- h$designation[layers]
  proxy <- grepl("Cgarb|garb|landfill|refuse|waste", d, ignore.case = TRUE)
  proxy[is.na(proxy)] <- FALSE
  passed <- any(proxy)
  DiagnosticResult$new(
    name = "Garbic", passed = passed,
    layers = layers[proxy],
    evidence = list(designation = d),
    missing = character(0),
    reference = "WRB (2022) Ch 5, Garbic",
    notes = "v0.9.1: designation proxy; artefacts_garbic_pct in v0.9.2"
  )
}

#' Ekranic qualifier (ek): impervious cover (asphalt, concrete) starting
#' within 5 cm of the surface. v0.9.1: technic_hard_material with top
#' depth <= 5 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_ekranic <- function(pedon) {
  th <- technic_hard_material(pedon)
  if (!isTRUE(th$passed))
    return(DiagnosticResult$new(name = "Ekranic", passed = FALSE,
            layers = integer(0), evidence = list(hard = th),
            missing = th$missing %||% character(0),
            reference = "WRB (2022) Ch 5, Ekranic"))
  h <- pedon$horizons
  shallow <- intersect(th$layers, which(!is.na(h$top_cm) & h$top_cm <= 5))
  passed <- length(shallow) > 0L
  DiagnosticResult$new(
    name = "Ekranic", passed = passed,
    layers = if (passed) shallow else integer(0),
    evidence = list(hard = th),
    missing = th$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Ekranic"
  )
}

#' Linic qualifier (li): continuous artificial geomembrane within 100 cm.
#' v0.9.1 proxy: designation pattern (\code{linic|geomemb|liner}).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_linic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Linic", passed = FALSE,
            layers = integer(0), evidence = list(),
            missing = character(0),
            reference = "WRB (2022) Ch 5, Linic"))
  d <- h$designation[layers]
  proxy <- grepl("linic|geomemb|liner|membr", d, ignore.case = TRUE)
  proxy[is.na(proxy)] <- FALSE
  passed <- any(proxy)
  DiagnosticResult$new(
    name = "Linic", passed = passed,
    layers = layers[proxy],
    evidence = list(designation = d),
    missing = character(0),
    reference = "WRB (2022) Ch 5, Linic",
    notes = "v0.9.1: designation proxy; geomembrane flag column in v0.9.2"
  )
}


# ---------- ARIDIC PRINCIPAL QUALIFIERS -------------------------------------

#' Yermic qualifier (ye): yermic properties in upper 50 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_yermic <- function(pedon) .q_presence("Yermic", yermic_properties(pedon), 50, pedon)

#' Takyric qualifier (ty): takyric properties in upper 50 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_takyric <- function(pedon) .q_presence("Takyric", takyric_properties(pedon), 50, pedon)


# ---------- COLD / CRYO PRINCIPAL QUALIFIERS -------------------------------

#' Glacic qualifier (gc): >= 75\% ice by volume within 100 cm. v0.9.1
#' proxy: cryic conditions + designation pattern (\code{ice|gel|glac}).
#' Schema column \code{ice_pct} scheduled for v0.9.2.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_glacic <- function(pedon) {
  cy <- cryic_conditions(pedon)
  if (!isTRUE(cy$passed))
    return(DiagnosticResult$new(name = "Glacic", passed = FALSE,
            layers = integer(0), evidence = list(cryic = cy),
            missing = cy$missing %||% character(0),
            reference = "WRB (2022) Ch 5, Glacic"))
  h <- pedon$horizons
  layers <- intersect(cy$layers, .in_upper(pedon, 100))
  d <- h$designation[layers]
  # WRB 2022 Ch 5 Glacic: layer >= 30 cm, <= 100 cm, with >= 75% ice by volume.
  # Where ice_pct is measured, require >= 75%; otherwise the cryic +
  # ice-designation proxy is used (v0.9.133, refine-when-present). >= 30 cm.
  ice <- (h$ice_pct %||% rep(NA_real_, nrow(h)))[layers]
  proxy <- grepl("ice|^gel|glac|^Wf$", d, ignore.case = TRUE)
  proxy[is.na(proxy)] <- FALSE
  ok <- proxy & (is.na(ice) | ice >= 75)
  qly <- layers[ok]
  thk <- if (length(qly) > 0L)
    sum(h$bottom_cm[qly] - h$top_cm[qly], na.rm = TRUE) else 0
  passed <- thk >= 30
  DiagnosticResult$new(
    name = "Glacic", passed = passed,
    layers = if (passed) qly else integer(0),
    evidence = list(cryic = cy, designation = d, ice_pct = ice,
                    thickness_cm = thk),
    missing = character(0),
    reference = "WRB (2022) Ch 5, Glacic",
    notes = "v0.9.133: ice_pct >= 75% enforced where measured; else proxy"
  )
}

#' Turbic qualifier (tb): cryoturbation features within 100 cm. v0.9.1
#' proxy: cryic conditions + designation pattern (\code{turb|jj|cryot})
#' OR slickensides "common"/"many" in a cryic profile.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_turbic <- function(pedon) {
  cy <- cryic_conditions(pedon)
  if (!isTRUE(cy$passed))
    return(DiagnosticResult$new(name = "Turbic", passed = FALSE,
            layers = integer(0), evidence = list(cryic = cy),
            missing = cy$missing %||% character(0),
            reference = "WRB (2022) Ch 5, Turbic"))
  h <- pedon$horizons
  layers <- intersect(cy$layers, .in_upper(pedon, 100))
  d <- h$designation[layers]
  ss <- h$slickensides[layers]
  proxy <- grepl("turb|jj|cryot|@@", d, ignore.case = TRUE) |
            (!is.na(ss) & ss %in% c("common", "many", "continuous"))
  proxy[is.na(proxy)] <- FALSE
  passed <- any(proxy)
  DiagnosticResult$new(
    name = "Turbic", passed = passed,
    layers = layers[proxy],
    evidence = list(cryic = cy, designation = d, slickensides = ss),
    missing = character(0),
    reference = "WRB (2022) Ch 5, Turbic",
    notes = "v0.9.1: cryic + designation/slickensides proxy"
  )
}


# ---------- LEPTIC-FAMILY FINE-GRAINED PRINCIPAL QUALIFIERS -----------------

#' Lithic qualifier (lt): continuous rock starting within 10 cm. Tighter
#' depth gate than Leptic (which is <= 100 cm) and Nudilithic (== 0 cm).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_lithic <- function(pedon) {
  rk <- continuous_rock(pedon)
  if (!isTRUE(rk$passed))
    return(DiagnosticResult$new(name = "Lithic", passed = FALSE,
            layers = integer(0), evidence = list(rock = rk),
            missing = rk$missing %||% character(0),
            reference = "WRB (2022) Ch 5, Lithic"))
  h <- pedon$horizons
  shallow <- intersect(rk$layers, which(!is.na(h$top_cm) & h$top_cm <= 10))
  passed <- length(shallow) > 0L
  DiagnosticResult$new(
    name = "Lithic", passed = passed,
    layers = if (passed) shallow else integer(0),
    evidence = list(rock = rk),
    missing = rk$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Lithic"
  )
}

#' Nudilithic qualifier (nt): continuous rock at the soil surface (top_cm == 0).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_nudilithic <- function(pedon) {
  rk <- continuous_rock(pedon)
  if (!isTRUE(rk$passed))
    return(DiagnosticResult$new(name = "Nudilithic", passed = FALSE,
            layers = integer(0), evidence = list(rock = rk),
            missing = rk$missing %||% character(0),
            reference = "WRB (2022) Ch 5, Nudilithic"))
  h <- pedon$horizons
  surface <- intersect(rk$layers, which(!is.na(h$top_cm) & h$top_cm <= 0))
  passed <- length(surface) > 0L
  DiagnosticResult$new(
    name = "Nudilithic", passed = passed,
    layers = if (passed) surface else integer(0),
    evidence = list(rock = rk),
    missing = rk$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Nudilithic"
  )
}

#' Hyperskeletic qualifier (hk): coarse fragments >= 90\% throughout the
#' upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_hyperskeletic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Hyperskeletic", passed = NA,
            layers = integer(0), evidence = list(),
            missing = "coarse_fragments_pct",
            reference = "WRB (2022) Ch 5, Hyperskeletic"))
  cf <- h$coarse_fragments_pct[layers]
  passed <- length(cf) > 0L && all(!is.na(cf) & cf >= 90)
  DiagnosticResult$new(
    name = "Hyperskeletic", passed = passed,
    layers = if (passed) layers else integer(0),
    evidence = list(coarse_fragments = cf),
    missing = if (any(is.na(cf))) "coarse_fragments_pct" else character(0),
    reference = "WRB (2022) Ch 5, Hyperskeletic"
  )
}

# Per layer: calcaric material or calcareous rock with >= 40% calcium
# carbonate equivalent, TRUE / FALSE / NA (WRB 2022 Ch 5, Rendzic, p. 145).
# The CaCO3 equivalent decides where it is recorded (caco3_pct >= 40). A layer
# of fine earth without it is not calcaric material when its HCl reaction is
# not visible (none or slight; .wrb_calcaric_status(), Ch 3.3.3, p. 86), and is
# undecided otherwise: the reaction shows carbonates, not how much. A layer of
# rock (an R designation, "consolidated rock", Annex 1, p. 225) without a
# recorded CCE is read from the rock named in its rock_origin or layer_origin,
# or in the site's parent_material: limestone, chalk, dolomite (dolostone) and
# marble are carbonate rocks by their names; any other rock is undecided, and
# a weak reaction of rock is not read as absence (dolomite hardly reacts with
# cold 1 M HCl).
.wrb_rendzic_cce40 <- function(pedon) {
  h <- pedon$horizons
  n <- nrow(h)
  ca <- h$caco3_pct %||% rep(NA_real_, n)
  calc <- .wrb_calcaric_status(h)
  out <- ifelse(!is.na(ca), ca >= 40, ifelse(calc %in% FALSE, FALSE, NA))
  d <- as.character(h$designation %||% rep(NA_character_, n))
  rock <- !is.na(d) & grepl(.WRB_ROCK_DESIGNATION, d)
  if (!any(rock)) return(out)
  site_pm <- as.character(pedon$site$parent_material %||% NA_character_)[1L]
  txt <- function(x) {
    x <- as.character(x %||% rep(NA_character_, n))
    ifelse(is.na(x), "", x)
  }
  lith <- .field_term(paste(txt(h$rock_origin), txt(h$layer_origin),
                            if (is.na(site_pm)) "" else site_pm))
  carb_rock <- grepl("limestone|chalk|dolomit|dolostone|marble|calcario|marmore", lith)
  out[rock & is.na(ca)] <- ifelse(carb_rock[rock & is.na(ca)], TRUE, NA)
  out
}

#' Rendzic qualifier (rz), WRB 2022 Ch 5 (p. 145).
#'
#' v0.9.315: "having a mollic horizon that contains or directly overlies
#' calcaric material containing >= 40% calcium carbonate equivalent or that
#' directly overlies calcareous rock containing >= 40% calcium carbonate
#' equivalent". So a mollic horizon with a layer of >= 40% CaCO3 equivalent,
#' or whose lower limit is the upper limit of such a layer or of such rock
#' (.wrb_rendzic_cce40()). Before v0.9.315 any layer anywhere with >= 2% CaCO3
#' (calcaric material, whatever its depth) or a carbonate word in the site's
#' parent material made a mollic horizon Rendzic: the Phaeozems of ISRIC's
#' KE037 (3% CaCO3) or CU016 (6.8% under the mollic horizon). Nothing described
#' below the mollic horizon leaves "directly overlies" undecided.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_rendzic <- function(pedon) {
  h <- pedon$horizons
  ref <- "WRB (2022) Ch 5, Rendzic (p. 145); calcaric material, Ch 3.3.3 (p. 86)"
  mo <- mollic(pedon)
  st <- .wrb_rendzic_cce40(pedon)
  miss_carb <- c("caco3_pct", "effervescence_class")
  out <- function(passed, layers = integer(0), missing = character(0), ...)
    DiagnosticResult$new(name = "Rendzic", passed = passed,
                         layers = if (isTRUE(passed)) layers else integer(0),
                         evidence = list(mollic = mo, cce40_status = st, ...),
                         missing = if (is.na(passed)) unique(missing) else character(0),
                         reference = ref)
  if (isFALSE(mo$passed)) return(out(FALSE))
  if (is.na(mo$passed) || !length(mo$layers))
    return(out(if (all(st %in% FALSE)) FALSE else NA,
               missing = c(mo$missing %||% character(0), miss_carb)))
  L <- mo$layers
  bot <- max(h$bottom_cm[L], na.rm = TRUE)
  contains <- .wrb_any3(st[L])
  below <- which(!is.na(h$top_cm) & abs(h$top_cm - bot) < 1e-6)
  overlies <- if (length(below)) .wrb_any3(st[below]) else NA
  passed <- .wrb_any3(c(contains, overlies))
  out(passed, layers = L,
      missing = c(miss_carb, if (!length(below)) "horizons below the mollic horizon"),
      contains = contains, directly_overlies = overlies,
      layers_below = below)
}

#' Vermic qualifier (vm): >= 50\% bioturbation by worm casts / krotovinas
#' in the upper 100 cm. v0.9.1: \code{worm_holes_pct >= 50}.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_vermic <- function(pedon) {
  h <- pedon$horizons
  layers <- which(!is.na(h$top_cm) & h$top_cm <= 100)
  if (length(layers) == 0L)
    return(DiagnosticResult$new(name = "Vermic", passed = NA,
            layers = integer(0), evidence = list(),
            missing = "worm_holes_pct",
            reference = "WRB (2022) Ch 5, Vermic"))
  wp <- h$worm_holes_pct[layers]
  passed <- any(!is.na(wp) & wp >= 50)
  DiagnosticResult$new(
    name = "Vermic", passed = passed,
    layers = layers[which(!is.na(wp) & wp >= 50)],
    evidence = list(worm_holes_pct = wp),
    missing = if (all(is.na(wp))) "worm_holes_pct" else character(0),
    reference = "WRB (2022) Ch 5, Vermic"
  )
}


# ---------- PETRIC AND SULFIDIC SPECIALS -----------------------------------

#' Petric qualifier (pt): any petro-cemented horizon (petrocalcic /
#' petroduric / petrogypsic / petroplinthic) within 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_petric <- function(pedon) {
  pc <- petrocalcic(pedon)
  pd <- petroduric(pedon)
  pg <- petrogypsic(pedon)
  pp <- petroplinthic(pedon)
  any_pass <- vapply(list(pc, pd, pg, pp), function(d) isTRUE(d$passed),
                     logical(1))
  layers <- unique(unlist(lapply(list(pc, pd, pg, pp), `[[`, "layers")))
  in_upper <- intersect(layers, .in_upper(pedon, 100))
  passed <- any(any_pass) && length(in_upper) > 0L
  DiagnosticResult$new(
    name = "Petric", passed = passed,
    layers = if (passed) in_upper else integer(0),
    evidence = list(petrocalcic = pc, petroduric = pd,
                    petrogypsic = pg, petroplinthic = pp),
    missing = unique(unlist(lapply(list(pc, pd, pg, pp), `[[`, "missing"))),
    reference = "WRB (2022) Ch 5, Petric"
  )
}

#' Thionic qualifier (tn): thionic horizon within 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_thionic <- function(pedon) .q_presence("Thionic", thionic(pedon), 100, pedon)


# ---------- SITE / MOISTURE / ORGANIC-DECOMPOSITION QUALIFIERS --------------
# Histosols Ch 4 distinguishes Sapric / Hemic / Fibric (decomposition
# state) and Ombric / Rheic (water source). The schema does not yet
# carry a decomposition_class column or a hydrology source field.
# v0.9.1 uses the conventional designation tokens (US Soil Taxonomy
# Histosol convention reused by WRB tables):
#   Oa -> Sapric    Oe -> Hemic    Oi -> Fibric
# and site$drainage_class for Drainic. Floatic / Subaquatic / Tidalic /
# Ombric / Rheic are deferred to v0.9.2 (need first-class flags).

# Internal helper -- picks the thickness-dominant decomposition class
# in the upper 100 cm of organic material. WRB 2022 Ch 5 specifies
# Sapric / Hemic / Fibric as mutually exclusive ("the dominant kind of
# organic material"); a single soil therefore receives at most one of
# the three.
.decomp_class <- function(pedon) {
  om <- organic_material(pedon)
  if (!isTRUE(om$passed)) {
    return(list(class = NA_character_, layers = integer(0),
                organic = om))
  }
  h <- pedon$horizons
  oi <- intersect(om$layers, .in_upper(pedon, 100))
  if (length(oi) == 0L)
    return(list(class = NA_character_, layers = integer(0),
                organic = om))
  d <- h$designation[oi]
  thk <- pmax(0, h$bottom_cm[oi] - h$top_cm[oi])
  classes <- rep(NA_character_, length(oi))
  classes[grepl("^Oa\\b|^Oa[a-z]?$|sapric", d, ignore.case = TRUE)] <- "sapric"
  classes[grepl("^Oe\\b|^Oe[a-z]?$|hemic",  d, ignore.case = TRUE)] <- "hemic"
  classes[grepl("^Oi\\b|^Oi[a-z]?$|fibric", d, ignore.case = TRUE)] <- "fibric"

  # v0.9.122: for organic layers the O-subscript proxy left unclassified, fall
  # back to MEASURED decomposition -- the von Post humification index, else the
  # rubbed-fibre content -- using the thresholds declared in
  # horizon_column_spec() (von Post H1-H4 fibric / H5-H6 hemic / H7-H10 sapric;
  # rubbed fibre >= 40% fibric / 17-40% hemic / < 17% sapric). Additive only: a
  # layer the designation already classified is never overridden, so a profile
  # keyed via O-subscripts stays byte-identical.
  na_idx <- which(is.na(classes))
  if (length(na_idx) > 0L) {
    vp <- h$von_post_index[oi][na_idx]
    fb <- h$fiber_content_rubbed_pct[oi][na_idx]
    cls <- rep(NA_character_, length(na_idx))
    cls[!is.na(vp) & vp <= 4L]            <- "fibric"
    cls[!is.na(vp) & vp >= 5L & vp <= 6L] <- "hemic"
    cls[!is.na(vp) & vp >= 7L]            <- "sapric"
    need <- is.na(cls)
    cls[need & !is.na(fb) & fb >= 40]           <- "fibric"
    cls[need & !is.na(fb) & fb >= 17 & fb < 40] <- "hemic"
    cls[need & !is.na(fb) & fb < 17]            <- "sapric"
    classes[na_idx] <- cls
  }

  if (all(is.na(classes)))
    return(list(class = NA_character_, layers = integer(0),
                organic = om))
  agg <- tapply(thk, classes, sum, na.rm = TRUE)
  max_thk <- max(agg, na.rm = TRUE)
  tied <- names(agg)[!is.na(agg) & agg == max_thk]
  winner <- if (length(tied) == 1L) {
    tied
  } else {
    # Tiebreak: take the class of the topmost organic layer.
    top_class <- classes[which.min(h$top_cm[oi])]
    if (!is.na(top_class) && top_class %in% tied) top_class else tied[1L]
  }
  layers <- oi[!is.na(classes) & classes == winner]
  list(class = winner, layers = layers, organic = om,
       per_class_thickness = agg)
}

.qual_decomp <- function(pedon, want, name) {
  dc <- .decomp_class(pedon)
  passed <- !is.na(dc$class) && dc$class == want
  DiagnosticResult$new(
    name = name, passed = passed,
    layers = if (passed) dc$layers else integer(0),
    evidence = list(organic = dc$organic, dominant_class = dc$class,
                    per_class_thickness = dc$per_class_thickness),
    missing = character(0),
    reference = sprintf("WRB (2022) Ch 5, %s", name),
    notes = "v0.9.1: thickness-dominant designation proxy (Oa/Oe/Oi)"
  )
}

#' Sapric qualifier (sa): organic material whose dominant decomposition
#' class in the upper 100 cm is sapric (rubbed fiber < 1/6).
#' v0.9.1: thickness-weighted dominance via Oa designation.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_sapric <- function(pedon) .qual_decomp(pedon, "sapric", "Sapric")

#' Hemic qualifier (hc): organic material whose dominant decomposition
#' class in the upper 100 cm is hemic (1/6 - 2/3 fiber).
#' v0.9.1: thickness-weighted dominance via Oe designation.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_hemic <- function(pedon) .qual_decomp(pedon, "hemic", "Hemic")

#' Fibric qualifier (fi): organic material whose dominant decomposition
#' class in the upper 100 cm is fibric (>= 2/3 fiber).
#' v0.9.1: thickness-weighted dominance via Oi designation.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_fibric <- function(pedon) .qual_decomp(pedon, "fibric", "Fibric")

#' Drainic qualifier (dr): artificially drained organic soil. v0.9.1:
#' site$drainage_class or site$land_use carries an explicit
#' \emph{artificial} drainage marker AND organic_material passes.
#' Natural drainage classes (e.g. "very poorly drained", "well drained")
#' do NOT trigger Drainic on their own.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_drainic <- function(pedon) {
  om <- organic_material(pedon)
  if (!isTRUE(om$passed))
    return(DiagnosticResult$new(name = "Drainic", passed = FALSE,
            layers = integer(0), evidence = list(organic = om),
            missing = om$missing %||% character(0),
            reference = "WRB (2022) Ch 5, Drainic"))
  drain <- pedon$site$drainage_class %||% NA_character_
  land  <- pedon$site$land_use %||% NA_character_
  # v0.9.414: the markers live in .wrb_site_drained(), shared with the
  # histic / folic water regime; it also reads site$artificially_drained.
  drained <- .wrb_site_drained(pedon)
  DiagnosticResult$new(
    name = "Drainic", passed = drained,
    layers = if (drained) om$layers else integer(0),
    evidence = list(organic = om, drainage_class = drain, land_use = land),
    missing = if (is.na(drain) && is.na(land)) "site$drainage_class" else character(0),
    reference = "WRB (2022) Ch 5, Drainic",
    notes = "v0.9.1: site proxy (artificial-drainage marker in drainage_class or land_use)"
  )
}

#' Subaquatic qualifier (sq): permanently under water. v0.9.1:
#' site$drainage_class == "subaquatic" or "submerged".
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_subaquatic <- function(pedon) {
  drain <- pedon$site$drainage_class %||% NA_character_
  passed <- !is.na(drain) &&
              grepl("subaquatic|submerged|underwater", drain, ignore.case = TRUE)
  DiagnosticResult$new(
    name = "Subaquatic", passed = passed,
    layers = if (passed) seq_len(nrow(pedon$horizons)) else integer(0),
    evidence = list(drainage_class = drain),
    missing = if (is.na(drain)) "site$drainage_class" else character(0),
    reference = "WRB (2022) Ch 5, Subaquatic",
    notes = "v0.9.1: site$drainage_class proxy"
  )
}

#' Tidalic qualifier (td): subject to tidal flooding. v0.9.1:
#' site$drainage_class contains "tidal".
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_tidalic <- function(pedon) {
  drain <- pedon$site$drainage_class %||% NA_character_
  land  <- pedon$site$land_use      %||% NA_character_
  passed <- (!is.na(drain) && grepl("tidal", drain, ignore.case = TRUE)) ||
              (!is.na(land) && grepl("tidal|salt marsh|mangrove", land, ignore.case = TRUE))
  DiagnosticResult$new(
    name = "Tidalic", passed = passed,
    layers = if (passed) seq_len(nrow(pedon$horizons)) else integer(0),
    evidence = list(drainage_class = drain, land_use = land),
    missing = if (is.na(drain) && is.na(land)) "site$drainage_class" else character(0),
    reference = "WRB (2022) Ch 5, Tidalic",
    notes = "v0.9.1: site$drainage_class / site$land_use proxy"
  )
}

#' Reductic qualifier (rd): permanently reducing conditions caused by
#' anthropogenic gas / liquid emissions (typical of Technosols on
#' landfills). v0.9.1: reducing_conditions + Technic context.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_reductic <- function(pedon) {
  rc <- reducing_conditions(pedon)
  tc <- qual_technic(pedon)
  passed <- isTRUE(rc$passed) && isTRUE(tc$passed)
  DiagnosticResult$new(
    name = "Reductic", passed = passed,
    layers = if (passed)
               intersect(rc$layers, tc$layers)
             else integer(0),
    evidence = list(reducing = rc, technic = tc),
    missing = unique(c(rc$missing, tc$missing)),
    reference = "WRB (2022) Ch 5, Reductic"
  )
}


# ---------- ORGANO-TECHNIC QUALIFIER ----------------------------------------

#' Organotechnic qualifier (ot): organotechnic material in upper 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
qual_organotechnic <- function(pedon) {
  ot <- organotechnic_material(pedon)
  passed <- isTRUE(ot$passed) &&
              length(intersect(ot$layers, .in_upper(pedon, 100))) > 0L
  DiagnosticResult$new(
    name = "Organotechnic", passed = passed,
    layers = if (passed) intersect(ot$layers, .in_upper(pedon, 100))
             else integer(0),
    evidence = list(organotechnic = ot),
    missing = ot$missing %||% character(0),
    reference = "WRB (2022) Ch 5, Organotechnic"
  )
}
