# ============================================================================
# SiBCS 5a edicao (Embrapa, 2018) -- Horizontes diagnosticos (Cap 2,
# pp 49-74). v0.7 substitui o scaffold v0.2 (que delegava B_textural e
# B_latossolico ao WRB) por implementacoes que enforce os criterios
# canonicos do SiBCS.
#
# Quando o criterio SiBCS e operacionalmente identico ao WRB, esta
# implementacao chama o WRB e re-rotula como SiBCS; quando difere,
# implementa diretamente.
# ============================================================================


# ============================================================================
# Horizontes diagnosticos SUPERFICIAIS
# ============================================================================


#' Horizonte histico (SiBCS Cap 2, p 49-50)
#'
#' Horizonte O ou H de coloracao preta/cinza muito escura/brunada,
#' \\>= 80 g/kg (8\%) C organico, com:
#' \itemize{
#'   \item espessura \\>= 20 cm; OR
#'   \item espessura \\>= 40 cm se \\>= 75\% volume tecido vegetal; OR
#'   \item espessura \\>= 10 cm sobre contato litico/fragmentario OR
#'         camada com \\>= 90\% material > 2 mm.
#' }
#'
#' Since v0.9.253 the horizon is read wherever it lies and with the whole of
#' its thickness. The book says of it that it is so "ainda que, no presente,
#' possa encontrar-se recoberto por horizontes ou depositos minerais" (p. 49),
#' and its thickness is that of the horizon, made of its adjoining
#' sub-horizons (Oo1, Oo2, Oo3; Hd, Hod1, Hod2). Until v0.9.252 only a layer
#' starting within 5 cm of the surface was looked at, so that a horizon
#' described in sub-horizons counted the first of them alone, and a buried
#' one was not seen.
#'
#' The layers returned are those of every horizon that meets one of the
#' thicknesses. The evidence gives, for each run of adjoining organic layers
#' (\code{horizons}), its limits, its thickness, whether it lies on a lithic
#' contact (a layer R or Cr right below it) and whether it passes;
#' \code{thickness_cm} and \code{on_rock} are those of the thickest horizon
#' that passes, or of the thickest run when none does.
#'
#' Since v0.9.254 an O or H layer whose upper depth is greater than its lower
#' one ("O 120-0"; "Hd 110-60" above "Hoj 60-0") is read as the older
#' descriptions record it, upward from the top of the mineral soil: it lies
#' above the mineral surface and has the thickness between its two figures.
#' Until v0.9.253 such a layer, of a thickness below zero, was never part of
#' the horizon. \code{surface_cm} in the evidence is the top of the soil in
#' the depths of the description: zero, or the top of the uppermost layer
#' recorded upward (minus 120 for "O 120-0"). The depths of the profile are
#' not changed, and a layer that is no O or H is not read this way. Since
#' v0.9.449 the top of the soil is also that of a layer above the zero of the
#' description, as the BDsolos loader places a litter layer written "3-0"
#' (from -3 to 0 cm; audit L7, reading R35 a).
#'
#' Not tested: the volume of plant tissue is no column of the profile, so the
#' 40 cm asked where it makes 75\% or more of the horizon (item b) are not
#' asked; and a layer with 90\% or more of its volume in fragments over 2 mm
#' is not told from the weight of gravel the sheets record.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_oc_g_kg Numeric threshold or option (see Details).
#' @noRd
horizonte_histico <- function(pedon, min_oc_g_kg = 80) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 49-50"
  # Convert g/kg threshold to %.
  min_oc_pct <- min_oc_g_kg / 10
  # v0.9.10: candidate layers must EITHER carry an organic-horizon
  # designation (O, H, Op, Oa, Oe, Oi, Hr, Hd) OR have OC well above
  # the mineral-soil ceiling (>= 12 % is the threshold for organic-
  # dominant material per SiBCS Cap 1). Pre-v0.9.10 the test only
  # checked oc_pct >= 8 %, which falsely matched mineral A horizons of
  # high-OC andic profiles (canonical Andosol with Ah of 8 % OC was
  # being routed into Organossolos).
  desg <- .desg_master(h$designation, site = pedon$site)
  is_organic_designation <- !is.na(desg) &
                              grepl("^[OH][a-z]?", desg)
  is_dominantly_organic  <- !is.na(h$oc_pct) & h$oc_pct >= 12
  # v0.9.254: an O or H layer recorded upward from the mineral surface
  dp <- .histico_depths(h, is_organic_designation)
  top <- dp$top; bottom <- dp$bottom
  candidates <- which((is_organic_designation | is_dominantly_organic) &
                        !is.na(h$oc_pct) & h$oc_pct >= min_oc_pct &
                        !is.na(top) & !is.na(bottom) & bottom > top)
  # v0.9.445 (audit G2/A8): an O or H layer whose carbon is not measured may
  # be part of the horizon; where with such layers it could reach the
  # thickness, the horizon is undecided
  unmeasured <- which(is_organic_designation & is.na(h$oc_pct) &
                        !is.na(top) & !is.na(bottom) & bottom > top)
  known <- which(!is.na(top))
  by_depth <- known[order(top[known])]
  # the horizons made of the adjoining sub-horizons of a set, wherever they
  # lie in the profile (v0.9.253), each with its thickness and whether it
  # lies on a lithic contact
  group <- function(cand) {
    cs <- cand[order(top[cand])]
    run <- integer(length(cs)); reach <- -Inf; k <- 0L
    for (j in seq_along(cs)) {
      if (top[cs[j]] > reach + 1e-6) k <- k + 1L
      run[j] <- k
      reach <- max(reach, bottom[cs[j]])
    }
    hz <- do.call(rbind, lapply(seq_len(k), function(g) {
      L <- cs[run == g]
      g_top <- min(top[L]); g_bottom <- max(bottom[L])
      # the layer right below the horizon: a lithic contact?
      below <- by_depth[!(by_depth %in% L) & top[by_depth] >= g_bottom - 1e-6]
      on_rock <- length(below) > 0L && !is.na(desg[below[1L]]) &&
                   grepl("^R|^Cr", desg[below[1L]])
      data.frame(top_cm = g_top, bottom_cm = g_bottom,
                 thickness_cm = g_bottom - g_top, on_rock = on_rock)
    }))
    hz$passed <- hz$thickness_cm >= 20 | (hz$thickness_cm >= 10 & hz$on_rock)
    list(cs = cs, run = run, hz = hz)
  }
  could <- length(unmeasured) > 0L &&
    any(group(c(candidates, unmeasured))$hz$passed)
  if (length(candidates) == 0L) {
    have_oc <- !all(is.na(h$oc_pct))
    undecided <- !have_oc || could
    return(DiagnosticResult$new(
      name = "horizonte_histico",
      passed = if (undecided) NA else FALSE,
      layers = integer(0),
      evidence = list(),
      missing = if (undecided) "oc_pct" else character(0),
      reference = ref
    ))
  }
  g <- group(candidates)
  cs <- g$cs; run <- g$run; hz <- g$hz
  layers <- sort(cs[run %in% which(hz$passed)])
  best <- if (any(hz$passed))
            which(hz$passed)[which.max(hz$thickness_cm[hz$passed])]
          else which.max(hz$thickness_cm)
  passed <- if (any(hz$passed)) TRUE else if (could) NA else FALSE
  DiagnosticResult$new(
    name = "horizonte_histico",
    passed = passed, layers = layers,
    evidence = list(thickness_cm = hz$thickness_cm[best],
                     on_rock = hz$on_rock[best],
                     contiguous_layers = layers,
                     horizons = hz,
                     surface_cm = min(c(0, top[!is.na(top)])),
                     recorded_upward = dp$upward),
    missing = if (is.na(passed)) "oc_pct" else character(0),
    reference = ref
  )
}


#' The depths of the layers as the histic horizon reads them. An O or H layer
#' whose upper depth is greater than its lower one is recorded upward from the
#' top of the mineral soil ("O 120-0"): it lies above that surface, from minus
#' its first figure to minus its second. Every other layer keeps its depths.
#' Returns \code{top}, \code{bottom} and \code{upward}, the layers read so.
#' @noRd
.histico_depths <- function(h, organic) {
  top <- h$top_cm; bottom <- h$bottom_cm
  up <- organic & !is.na(top) & !is.na(bottom) & top > bottom
  top[up] <- -h$top_cm[up]; bottom[up] <- -h$bottom_cm[up]
  list(top = top, bottom = bottom, upward = which(up))
}


#' Horizonte A chernozemico (SiBCS Cap 2, p 50-51)
#'
#' Horizonte mineral superficial relativamente espesso, escuro, com
#' alta saturacao por bases (V \\>= 65\%), OC \\>= 6 g/kg, estrutura
#' desenvolvida e espessura conforme criterio.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_oc_g_kg Numeric threshold or option (see Details).
#' @param min_v_pct Numeric threshold or option (see Details).
#' @param max_value_moist Numeric threshold or option (see Details).
#' @param max_chroma_moist Numeric threshold or option (see Details).
#' @param max_value_dry Numeric threshold or option (see Details).
#' @param min_thickness_cm Numeric threshold or option (see Details).
#' @noRd
horizonte_A_chernozemico <- function(pedon,
                                        min_oc_g_kg = 6,
                                        min_v_pct   = 65,
                                        max_value_moist = 3,
                                        max_chroma_moist = 3,
                                        max_value_dry   = 5,
                                        min_thickness_cm = 18) {
  h <- pedon$horizons
  # v0.9.107: the chernic A may be split across stacked A horizons (A1/A2/...);
  # take the CONTIGUOUS run of A-master horizons from the surface so the
  # thickness test aggregates the whole chernic A, not just the topmost slice.
  candidates <- .sibcs_surface_a(h, site = pedon$site)
  if (length(candidates) == 0L) {
    return(DiagnosticResult$new(
      name = "horizonte_A_chernozemico",
      passed = FALSE, layers = integer(0),
      evidence = list(reason = "no surface candidate layer"),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 50"
    ))
  }
  # v0.9.450 (audit A5): an A with 400 g/kg or more of CaCO3 equivalent has
  # the moist value up to 5, no dry value asked, and 25 g/kg of organic
  # carbon or more in the upper 18 cm in place of 6 g/kg (items b and d,
  # p. 50). A CaCO3 not determined is no carbonate (v0.9.445).
  caco3 <- h$caco3_pct %||% rep(NA_real_, nrow(h))
  oc_18 <- .sibcs_mean_over(h, "oc_pct", 0, 18)
  # v0.9.445 (audit G2/A4, reading R7 a): each sub-horizon is three-valued.
  # A carbon or V not measured, a moist or dry colour or a structure grade
  # not recorded leaves it undecided (until then the colour and the grade
  # passed, and a layer lacking carbon or V was skipped).
  le <- function(x, t) if (is.na(x)) NA else x <= t
  state <- rep(NA, length(candidates)); details <- list(); missing <- character(0)
  for (k in seq_along(candidates)) {
    i <- candidates[k]
    oc <- h$oc_pct[i]; v <- h$bs_pct[i]
    grade <- h$structure_grade[i] %||% NA_character_
    carbonatic <- !is.na(caco3[i]) && caco3[i] >= 40
    c_oc  <- if (carbonatic) { if (is.na(oc_18)) NA else oc_18 * 10 >= 25 }
             else if (is.na(oc)) NA else oc * 10 >= min_oc_g_kg
    c_v   <- if (is.na(v)) NA else v >= min_v_pct
    color_ok <- if (carbonatic)
                  .and3(le(h$munsell_value_moist[i], 5),
                        le(h$munsell_chroma_moist[i], max_chroma_moist))
                else .and3(le(h$munsell_value_moist[i], max_value_moist),
                           le(h$munsell_chroma_moist[i], max_chroma_moist),
                           le(h$munsell_value_dry[i], max_value_dry))
    # v0.9.136: SiBCS Cap 2 p.50 (criterion a) requires structure of grade
    # "predominantemente moderado ou forte"
    struct_ok <- if (.field_unrecorded(grade)) NA
                 else grepl("moder|strong|forte", grade, ignore.case = TRUE)
    state[k] <- .and3(c_oc, c_v, color_ok, struct_ok)
    if (is.na(state[k])) {
      moist_na <- is.na(h$munsell_value_moist[i]) ||
        is.na(h$munsell_chroma_moist[i])
      missing <- c(missing, c("oc_pct", "bs_pct", "munsell_moist",
                              "munsell_value_dry", "structure_grade")[
        c(is.na(c_oc), is.na(c_v), moist_na,
          !carbonatic && is.na(h$munsell_value_dry[i]), is.na(struct_ok))])
    }
    details[[as.character(i)]] <- list(
      idx = i, oc_g_kg = oc * 10, bs_pct = v, color_ok = color_ok,
      struct_ok = struct_ok, carbonatic = carbonatic, passed = state[k]
    )
  }
  passing  <- candidates[state %in% TRUE]
  possible <- candidates[!(state %in% FALSE)]
  # v0.9.136: SiBCS Cap 2 p.51 (criterion e) makes the minimum thickness
  # conditional on solum depth and lithic contact, not a flat 18 cm
  # (.sibcs_a_thickness()).
  tk <- function(L) .sibcs_a_thickness(h, L, site = pedon$site,
                                       fallback_cm = min_thickness_cm)
  passed <- if (isTRUE(tk(passing)$ok)) TRUE
            else if (length(possible) > length(passing) && isTRUE(tk(possible)$ok)) NA
            else FALSE
  tp <- tk(passing)
  DiagnosticResult$new(
    name = "horizonte_A_chernozemico",
    passed = passed, layers = if (isTRUE(passed)) passing else integer(0),
    evidence = list(layers = details, thickness_cm = tp$thickness_cm,
                     solum_cm = tp$solum_cm, over_rock = tp$over_rock),
    missing = if (is.na(passed)) unique(missing) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 50-51"
  )
}


#' The surface A of a profile (v0.9.450): the run of adjoining A
#' sub-horizons from the surface, transitional AB, AC and AE included (their
#' master is A), as the A chernozemico has read it since v0.9.107. The first
#' starts within 5 cm of the zero of the description.
#' @noRd
.sibcs_surface_a <- function(h, site = NULL) {
  dm <- .desg_master(h$designation %||% rep(NA_character_, nrow(h)), site = site)
  ord <- order(h$top_cm, na.last = NA)
  out <- integer(0); prev_bot <- 0
  for (i in ord) {
    is_A <- grepl("^[0-9]*A", dm[i] %||% "")
    if (length(out) == 0L) {
      if (h$top_cm[i] <= 5 && h$top_cm[i] >= 0 && is_A) {
        out <- i
        prev_bot <- h$bottom_cm[i] %||% h$top_cm[i]
      }
    } else if (is_A && h$top_cm[i] <= prev_bot + 1) {
      out <- c(out, i)
      prev_bot <- h$bottom_cm[i] %||% prev_bot
    } else break
  }
  out
}


#' The thickness asked of the A chernozemico (item e, p. 51), which the A
#' humico (item a) and the A proeminente share: 10 cm or more over a lithic
#' contact; 18 cm and more than a third of the solum (A + B), or of A + C in
#' a soil with no B, when that is under 75 cm; 25 cm when it is 75 cm or
#' more. `fallback_cm` where the solum cannot be established. Returns
#' whether the layers `L` meet it, with the figures.
#' @noRd
.sibcs_a_thickness <- function(h, L, site = NULL, fallback_cm = 18) {
  dm <- .desg_master(h$designation %||% rep(NA_character_, nrow(h)), site = site)
  is_B    <- !is.na(dm) & grepl("^[0-9]*B", dm)
  is_rock <- !is.na(dm) & grepl("^[0-9]*(R|Cr|Cd)", dm)
  solum_cm <- if (any(is_B)) suppressWarnings(max(h$bottom_cm[is_B], na.rm = TRUE)) else {
    nonrock <- which(!is_rock & !is.na(h$bottom_cm))
    if (length(nonrock)) suppressWarnings(max(h$bottom_cm[nonrock], na.rm = TRUE)) else NA_real_
  }
  if (length(L) == 0L)
    return(list(ok = FALSE, thickness_cm = 0, solum_cm = solum_cm, over_rock = FALSE))
  thickness <- sum(h$bottom_cm[L] - h$top_cm[L], na.rm = TRUE)
  a_bottom <- suppressWarnings(max(h$bottom_cm[L], na.rm = TRUE))
  over_rock <- !any(is_B) && is.finite(a_bottom) &&
    any(is_rock & !is.na(h$top_cm) & h$top_cm <= a_bottom + 1)
  ok <- if (over_rock) thickness >= 10
        else if (is.finite(solum_cm) && solum_cm >= 75) thickness >= 25
        else if (is.finite(solum_cm)) thickness >= 18 && thickness > solum_cm / 3
        else thickness >= fallback_cm
  list(ok = ok, thickness_cm = thickness, solum_cm = solum_cm, over_rock = over_rock)
}


#' The mean of a column over the depths `from` to `to` cm, weighted by the
#' thickness of each layer inside them; NA when a layer inside them has no
#' value or the depths are not all covered.
#' @noRd
.sibcs_mean_over <- function(h, col, from, to) {
  x <- h[[col]]
  if (is.null(x)) return(NA_real_)
  w <- pmax(0, pmin(h$bottom_cm, to) - pmax(h$top_cm, from))
  w[is.na(w)] <- 0
  if (sum(w) < (to - from) - 1e-6 || anyNA(x[w > 0])) return(NA_real_)
  sum(x[w > 0] * w[w > 0]) / sum(w)
}


#' Horizonte A humico (SiBCS Cap 2, p 51-52)
#'
#' Horizonte A com cor moderadamente escura (value/chroma <= 4),
#' V < 65\%, e C organico total >= 60 + 0.1 * argila_media (g/kg).
#' Espessura \\>= a do A chernozemico.
#'
#' Since v0.9.450 (audit A1 to A3, reading R8 a) the A is the run of its
#' sub-horizons from the surface, AB, AC and AE included
#' (\code{.sibcs_surface_a()}): the carbon of each times its thickness is
#' summed and the clay is their weighted mean, as the worked example of
#' Tabela 1 sums A1, A2 and AB (pp. 51-52); until v0.9.449 only the layers
#' starting within 5 cm were read. The thickness is that of the A
#' chernozemico (item a; \code{.sibcs_a_thickness()}), not a flat 18 cm; and
#' the carbon, its weighted mean over the A, is below the 80 g/kg of the
#' horizonte histico (item b).
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_v_pct_max Numeric threshold or option (see Details).
#' @param min_thickness_cm The thickness asked where the solum cannot be
#'   established.
#' @param max_oc_g_kg The histic minimum, below which the carbon must lie.
#' @noRd
horizonte_A_humico <- function(pedon, min_v_pct_max = 65,
                                  min_thickness_cm = 18, max_oc_g_kg = 80) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 51-52"
  a_layers <- .sibcs_surface_a(h, site = pedon$site)
  if (length(a_layers) == 0L) {
    return(DiagnosticResult$new(
      name = "horizonte_A_humico", passed = FALSE,
      layers = integer(0), evidence = list(reason = "no surface A"),
      missing = character(0), reference = ref
    ))
  }
  espess_dm <- (h$bottom_cm[a_layers] - h$top_cm[a_layers]) / 10
  oc_g_kg <- h$oc_pct[a_layers] * 10
  clay_g_kg <- h$clay_pct[a_layers] * 10
  argila_media <- if (anyNA(clay_g_kg) || anyNA(espess_dm)) NA_real_
                  else sum(clay_g_kg * espess_dm) / sum(espess_dm)
  oc_total <- sum(oc_g_kg * espess_dm)
  threshold <- 60 + 0.1 * argila_media
  oc_mean <- if (anyNA(oc_g_kg) || anyNA(espess_dm)) NA_real_
             else sum(oc_g_kg * espess_dm) / sum(espess_dm)
  bs_vals <- h$bs_pct[a_layers]
  v_max <- if (any(!is.na(bs_vals))) max(bs_vals, na.rm = TRUE) else NA_real_
  tk <- .sibcs_a_thickness(h, a_layers, site = pedon$site,
                           fallback_cm = min_thickness_cm)
  vm_a <- h$munsell_value_moist[a_layers]
  cm_a <- h$munsell_chroma_moist[a_layers]
  # v0.9.445 (audit G2/A4): each condition is three-valued. A moist colour
  # not recorded leaves the colour undecided; a carbon, clay or V not
  # measured leaves its condition undecided, unless the recorded layers
  # decide it.
  color_ok <- if (any(vm_a > 4 | cm_a > 4, na.rm = TRUE)) FALSE
              else if (anyNA(vm_a) || anyNA(cm_a)) NA else TRUE
  # the carbon recorded may reach the threshold already; more can only add
  oc_known <- sum(oc_g_kg * espess_dm, na.rm = TRUE)
  oc_ok <- if (is.na(threshold)) NA
           else if (oc_known >= threshold) TRUE
           else if (anyNA(oc_g_kg) || anyNA(espess_dm)) NA else FALSE
  oc_below_histic <- if (is.na(oc_mean)) NA else oc_mean < max_oc_g_kg
  v_ok <- if (any(bs_vals >= min_v_pct_max, na.rm = TRUE)) FALSE
          else if (anyNA(bs_vals)) NA else TRUE
  passed <- .and3(oc_ok, oc_below_histic, v_ok, tk$ok, color_ok)
  humico_missing <- if (is.na(passed))
    c("oc_pct", "clay_pct", "bs_pct", "munsell_moist")[
      c(is.na(oc_ok) || is.na(oc_below_histic), anyNA(clay_g_kg),
        is.na(v_ok), is.na(color_ok))]
  else character(0)
  DiagnosticResult$new(
    name = "horizonte_A_humico",
    passed = passed, layers = if (isTRUE(passed)) a_layers else integer(0),
    evidence = list(
      a_layers = a_layers,
      argila_media_g_kg = argila_media,
      oc_total_g_dm_kg = oc_total,
      threshold = threshold,
      oc_mean_g_kg = oc_mean,
      bs_pct_max = v_max,
      color_ok = color_ok,
      thickness_cm = tk$thickness_cm,
      solum_cm = tk$solum_cm
    ),
    missing = humico_missing,
    reference = ref
  )
}


#' Horizonte A proeminente (SiBCS Cap 2, p 52-53)
#'
#' Como A chernozemico (cor escura, OC >= 6 g/kg) **mas com V < 65\%**.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
horizonte_A_proeminente <- function(pedon) {
  ch <- horizonte_A_chernozemico(pedon, min_v_pct = 0)  # bypass V check
  if (!isTRUE(ch$passed)) {
    return(DiagnosticResult$new(
      name = "horizonte_A_proeminente",
      passed = if (is.na(ch$passed)) NA else FALSE,
      layers = integer(0), evidence = list(chernozemico = ch),
      missing = ch$missing,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 52-53"
    ))
  }
  h <- pedon$horizons
  # v0.9.27: guard against all-NA bs_pct returning -Inf with warning.
  bs_vals <- h$bs_pct[ch$layers]
  v_max <- if (any(!is.na(bs_vals))) max(bs_vals, na.rm = TRUE) else NA_real_
  # v0.9.445 (audit G2/A4): V not measured is undecided
  passed <- if (any(bs_vals >= 65, na.rm = TRUE)) FALSE
            else if (anyNA(bs_vals)) NA else TRUE
  DiagnosticResult$new(
    name = "horizonte_A_proeminente",
    passed = passed, layers = if (isTRUE(passed)) ch$layers else integer(0),
    evidence = list(chernozemico_color = ch, bs_pct_max = v_max),
    missing = if (is.na(passed)) "bs_pct" else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 52-53"
  )
}


#' Horizonte A antropico (SiBCS) (SiBCS Cap 2, p 53)
#'
#' A horizon formed or modified by long human use. The evidence of human
#' activity (ceramic or lithic artefacts, bones, shells, charcoal and ash) is
#' "de presenca obrigatoria"; besides it, at least one A sub-horizon (AB, AC
#' and AE included) has 20 cm or more and 30 mg/kg or more of phosphorus
#' extracted with Mehlich-1.
#'
#' Since v0.9.450 (audit A6) the horizon is read as the text gives it: the
#' artefacts recorded in the A (\code{artefacts_pct}; a field observation,
#' absent where not recorded), and a sub-horizon of the A
#' (\code{.sibcs_surface_a()}) of 20 cm with \code{p_mehlich1_mg_kg} of 30
#' or more; a phosphorus not determined leaves that sub-horizon undecided.
#' Until v0.9.449 it was the WRB hortic horizon, which adds a carbon minimum
#' of 0.6 \%, reads the layers starting within 5 cm only, and reads the
#' Mehlich-3 phosphorus.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness_cm,min_p_mg_kg The two requirements of a sub-horizon.
#' @noRd
horizonte_A_antropico <- function(pedon, min_thickness_cm = 20, min_p_mg_kg = 30) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 53"
  a_layers <- .sibcs_surface_a(h, site = pedon$site)
  art <- h[["artefacts_pct"]] %||% rep(NA_real_, nrow(h))
  artefacts_present <- length(a_layers) > 0L &&
    any(!is.na(art[a_layers]) & art[a_layers] > 0)
  p1 <- h[["p_mehlich1_mg_kg"]] %||% rep(NA_real_, nrow(h))
  thick <- h$bottom_cm - h$top_cm
  sub_ok <- vapply(a_layers, function(i) {
    t_ok <- if (is.na(thick[i])) NA else thick[i] >= min_thickness_cm
    p_ok <- if (is.na(p1[i])) NA else p1[i] >= min_p_mg_kg
    .and3(t_ok, p_ok)
  }, NA)
  passed <- if (!artefacts_present) FALSE
            else if (any(sub_ok %in% TRUE)) TRUE
            else if (anyNA(sub_ok)) NA else FALSE
  DiagnosticResult$new(
    name = "horizonte_A_antropico", passed = passed,
    layers = if (isTRUE(passed)) a_layers[sub_ok %in% TRUE] else integer(0),
    evidence = list(a_layers = a_layers, artefacts_present = artefacts_present,
                    p_mehlich1_mg_kg = p1[a_layers],
                    thickness_cm = thick[a_layers], sub_horizons = sub_ok),
    missing = if (is.na(passed)) "p_mehlich1_mg_kg" else character(0),
    reference = ref
  )
}


#' Horizonte A fraco (SiBCS Cap 2, p 53): cor clara + estrutura grao
#' simples/macica + OC < 6 g/kg; OR espessura < 5 cm.
#'
#' Since v0.9.450 (audit A7) the thickness under 5 cm is that of the whole
#' surface horizon, its sub-horizons together ("todo horizonte superficial
#' com menos de 5 cm de espessura e fraco"); until v0.9.449 a 3 cm A1 over an
#' A2 made the A fraco. Item (a) is read in each sub-horizon of the A and is
#' three-valued: a dry value, a grade or a carbon not recorded leaves it
#' undecided.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
horizonte_A_fraco <- function(pedon) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 53"
  a <- .sibcs_surface_a(h, site = pedon$site)
  # a profile whose layers carry no designation: its first layer
  if (!length(a) && all(is.na(h$designation))) {
    first <- which(!is.na(h$top_cm) & h$top_cm >= 0 & h$top_cm <= 5)
    a <- first[order(h$top_cm[first])][seq_len(min(1L, length(first)))]
  }
  if (!length(a)) {
    return(DiagnosticResult$new(
      name = "horizonte_A_fraco", passed = FALSE,
      layers = integer(0), evidence = list(),
      missing = "top_cm", reference = ref
    ))
  }
  whole <- suppressWarnings(max(h$bottom_cm[a], na.rm = TRUE) - min(h$top_cm[a]))
  if (is.finite(whole) && whole < 5) {
    return(DiagnosticResult$new(
      name = "horizonte_A_fraco", passed = TRUE, layers = a,
      evidence = list(path = "thin", whole_thickness_cm = whole),
      missing = character(0), reference = ref
    ))
  }
  ge <- function(x, t) if (is.na(x)) NA else x >= t
  state <- vapply(a, function(i) {
    grade <- h$structure_grade[i] %||% NA_character_
    type  <- h$structure_type[i] %||% NA_character_
    weak <- if (!.field_unrecorded(type) &&
                  grepl("grain|graos|massive|macica", .field_term(type))) TRUE
            else if (.field_unrecorded(grade)) NA
            else .field_grade_class(grade) %in% 0:1
    oc_low <- if (is.na(h$oc_pct[i])) NA else h$oc_pct[i] * 10 < 6
    .and3(ge(h$munsell_value_moist[i], 4), ge(h$munsell_value_dry[i], 6),
          weak, oc_low)
  }, NA)
  passed <- if (any(state %in% TRUE)) TRUE else if (anyNA(state)) NA else FALSE
  DiagnosticResult$new(
    name = "horizonte_A_fraco", passed = passed,
    layers = if (isTRUE(passed)) a[state %in% TRUE] else integer(0),
    evidence = list(path = "developmental", whole_thickness_cm = whole,
                    a_layers = a, sub_horizons = state),
    missing = if (is.na(passed))
      c("munsell_value_dry", "structure_grade", "oc_pct") else character(0),
    reference = ref
  )
}


#' Horizonte A moderado (SiBCS Cap 2, p 53-54): catch-all.
#' Returns TRUE quando o solo tem horizonte superficial mas nao se
#' enquadra nas demais classes diagnosticas superficiais.
#'
#' Since v0.9.450 (audit A7) the A moderado is undecided where one of the
#' other surface horizons is: it is what meets none of them, and an
#' undecided one may be met.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
horizonte_A_moderado <- function(pedon) {
  others <- list(
    histico    = horizonte_histico(pedon),
    chernic    = horizonte_A_chernozemico(pedon),
    humico     = horizonte_A_humico(pedon),
    proeminente= horizonte_A_proeminente(pedon),
    antropico  = horizonte_A_antropico(pedon),
    fraco      = horizonte_A_fraco(pedon)
  )
  st <- vapply(others, function(d) {
    p <- d$passed; if (length(p) == 1L) as.logical(p) else NA }, NA)
  h <- pedon$horizons
  has_a <- any(!is.na(h$top_cm) & h$top_cm >= 0 & h$top_cm <= 5)
  passed <- if (!has_a || any(st %in% TRUE)) FALSE else if (anyNA(st)) NA else TRUE
  DiagnosticResult$new(
    name = "horizonte_A_moderado", passed = passed,
    layers = if (isTRUE(passed)) which(!is.na(h$top_cm) & h$top_cm >= 0 &
                                         h$top_cm <= 5) else integer(0),
    evidence = others,
    missing = if (is.na(passed)) names(st)[is.na(st)] else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 53-54"
  )
}


# ============================================================================
# Horizontes diagnosticos SUBSUPERFICIAIS
# ============================================================================


#' Horizonte B textural (SiBCS Cap 2, p 54-57)
#'
#' The B textural as the book states it: a subsurface horizon of texture
#' francoarenosa or finer, at least 7.5 cm thick (thickness items a to e),
#' that meets one or more of the items below (v0.9.241).
#' \itemize{
#'   \item (f) an E horizon above the B, the B having more clay than the
#'         horizons above it and being no B espodico, plintico or planico;
#'   \item (g) a mudanca textural abrupta from the A or E to the B (Cap 1,
#'         p 30-31): at least twice the clay when the A or E has less than
#'         200 g/kg, 200 g/kg more otherwise, within 7.5 cm. The distance is
#'         read from the distinctness of the transition
#'         (\code{boundary_distinctness}: abrupt or clear); where it is not
#'         recorded the item is undecided (v0.9.445);
#'   \item (h) the relacao textural B/A of footnote 4, above 1.50, 1.70 or
#'         1.80 according to the clay of the A
#'         (\code{test_ratio_textural_sibcs});
#'   \item (i) where the increase is below item (h), the cerosidade of one or
#'         more sub-horizons of the upper part of the B (read as its upper
#'         half): (1) texture media with no macroaggregates and cerosidade of
#'         moderate grade; (2) texture media with prismatic or blocky
#'         structure of moderate or strong grade and cerosidade of at least
#'         moderate grade; (3) texture argilosa or muito argilosa with that
#'         structure and cerosidade at least common and weak or few and
#'         moderate; (4) relacao textural of 1.4 or more with a fragipa
#'         within 200 cm, the B being no B espodico;
#'   \item (j) with a discontinuity of parent material between the A or E and
#'         the B, or with only a ploughed layer above the B, items (h) or (i)
#'         are needed.
#' }
#' Amounts and grades written as ranges are read by their lower end, the
#' requirements being minima. Lamellae (item d, v0.9.499): lamellae that
#' together make 15 cm or more (\code{lamellae_cumulative_cm} of the layers
#' below the A, a field observation, absent when not recorded) are a B
#' textural; until v0.9.498 they were not tested.
#'
#' Until v0.9.240 this function was the WRB \code{\link{argic}} horizon, whose
#' clay increase (6 percentage points, a ratio of 1.4 or 20 points, between a
#' layer and the least clayey layer anywhere above it) is not the one of the
#' book, joined to item (h); items (f), (g) and (i) were not tested.
#'
#' The layers returned are the B sub-horizons (BC excluded) of texture
#' francoarenosa or finer; \code{evidence$upper_layers} are those that carry
#' the evidence, from the top of the B down.
#'
#' The items are stated for the A, E and B horizons. A profile with no horizon
#' designation at all (depth slices, for instance) cannot be read by them and
#' is tested as before, by the clay increase between layers.
#'
#' In the morphological mode
#' (\code{options(soilKey.morphological_inference = TRUE)}) a "t" in the
#' designation of a B horizon stands for the B textural when the items do not
#' show it. The diagnostic engine
#' (\code{options(soilKey.diagnostic_engine = "aqp")}) does not change this
#' test: it changed the argic horizon that this function used to be.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ... Passed to \code{\link{argic}} for a profile with no horizon
#'   designation; ignored otherwise.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
B_textural <- function(pedon, ...) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "B_textural", list(...),
        .B_textural_uncached(pedon = pedon, ...))
}

# The computation of B_textural().
.B_textural_uncached <- function(pedon, ...) {
  d <- pedon$horizons$designation
  if (!any(!is.na(d) & nzchar(trimws(as.character(d))))) {
    res <- .argic_impl(pedon, lithic_discontinuity = FALSE, ...)
    res$name      <- "B_textural"
    res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 54-57"
    res$notes     <- paste0("no horizon designation: tested by the clay ",
                            "increase between layers (WRB argic)")
    return(res)
  }
  .b_textural_sibcs(pedon)
}


#' The B textural by the items of SiBCS 2018, Cap 2, p. 54-57, for a profile
#' with horizon designations. See \code{\link{B_textural}}.
#' @noRd
.b_textural_sibcs <- function(pedon) {
  h   <- pedon$horizons
  dm  <- .desg_master(h$designation, site = pedon$site)
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 54-57"
  hm  <- data.table::copy(h); hm$designation <- dm
  # v0.9.499 (Hugo, 2026-12-09, item 6; p. 55, item d): lamellae of
  # francoarenosa or finer texture that together make 15 cm or more are a
  # B textural (sand or areia franca between them allowed), read from
  # lamellae_cumulative_cm of the layers below the A (a field observation:
  # absent when not recorded). Fewer than 15 cm is the caracter of the
  # Neossolos Quartzarenicos argissolicos (carater_lamelas_rq()). Until
  # 0.9.498 lamellae were not tested.
  lam <- h$lamellae_cumulative_cm %||% rep(NA_real_, nrow(h))
  lam_rows <- which(!is.na(lam) & lam > 0 & !is.na(h$top_cm) &
                      !(!is.na(dm) & grepl("^(A|O|H)", dm)))
  lam_cm <- sum(lam[lam_rows])
  out <- function(passed, layers = integer(0), evidence = list(),
                  missing = character(0)) {
    if (!isTRUE(passed) && lam_cm >= 15) {
      evidence$item_d_lamellae <- list(passed = TRUE, layers = lam_rows,
                                       lamellae_cm = lam_cm)
      passed <- TRUE; layers <- lam_rows; missing <- character(0)
    }
    # the morphological mode: a "t" in the designation of a B horizon
    if (!isTRUE(passed) && .morph_inference_enabled()) {
      ml <- .morph_layers(hm, "argic")
      if (length(ml) > 0L) {
        evidence$morphological_inference <- list(
          passed = TRUE, layers = ml, diagnostic = "argic",
          provenance = "morphological_designation")
        passed <- TRUE; layers <- ml
      }
    }
    DiagnosticResult$new(name = "B_textural", passed = passed, layers = layers,
                         evidence = evidence, missing = missing,
                         reference = ref)
  }
  is_a <- !is.na(dm) & grepl("^A", dm)
  is_e <- !is.na(dm) & grepl("^E", dm)
  is_b <- !is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm)
  b <- which(is_b & !is.na(h$top_cm))
  b <- b[order(h$top_cm[b])]
  if (length(b) == 0L) return(out(FALSE, evidence = list(reason = "no B horizon")))

  # texture francoarenosa or finer
  tex <- .francoarenosa_or_finer(h$silt_pct[b], h$clay_pct[b])
  bt <- b[!is.na(tex) & tex]
  if (length(bt) == 0L) {
    unknown <- all(is.na(tex))
    return(out(if (unknown) NA else FALSE,
               evidence = list(reason = "texture"),
               missing = if (unknown) c("sand_pct", "silt_pct", "clay_pct")
                         else character(0)))
  }
  b_top <- min(h$top_cm[b])
  ord   <- order(h$top_cm)
  pos   <- match(b[1], ord)
  up    <- if (!is.na(pos) && pos > 1L) ord[pos - 1L] else NA_integer_
  above <- which((is_a | is_e) & !is.na(h$top_cm) & h$top_cm < b_top)

  # thickness, items (a) to (e). v0.9.450 (reading R6 a): 15 cm where the A
  # and B together exceed 150 cm (item b) or the A or E right above the B is
  # areia or areia franca (item c); 7.5 cm otherwise (items a and e; the 10
  # % of item a never asks more). Until v0.9.449, 7.5 cm in every case.
  # Lamellae (item d): in out(), v0.9.499.
  thickness <- sum(h$bottom_cm[bt] - h$top_cm[bt], na.rm = TRUE)
  ab_cm <- sum((h$bottom_cm - h$top_cm)[which((is_a | is_b) & !is.na(h$top_cm))],
               na.rm = TRUE)
  sandy_above <- if (!is.na(up) && (is_a[up] || is_e[up])) {
    f <- .francoarenosa_or_finer(h$silt_pct[up], h$clay_pct[up])
    if (is.na(f)) NA else !f
  } else FALSE
  min_thick <- if (ab_cm > 150 || isTRUE(sandy_above)) 15 else 7.5
  thick_ok <- if (thickness >= 15) TRUE
              else if (thickness < 7.5) FALSE
              else if (min_thick == 15) FALSE
              else if (is.na(sandy_above)) NA else TRUE
  if (isFALSE(thick_ok))
    return(out(FALSE, evidence = list(reason = "thickness",
                                      thickness_cm = thickness,
                                      min_thickness_cm = min_thick)))
  if (is.na(thick_ok))
    return(out(NA, evidence = list(reason = "thickness",
                                   thickness_cm = thickness),
               missing = c("silt_pct", "clay_pct")))

  # (h) relacao textural
  # v0.9.445 (audit G2/A9): a ratio that cannot be computed for want of the
  # clay of the A or the B is undecided, not absent
  rt <- test_ratio_textural_sibcs(h, site = pedon$site)
  ratio  <- rt$details$ratio %||% NA_real_
  item_h <- if (isTRUE(rt$passed)) TRUE
            else if (!is.finite(ratio) && "clay_pct" %in% (rt$missing %||% character(0))) NA
            else FALSE

  # (g) mudanca textural abrupta, from the A or E to the B: the increase of
  # clay "em uma distancia vertical <= 7,5 cm". The distance is what the
  # field sheet records as the distinctness of the transition to the horizon
  # below (abrupt, under 2.5 cm; clear, 2.5 to 7.5 cm); where it is recorded
  # as gradual or diffuse there is no abrupt change.
  # (v0.9.445: three-valued; undecided where the clay is not measured or the
  # distinctness of the transition is not recorded, audit B13)
  item_g <- .mudanca_abrupta_a_b(h, site = pedon$site)$passed

  # (f) an E horizon above the B
  item_f <- FALSE
  if (any(is_e[above])) {
    b_clay <- suppressWarnings(max(h$clay_pct[bt], na.rm = TRUE))
    a_clay <- suppressWarnings(max(h$clay_pct[above], na.rm = TRUE))
    item_f <- (if (is.finite(b_clay) && is.finite(a_clay)) b_clay > a_clay
               else NA) &&
      !isTRUE(B_espodico(pedon)$passed) &&
      !isTRUE(horizonte_plintico(pedon)$passed) &&
      !isTRUE(B_planico(pedon)$passed)
  }

  # (i) cerosidade, where the increase is below item (h)
  # v0.9.445 (audit G2/A9): a cerosidade recorded in a sub-horizon whose
  # clay, structure type or structure grade is not leaves item (i) undecided
  # there; a cerosidade not recorded is absent (a field observation)
  item_i <- NA_character_
  i_layers <- integer(0)
  i_undecided <- FALSE
  i_missing <- character(0)
  if (!isTRUE(item_h)) {
    b_thick <- max(h$bottom_cm[b], na.rm = TRUE) - b_top
    upper   <- bt[h$top_cm[bt] < b_top + b_thick / 2]
    for (j in upper) {
      it <- .b_textural_item_i(h$clay_pct[j], h$structure_type[j],
                                h$structure_grade[j], h$clay_films_amount[j],
                                h$clay_films_strength[j])
      if (!is.na(it)) {
        if (is.na(item_i)) item_i <- it
        i_layers <- c(i_layers, j)
      } else if (.b_textural_item_i_undecided(h$clay_pct[j],
                                               h$structure_type[j],
                                               h$structure_grade[j],
                                               h$clay_films_amount[j],
                                               h$clay_films_strength[j])) {
        i_undecided <- TRUE
        # v0.9.494: name only what this sub-horizon lacks
        i_missing <- c(i_missing,
                       c("clay_pct", "structure_type", "structure_grade")[
                         c(is.na(h$clay_pct[j]),
                           { st <- .field_term(h$structure_type[j]); is.na(st) || !nzchar(st) },
                           is.na(.field_grade_class(h$structure_grade[j])))])
      }
    }
    if (is.na(item_i) && is.finite(ratio) && .limit_ge(ratio, 1.4) &&  # v0.9.529
          isTRUE(fragipa(pedon)$passed) && !isTRUE(B_espodico(pedon)$passed))
      item_i <- "i4"
  }

  # (j) a discontinuity of parent material between the A or E and the B, or
  # only a ploughed layer above the B: items (h) or (i) are needed
  mat <- .desg_material_sibcs(h$designation)
  discontinuity <- !is.na(up) && !is.na(mat[up]) && !is.na(mat[b[1]]) &&
    mat[up] != mat[b[1]]
  over_b <- which(!is.na(h$top_cm) & h$top_cm < b_top)
  only_ap <- length(over_b) == 1L && !is.na(dm[over_b]) &&
    grepl("^Ap", dm[over_b])
  item_j <- discontinuity || only_ap

  item_i_state <- if (!is.na(item_i)) TRUE else if (i_undecided) NA else FALSE
  passed <- .usda_or3(item_h, item_i_state,
                      .and3(!item_j, .usda_or3(item_f, item_g)))
  missing <- if (is.na(passed))
    unique(c(if (is.na(item_h) || is.na(item_f)) "clay_pct",
             if (is.na(item_g)) .mudanca_abrupta_a_b(h, site = pedon$site)$missing,
             if (i_undecided) i_missing))
  else character(0)

  # the sub-horizons that carry the evidence, from the top of the B down
  deepest <- -Inf
  if (isTRUE(item_h)) deepest <- max(deepest, h$top_cm[rt$layers %||% integer(0)])
  if (length(i_layers)) deepest <- max(deepest, h$top_cm[i_layers])
  if (!is.finite(deepest)) deepest <- b_top
  upper_layers <- bt[h$top_cm[bt] <= deepest]

  out(passed, if (isTRUE(passed)) bt else integer(0),
      evidence = list(item_f = item_f, item_g = item_g, item_h = item_h,
                      item_i = item_i, item_i_undecided = i_undecided,
                      item_j = item_j,
                      relacao_textural = rt, ratio = ratio,
                      thickness_cm = thickness,
                      upper_layers = if (isTRUE(passed)) upper_layers
                                     else integer(0)),
      missing = missing)
}


#' Whether item (i) of the B textural is undecided in a B sub-horizon: a
#' cerosidade is recorded there, but the clay, the structure type or, for a
#' structure with peds, its grade is not, so that the conditions i1 to i3
#' cannot be read (v0.9.445, audit G2/A9).
#' @noRd
.b_textural_item_i_undecided <- function(clay, structure_type,
                                          structure_grade, films_amount,
                                          films_grade = NA_character_) {
  amt <- .clay_films_class(.field_term(films_amount))
  if (is.na(amt) || amt < 1L) return(FALSE)
  st <- .field_term(structure_type)
  # v0.9.494: undecided only where a value of what is not recorded (the
  # clay, the structure type or grade) would meet a condition of item (i)
  # with the cerosidade recorded; "pouca e fraca" meets none, whatever the
  # structure.
  clays <- if (is.na(clay)) c(20, 50) else clay
  sts <- if (is.na(st) || !nzchar(st)) c("blocos subangulares", "macica") else structure_type
  sgs <- if (is.na(.field_grade_class(structure_grade))) "forte" else structure_grade
  if (!is.na(clay) && !is.na(st) && nzchar(st) &&
      !is.na(.field_grade_class(structure_grade))) return(FALSE)
  for (cl in clays) for (t in sts) for (g in sgs)
    if (!is.na(.b_textural_item_i(cl, t, g, films_amount, films_grade))) return(TRUE)
  FALSE
}


#' Which condition of item (i) of the B textural a B sub-horizon meets, by its
#' texture, structure and cerosidade (SiBCS 2018, Cap 2, p. 56): "i1", "i2",
#' "i3" or NA. Texture media is read as less than 35% of clay, argilosa and
#' muito argilosa as 35% or more. Amounts and grades written as ranges count
#' by their lower end.
#' @noRd
.b_textural_item_i <- function(clay, structure_type, structure_grade,
                                films_amount, films_grade) {
  if (is.na(clay)) return(NA_character_)
  st  <- .field_term(structure_type)
  sg  <- .field_grade_class(structure_grade)
  amt <- .clay_films_class(.field_term(films_amount))
  gr  <- .field_grade_class(films_grade)
  if (is.na(amt) || amt < 1L) return(NA_character_)
  # a cerosidade that is present is at least weak: "comum e fraca" asks no
  # more of the grade, so that an unrecorded grade does not fail it
  weak_or_more <- is.na(gr) || gr >= 1L
  gr <- if (is.na(gr)) 0L else gr
  blocky <- !is.na(st) && !is.na(sg) && sg >= 2L &&
    grepl("bloc|block|prism|polyhedr|polyedr|poliedr", st)
  no_macro <- !is.na(st) &&
    grepl("graos? simples|single grain|macica|massive", st)
  if (clay < 35) {
    if (no_macro && gr >= 2L) return("i1")
    if (blocky && gr >= 2L) return("i2")
  } else if (blocky && ((amt >= 3L && weak_or_more) || (amt >= 2L && gr >= 2L))) {
    return("i3")
  }
  NA_character_
}


#' Horizonte B latossolico (SiBCS Cap 2, p 57-59)
#'
#' The requirements of the book that the data of a profile can show
#' (v0.9.241):
#' \itemize{
#'   \item (d) texture francoarenosa or finer;
#'   \item (g) cation exchange capacity below 17 cmolc per kg of clay, with no
#'         correction for carbon;
#'   \item (e) a molecular ratio SiO2/Al2O3 (Ki) of 2.2 or less, where the
#'         sulfuric attack is recorded (\code{sio2_sulfuric_pct},
#'         \code{al2o3_sulfuric_pct}): a layer with a Ki above 2.20 is no
#'         B latossolico (v0.9.243);
#'   \item (h) cerosidade, if present, at most few and weak: a layer with a
#'         larger amount or a higher grade is no B latossolico (a range
#'         counts by its upper end, the requirement being a maximum);
#'   \item (a) structure (v0.9.499): a layer whose recorded structure item
#'         (a) rules out (angular blocks, prismatic, columnar, platy,
#'         wedge-shaped, single grain; subangular blocks of strong grade;
#'         granular medium or larger) is no B latossolico; a range is read by
#'         its lower end. A structure not recorded, massive or "que se desfaz"
#'         is read as met, and the result's notes say so;
#'   \item (c) rock structure under 5 \% of the volume (v0.9.499):
#'         \code{rock_structure_pct}, else \code{saprolite_pct}, a field
#'         observation, absent when not recorded (since v0.9.515 the
#'         result's notes say so);
#'   \item (f) under 4 \% weatherable minerals and under 6 \% muscovite
#'         (v0.9.499): \code{weatherable_minerals_pct} and
#'         \code{muscovite_pct} where recorded; not recorded, read as met, as
#'         USDA reading L21, and the result's notes say so;
#'   \item (b) a thickness of 50 cm or more, of the horizon: of the adjoining
#'         sub-horizons that meet the other requirements, taken together;
#'   \item it "nao apresenta caracteristicas diagnosticas de horizontes glei,
#'         B textural, B nitico e plintico": the layers of a
#'         \code{\link{B_textural}}, of a horizonte glei, of a horizonte
#'         plintico and of a \code{\link{B_nitico}} are no B latossolico.
#'         Since v0.9.249 they take out their own layers only: until then the
#'         glei and the plinthic horizon were those of WRB (gleyic
#'         properties, plinthic horizon), and one of them, or a B nitico,
#'         anywhere in the profile voided the B latossolico of the whole
#'         profile.
#' }
#' Where the designations are recorded, only B horizons are candidates: the
#' B latossolico is a subsurface horizon below the A. Until v0.9.498 items
#' (a) structure, (c) rock structure and (f) weatherable minerals were not
#' tested.
#'
#' Until v0.9.240 the 50 cm were asked of each layer on its own, so that a
#' B latossolico described as B1, B21 and B22 of 35 cm each was none; and
#' since v0.9.61 a B textural did not exclude it unless its clay films were
#' common or more, on a rule the comments attributed to Cap 18 of the book,
#' which deals with families and series.
#'
#' In the morphological mode a "Bw" or "Bo" of a tropical profile stands for
#' the B latossolico when the data do not show it.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness Minimum thickness of the horizon, in cm (50).
#' @param max_cec_per_clay CEC per kg clay the horizon must stay below.
#'   Defaults to \code{NULL} (engine-aware): 17 in soilkey engine
#'   (SiBCS Cap 2: "menor que 17 cmolc kg-1 de argila, sem correcao
#'   para carbono") or 20 in aqp engine (v0.9.68 regional tolerance for
#'   Embrapa lab methodology offset). Strict since v0.9.212: a value of
#'   exactly 17 is not latossolic, it is the B incipiente's "17 ou maior".
#' @param engine One of \code{"soilkey"} (default) or \code{"aqp"};
#'   \code{NULL} reads \code{getOption("soilKey.diagnostic_engine")}.
#' @param ... Reserved for future arguments.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
B_latossolico <- function(pedon, min_thickness = 50,
                              max_cec_per_clay = NULL,
                              engine = NULL, ...) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "B_latossolico",
        list(min_thickness, max_cec_per_clay, engine, ...),
        .B_latossolico_uncached(pedon = pedon, min_thickness = min_thickness,
                                max_cec_per_clay = max_cec_per_clay,
                                engine = engine, ...))
}

# The computation of B_latossolico().
.B_latossolico_uncached <- function(pedon, min_thickness = 50,
                              max_cec_per_clay = NULL,
                              engine = NULL, ...) {
  if (is.null(engine))
    engine <- getOption("soilKey.diagnostic_engine", "soilkey")
  engine <- match.arg(engine, c("soilkey", "aqp"))
  if (is.null(max_cec_per_clay))
    max_cec_per_clay <- if (engine == "aqp") 20 else 17
  bt <- B_textural(pedon)
  d  <- pedon$horizons$designation
  described <- any(!is.na(d) & nzchar(trimws(as.character(d))))
  # a profile with no horizon designation has its B textural tested by the
  # clay increase between layers, which did not exclude the B latossolico
  not_latossolic <- if (described && isTRUE(bt$passed)) bt$layers
                    else integer(0)
  res <- .b_latossolico_core(pedon, min_thickness, max_cec_per_clay,
                              not_latossolic = not_latossolic, B_textural = bt)
  # v0.9.493: a B textural the data leave undecided does not tell which
  # layers it would take, and its layers are no B latossolico (p. 59). The
  # B latossolico passes only if it also passes without any B layer that
  # could be textural; if it needs them, it is undecided on what the B
  # textural lacks.
  if (described && is.na(bt$passed) && isTRUE(res$passed)) {
    dm <- .desg_master(pedon$horizons$designation, site = pedon$site)
    b_rows <- which(!is.na(dm) & grepl("^B", dm))
    strict <- .b_latossolico_core(pedon, min_thickness, max_cec_per_clay,
                                  not_latossolic = b_rows, B_textural = bt)
    if (!isTRUE(strict$passed)) {
      res$passed  <- NA
      res$layers  <- integer(0)
      res$missing <- unique(c(res$missing, bt$missing))
      res$notes   <- paste(stats::na.omit(c(res$notes, paste0(
        "B textural undecided (", paste(bt$missing, collapse = ", "),
        "): its layers would be no B latossolico"))), collapse = "; ")
    }
  }
  res
}


#' The B latossolico of a profile, given the layers that are not latossolic
#' because they are a B textural. \code{\link{B_latossolico}} gives all the
#' layers of the B textural; \code{carater_latossolico()}, which looks for a
#' B latossolico below a B textural, gives its upper sub-horizons only.
#' @noRd
.b_latossolico_core <- function(pedon, min_thickness, max_cec_per_clay,
                                 not_latossolic = integer(0),
                                 B_textural = NULL) {
  h  <- pedon$horizons
  dm <- .desg_master(h$designation, site = pedon$site)
  tropical <- .pedon_is_tropical(pedon)
  tests <- list()
  tests$texture      <- test_ferralic_texture(h, tropical = tropical)
  tests$cec_per_clay <- test_cec_per_clay(h,
                                          max_cmol_per_kg_clay = max_cec_per_clay)
  tex_layers <- union(tests$texture$layers %||% integer(0),
                      which(.francoarenosa_or_finer(h$silt_pct, h$clay_pct)))
  cand <- intersect(tex_layers, tests$cec_per_clay$layers %||% integer(0))
  # a subsurface horizon below the A: B horizons, where designations exist
  cand <- cand[is.na(dm[cand]) | !nzchar(dm[cand]) | grepl("^B", dm[cand])]

  # v0.9.249: "nao apresenta caracteristicas diagnosticas de horizontes glei,
  # B textural, B nitico e plintico" (p. 59) is said of the horizon. The
  # layers of those horizons, as this system defines them, are no part of
  # the B latossolico; the layers that are left make it if they make its
  # 50 cm. Until v0.9.248 the horizons tested were those of WRB (gleyic
  # properties, plinthic horizon), and one of them anywhere in the profile
  # voided the B latossolico of the whole profile.
  pl <- horizonte_plintico(pedon)
  gl <- horizonte_glei(pedon)
  bn <- B_nitico(pedon)
  pass_layers <- function(x) if (isTRUE(x$passed)) x$layers else integer(0)
  # (h) cerosidade at most few and weak
  films_over <- which(.films_above_few_and_weak(h$clay_films_amount,
                                                h$clay_films_strength))
  # (e) "Relacao molecular SiO2/Al2O3 (Ki) igual ou inferior a 2,2": a layer
  # whose Ki is recorded above it is no B latossolico (v0.9.243)
  ki <- compute_ki(h$sio2_sulfuric_pct, h$al2o3_sulfuric_pct)
  ki_over <- which(!is.na(ki) & round(ki, 2) > 2.2)
  # v0.9.499 (Hugo, 2026-12-09, items 6, 11 and 12; p. 59, items a, c, f): a
  # layer whose recorded structure item (a) rules out, whose recorded rock
  # structure is 5 % or more (c), or whose recorded weatherable minerals are
  # 4 % or more, or muscovite 6 % or more (f), is no B latossolico. Not
  # recorded: structure (and massive or "que se desfaz") and weatherable
  # minerals are treated as met, flagged; rock structure is absent (a field
  # observation). Until 0.9.498 the three items were not tested.
  li <- .b_latossolico_layer_items(h)
  items_out <- which(li$structure %in% "out" | li$rock_structure %in% FALSE |
                       li$weatherable %in% FALSE)
  excluded <- unique(c(not_latossolic, pass_layers(pl), pass_layers(gl),
                       pass_layers(bn), films_over, ki_over, items_out))
  cand <- setdiff(cand, excluded)

  tests$thickness <- test_minimum_thickness(h, min_cm = min_thickness,
                                            candidate_layers = cand,
                                            adjoining = TRUE)
  layers <- tests$thickness$layers %||% integer(0)
  passed <- length(layers) > 0L
  missing <- unique(c(tests$texture$missing, tests$cec_per_clay$missing,
                      tests$thickness$missing))
  if (length(layers) == 0L) {
    # v0.9.444 (G1, G2): undecided only where the B layers that lack the
    # CEC or the clay could make the 50 cm with the layers that pass. Up to
    # 0.9.443 a CEC missing in any layer, an A or a C included, left the
    # horizon undecided in a profile described with no B at all, which left
    # its Neossolos step undecided once that step became three-valued.
    # v0.9.486: the check runs whenever no layer set makes the 50 cm, not
    # only when a whole subtest is undecided. A B layer counts as a gap when
    # it lacks the CEC or the clay and no known value already excludes it
    # (a texture or CEC per clay that fails).
    whole_na <- (is.na(tests$texture$passed) || is.na(tests$cec_per_clay$passed)) &&
      length(missing) > 0L
    b_rows <- which(is.na(dm) | !nzchar(dm) | grepl("^B", dm))
    tex_possible <- union(.subtest_possible(tests$texture), tex_layers)
    gaps <- setdiff(b_rows[is.na(h$cec_cmol[b_rows]) | is.na(h$clay_pct[b_rows])],
                    excluded)
    gaps <- intersect(gaps, intersect(tex_possible,
                                      .subtest_possible(tests$cec_per_clay)))
    could <- length(gaps) > 0L && isTRUE(test_minimum_thickness(
      h, min_cm = min_thickness, candidate_layers = sort(unique(c(cand, gaps))),
      adjoining = TRUE)$passed)
    if (could) {
      passed <- NA
      missing <- unique(c(missing,
                          if (anyNA(h$cec_cmol[gaps])) "cec_cmol",
                          if (anyNA(h$clay_pct[gaps])) "clay_pct"))
    } else if (whole_na) {
      passed <- FALSE
      missing <- character(0)
    }
  }

  evidence <- c(tests, list(
    max_cec_used = max_cec_per_clay,
    B_textural   = B_textural,
    films_above_few_and_weak = films_over,
    ki = ki, ki_above_2_2 = ki_over,
    excluded_by  = list(plintico = pl, glei = gl, B_nitico = bn),
    item_a_structure = li$structure,
    item_c_rock_structure = li$rock_structure,
    item_f_weatherable_minerals = li$weatherable))
  # v0.9.499: the readings that treat what is not recorded as met, said of
  # the layers of the horizon found
  notes <- NA_character_
  if (isTRUE(passed) && length(layers)) {
    nt <- character(0)
    fl <- layers[li$structure[layers] %in% "flag"]
    if (length(fl))
      nt <- c(nt, sprintf(paste0("item (a): structure not recorded, massive or ",
                                 "'que se desfaz' in %s, read as met (SiBCS reading, 0.9.499)"),
                          paste(.b_lat_layer_names(h, fl), collapse = ", ")))
    # v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 14; p. 59, item c):
    # rock structure not recorded is read as absent and, as structure and
    # weatherable minerals, said in the notes as an assumed criterion (the
    # policy for criteria not recorded: tested where recorded, never a
    # reason to fail or leave undecided). Until 0.9.514 nothing was said.
    rs_nr <- layers[li$rock_structure_recorded[layers] %in% FALSE]
    if (length(rs_nr))
      nt <- c(nt, sprintf(paste0("item (c): rock structure not recorded in %s, ",
                                 "read as under 5 %% (assumed; SiBCS reading, 0.9.515)"),
                          paste(.b_lat_layer_names(h, rs_nr), collapse = ", ")))
    if (any(is.na(li$weatherable[layers])))
      nt <- c(nt, paste0("item (f): weatherable minerals not recorded, read as met ",
                         "(SiBCS reading, as USDA reading L21, 0.9.499)"))
    if (length(nt)) notes <- paste(nt, collapse = "; ")
  }

  # the morphological mode: a "Bw" or "Bo" of a tropical profile
  if (!isTRUE(passed) && .morph_inference_enabled()) {
    hm <- data.table::copy(h); hm$designation <- dm
    ml <- setdiff(.morph_layers(hm, "ferralic", min_top = 25,
                                tropical = tropical), excluded)
    if (length(ml) > 0L) {
      evidence$morphological_inference <- list(
        passed = TRUE, layers = ml, diagnostic = "ferralic",
        provenance = "morphological_designation")
      layers <- ml
      passed <- TRUE
    }
  }

  DiagnosticResult$new(
    name = "B_latossolico", passed = passed,
    layers = if (isTRUE(passed)) layers else integer(0),
    evidence = evidence, missing = missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 57-59",
    notes = notes
  )
}


#' Items (a), (c) and (f) of the B latossolico for each layer (SiBCS 2018,
#' Cap 2, p. 59; v0.9.499, Hugo, 2026-12-09, items 6, 11 and 12).
#' \code{structure}: "fit" where the recorded structure is one item (a)
#' lists (granular very small or small, of any grade; subangular blocks of
#' weak or moderate grade), "out" where it is one item (a) rules out
#' (angular blocks, prismatic, columnar, platy, wedge-shaped or
#' parallelepipedic, single grain; subangular blocks of strong grade;
#' granular medium or larger), "flag" otherwise (not recorded, massive, "que
#' se desfaz", or a size or grade not recorded): such a layer is not
#' excluded, and the result says so. A range is read by its lower end
#' ("pequena a media" is pequena, "moderada a forte" moderada).
#' \code{rock_structure}: FALSE where \code{rock_structure_pct} (else
#' \code{saprolite_pct}) is 5 or more, TRUE otherwise (a field observation,
#' absent when not recorded). \code{weatherable}: FALSE where
#' \code{weatherable_minerals_pct} is 4 or more or \code{muscovite_pct} 6
#' or more, TRUE where recorded below, NA where neither is recorded (read as
#' met, as USDA reading L21).
#' @noRd
.b_latossolico_layer_items <- function(h) {
  n <- nrow(h)
  col <- function(k, na = NA_character_) if (is.null(h[[k]])) rep(na, n) else h[[k]]
  st <- .field_term(col("structure_type"))
  st[!is.na(st) & !nzchar(st)] <- NA_character_
  gr <- .field_grade_class(col("structure_grade"))
  sz <- .field_term(col("structure_size"))
  sz <- ifelse(!is.na(sz) & grepl(" a ", sz), sub(" a .*", "", sz), sz)
  size <- ifelse(is.na(sz), NA_integer_,
          ifelse(grepl("^(muito pequena|ultrapequena|very fine|very thin)", sz), 1L,
          ifelse(grepl("^(pequena|fine|thin)", sz), 2L,
          ifelse(grepl("^(media|medium)", sz), 3L,
          ifelse(grepl("^(muito grande|very coarse|very thick|extremamente)", sz), 5L,
          ifelse(grepl("^(grande|coarse|thick)", sz), 4L, NA_integer_))))))
  desfaz <- !is.na(st) & grepl("desfaz", st)
  gran <- !is.na(st) & !desfaz & grepl("granul", st)
  suba <- !is.na(st) & !desfaz & !gran & grepl("subangular|subarredond", st)
  out_type <- !is.na(st) & !desfaz & !gran & !suba &
    grepl(paste0("angular|prism|colun|column|laminar|platy|graos? simples|",
                 "single grain|cuneif|wedge|paralelep"), st)
  structure <- rep("flag", n)
  structure[out_type] <- "out"
  structure[gran & !is.na(size)] <- ifelse(size[gran & !is.na(size)] <= 2L, "fit", "out")
  structure[suba & !is.na(gr)] <- ifelse(gr[suba & !is.na(gr)] <= 2L, "fit", "out")
  rs <- col("rock_structure_pct", NA_real_)
  sap <- col("saprolite_pct", NA_real_)
  rs <- ifelse(is.na(rs), sap, rs)
  rock_structure <- is.na(rs) | rs < 5
  wm <- col("weatherable_minerals_pct", NA_real_)
  mu <- col("muscovite_pct", NA_real_)
  weatherable <- ifelse((!is.na(wm) & wm >= 4) | (!is.na(mu) & mu >= 6), FALSE,
                        ifelse(is.na(wm) & is.na(mu), NA, TRUE))
  # v0.9.515 (Hugo, 2026-12-14, MATH_FINDINGS item 14): whether item (c)
  # was recorded, for the notes of the assumed criteria
  list(structure = structure, rock_structure = rock_structure,
       rock_structure_recorded = !is.na(rs), weatherable = weatherable)
}

# The designations of layers `i` (their row numbers where not recorded).
.b_lat_layer_names <- function(h, i) {
  d <- as.character(h$designation[i] %||% rep(NA_character_, length(i)))
  ifelse(is.na(d) | !nzchar(trimws(d)), paste0("layer ", i), d)
}


#' Whether the cerosidade recorded for a layer is above "pouca e fraca", the
#' most a B latossolico may have (SiBCS 2018, Cap 2, p. 59, item h): an
#' amount of common or more, or a grade of moderate or more. The requirement
#' is a maximum, so that a range counts by its upper end ("Pouca a comum",
#' "Fraca a moderada"). FALSE where nothing is recorded or the cerosidade is
#' recorded as absent. Vectorised.
#' @noRd
.films_above_few_and_weak <- function(amount, grade) {
  a <- .field_term(amount)
  g <- .field_term(grade)
  present <- !is.na(a) & nzchar(a) &
    !grepl("^(none|absent|no|nenhuma|ausente|sem)\\b", a)
  amount_over <- present &
    grepl("comu|common|abundan|\\bmany\\b|muita|dominan", a)
  grade_over <- present & !is.na(g) & grepl("moder|fort|strong", g)
  amount_over | grade_over
}


#' Whether the texture of a layer is francoarenosa or finer: silt plus twice
#' the clay of 30% or more. With 15% of clay or more it is so whatever the
#' silt, which a sheet may lack; NA where the two cannot tell. Vectorised.
#' @noRd
.francoarenosa_or_finer <- function(silt, clay) {
  out <- silt + 2 * clay >= 30
  out[!is.na(clay) & clay >= 15] <- TRUE
  out
}


#' Whether the transition to the horizon below, as its distinctness is
#' recorded on the field sheet, takes place within 7.5 cm: TRUE for abrupt
#' ("abrupta", under 2.5 cm) and clear ("clara", 2.5 to 7.5 cm), FALSE for
#' gradual and diffuse ("difusa"), NA where it is not recorded or not read.
#' The limit is a maximum, so that a range counts by its wider end ("Clara a
#' gradual" is FALSE). Vectorised.
#' @noRd
.boundary_within_7_5_cm <- function(x) {
  t <- .field_term(x)
  out <- rep(NA, length(t))
  out[!is.na(t) & grepl("abrupt|clear|clara|sharp", t)] <- TRUE
  out[!is.na(t) & grepl("gradual|diffuse|difus", t)] <- FALSE
  out
}


#' The number of the material a designation records, the Roman numerals of
#' the older surveys included ("IIBt" and "2Bt" are 2, "Bt" is 1). NA where
#' there is no designation.
#' @noRd
.desg_material_sibcs <- function(d) {
  d <- trimws(as.character(d))
  out <- rep(1L, length(d))
  ar <- grepl("^[0-9]+", d)
  out[ar] <- suppressWarnings(as.integer(sub("^([0-9]+).*", "\\1", d[ar])))
  ro <- !ar & grepl("^[IVX]+(?=[A-HJ-UWYZ(])", d, perl = TRUE)
  out[ro] <- suppressWarnings(as.integer(utils::as.roman(
    sub("^([IVX]+).*", "\\1", d[ro]))))
  out[is.na(d) | !nzchar(d)] <- NA_integer_
  out
}


#' Horizonte B incipiente (SiBCS Cap 2, p 59-61; v0.7)
#'
#' Subsuperficial sob A/Ap/AB com alteracao fisica e quimica
#' incipiente, NAO satisfazendo a B textural / latossolico / nitico /
#' espodico / planico, com:
#' \itemize{
#'   \item espessura \\>= 10 cm;
#'   \item textura francoarenosa ou mais fina;
#'   \item < 50\% estrutura da rocha original;
#'   \item evidencias de pedogenese (cor mais viva OR remocao de
#'         carbonatos OR designation \code{Bw}/\code{Bi});
#'   \item NAO satisfaz: argic, ferralic, espodic, planic, e nao tem
#'         duripa/petrocalcico/fragipa.
#' }
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness Numeric threshold or option (see Details).
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
B_incipiente <- function(pedon, min_thickness = 10) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "B_incipiente", list(min_thickness),
        .B_incipiente_uncached(pedon = pedon, min_thickness = min_thickness))
}

# The computation of B_incipiente().
.B_incipiente_uncached <- function(pedon, min_thickness = 10) {
  h <- pedon$horizons
  # v0.9.10: extended designation pattern to cover the full set of
  # "weakly developed B" suffixes used in canonical descriptions:
  # Bw (weathered), Bi (incipient), Bk (calcic accumulation),
  # Bv (vertic-like), Bg (gleyed), Bn (natric-incipient), Bj
  # (jarositic), Bz (salt-accumulating). Excludes Bt (argic / textural),
  # Bo (latossolic / oxic), Bs / Bh (spodic), Bp (plinthic) -- those
  # are caught by the exclusion list below. Pre-v0.9.10 the regex was
  # `^B[wi]|^Bg|^Bv`, which dropped chernozem-style Bk and similar
  # calcic / saline B horizons and is what made the canonical
  # chernozem fixture fall through chernossolo() (no Bi nor Bt
  # path) into Neossolos.
  desg_match <- test_pattern_match(.h_master(h, site = pedon$site), "designation", "^B[wikvgnzj]")
  candidates <- desg_match$layers
  # Exclusoes
  # v0.9.241: item (a), "nao satisfazer aos requisitos estabelecidos para
  # caracterizar um horizonte B textural, B nitico, B espodico, B planico e
  # B latossolico": the B textural and the B latossolico of this system. The
  # WRB argic and ferralic horizons (30 cm, 16 cmolc) were tested.
  fer  <- B_latossolico(pedon)
  arg  <- B_textural(pedon)
  # v0.9.245: the vertic horizon of this system (20 cm, cracks of 1 cm, the
  # structure of the book), which "tem precedencia diagnostica sobre os
  # horizontes B incipiente, B nitico e glei" (p. 73); the WRB one was tested.
  ver  <- horizonte_vertico(pedon)
  # v0.9.137: SiBCS Cap 2 p.60 (a) -- B incipiente must ALSO NOT show
  # cementation/hardening (duripa, petrocalcico), fragipa brittleness, the
  # plinthite of a plintico, nor distinct gleyic reduction.
  # v0.9.450 (audit A11): the horizons of this system, the B nitico among
  # them, which item (a) lists and the WRB tests (spodic, planic, duric,
  # petrocalcic, fragic, plinthic) stood for until v0.9.449.
  nit  <- B_nitico(pedon)
  esp  <- B_espodico(pedon)
  plan <- B_planico(pedon)
  dur  <- duripa(pedon)
  pet  <- horizonte_petrocalcico(pedon)
  fra  <- fragipa(pedon)
  pli  <- horizonte_plintico(pedon)
  # v0.9.310: the glei horizon of this system, not the WRB 2022 gleyic
  # properties, whose colour criterion 1b (2.5Y or 5Y with chroma <= 2) reads
  # a dark Vertissolo matrix as reductimorphic
  gle  <- horizonte_glei(pedon)
  lay <- function(r) if (isTRUE(r$passed)) r$layers %||% integer(0) else integer(0)
  excluded <- unique(c(lay(fer), lay(arg), lay(nit), lay(esp), lay(plan),
                       lay(ver), lay(dur), lay(pet), lay(fra), lay(pli),
                       lay(gle)))
  layers_ok <- setdiff(candidates, excluded)
  # v0.9.450 (audit A10): item (c), texture francoarenosa or finer. A layer
  # coarser is no B incipiente; one whose texture is not measured may be.
  tex <- .francoarenosa_or_finer(h$silt_pct[layers_ok], h$clay_pct[layers_ok])
  layers_tex <- layers_ok[tex %in% TRUE]
  layers_maybe <- layers_ok[!(tex %in% FALSE)]
  # v0.9.246: "deve ter no minimo 10 cm de espessura" is said of the horizon:
  # the thickness is that of its adjoining sub-horizons, as in the
  # B latossolico since v0.9.241.
  thick_test <- test_minimum_thickness(h, min_cm = min_thickness,
                                          candidate_layers = layers_tex,
                                          adjoining = TRUE)
  thick_maybe <- test_minimum_thickness(h, min_cm = min_thickness,
                                           candidate_layers = layers_maybe,
                                           adjoining = TRUE)
  passed <- if (isTRUE(thick_test$passed) && length(thick_test$layers) > 0L) TRUE
            else if (length(layers_maybe) > length(layers_tex) &&
                       isTRUE(thick_maybe$passed)) NA
            else FALSE
  DiagnosticResult$new(
    name = "B_incipiente", passed = passed,
    layers = if (isTRUE(passed)) thick_test$layers else integer(0),
    evidence = list(
      designation = desg_match,
      thickness   = thick_test,
      texture_francoarenosa_or_finer = stats::setNames(tex, layers_ok),
      excluded_by = list(B_latossolico = lay(fer), B_textural = lay(arg),
                           B_nitico = lay(nit), B_espodico = lay(esp),
                           B_planico = lay(plan), vertico = lay(ver),
                           duripa = lay(dur), petrocalcico = lay(pet),
                           fragipa = lay(fra), plintico = lay(pli),
                           glei = lay(gle))
    ),
    missing = c(desg_match$missing, thick_test$missing,
                if (is.na(passed)) c("silt_pct", "clay_pct")),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 59-61"
  )
}


#' Horizonte B nitico (SiBCS Cap 2, p 61-62; v0.7)
#'
#' Subsuperficial nao hidromorfico, textura argilosa/muito argilosa
#' (clay \\>= 35\% desde a superficie), com pequeno incremento de
#' argila (B/A \\<= 1.5), estrutura em blocos sub/angulares ou
#' prismatica grau moderado/forte, cerosidade no minimo comum +
#' moderada, espessura \\>= 30 cm. Argila ativ baixa OR ativ alta +
#' carater aluminico.
#'
#' The amount of cerosidade (\code{clay_films_amount}) and the type of
#' structure (\code{structure_type}) are read as the field sheet words them,
#' in English or in Portuguese, whatever the case and the accents: "Comum",
#' "Abundante" and "Prismatica que se desfaz" (written with its accent) of the
#' Brazilian surveys count as "common", "many" and "prismatic" do. Until v0.9.226 the amount was
#' compared with the literal English terms of \code{min_cerosidade}, so no
#' profile described in Portuguese could have a B nitico.
#'
#' The criteria of the B nitico are minima ("cerosidade em quantidade no
#' minimo comum e com grau forte ou moderado", "estrutura ... de grau de
#' desenvolvimento moderado ou forte"), and a range meets a minimum only if
#' all of it does: an amount or a grade written as a range is read by its
#' lower end. "Pouca a comum" is below "comum" and, since v0.9.231, "Fraca a
#' moderada" is below "moderada" for the cerosidade and for the structure.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness Numeric threshold or option (see Details).
#' @param min_clay_pct Numeric threshold or option (see Details).
#' @param max_b_a_ratio Numeric threshold or option (see Details).
#' @param min_cerosidade Terms of the amount of cerosidade that satisfy
#'   criterion (c). The lowest of them on the scale none < few < common < many
#'   sets the threshold (the default is "common", the "comum" of SiBCS), and
#'   an amount of that class or above passes, in English or Portuguese. A
#'   term the scale does not know passes only if it is literally listed.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
B_nitico <- function(pedon, min_thickness = 30, min_clay_pct = 35,
                        max_b_a_ratio = 1.5,
                        min_cerosidade = c("common","many","abundant","strong")) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "B_nitico",
        list(min_thickness, min_clay_pct, max_b_a_ratio, min_cerosidade),
        .B_nitico_uncached(pedon = pedon, min_thickness = min_thickness,
                           min_clay_pct = min_clay_pct,
                           max_b_a_ratio = max_b_a_ratio,
                           min_cerosidade = min_cerosidade))
}

# The computation of B_nitico().
.B_nitico_uncached <- function(pedon, min_thickness = 30, min_clay_pct = 35,
                        max_b_a_ratio = 1.5,
                        min_cerosidade = c("common","many","abundant","strong")) {
  h <- pedon$horizons
  # Step 1: textura argilosa em B
  b_layers <- which(!is.na(h$designation) &
                      grepl("^B", .desg_master(h$designation, site = pedon$site)))
  if (length(b_layers) == 0L) {
    return(DiagnosticResult$new(
      name = "B_nitico", passed = FALSE,
      layers = integer(0), evidence = list(reason = "no B horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 61"
    ))
  }
  clay_ok <- b_layers[!is.na(h$clay_pct[b_layers]) &
                        h$clay_pct[b_layers] >= min_clay_pct]
  # Step 2: pequeno incremento de argila B/A.
  # v0.9.450 (audit A12): the relacao textural of footnote 4 (p. 56), with
  # its control section and the BC left out (test_ratio_textural_sibcs()),
  # which the B nitico names ("relacao textural B/A sempre igual ou inferior
  # a 1,5", p. 61). Until v0.9.449 the mean clay of the B layers of 35 % or
  # more over that of every A layer. A ratio that cannot be computed for
  # want of clay is undecided.
  rt <- test_ratio_textural_sibcs(h, site = pedon$site)
  ratio <- rt$details$ratio %||% NA_real_
  # v0.9.529: a ratio of 1.5 on paper is "igual", not over it
  ratio_ok <- if (is.finite(ratio)) !.limit_gt(ratio, max_b_a_ratio)
              else if ("clay_pct" %in% (rt$missing %||% character(0))) NA
              else FALSE
  # Step 3: estrutura em blocos / prismatica / polyhedral.
  # v0.9.10: added "polyhedral" / "polyedric" -- canonical SiBCS B
  # nitico structure descriptor in tropical Nitossolos (estrutura em
  # blocos sub-angulares evoluindo para "poliedrica") that the older
  # regex was missing.
  # v0.9.137: SiBCS Cap 2 p.62 (c) requires the structure GRADE to be moderate
  # or strong (not merely the type in blocks/prismatic). refine-when-present:
  # a RECORDED structure_grade must read moderate/strong; NA grade -> the layer
  # is admitted as before (byte-identical).
  # v0.9.227: matched on the term without accents (the accented "Prismatica"
  # and "Poliedrica" of the Brazilian field sheets did not match).
  type_match <- !is.na(h$structure_type[clay_ok]) &
                  grepl(paste0("blocks|block|blocos|bloco|",
                                 "prismatic|prismatica|",
                                 "polyhedral|polyedric|poliedric"),
                          .field_term(h$structure_type[clay_ok]))
  # v0.9.231: the grade is read on the scale of .field_grade_class(), where a range
  # counts by its lower end: "Fraca a moderada" is not "moderado ou forte".
  # The pattern "moder|strong|forte" let it through.
  grade_ok   <- is.na(h$structure_grade[clay_ok]) |
                  .field_grade_class(h$structure_grade[clay_ok]) %in% 2:3
  struct_ok  <- any(type_match & grade_ok)
  # Step 4: cerosidade. SiBCS Cap 2 p.62 (c): quantity >= "comum" AND GRADE
  # >= moderate ("grau forte ou moderado") -- the critical discriminant vs
  # Latossolos (which carry at most "pouca e fraca" clay-skins). The prior test
  # checked only quantity; refine-when-present adds the grade gate via
  # clay_films_strength (NA strength -> byte-identical).
  # v0.9.227: the amount is read on the ordinal scale of .clay_films_class(),
  # which knows the Portuguese terms beside the English ones. The literal
  # comparison with `min_cerosidade` let only "common", "many", "abundant" and
  # "strong" through, so "Comum" and "Abundante" never passed.
  amt       <- h$clay_films_amount[clay_ok]
  amt_class <- .clay_films_class(.field_term(amt))
  min_class <- suppressWarnings(min(.clay_films_class(min_cerosidade),
                                      na.rm = TRUE))
  ceros_amount  <- !is.na(amt) &
                     (amt %in% min_cerosidade |
                        (is.finite(min_class) & !is.na(amt_class) &
                           amt_class >= min_class))
  ceros_grade   <- is.na(h$clay_films_strength[clay_ok]) |
                     .field_grade_class(h$clay_films_strength[clay_ok]) %in% 2:3
  cerosidade_ok <- any(ceros_amount & ceros_grade)
  # Step 5: thickness. SiBCS Cap 2 p.62 (a): >= 30 cm, EXCEPT >= 15 cm when a
  # lithic / lithic-fragmentary contact occurs within the first 50 cm.
  contact_shallow <- any(!is.na(h$designation) &
                           grepl("^[0-9]*(R|Cr|Cd)", .desg_master(h$designation, site = pedon$site)) &
                           !is.na(h$top_cm) & h$top_cm <= 50)
  eff_min_thick <- if (contact_shallow) 15 else min_thickness
  # v0.9.246: the thickness of the horizon, made of adjoining sub-horizons
  thk <- test_minimum_thickness(h, min_cm = eff_min_thick,
                                   candidate_layers = clay_ok,
                                   adjoining = TRUE)
  # Step 6: argila atividade baixa OR (atividade alta + carater aluminico).
  # v0.9.137: this is the VERBATIM SiBCS Cap 2 p.62 criterion (d) -- there is
  # no "ferric / high-Fe" alternative path in the B nitico DEFINITION. The
  # earlier v0.9.10 `ferri_ok` short-circuit (>= 8% Fe-DCB) was a deviation
  # added on the premise that high-activity ferric Nitossolos were being lost
  # to Argissolos; it is REMOVED here because (1) it is not in the verbatim
  # definition and (2) measured removal is benchmark-neutral (BDsolos RJ
  # confusion and Redape order accuracy both unchanged) -- ferric Nitossolos
  # are oxidic, hence low-activity, and already pass via the low-activity path.
  # v0.9.452 (audit R21 a, G1): the low activity is tested in the maior parte
  # of the B, as the high one is, and the item is three-valued: an activity
  # that cannot be told was read as low.
  ta_alta <- atividade_argila_alta(pedon)
  ta_baixa <- atividade_argila_baixa(pedon)
  ali     <- carater_aluminico(pedon)
  # With the caracter aluminico the activity does not matter, unless it is
  # known to be neither low nor high (exactly half and half).
  ativ_ok <- if (isTRUE(ali$passed) && is.na(ta_alta$passed) &&
                 is.na(ta_baixa$passed)) TRUE
             else .usda_or3(ta_baixa$passed, .and3(ta_alta$passed, ali$passed))
  # v0.9.445 (audit G2/A13): the structure and the cerosidade are
  # three-valued. A structure type not recorded, or a structure of blocks or
  # prisms whose grade is not, leaves the structure undecided (the type gave
  # FALSE, the grade passed); a cerosidade at least comum whose grade is not
  # recorded leaves the cerosidade undecided (it passed). A cerosidade not
  # recorded is absent, a field observation.
  grade_known <- !is.na(.field_grade_class(h$structure_grade[clay_ok]))
  type_known  <- !.field_unrecorded(h$structure_type[clay_ok])
  struct3 <- if (any(type_match & grade_ok & grade_known)) TRUE
             else if (any((type_match | !type_known) & grade_ok)) NA
             else FALSE
  ceros_grade_known <- !is.na(.field_grade_class(h$clay_films_strength[clay_ok]))
  ceros3 <- if (any(ceros_amount & ceros_grade & ceros_grade_known)) TRUE
            else if (cerosidade_ok) NA
            else FALSE
  base_ok <- length(clay_ok) > 0L && isTRUE(thk$passed)
  passed <- .and3(base_ok, ativ_ok, ratio_ok, struct3, ceros3)
  DiagnosticResult$new(
    name = "B_nitico", passed = passed,
    layers = if (isTRUE(passed)) clay_ok else integer(0),
    evidence = list(
      clay_ok       = clay_ok,
      b_a_ratio     = ratio,
      structure_ok  = struct3,
      cerosidade_ok = ceros3,
      thickness     = thk,
      ativ_argila_alta = ta_alta,
      ativ_argila_baixa = ta_baixa,
      carater_aluminico = ali
    ),
    missing = if (is.na(passed))
      unique(c(if (is.na(ratio_ok)) "clay_pct",
               if (is.na(ativ_ok)) c("cec_cmol", "al_cmol"),
               if (is.na(struct3)) c("structure_type", "structure_grade"),
               if (is.na(ceros3)) "clay_films_strength"))
      else thk$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 61-62"
  )
}


#' Horizonte B espodico (SiBCS Cap 2, p 62-65; v0.7)
#'
#' Subsuperficial com acumulo iluvial de Al + Fe + materia organica;
#' espessura \\>= 2.5 cm. Tipos: Bs, Bhs, Bh, ortstein. Reuso de
#' \code{\link{spodic}} (WRB) que ja codifica criterios essencialmente
#' identicos.
#'
#' In the morphological mode the horizon is also read from its designation.
#' Since v0.9.247 that includes the "ir" of the older surveys (\code{Bir},
#' \code{B2ir}, \code{B22irx}), the illuvial iron that the present notation
#' writes "s": the mode read "h" and "s" only.
#'
#' Since v0.9.255 a horizon that the WRB test does not find is looked for by
#' item (a) of the book (p. 65), in both modes. The B espodico has an
#' "acumulacao iluvial de compostos organometalicos" and, by that item, "um
#' horizonte E (albico ou nao) sobrejacente e cores umidas de acordo com um
#' dos itens a seguir: 1) matiz 5YR ou mais vermelho; 2) matiz 7,5YR com valor
#' 5 ou menor e croma 4 ou menor; 3) matiz 10YR, com valor e croma 3 ou menor;
#' 4) cores neutras com valor 3 ou menor". A B layer of 2.5 cm or more passes
#' when:
#' \itemize{
#'   \item an E lies above it in the profile;
#'   \item its moist colour is one of the four;
#'   \item its organic carbon is 0.5\% or more and at least twice that of
#'         the nearest E above it; and
#'   \item no cerosidade is recorded in it.
#' }
#' The last two stand for the illuvial accumulation, which the sheets do not
#' measure where there is no oxalate extraction. The first takes the form the
#' book gives in item (b)(3) for aluminium and iron by oxalate, "valor 0,50 ou
#' maior, sendo este valor pelo menos o dobro do encontrado no horizonte
#' sobrejacente"; the second keeps out the B whose illuvial material is clay.
#' It is a reading by analogy, decided on 2026-10-13, and not the letter of
#' the book: the colours alone are those of the B textural of many an
#' Argissolo below an E. Items (b) and (c), the cementation and the ortstein,
#' are not tested. Since v0.9.450 (reading R13 a) a Bh, Bhs or Bs below an E,
#' with 0.5 \% of organic carbon or more, is a B espodico too.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ... Reserved for future arguments.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
B_espodico <- function(pedon, ...) {
  res <- spodic(pedon, ...)
  if (!isTRUE(res$passed)) {
    it <- .b_espodico_item_a(pedon$horizons, site = pedon$site)
    if (length(it$layers) > 0L) {
      ev <- res$evidence
      ev$item_a <- it
      res$evidence <- ev
      res$passed <- TRUE
      res$layers <- it$layers
    }
  }
  # v0.9.450 (audit A14, reading R13 a): a B the survey designates as
  # spodic (Bh, Bhs, Bs, Bsh, numbered or cemented), below an E, albico or
  # not ("um horizonte E (albico ou nao) sobrejacente", p. 65), with 0.5 %
  # of organic carbon or more. Until v0.9.449 the WRB test asked a WRB albic
  # E above it, by the WRB colour limits, and so never held without them.
  if (!isTRUE(res$passed)) {
    h <- pedon$horizons
    dm <- .desg_master(h$designation, site = pedon$site)
    bs <- which(!is.na(dm) & grepl("^B(h|s|hs|sh)([0-9m]|$)", dm) &
                  !is.na(h$top_cm) & !is.na(h$oc_pct) & h$oc_pct >= 0.5)
    e <- which(!is.na(dm) & grepl("^E", dm) & !is.na(h$top_cm))
    L <- bs[vapply(bs, function(i) any(h$top_cm[e] < h$top_cm[i]), NA)]
    if (length(L) > 0L) {
      ev <- res$evidence
      ev$designation_route <- list(layers = L, e_layers = e)
      res$evidence <- ev
      res$passed <- TRUE
      res$layers <- L
      res$missing <- character(0)
    }
  }
  if (.morph_inference_enabled() && !isTRUE(res$passed)) {
    dm <- .desg_master(pedon$horizons$designation, site = pedon$site)
    ir <- which(!is.na(dm) & grepl("^B[^A-Z]*ir", dm))
    if (length(ir) > 0L) {
      ev <- res$evidence
      ev$morphological_inference <- list(
        passed = TRUE, layers = ir, diagnostic = "spodic",
        provenance = "morphological_designation",
        note = paste0("v0.9.247: the designation carries 'ir', the ",
                      "illuvial iron of the older notation"))
      res$evidence <- ev
      res$passed <- TRUE
      res$layers <- ir
    }
  }
  # v0.9.444 (audit A15, decision G2): the test is undecided for lack of
  # oxalate only where a B layer could meet item (b): the oxalate of item
  # (b)(3) is asked of a B with the colours of item (a), or 7.5YR with value
  # 5 or less and chroma 5 or 6, or 10YR with value 5 or less and chroma
  # under 6 (p. 65); items (b)(1) and (b)(2), cementation and cracked
  # coatings, are field observations, absent when not recorded. Up to
  # 0.9.443 the WRB spodic test asked for oxalate on every profile, so the B
  # espodico was undecided on 4,713 of the 4,744 complete BDsolos profiles.
  # A B layer whose moist colour is not recorded keeps the test undecided.
  if (is.na(res$passed)) {
    h <- pedon$horizons
    no_ox <- all(is.na(h$al_ox_pct)) && all(is.na(h$fe_ox_pct))
    dm <- .desg_master(h$designation, site = pedon$site)
    if (no_ox && any(!is.na(dm) & nzchar(dm))) {
      b <- which(!is.na(dm) & grepl("^B", dm) & !is.na(h$top_cm) &
                   !is.na(h$bottom_cm) & h$bottom_cm - h$top_cm >= 2.5)
      col_b <- vapply(b, function(i) .b_espodico_colour_b(
        h$munsell_hue_moist[i], h$munsell_value_moist[i],
        h$munsell_chroma_moist[i]), NA)
      if (!any(col_b %in% TRUE) && !anyNA(col_b)) {
        ev <- res$evidence
        ev$item_b_colours <- list(b_layers = b, note = paste(
          "no B layer has the colours of item (b), so the oxalate of",
          "(b)(3) is not asked; (b)(1) and (b)(2) are field observations"))
        res$evidence <- ev
        res$passed <- FALSE
        res$missing <- character(0)
      }
    }
  }
  res$name      <- "B_espodico"
  res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 62-65"
  res
}

#' The moist colours of item (b) of the B espodico (p. 65): those of item (a),
#' or hue 7.5YR with value 5 or less and chroma 5 or 6, or hue 10YR with value
#' 5 or less and chroma under 6. TRUE, FALSE, or NA when the colour is not
#' recorded.
#' @noRd
.b_espodico_colour_b <- function(hue, value, chroma) {
  hp <- .munsell_hue_parts(hue)
  if (is.na(hp$family)) return(NA)
  if (isTRUE(.b_espodico_colour_a(hp$number, hp$family, value, chroma))) return(TRUE)
  if (hp$family %in% c("N", "R")) return(FALSE)
  if (is.na(value) || is.na(chroma) || is.na(hp$number)) return(NA)
  # a hue between two of them takes the limits of the yellower one, as in
  # .b_espodico_colour_a()
  if (hp$family == "YR" && hp$number <= 7.5) return(value <= 5 && chroma <= 6)
  if (hp$family == "YR" && hp$number <= 10) return(value <= 5 && chroma < 6)
  FALSE
}


#' Item (a) of the B espodico (SiBCS Cap 2, p 65), with the illuvial
#' accumulation read from the organic carbon: the B layers, of 2.5 cm or more,
#' that lie below an E, have one of the moist colours of the item, hold 0.5\%
#' of organic carbon or more and at least twice that of the nearest E above
#' them, and have no cerosidade recorded. Returns the layers and, for each,
#' the E it was compared with and the two carbon contents.
#' @noRd
.b_espodico_item_a <- function(h, site = NULL) {
  none <- list(layers = integer(0), e_above = integer(0),
               oc_pct = numeric(0), oc_e_pct = numeric(0))
  dm <- .desg_master(h$designation, site = site)
  known <- !is.na(dm) & !is.na(h$top_cm)
  e <- which(known & grepl("^E", dm))
  b <- which(known & grepl("^B", dm) & !grepl("^B/?C", dm))
  if (length(e) == 0L || length(b) == 0L) return(none)
  out <- none
  for (i in b) {
    above <- e[h$top_cm[e] < h$top_cm[i]]
    if (length(above) == 0L) next
    if (is.na(h$bottom_cm[i]) || h$bottom_cm[i] - h$top_cm[i] < 2.5) next
    hp <- .munsell_hue_parts(h$munsell_hue_moist[i])
    if (!isTRUE(.b_espodico_colour_a(hp$number, hp$family,
                                     h$munsell_value_moist[i],
                                     h$munsell_chroma_moist[i]))) next
    up <- above[which.max(h$top_cm[above])]
    oc_b <- h$oc_pct[i]; oc_e <- h$oc_pct[up]
    if (is.na(oc_b) || is.na(oc_e)) next
    if (oc_b < 0.5 || oc_b < 2 * oc_e) next
    if (isTRUE(.amount_at_least(h$clay_films_amount[i], "few"))) next
    out$layers <- c(out$layers, i); out$e_above <- c(out$e_above, up)
    out$oc_pct <- c(out$oc_pct, oc_b); out$oc_e_pct <- c(out$oc_e_pct, oc_e)
  }
  out
}

#' The moist colours of item (a) of the B espodico (p. 65): hue 5YR or redder;
#' 7.5YR with value 5 or less and chroma 4 or less; 10YR with value and chroma
#' 3 or less; neutral with value 3 or less. A hue between two of them takes
#' the limits of the yellower one; one yellower than 10YR is none of them.
#' One colour at a time.
#' @noRd
.b_espodico_colour_a <- function(number, family, value, chroma) {
  if (is.na(family)) return(FALSE)
  if (family == "N") return(!is.na(value) && value <= 3)
  if (family == "R") return(TRUE)
  if (family != "YR" || is.na(number)) return(FALSE)
  if (number <= 5) return(TRUE)
  if (is.na(value) || is.na(chroma)) return(FALSE)
  if (number <= 7.5) return(value <= 5 && chroma <= 4)
  if (number <= 10) return(value <= 3 && chroma <= 3)
  FALSE
}


#' Horizonte B planico (SiBCS Cap 2, p 65-66)
#'
#' "E um tipo especial de horizonte B textural, com ou sem carater sodico,
#' subjacente a horizontes A ou E, apresentando mudanca textural abrupta ou
#' transicao abrupta associada a relacao textural com valor dentro do
#' especificado para o horizonte B textural (subitem h), porem calculado entre
#' o primeiro sub-horizonte B e o horizonte imediatamente acima (A ou E)".
#'
#' Since v0.9.244 the horizon is looked for where the book puts it, in the
#' first B sub-horizon, below an A or an E, by one of the two:
#' \itemize{
#'   \item a \code{\link{mudanca_textural_abrupta}} from the A or E to it; or
#'   \item a transition recorded as abrupt (\code{boundary_distinctness}) with
#'         a ratio of its clay to that of the horizon above over the limit of
#'         item (h) of the B textural (1.50, 1.70 or 1.80).
#' }
#' As a type of B textural, that sub-horizon has a texture francoarenosa or
#' finer (p. 54): one known to be coarser is no B planico, whatever its clay
#' over that of the E. The structure and the colours below are asked of that
#' first sub-horizon.
#' Until v0.9.243 any layer with a jump of clay over the layer above it could
#' be the B planico, the second way was not tested, and the structure and the
#' colours were asked of the layer with the jump. A profile with no horizon
#' designation at all is still tested that way.
#'
#' The structure (p. 65): "Apresenta estrutura prismatica, colunar ou em
#' blocos angulares e subangulares grandes ou medios e, as vezes, estrutura
#' macica". It is tested where the sheet records it
#' (\code{structure_type}, \code{structure_size}): a prismatic, columnar or
#' massive structure passes; blocks pass when medium or larger, or when
#' their size is not recorded; any other recorded structure does not pass.
#'
#' The colours "devem atender a pelo menos um dos seguintes requisitos"
#' (p. 65-66):
#' \itemize{
#'   \item (a) the matrix colour, with or without mottles: "Matiz 10YR ou mais
#'         amarelo, cromas <= 3" or "Matizes 7,5YR ou 5YR, cromas <= 2";
#'   \item (b) "Coloracao variegada com pelo menos uma cor apresentando matiz
#'         e croma conforme especificado no item (a)" (\code{variegated_colors});
#'   \item (c) "matiz 10YR ou mais amarelo, cromas >= 4, combinado com
#'         mosqueado de croma conforme especificado no item (a)": a mottle
#'         colour (\code{mottle_colors}) that satisfies item (a).
#' }
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
B_planico <- function(pedon) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "B_planico", list(),
        .B_planico_uncached(pedon = pedon))
}

# The computation of B_planico().
.B_planico_uncached <- function(pedon) {
  h <- pedon$horizons
  abrupt <- mudanca_textural_abrupta(pedon)
  described <- any(!is.na(h$designation) &
                     nzchar(trimws(as.character(h$designation))))
  ab <- if (described) .mudanca_abrupta_a_b(h, site = pedon$site) else NULL
  b_layers <- which(!is.na(h$designation) & grepl("^B", .desg_master(h$designation, site = pedon$site)))
  cor_ok <- integer(0)
  cor_item <- character(0)
  for (i in b_layers) {
    # v0.9.233: the hue is read as a number and a family: the pattern
    # "10YR|2\\.5Y|5Y" also matched "5YR", "7.5YR" and "2.5YR", which all
    # contain "5Y", so that those hues passed with chroma 3.
    hue <- .munsell_hue_parts(h$munsell_hue_moist[i])
    cm  <- h$munsell_chroma_moist[i]
    item <- NA_character_
    if (isTRUE(.b_planico_item_a(hue$number, hue$family, cm))) {
      item <- "a"
    } else {
      # v0.9.238: items (b) and (c), which need the colours a horizon has
      # beside its matrix colour.
      vc <- .munsell_notations(h$variegated_colors[i])
      mc <- .munsell_notations(h$mottle_colors[i])
      yellow4 <- !is.na(hue$family) && !is.na(cm) && cm >= 4 &&
        ((hue$family == "YR" && hue$number >= 10) || hue$family == "Y")
      if (nrow(vc) > 0L &&
            any(.b_planico_item_a(vc$number, vc$family, vc$chroma))) {
        item <- "b"
      } else if (yellow4 && nrow(mc) > 0L &&
                   any(.b_planico_item_a(mc$number, mc$family, mc$chroma))) {
        item <- "c"
      }
    }
    if (!is.na(item)) {
      cor_ok <- c(cor_ok, i)
      cor_item <- c(cor_item, item)
    }
  }
  # v0.9.238: the structure the definition describes, where it is recorded
  estrutura_ok <- b_layers[.b_planico_structure_ok(h$structure_type[b_layers],
                                                    h$structure_size[b_layers])]
  texture_ok <- NA
  if (!described) {
    layers_pass <- intersect(intersect(abrupt$layers %||% integer(0), cor_ok),
                             estrutura_ok)
    by_ratio <- FALSE
  } else {
    # the first B sub-horizon, below an A or an E: an abrupt textural change,
    # or an abrupt transition with the textural ratio of item (h)
    by_ratio <- isTRUE(ab$abrupt_transition) && is.finite(ab$ratio) &&
      .limit_gt(ab$ratio, ab$ratio_limit)  # v0.9.529
    # "um tipo especial de horizonte B textural", which has a texture
    # francoarenosa or finer: the sandy Bh below the E of an Espodossolo,
    # 4% of clay over 1%, has twice the clay and is none
    if (!is.na(ab$first_b))
      texture_ok <- !isFALSE(.francoarenosa_or_finer(h$silt_pct[ab$first_b],
                                                     h$clay_pct[ab$first_b]))
    first_b <- if (!is.na(ab$above) && texture_ok &&
                     (isTRUE(ab$passed) || by_ratio))
      ab$first_b else integer(0)
    layers_pass <- intersect(intersect(first_b, cor_ok), estrutura_ok)
  }
  passed <- length(layers_pass) > 0L
  missing <- abrupt$missing
  # v0.9.445 (audit G2/A19): the first B sub-horizon below an A or E, of the
  # texture asked, whose colour is not recorded, or whose transition is
  # undecided (clay not measured, distinctness not recorded), leaves the
  # horizon undecided. A structure not recorded still passes (decision of
  # 12 October 2026, reading R9).
  if (!passed && described && !is.na(ab$first_b) && !is.na(ab$above) &&
        isTRUE(texture_ok)) {
    fb <- ab$first_b
    change <- .usda_or3(ab$passed, by_ratio)
    colour <- if (fb %in% cor_ok) TRUE
      else if ((is.na(h$munsell_hue_moist[fb]) ||
                  is.na(h$munsell_chroma_moist[fb])) &&
                 .field_unrecorded(h$variegated_colors[fb]) &&
                 .field_unrecorded(h$mottle_colors[fb])) NA
      else FALSE
    state <- .and3(change, colour, fb %in% estrutura_ok)
    if (is.na(state)) {
      passed <- NA
      missing <- unique(c(if (is.na(change)) ab$missing,
                          if (is.na(colour)) c("munsell_hue_moist",
                                               "munsell_chroma_moist")))
    }
  }
  DiagnosticResult$new(
    name = "B_planico", passed = passed,
    layers = layers_pass,
    evidence = list(abrupt = abrupt, transition = ab,
                     abrupt_transition_with_ratio = by_ratio,
                     texture_ok = texture_ok,
                     cor_ok = cor_ok, cor_item = cor_item,
                     estrutura_ok = estrutura_ok),
    missing = if (isTRUE(passed)) character(0) else missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 65-66"
  )
}


#' Whether a field entry is not recorded: NULL, NA or blank. Vectorised.
#' @noRd
.field_unrecorded <- function(x) {
  if (is.null(x)) return(TRUE)
  is.na(x) | !nzchar(trimws(as.character(x)))
}


#' Whether a recorded structure is one the definition of the B planico
#' describes (SiBCS 2018, Cap 2, p. 65): "prismatica, colunar ou em blocos
#' angulares e subangulares grandes ou medios e, as vezes, estrutura macica".
#' English and Portuguese terms. A structure that is not recorded passes, and
#' so do blocks whose size is not recorded. Vectorised.
#' @noRd
.b_planico_structure_ok <- function(type, size) {
  t <- .field_term(type)
  k <- .structure_size_class(size)
  unrecorded <- is.na(t) | !nzchar(t)
  shaped <- grepl("prismat|colun|column|macic|massive", t)
  blocks <- grepl("bloco|blocky", t) & (is.na(k) | k >= 3L)
  unrecorded | shaped | blocks
}


#' Item (a) of the colours of the B planico (SiBCS 2018, Cap 2, p. 65-66), for
#' a colour given by the number and the family of its hue and by its chroma:
#' "Matiz 10YR ou mais amarelo, cromas <= 3" or "Matizes 7,5YR ou 5YR, cromas
#' <= 2". Neutral and gley hues are not among them. Vectorised; a colour that
#' is not recorded does not satisfy.
#' @noRd
.b_planico_item_a <- function(number, family, chroma) {
  known <- !is.na(family) & !is.na(chroma)
  yellow <- known & ((family == "YR" & !is.na(number) & number >= 10) | family == "Y")
  brown  <- known & family == "YR" & !is.na(number) & number >= 5 & number < 10
  (yellow & chroma <= 3) | (brown & chroma <= 2)
}


#' Horizonte E albico (SiBCS Cap 2, p 66-67; v0.7)
#'
#' Since v0.9.450 (audit A26) the E albico of the book: an E horizon of 1 cm
#' or more with one of the colours of items (a) to (d), p. 66: (a) moist value
#' 6 or more and moist chroma 3 or less; (b) dry value 7 or more and moist
#' chroma 3 or less; (c) moist value 4 or more, dry value 5 or more and moist
#' chroma 2 or less; (d) moist value 3 or more, dry value 6 or more and moist
#' chroma 2 or less. A colour not recorded leaves an item undecided. Until
#' v0.9.449 the WRB albic horizon, with its own colour limits.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ... Reserved for future arguments.
#' @noRd
horizonte_E_albico <- function(pedon, ...) {
  h <- pedon$horizons
  dm <- .desg_master(h$designation, site = pedon$site)
  e <- which(!is.na(dm) & grepl("^E", dm) & !is.na(h$top_cm) &
               !is.na(h$bottom_cm) & h$bottom_cm - h$top_cm >= 1)
  ge <- function(x, t) if (is.na(x)) NA else x >= t
  le <- function(x, t) if (is.na(x)) NA else x <= t
  st <- vapply(e, function(i) {
    vm <- h$munsell_value_moist[i]; vd <- h$munsell_value_dry[i]
    cm <- h$munsell_chroma_moist[i]
    .usda_or3(.and3(ge(vm, 6), le(cm, 3)), .and3(ge(vd, 7), le(cm, 3)),
              .and3(ge(vm, 4), ge(vd, 5), le(cm, 2)),
              .and3(ge(vm, 3), ge(vd, 6), le(cm, 2)))
  }, NA)
  passed <- if (any(st %in% TRUE)) TRUE else if (anyNA(st)) NA else FALSE
  DiagnosticResult$new(
    name = "horizonte_E_albico", passed = passed,
    layers = e[st %in% TRUE], evidence = list(e_layers = e, colours = st),
    missing = if (is.na(passed)) c("munsell_value_moist", "munsell_value_dry",
                                   "munsell_chroma_moist") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 66-67"
  )
}


#' Horizonte plintico (SiBCS Cap 2, p 67-68; v0.7)
#'
#' Plintita \\>= 15\% volume, espessura \\>= 15 cm. Tem precedencia
#' sobre B textural, latossolico, nitico, B incipiente, planico (sem
#' carater sodico), e glei. Reuso de \code{\link{plinthic}} (WRB).
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_plinthite_pct Numeric threshold or option (see Details).
#' @param min_thickness Numeric threshold or option (see Details).
#' @noRd
horizonte_plintico <- function(pedon, min_plinthite_pct = 15,
                                  min_thickness = 15) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "horizonte_plintico", list(min_plinthite_pct, min_thickness),
        .horizonte_plintico_uncached(pedon = pedon,
                                     min_plinthite_pct = min_plinthite_pct,
                                     min_thickness = min_thickness))
}

# The computation of horizonte_plintico().
# v0.9.450 (audit A25): plinthite of 15 % or more by volume in 15 cm or more
# of adjoining layers, as the text gives it (p. 67); until v0.9.449 the WRB
# 2022 plinthic horizon, which adds iron criteria (Fe-dith >= 2.5 %, Feox /
# Fed < 0.1) the book does not ask.
.horizonte_plintico_uncached <- function(pedon, min_plinthite_pct = 15,
                                  min_thickness = 15) {
  h <- pedon$horizons
  plin <- h$plinthite_pct %||% rep(NA_real_, nrow(h))
  # plinthite is a field observation; a layer with none recorded has none
  # (v0.9.445, audit G2)
  cand <- which(!is.na(plin) & plin >= min_plinthite_pct)
  thk <- test_minimum_thickness(h, min_cm = min_thickness,
                                candidate_layers = cand, adjoining = TRUE)
  res <- DiagnosticResult$new(
    name = "horizonte_plintico", passed = isTRUE(thk$passed),
    layers = if (isTRUE(thk$passed)) thk$layers else integer(0),
    evidence = list(plinthite_layers = cand, thickness = thk),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 67-68"
  )
  # v0.9.234: the Brazilian surveys before the present notation wrote
  # plinthite as "pl" (B21pl, Cpl) where "f" is written today (Btf). In the
  # morphological mode the "f" and the "pl" are read, with the same
  # thickness.
  # v0.9.248: and the "p1" that stands for it in B and C horizons (B2tp1,
  # Cp1, B2tp1cn), the letter "l" written as the figure 1. It is read so
  # unless the profile numbers such horizons on ("p2"), in which case the
  # "p1" is the first of a series. "Ap1" is a ploughed layer.
  if (.morph_inference_enabled() && !isTRUE(res$passed)) {
    d  <- .desg_master(h$designation, site = pedon$site)
    numbered <- any(!is.na(d) & grepl("^[BC][a-z0-9]*p[2-9]", d))
    pl <- which(!is.na(d) & (grepl("^[A-Z][a-z0-9]*pl", d) |
                               grepl("^[BC][a-z0-9]*f", d) |
                               (!numbered & grepl("^[BC][a-z0-9]*p1", d))))
    tk <- sum(pmax(h$bottom_cm[pl] - h$top_cm[pl], 0), na.rm = TRUE)
    if (length(pl) > 0L && tk >= min_thickness) {
      res$passed <- TRUE
      res$layers <- pl
      ev <- res$evidence
      ev$designation_inference <- list(
        passed = TRUE, layers = pl, source = "designation_pl",
        details = list(matched_designations = as.character(h$designation[pl]),
                       total_thickness_cm = tk, min_thickness = min_thickness))
      res$evidence <- ev
    }
  }
  res
}


#' Horizonte concrecionario (SiBCS Cap 2, p 68-69; v0.7)
#'
#' \\>= 50\% volume material grosso (predominio petroplintita) numa
#' matriz, espessura \\>= 30 cm. Designation Ac/Ec/Bc/Cc.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_petroplinthite_pct Numeric threshold or option (see Details).
#' @param min_thickness Numeric threshold or option (see Details).
#' @noRd
horizonte_concrecionario <- function(pedon, min_petroplinthite_pct = 50,
                                        min_thickness = 30) {
  h <- pedon$horizons
  # plinthite_pct as proxy for petroplintita; refine via designation Ac/Bc/Cc
  desg <- test_pattern_match(.h_master(h, site = pedon$site), "designation", "^[ABCE]c|c[g]?[fr]?$")
  # v0.9.450 (audit A17, reading R15 a): the coarse material of the horizon
  # is read from the coarse fragments (coarse_fragments_pct) of a layer the
  # survey designates "c", where the volume of petroplinthite is not
  # recorded; until v0.9.449 the plinthite volume alone, never recorded.
  pp <- h$plinthite_pct %||% rep(NA_real_, nrow(h))
  cf <- h$coarse_fragments_pct %||% rep(NA_real_, nrow(h))
  L <- desg$layers[(!is.na(pp[desg$layers]) & pp[desg$layers] >= min_petroplinthite_pct) |
                     (!is.na(cf[desg$layers]) & cf[desg$layers] >= min_petroplinthite_pct)]
  # v0.9.246: "deve apresentar no minimo 30 cm de espessura", of adjoining
  # sub-horizons
  thk <- test_minimum_thickness(h, min_cm = min_thickness,
                                   candidate_layers = L,
                                   adjoining = TRUE)
  passed <- isTRUE(thk$passed)
  DiagnosticResult$new(
    name = "horizonte_concrecionario", passed = passed,
    layers = if (passed) thk$layers else integer(0),
    evidence = list(designation = desg, coarse_layers = L, thickness = thk),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 68-69"
  )
}


#' Horizonte litoplintico (SiBCS Cap 2, p 69; v0.7)
#'
#' Petroplintita continua (ironstone). Reuso de
#' \code{\link{petroplinthic}} (WRB), espessura \\>= 10 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness Numeric threshold or option (see Details).
#' @noRd
horizonte_litoplintico <- function(pedon, min_thickness = 10) {
  res <- petroplinthic(pedon, min_thickness = min_thickness)
  res$name <- "horizonte_litoplintico"
  res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 69"
  res
}


#' Horizonte glei (SiBCS Cap 2, p 69-71)
#'
#' "Em sintese, o horizonte glei e um horizonte mineral, com espessura minima
#' de 15 cm, com menos de 15% de plintita e e saturado com agua por influencia
#' do lencol freatico durante algum periodo ou o ano todo [...], apresentando
#' evidencias de processos de reducao, com ou sem segregacao de ferro,
#' caracterizadas por um ou mais dos seguintes requisitos" (p. 70-71):
#' \itemize{
#'   \item (a) the dominant colour, moist: 1) neutral, or bluer than 10Y; 2)
#'         hues redder than 5YR with value 4 or more, chroma 1 or less; 3)
#'         hues 5YR or yellower with value 4 or more, chroma 2 or less, or 3
#'         in a hue 10YR or yellower when the chroma decreases in the horizon
#'         below; 4) any hue and value, chroma 2 or less, with mottles;
#'   \item (b) "Coloracao variegada com pelo menos uma das cores de acordo com
#'         um dos itens anteriores" (\code{variegated_colors});
#'   \item (c) reduced iron shown by a field test, which no profile records.
#' }
#'
#' The saturation is not measured. What a survey records of it is the
#' drainage class of the site (\code{site$drainage}), and Anexo B of the book
#' (p. 315) describes the classes: in a "mal drenado" soil "o lencol freatico
#' comumente esta a superficie ou proximo dela durante uma consideravel parte
#' do ano", in a "muito mal drenado" one "durante a maior parte do ano", while
#' an "imperfeitamente drenado" soil shows "indicios de gleizacao nos seus
#' horizontes mais profundos". The colours count as a glei horizon when the
#' site is "mal drenado" or "muito mal drenado". A class written as a range
#' counts by its wetter end ("imperfeitamente a mal drenado" is "mal
#' drenado").
#'
#' When the drainage class is not recorded, the sign of the saturation is
#' asked of the layer itself, beside its colours: mottles ("O horizonte sendo
#' saturado com agua periodicamente ou o solo tendo sido drenado deve
#' apresentar algum mosqueado", p. 70), a neutral, bluish or greenish colour
#' (item a1), or a variegated colour (item b). Without it, a greyish A or a
#' pale E of any soil would satisfy item (a3).
#'
#' In the morphological mode the "g" of a horizon designation (Cg, Btg) is the
#' surveyor's record of the gleying and stands for the colours and for the
#' saturation.
#'
#' Until v0.9.238 this was the WRB test of gleyic properties: redoximorphic
#' features of 5% or more in a layer that starts within 50 cm, with no colour
#' asked.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness Minimum thickness of the glei horizon, in cm (default
#'   15); since v0.9.246 that of its adjoining layers.
#' @noRd
horizonte_glei <- function(pedon, min_thickness = 15) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "horizonte_glei", list(min_thickness),
        .horizonte_glei_uncached(pedon = pedon, min_thickness = min_thickness))
}

# The computation of horizonte_glei().
.horizonte_glei_uncached <- function(pedon, min_thickness = 15) {
  h <- pedon$horizons
  colour <- .glei_colour_layers(pedon)
  term <- pedon$site[["drainage"]] %||% pedon$site[["drainage_class"]] %||%
    NA_character_
  drainage <- .drainage_class(term, end = "wetter")
  saturated <- if (is.na(drainage)) NA else drainage >= 7L
  layers <- if (isTRUE(saturated)) {
    colour$layers
  } else if (is.na(saturated)) {
    colour$layers[colour$mottled | colour$items %in% c("a1", "b")]
  } else {
    integer(0)
  }
  by_letter <- integer(0)
  if (.morph_inference_enabled()) {
    d <- .desg_master(h$designation, site = pedon$site)
    by_letter <- which(!is.na(d) & grepl("^[A-Z][a-z0-9]*g", d))
    layers <- union(layers, by_letter)
  }
  # v0.9.246: "com espessura de 15 cm ou mais", of adjoining sub-horizons
  thk <- test_minimum_thickness(h, min_cm = min_thickness,
                                candidate_layers = sort(layers),
                                adjoining = TRUE)
  no_colour <- nrow(h) > 0L && all(is.na(h$munsell_hue_moist)) &&
    all(is.na(h$variegated_colors))
  DiagnosticResult$new(
    name = "horizonte_glei", passed = isTRUE(thk$passed),
    layers = thk$layers,
    evidence = list(colour_layers = colour$layers, colour_items = colour$items,
                     drainage = list(recorded = term, class = drainage,
                                     saturated = saturated),
                     designation_g = by_letter, thickness = thk),
    missing = if (no_colour) "munsell_hue_moist" else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 69-71"
  )
}


#' Which item of requirement (a) of the glei horizon a colour satisfies (SiBCS
#' 2018, Cap 2, p. 70-71), "a1" to "a4", or NA. The colour is given by the
#' number and the family of its hue, its value and its chroma; `mottled` says
#' whether the horizon has mottles (item 4), and `chroma_below` is the chroma
#' of the horizon below (the chroma 3 that item 3 admits "devera diminuir no
#' horizonte subjacente").
#' @noRd
.glei_colour_item <- function(number, family, value, chroma,
                              mottled = FALSE, chroma_below = NA_real_) {
  if (is.na(family)) return(NA_character_)
  if (family %in% c("N", "GY", "G", "BG", "B", "PB")) return("a1")
  if (is.na(chroma)) return(NA_character_)
  redder <- family %in% c("R", "RP") ||
    (family == "YR" && !is.na(number) && number < 5)
  yellower <- (family == "YR" && !is.na(number) && number >= 5) || family == "Y"
  light <- !is.na(value) && value >= 4
  if (redder && light && chroma <= 1) return("a2")
  if (yellower && light && chroma <= 2) return("a3")
  yellow10 <- (family == "YR" && !is.na(number) && number >= 10) || family == "Y"
  if (yellow10 && light && chroma <= 3 &&
        !is.na(chroma_below) && chroma_below < chroma) return("a3")
  if (chroma <= 2 && isTRUE(mottled)) return("a4")
  NA_character_
}


#' The mineral layers with less than 15% of plinthite whose colours satisfy
#' requirement (a) or (b) of the glei horizon, the item each one satisfies
#' ("a1" to "a4", or "b" for a variegated layer) and whether it has mottles
#' recorded (an amount of redoximorphic features, or the colours of mottles).
#' @noRd
.glei_colour_layers <- function(pedon) {
  h <- pedon$horizons
  n <- nrow(h)
  if (n == 0L) return(list(layers = integer(0), items = character(0),
                           mottled = logical(0)))
  o <- order(h$top_cm)
  d <- .desg_master(h$designation, site = pedon$site)
  item <- rep(NA_character_, n)
  has_mottles <- (!is.na(h$redoximorphic_features_pct) &
                    h$redoximorphic_features_pct > 0) | !is.na(h$mottle_colors)
  for (k in seq_len(n)) {
    i <- o[k]
    if (!is.na(h$plinthite_pct[i]) && h$plinthite_pct[i] >= 15) next
    if (!is.na(d[i]) && grepl("^[OH]", d[i])) next
    mottled <- has_mottles[i]
    below <- if (k < n) h$munsell_chroma_moist[o[k + 1L]] else NA_real_
    hue <- .munsell_hue_parts(h$munsell_hue_moist[i])
    item[i] <- .glei_colour_item(hue$number, hue$family,
                                 h$munsell_value_moist[i],
                                 h$munsell_chroma_moist[i], mottled, below)
    if (is.na(item[i])) {
      vc <- .munsell_notations(h$variegated_colors[i])
      for (r in seq_len(nrow(vc))) {
        if (!is.na(.glei_colour_item(vc$number[r], vc$family[r], vc$value[r],
                                     vc$chroma[r]))) { item[i] <- "b"; break }
      }
    }
  }
  ok <- which(!is.na(item))
  list(layers = ok, items = item[ok], mottled = has_mottles[ok])
}


#' Horizonte calcico (SiBCS Cap 2, p 71-72; v0.7)
#'
#' 15 cm or more, enriched with secondary calcium carbonate, with 150 g/kg
#' or more of CaCO3 equivalent and at least 50 g/kg more than the horizon or
#' layer right below; the decrease is not asked over a highly calcareous
#' material (400 g/kg or more). The enrichment may be shown by volume where
#' the secondary carbonate is gravel, concretions or powder
#' (\code{secondary_carbonates_pct} of 5 \% or more).
#'
#' Since v0.9.450 (audit A18) the 15 cm are those of the horizon, of its
#' adjoining sub-horizons, and the enrichment is that of the horizon (the mean
#' of its sub-horizons, weighted by their thickness) over the layer right
#' below it (until v0.9.449, each layer alone, over the least calcareous of
#' all the layers below). A CaCO3 not determined is no carbonate (v0.9.445), the
#' layer below included; a deepest layer, with nothing sampled below it,
#' leaves the enrichment undecided.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_caco3_pct,min_delta_pct,substrate_pct,min_thickness The limits.
#' @param ... Ignored.
#' @noRd
horizonte_calcico <- function(pedon, min_caco3_pct = 15, min_delta_pct = 5,
                              substrate_pct = 40, min_thickness = 15, ...) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 71-72"
  cc <- h$caco3_pct %||% rep(NA_real_, nrow(h))
  sc <- h[["secondary_carbonates_pct"]] %||% rep(NA_real_, nrow(h))
  ord <- order(h$top_cm, na.last = NA)
  cand <- which(!is.na(cc) & cc >= min_caco3_pct & !is.na(h$top_cm) &
                  !is.na(h$bottom_cm))
  cand <- cand[order(h$top_cm[cand])]
  # the horizon: adjoining layers of 150 g/kg or more, of 15 cm or more,
  # compared as a whole (its mean, weighted by thickness) with the layer
  # right below it, which may itself hold 150 g/kg or more; every run of
  # adjoining such layers is tried
  grp <- if (length(cand)) cumsum(c(TRUE, h$top_cm[cand][-1L] >
                                      h$bottom_cm[cand][-length(cand)] + 1e-6))
         else integer(0)
  state <- logical(0); groups <- list()
  for (g in unique(grp)) {
    G <- cand[grp == g]
    for (i1 in seq_along(G)) for (i2 in i1:length(G)) {
      L <- G[i1:i2]
      w <- h$bottom_cm[L] - h$top_cm[L]
      if (sum(w) < min_thickness) next
      k <- match(L[length(L)], ord)
      st <- if (any(!is.na(sc[L]) & sc[L] >= 5)) TRUE
            else if (is.na(k) || k == length(ord)) NA
            else {
              cb <- cc[ord[k + 1L]]; if (is.na(cb)) cb <- 0
              if (cb >= substrate_pct) TRUE
              else sum(cc[L] * w) / sum(w) - cb >= min_delta_pct
            }
      state <- c(state, st); groups[[length(groups) + 1L]] <- L
    }
  }
  passed <- if (any(state %in% TRUE)) TRUE else if (anyNA(state)) NA else FALSE
  layers <- sort(unique(unlist(groups[state %in% TRUE], use.names = FALSE))) %||% integer(0)
  DiagnosticResult$new(
    name = "horizonte_calcico", passed = passed,
    layers = if (isTRUE(passed)) layers else integer(0),
    evidence = list(candidates = cand, horizons = groups, enrichment = state),
    missing = if (is.na(passed)) "caco3_pct" else character(0),
    reference = ref
  )
}


#' Horizonte petrocalcico (SiBCS Cap 2, p 72; v0.7)
#'
#' Reuso de \code{\link{petrocalcic}} (WRB v0.3.3).
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm The depth within which the horizon must begin
#'        (default NULL, any; since v0.9.458).
#' @param ... Reserved for future arguments.
#' @noRd
horizonte_petrocalcico <- function(pedon, max_depth_cm = NULL, ...) {
  res <- petrocalcic(pedon, ...)
  # v0.9.458 (audit D23): the Chernossolos Rendzicos Petrocalcicos ask it
  # "dentro de 150 cm a partir da sua superficie" (p. 158)
  if (!is.null(max_depth_cm) && isTRUE(res$passed)) {
    top <- pedon$horizons$top_cm[res$layers]
    keep <- !is.na(top) & top < max_depth_cm
    res$layers <- res$layers[keep]
    if (!any(keep)) res$passed <- FALSE
  }
  res$name <- "horizonte_petrocalcico"
  res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 72"
  res
}


#' Horizonte sulfurico (SiBCS Cap 2, p 72-73; v0.7)
#'
#' 15 cm or more of material with pH (water, 1:2.5) of 3.5 or less, with one
#' or more of: (a) jarosite; (b) sulfidic materials right below it; (c) 0.05
#' \% or more of water-soluble sulfate.
#'
#' Since v0.9.450 (audit A23) the three items of the book: jarosite
#' (\code{jarosite_present}) or sulfate (\code{sulfate_s_pct}, 0.05 \% or
#' more) in the horizon, or materiais sulfidricos in the layer right below
#' it, read from the incubation (pH above 3.5 that drops 0.5 or more to 4.0
#' or less, \code{incubation_ph}) or, where no incubation is recorded, from
#' the sulfidic sulfur (\code{sulfidic_s_pct} of 0.5 \% or more, as the
#' caracter tionico reads it). Until v0.9.449 the WRB thionic horizon, whose
#' sulfidic sulfur lies in the horizon itself. Jarosite and sulfate are read
#' where recorded and are absent otherwise.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_ph,min_thickness The limits.
#' @param ... Ignored.
#' @noRd
horizonte_sulfurico <- function(pedon, max_ph = 3.5, min_thickness = 15, ...) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 72-73"
  ph <- h$ph_h2o
  acid <- which(!is.na(ph) & ph <= max_ph & !is.na(h$top_cm) & !is.na(h$bottom_cm))
  if (!length(acid)) {
    return(DiagnosticResult$new(name = "horizonte_sulfurico", passed = FALSE,
      layers = integer(0), evidence = list(reason = "no layer of pH 3.5 or less"),
      missing = character(0), reference = ref))
  }
  jar <- h[["jarosite_present"]] %||% rep(NA, nrow(h))
  so4 <- h[["sulfate_s_pct"]] %||% rep(NA_real_, nrow(h))
  inc <- h[["incubation_ph"]] %||% rep(NA_real_, nrow(h))
  sfd <- h[["sulfidic_s_pct"]] %||% rep(NA_real_, nrow(h))
  sulfidic <- function(i) {
    if (is.na(ph[i]) || ph[i] <= max_ph) return(FALSE)
    if (!is.na(inc[i])) return(ph[i] - inc[i] >= 0.5 && inc[i] <= 4.0)
    !is.na(sfd[i]) && sfd[i] >= 0.5
  }
  acid <- acid[order(h$top_cm[acid])]
  grp <- cumsum(c(TRUE, h$top_cm[acid][-1L] > h$bottom_cm[acid][-length(acid)] + 1e-6))
  ord <- order(h$top_cm, na.last = NA)
  layers <- integer(0)
  for (g in unique(grp)) {
    L <- acid[grp == g]
    if (sum(h$bottom_cm[L] - h$top_cm[L]) < min_thickness) next
    item_ac <- any(jar[L] %in% TRUE) || any(!is.na(so4[L]) & so4[L] >= 0.05)
    k <- match(L[length(L)], ord)
    below <- if (!is.na(k) && k < length(ord)) ord[k + 1L] else NA_integer_
    item_b <- !is.na(below) && sulfidic(below)
    if (item_ac || item_b) layers <- c(layers, L)
  }
  DiagnosticResult$new(
    name = "horizonte_sulfurico", passed = length(layers) > 0L,
    layers = layers, evidence = list(acid_layers = acid),
    missing = character(0), reference = ref
  )
}


#' Horizonte vertico (SiBCS Cap 2, p 73; v0.7)
#'
#' Reuso de \code{\link{vertic_horizon}} (WRB Ch 3.1, v0.3.3) com
#' criterios essencialmente identicos: clay \\>= 30\%, slickensides,
#' fendas \\>= 1 cm, espessura \\>= 20 cm. v0.7 SiBCS additional gate:
#' COLE \\>= 0.06 (proxy via shrink-swell).
#'
#' Since v0.9.245 the horizon also passes by the features of the book that
#' \code{vertic_horizon()} does not read
#' (\code{.horizonte_vertico_sibcs()}): wedge-shaped or parallelepipedic
#' structural units in place of the slickensides ("e/ou"), and 20 cm made
#' of adjoining layers.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ... Reserved for future arguments.
#' @noRd
horizonte_vertico <- function(pedon, ...) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "horizonte_vertico", list(...),
        .horizonte_vertico_uncached(pedon = pedon, ...))
}

# The computation of horizonte_vertico().
.horizonte_vertico_uncached <- function(pedon, ...) {
  # v0.9.137: SiBCS Cap 2 p.73 requires cracks ">= 1 cm" wide (vs the WRB/USDA
  # 0.5 cm). Pass min_crack_width_cm = 1.0 so the SiBCS vertico is stricter on
  # the field-crack path; the COLE and 'v'-designation paths are unaffected, so
  # a Vertissolo recorded via COLE or a v-modifier designation still passes.
  # v0.9.234: in the Brazilian notation the suffix "v" marks vertic features
  # (Bv, Cv, Biv) and the morphological mode reads it. vertic_horizon() keeps
  # that reading behind an option of its own because it serves WRB and USDA
  # too, where "v" is plinthite (KST, FAO); it is turned on here, for SiBCS.
  if (.morph_inference_enabled()) {
    old <- options(soilKey.vertic_designation_inference = TRUE)
    on.exit(options(old), add = TRUE)
  }
  # v0.9.311: the reading it was built on (reading = "usda": slickensides and
  # cracks of one layer, or the COLE path of v0.7); vertic_horizon() itself
  # now follows WRB 2022 Ch 3.1.40.
  res <- vertic_horizon(pedon, min_thickness = 20, min_crack_width_cm = 1.0,
                        reading = "usda", ...)
  # v0.9.245: the features of the book. That reading asks for slickensides
  # and 20 cm of one layer; the book
  # (p. 73) gives "superficies de friccao (slickensides) em quantidade no
  # minimo comum, e/ou unidades estruturais cuneiformes e/ou
  # paralelepipedicas", and its 20 cm are those of the horizon.
  own <- .horizonte_vertico_sibcs(pedon)
  if (isTRUE(own$passed)) {
    res$layers <- if (isTRUE(res$passed))
      sort(unique(c(res$layers, own$layers))) else own$layers
    res$passed <- TRUE
  } else if (!isTRUE(res$passed)) {
    # v0.9.444 (reading R10 (a), Hugo, 2026-11-27): the reading of the
    # other systems left the horizon undecided wherever the crack width or
    # the COLE was not recorded (4,649 complete BDsolos profiles), with
    # nothing to show for it in the profile. In this system the horizon is
    # its features, slickensides common or more and/or wedge-shaped or
    # parallelepipedic units (p. 73), field observations absent when not
    # recorded; the cracks are not asked where those features are recorded
    # (no BDsolos layer has a crack width, a recorded width under 1 cm still
    # keeps a layer out), and the COLE stands in for the cracks of irrigated
    # or poorly drained soils "sem fendas aparentes", so its absence decides
    # nothing. The horizon is undecided only where a layer with the features
    # has no clay content recorded.
    res$passed <- own$passed
    res$layers <- integer(0)
    res$missing <- if (is.na(own$passed)) (own$missing %||% "clay_pct") else character(0)
  }
  ev <- res$evidence
  ev$sibcs <- own
  res$evidence <- ev
  res$name <- "horizonte_vertico"
  res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 73"
  res
}


#' The vertic horizon by the features of SiBCS 2018 (Cap 2, p. 73): layers
#' with 300 g/kg of clay or more that have slickensides in amount of common
#' or more, and/or wedge-shaped or parallelepipedic structural units, with
#' cracks of 1 cm where their width is recorded, and 20 cm of adjoining
#' layers. Returns a list (\code{passed}, \code{layers}, and the layers with
#' each feature).
#' @noRd
.horizonte_vertico_sibcs <- function(pedon, min_clay = 30, min_thickness = 20,
                                      min_crack_width_cm = 1) {
  h <- pedon$horizons
  clay  <- !is.na(h$clay_pct) & h$clay_pct >= min_clay
  slick <- .amount_at_least(h$slickensides, c("common", "many", "continuous"))
  st    <- .field_term(h$structure_type)
  wedge <- !is.na(st) & grepl("cuneiform|paralelepip|parallelepiped|wedge", st)
  # v0.9.495 (Hugo, 2026-12-08): the cracks of at least 1 cm are those of "algum
  # periodo mais seco do ano" (p. 73); a width recorded under 1 cm may have
  # been measured outside it, so it no longer keeps the layer out: the COLE
  # decides it (>= 0.06, the text's measure where cracks are not apparent),
  # and with no COLE the layer is undecided.
  cw <- h$cracks_width_cm %||% rep(NA_real_, nrow(h))
  cole <- suppressWarnings(as.numeric(h$cole_value %||% rep(NA_real_, nrow(h))))
  narrow <- !is.na(cw) & cw < min_crack_width_cm
  cracks_ok <- !narrow | (!is.na(cole) & cole >= 0.06)
  narrow_open <- narrow & is.na(cole)
  cand <- which(clay & (slick | wedge) & cracks_ok)
  thk <- test_minimum_thickness(h, min_cm = min_thickness,
                                candidate_layers = cand, adjoining = TRUE)
  passed <- isTRUE(thk$passed)
  # v0.9.444: undecided when the 20 cm would be reached with the layers that
  # have the features but no clay content recorded
  if (!passed) {
    maybe <- which(((is.na(h$clay_pct) | clay) & (slick | wedge) & (cracks_ok | narrow_open)) &
                     !(seq_len(nrow(h)) %in% cand))
    if (length(maybe)) {
      thk2 <- test_minimum_thickness(h, min_cm = min_thickness,
                                     candidate_layers = sort(c(cand, maybe)),
                                     adjoining = TRUE)
      if (isTRUE(thk2$passed)) passed <- NA
    }
  }
  list(passed = passed, layers = if (isTRUE(passed)) thk$layers %||% integer(0) else integer(0),
       slickensides = which(slick), structure = which(wedge), thickness = thk,
       narrow_cracks = which(narrow_open),
       missing = if (is.na(passed)) c(if (any(narrow_open)) "cole_value",
                                      if (anyNA(h$clay_pct)) "clay_pct") else character(0))
}


#' Fragipa (SiBCS Cap 2, p 73-74; v0.7)
#'
#' Reuso de \code{\link{fragic}} (WRB v0.3.3): horizonte
#' subsuperficial endurecido quando seco, baixa MO, BD elevada,
#' quebradicidade.
#'
#' Since v0.9.450 (audit A16, reading R14 a) a horizon the survey designates
#' with "x" (Bx, Btx, Cx) is a fragipa, of 15 cm or more of adjoining layers,
#' unless its dry consistence is recorded and is not hard, very hard or
#' extremely hard (p. 73). The book gives no bulk-density limit; the WRB
#' fragic horizon (1.65 g/cm3) still counts where it holds. The fragipa is a
#' field observation: where neither shows it, it is absent.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ... Passed to \code{fragic()}.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
fragipa <- function(pedon, ...) {
  res <- fragic(pedon, ...)
  if (!isTRUE(res$passed)) {
    h <- pedon$horizons
    dm <- .desg_master(h$designation, site = pedon$site)
    rr <- .field_term(h$rupture_resistance %||% rep(NA_character_, nrow(h)))
    hard <- is.na(rr) | grepl("^(hard|very hard|extremely hard|dur|muito dur|extremamente dur)", rr)
    x <- which(!is.na(dm) & grepl("^[A-Z]+[a-wyz0-9]*x", dm) & hard)
    thk <- test_minimum_thickness(h, min_cm = 15, candidate_layers = x,
                                  adjoining = TRUE)
    ev <- res$evidence
    ev$designation_x <- list(layers = x, thickness = thk)
    res$evidence <- ev
    res$passed <- isTRUE(thk$passed)
    res$layers <- if (isTRUE(thk$passed)) thk$layers else integer(0)
    res$missing <- character(0)
  }
  res$name <- "fragipa"
  res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 73-74"
  res
}


#' Duripa (SiBCS Cap 2, p 74; v0.7)
#'
#' A subsurface horizon cemented by silica, continuous or in 50 \% or more of
#' the volume of another horizon, very firm or extremely firm and brittle
#' when moist (p. 74).
#'
#' Since v0.9.450 (audit A24) the horizon of the book: a layer with a duripan
#' of 50 \% or more of its volume (\code{duripan_pct}), or one the survey
#' designates as cemented by silica ("qm": Bqm, Cqm), or one strongly
#' cemented or indurated (\code{cementation_class}) whose designation names
#' silica ("q"). Until v0.9.449 the WRB duric horizon (10 \% of durinodes),
#' which is not a pan. The cementation is a field observation, absent where
#' not recorded.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ... Ignored.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
duripa <- function(pedon, ...) {
  h <- pedon$horizons
  dm <- .desg_master(h$designation %||% rep(NA_character_, nrow(h)), site = pedon$site)
  dp <- h$duripan_pct %||% rep(NA_real_, nrow(h))
  cem <- .field_term(h$cementation_class %||% rep(NA_character_, nrow(h)))
  strong <- !is.na(cem) & grepl("strong|indurat|fort|extrem", cem)
  q <- !is.na(dm) & grepl("^[A-Z]+[a-z0-9]*q", dm)
  qm <- !is.na(dm) & grepl("^[A-Z]+[a-z0-9]*q[a-z0-9]*m|^[A-Z]+[a-z0-9]*m[a-z0-9]*q", dm)
  L <- which((!is.na(dp) & dp >= 50) | qm | (strong & q))
  DiagnosticResult$new(
    name = "duripa", passed = length(L) > 0L, layers = L,
    evidence = list(duripan_pct = dp[L], designation = h$designation[L]),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p. 74"
  )
}
