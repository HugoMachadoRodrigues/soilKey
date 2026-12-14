# =============================================================================
# v0.9.509 -- the key of the Romanian soil taxonomy (SRTS 2012): the 12
# classes of Table 6.1 (pp. 78-79) and the 29 types of Tables 6.2.1-6.2.12
# (pp. 80-88), in inst/rules/ro_srts2012/key.yaml and types/types.yaml, read
# by classify_hierarchical() with the gates below; the subtypes (sets of
# qualifiers) in R/srts-subtypes.R.
#
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 1, pp. 1-3, 11-13): the text
# is the pre-editorial PDF of 2012; pages are its printed pages (PDF page
# minus 1) and are to be checked against the Sitech book.
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 2, pp. 47-51, 77, 199-200):
# the class and the type are keyed; the subtype is the set of qualifiers of
# the type's list that apply; species, family and variant are left out; the
# quantitative varieties (indicators 14-19) are not given now.
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 3, pp. 17, 199): a class or
# type left undecided does not stop the key: it goes on, the name is
# provisional (grade C) and the alternatives are listed.
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 4, pp. 54-68, 78-79): the
# order of the key, with the numeric conditions of Tables 5.1 and 5.2 added
# where the key omits them (readings.yaml lists each).
# =============================================================================

.srts_gate <- function(name, passed, x, missing = character(0), where = "", layers = integer(0)) {
  .srts_result(name, passed, x = x, missing = missing, where = where, layers = layers)
}

# Accelerated erosion or stripping recorded (item 22): erosion_degree very
# strong or excessive (Eg4, Eg5, or the words), or anthropic_truncation.
.srts_eroded <- function(x) {
  e <- .srts_site_chr(x, "erosion_degree")
  tr <- .srts_site_chr(x, "anthropic_truncation")
  er <- !is.na(e) && grepl("eg4|eg5|very strong|excess|extreme|foarte puternic|excesiv", e)
  tt <- !is.na(tr) && tr %in% c("true", "yes", "y", "t", "1")
  list(any = er || tt, erosion = er, stripping = tt)
}

# The anthropic paths of the Antrisoluri (p. 78, Table 6.2.2, item 22): an
# anthropedogenic horizon (hortic or anthraquic) 50 cm thick; horizons
# mixed by deep loosening over 50 cm (aric); A and E removed by erosion or
# stripping, with B, C, or an AC or AB under 20 cm at the surface. Each
# needs a record: the designation, or the site and laboratory columns named
# below (v0.9.509, ro_srts2012 item 22 and reading R2).
.srts_ant_paths <- function(x) .srts_cache(x, "ant", {
  a <- .srts_a_rows(x)
  th_a <- if (length(a)) sum(pmax(0, x$bot[a] - x$top[a])) else 0
  # hortic (p. 34, item 21): Olsen P above 1500 ppm P2O5 (655 mg/kg P) in the
  # upper 25 cm, dark, V above 53 %; the SRTS ho
  po <- .srts_num(x$h$p_olsen_mg_kg, x$n)
  up <- a[x$d[a] < 25]
  ho_data <- if (length(up) && any(!is.na(po[up]))) {
    p_ok <- any(po[up] >= 655, na.rm = TRUE)
    col <- .srts_all(.srts_and(.srts_lt(.srts_val(x)[up], 3.5), .srts_lt(.srts_chroma(x)[up], 3.5)))
    v_ok <- .srts_all(.srts_gt(.srts_v(x)[up], 53))
    .srts_all(c(p_ok, col, v_ok))
  } else NA
  ho_des <- x$srts && length(a) && any(vapply(a, function(i) "ho" %in% x$pp[[i]]$tok, NA))
  hortic <- if (th_a < 50) FALSE else if (!is.na(ho_data)) ho_data else ho_des
  # anthraquic (p. 38): rice or intensive irrigation recorded, or the aq
  pf <- .srts_site_num(x, "paddy_years_frac")
  aq_des <- x$srts && any(.srts_has_v(x, "aq", TRUE))
  anthraquic <- (!is.na(pf) && pf > 0) || aq_des
  # aric: (A+B)d, or mechanical mixing deeper than 50 cm
  mix <- .srts_site_num(x, "mechanical_mixing_depth_cm")
  aric <- (!is.na(mix) && mix > 50) || any(vapply(x$pp, function(p) p$aric, NA))
  # erodic or decopertic: recorded, with B, C, Cca or a thin AC or AB at the
  # surface
  er <- .srts_eroded(x)
  first <- x$ord[x$mineral[x$ord]][1L]
  at_surface <- if (is.na(first) || is.na(x$masters[first])) NA
    else if (substr(x$masters[first], 1L, 1L) %in% c("B", "C")) TRUE
    else if (x$masters[first] %in% c("AC", "AB")) (x$bot[first] - x$top[first]) < 20 else FALSE
  eroded <- if (er$any) at_surface else FALSE
  list(hortic = hortic, anthraquic = anthraquic, aric = aric, eroded = eroded,
       erosion = er$erosion && isTRUE(eroded), stripping = er$stripping && isTRUE(eroded))
})

# Anthropogenic material 50 cm thick from the surface (30 cm when skeletal),
# for the Tehnosol (Table 6.2.2).
.srts_tehnic <- function(x) {
  am <- .srts_anthro_rows(x)
  qq <- .srts_qq_rows(x)
  r50 <- .srts_runs(x, am, min_th = 50, top_max = 0.5, open = FALSE)
  r30 <- .srts_runs(x, .srts_and(am, qq), min_th = 30, top_max = 0.5, open = FALSE)
  v <- .srts_or(r50$passed, r30$passed)
  if (is.na(v) && !x$ends_on_rock && !is.na(x$deepest) && x$deepest < 50 && any(am %in% TRUE)) v <- NA
  v
}

# Specific diagnostic horizons for the Protisoluri (p. 78): an E, a Bt or
# Btna, a Bv, a spodic or Bcp, a Cca, a Bzy, an andic horizon; Gr or W
# within 50 cm; sa or na within 50 cm. TRUE when one is present.
.srts_specific <- function(x) .srts_cache(x, "specific", {
  e <- if (length(.srts_e_rows(x))) TRUE else FALSE
  bt <- .srts_argic(x)$passed
  bv <- .srts_cambic(x)$passed
  sp <- .srts_or(.srts_spodic(x)$passed, .srts_bcp(x)$passed)
  cca <- .srts_cca(x)$passed
  # v0.9.512 (Hugo, 2026-12-11, item 15 (b), reading R15): under an Ao (an
  # A that is neither Am nor Au) the Cca does not close the Protisoluri: an
  # Ao over an AC over a Cca is a Regosol (pp. 59, 85, which allow other
  # horizons too weakly expressed; its carbonates give the calcaric subtype
  # when they reach the A, p. 69). Under an Am or Au the Cca stays specific
  # (an Am over an AC and a Cca is a Cernisol, reading R14); an A of unknown
  # kind leaves it undecided.
  if (isTRUE(cca)) {
    ak <- .srts_a_kind(x)
    if (identical(ak, "o")) cca <- FALSE else if (is.na(ak)) cca <- NA
  }
  bzy <- .srts_runs(x, .srts_bzy_rows(x), min_th = 25, open = FALSE)$passed
  an <- .srts_runs(x, .srts_andic_rows(x), min_th = 30, top_max = 25, open = FALSE)$passed
  g <- .srts_redox_within(x, "Gr", 50)$passed
  w <- .srts_redox_within(x, "W", 50)$passed
  ss <- .srts_or(.srts_salsodic_within(x, "sa", 50), .srts_salsodic_within(x, "na", 50))
  # the special horizons of a submerged soil (A limnic, T: p. 34)
  lm <- .srts_submerged(x)
  # v0.9.509 (ro_srts2012 reading R12): an Am or Au over an AC or AR with
  # their dark colours is the sequence of the Cernisoluri or Umbrisoluri,
  # not an A directly on unconsolidated material
  dk <- .srts_or(.srts_dark_sequence(x, "m"), .srts_dark_sequence(x, "u"))
  .srts_any(c(e, bt, bv, sp, cca, bzy, an, g, w, ss, lm, dk))
})

# The abrupt textural change between E and Bt (p. 40): the clay doubles
# (E under 20 % clay) or rises 20 points (E 20 % or more) within 7.5 cm;
# 7.5-15 cm is semi-abrupt (the planic qualifier). The distance is read
# from the boundary of the E (abrupt or clear: within 7.5 cm; gradual:
# 7.5-15 cm; diffuse: more), or the SRTS pl.
.srts_abrupt <- function(x) .srts_cache(x, "abrupt", {
  e <- .srts_e_rows(x)
  if (!length(e)) return(list(abrupt = if (isTRUE(.srts_e_present(x))) NA else FALSE, semi = FALSE))
  i <- e[which.max(x$top[e])]
  j <- .srts_below(x, i)
  if (is.na(j)) return(list(abrupt = NA, semi = NA))
  des <- x$srts && ("pl" %in% x$pp[[j]]$all_tok || "pl" %in% x$pp[[i]]$all_tok)
  ce <- x$clay[i]; cb <- x$clay[j]
  jump <- if (is.na(ce) || is.na(cb)) NA else if (ce < 20) cb >= 2 * ce else cb >= ce + 20
  bd <- .srts_chr(x$h$boundary_distinctness, x$n)[i]
  near <- if (is.na(bd)) NA else if (grepl("abrupt|sharp|clear", bd)) "a" else if (grepl("gradual", bd)) "s" else "n"
  ab <- if (isFALSE(jump)) FALSE else if (is.na(near)) NA else .srts_and(jump, near == "a")
  se <- if (isFALSE(jump)) FALSE else if (is.na(near)) NA else .srts_and(jump, near == "s")
  if (is.na(ab) && des) ab <- TRUE
  list(abrupt = ab, semi = se)
})


# ---- class gates (Table 6.1, pp. 78-79) ----------------------------------------

#' @noRd
histisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  s <- .srts_sum_th(x, x$peat, 0, 100, ref = "surface")
  first <- x$ord[!(x$peat[x$ord] %in% FALSE)][1L]
  start <- if (is.na(first)) FALSE else (x$top[first] - x$surface) <= 50
  v <- if (!start) FALSE else if (s[["sure"]] > 50 && isTRUE(x$peat[first])) TRUE else if (s[["possible"]] > 50) NA else FALSE
  .srts_gate("T over 50 cm within 100 cm, from 50 cm (HIS)", v, x, c("oc_pct", "water_saturation_days"), "p. 78")
}

#' @noRd
antrisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  ap <- .srts_ant_paths(x)
  te <- .srts_and(.srts_tehnic(x), .srts_not(.srts_specific(x)))
  v <- .srts_any(c(ap$hortic, ap$anthraquic, ap$aric, ap$eroded, te))
  .srts_gate("anthropedogenic horizon, aric, eroded or anthropogenic material (ANT)", v, x,
             c("p_olsen_mg_kg", "artefacts_pct", "site$erosion_degree", "site$mechanical_mixing_depth_cm"), "p. 78")
}

#' @noRd
vertisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  r <- .srts_runs(x, .srts_z_rows(x), min_th = 0.1, top_max = 25)
  v <- r$passed
  if (!(v %in% FALSE) && length(r$layers)) {
    deep <- r$bottom >= 100
    if (!deep) v <- if (r$layers[length(r$layers)] == x$last && !x$ends_on_rock) NA else FALSE
  }
  .srts_gate("z from 25 cm continuing below 100 cm (VER)", v, x,
             c("clay_pct", "cracks_width_cm", "slickensides"), "p. 78", layers = r$layers)
}

#' @noRd
protisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  sp <- .srts_specific(x)
  # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 9, pp. 40, 59, 85, 122): hard
  # rock, skeletal material (over 51 %) or calcareous skeletal material from
  # 25 cm (p. 122: 0-20 became 0-25 cm, 75 % became 51 %)
  p1 <- .srts_rock_depth(x) <= 25
  p2 <- .srts_runs(x, .srts_qq_rows(x), min_th = 0.1, top_max = 25)$passed
  p3 <- .srts_runs(x, .srts_mk_rows(x), min_th = 0.1, top_max = 25)$passed
  # an A (or none) directly over unconsolidated material or rock
  ms <- x$masters[x$ord[x$mineral[x$ord] | x$rock[x$ord]]]
  p4 <- if (!length(ms) || all(is.na(ms))) NA else {
    k <- ms[!is.na(ms)]
    first_c <- which(substr(k, 1L, 1L) %in% c("C", "R") | k == "AR")[1L]
    # v0.9.509 (ro_srts2012 reading R11): an AC is the passage from the A to
    # the C, not a horizon between them
    if (is.na(first_c)) FALSE else all(k[seq_len(first_c - 1L)] %in% c("A", "AC"))
  }
  v <- .srts_and(.srts_not(sp), .srts_any(c(p1, p2, p3, p4)))
  if (isTRUE(v) && isTRUE(.srts_cca(x)$passed))
    .srts_flag(x, "Cca under an Ao not counted as a specific horizon: Protisoluri (reading R15)")
  .srts_gate("no specific diagnostic horizon; rock, skeleton or A over C (PRO)", v, x,
             c("designation", "clay_pct", "coarse_fragments_pct"), "p. 78")
}

#' @noRd
salsodisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  v <- .srts_any(c(.srts_salsodic_within(x, "sa", 50), .srts_salsodic_within(x, "na", 50), .srts_btna(x)$passed))
  .srts_gate("sa or na within 50 cm, or a Btna (SAL)", v, x, c("ec_dS_m", "soluble_salts_pct", "esp_pct"), "p. 78")
}

#' @noRd
spodisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  v <- .srts_or(.srts_spodic(x)$passed, .srts_bcp(x)$passed)
  .srts_gate("spodic (Bhs, Bs) or cryptospodic (Bcp) B (SPO)", v, x, c("al_ox_pct", "fe_ox_pct", "munsell_hue_moist"), "p. 78")
}

#' @noRd
andisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  ok <- .srts_andic_rows(x)
  ok[!is.na(x$master) & x$master %in% c("E")] <- FALSE
  r <- .srts_runs(x, ok, min_th = 30, top_max = 25, open = FALSE)
  .srts_gate("andic on 30 cm from 25 cm (AND)", r$passed, x,
             c("al_ox_pct", "fe_ox_pct", "bulk_density_g_cm3", "phosphate_retention_pct"), "p. 79", layers = r$layers)
}

# Submerged (Limnosol, p. 83): subaqueous recorded, or water standing
# constantly on the surface.
.srts_submerged <- function(x) {
  s <- .srts_site_chr(x, "subaqueous")
  sw <- .srts_site_chr(x, "surface_water")
  if (!is.na(s)) return(s %in% c("true", "yes", "y", "t", "1"))
  if (!is.na(sw)) return(sw == "constant")
  FALSE
}

#' @noRd
hidrisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  g <- .srts_redox_within(x, "Gr", 50)$passed
  # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 4 (i), pp. 57, 66): the W
  # begins within 50 cm and continues for 50 cm; a thinner W falls to the
  # next class
  w <- .srts_redox_within(x, "W", 50, min_th = 50)$passed
  w <- .srts_and(w, .srts_not(.srts_abrupt(x)$abrupt))
  # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 12, pp. 35-37): strong
  # reduction colours within 50 cm whose water source is unknown decide the
  # class; the type stays undecided between Gleiosol and Stagnosol
  st <- .srts_redox_within(x, "strong", 50, min_th = 50)$passed
  gw <- .srts_or(g, w)
  if (is.na(gw) && isTRUE(st) && isFALSE(.srts_abrupt(x)$abrupt)) gw <- TRUE
  lm <- .srts_submerged(x)
  v <- .srts_or(gw, lm)
  .srts_gate("Gr or W within 50 cm, or submerged (HID)", v, x,
             c("reduction_colours_pct", "site$groundwater_depth_cm", "redox_segregations_location"), "p. 79")
}

#' @noRd
cernisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  p1 <- .srts_dark_sequence(x, "m")
  # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 10, pp. 34, 54, 79, 82): the
  # Amf path needs the structure (or the Amf of the SRTS notation) and a Cca
  # starting within 90 cm; it takes any colour of the AC or Bv
  amf <- .srts_amf(x)
  ac_bv <- .srts_or(.srts_cambic(x)$passed, any(x$masters %in% c("AC")))
  p2 <- .srts_all(c(amf, ac_bv, .srts_cca(x, top_max = 90)$passed))
  # v0.9.512 (Hugo, 2026-12-11, item 15 (a), reading R14): an Am over an AC
  # of any colour passes when a Cca starts within 125 cm (200 cm under a
  # coarse Am), the carbonate window of the Kastanoziom and Cernoziom (p.
  # 82), as the Amf path of p. 79 takes an AC or Bv of any colour over a
  # Cca. Without it such steppe soils got no class: the AC failed the colour
  # test, the Luvisoluri and Cambisoluri need a Bt or Bv, and the Cca
  # closed the Protisoluri (reading R12). Flagged, no grade cap.
  p3 <- FALSE
  am <- .srts_dark_a(x, "m")
  if (!(am$passed %in% FALSE) && length(am$rows)) {
    nxt <- .srts_below(x, am$rows[length(am$rows)])
    ac <- if (is.na(nxt)) FALSE else if (is.na(x$masters[nxt])) NA else x$masters[nxt] == "AC"
    lim <- if (isTRUE(.srts_a_coarse(x))) 200 else 125
    p3 <- .srts_all(c(am$passed, ac, .srts_cca(x, top_max = lim)$passed))
    if (isTRUE(p3) && !isTRUE(p1) && !isTRUE(p2))
      .srts_flag(x, "Am over an AC of any colour with a Cca within 125 cm (200 cm coarse): Cernisoluri (reading R14)")
  }
  v <- .srts_or(p1, .srts_or(p2, p3))
  .srts_gate("Am over AC, AR, Bv or Bt with mollic colours; or Amf and Cca from 90 cm; or Am over AC and Cca from 125 cm (CER)", v, x,
             c("munsell_value_moist", "munsell_chroma_moist", "oc_pct", "bs_pct", "coatings_value_moist"), "p. 79")
}

#' @noRd
umbrisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  v <- .srts_dark_sequence(x, "u")
  a <- .srts_a_rows(x)
  if (!(v %in% FALSE) && length(a)) {
    nxt <- .srts_below(x, a[length(a)])
    if (!is.na(nxt) && !x$rock[nxt] && isTRUE(.srts_argic_rows(x)[nxt])) v <- FALSE
  }
  .srts_gate("Au over AC, AR or Bv with umbric colours (UMB)", v, x,
             c("munsell_value_moist", "munsell_chroma_moist", "oc_pct", "bs_pct"), "p. 79")
}

# The colour of the top of a Bt or Bv for the Luvisoluri and Cambisoluri
# (item 7): value or chroma 3.5 or more, the complement of the Cernisoluri;
# tested only under an Am or Au.
.srts_light_b <- function(x, rows) {
  if (!length(rows)) return(FALSE)
  k <- .srts_a_kind(x)
  if (identical(k, "o")) return(TRUE)
  top_row <- rows[which.min(x$top[rows])]
  light <- .srts_not(.srts_intermediate_dark(x, top_row))
  if (is.na(k)) return(if (isTRUE(light)) TRUE else NA)
  light
}

#' @noRd
luvisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  bt <- .srts_argic(x)
  v <- .srts_and(bt$passed, .srts_light_b(x, bt$layers))
  .srts_gate("Bt with value or chroma 3.5 or more (LUV)", v, x, c("clay_pct", "clay_films_amount", "munsell_chroma_moist"), "p. 79",
             layers = bt$layers)
}

#' @noRd
cambisoluri_srts <- function(pedon) {
  x <- .srts_x(pedon)
  bv <- .srts_cambic(x)
  v <- .srts_and(bv$passed, .srts_light_b(x, bv$layers))
  .srts_gate("Bv with value or chroma 3.5 or more (CAM)", v, x, c("structure_type", "munsell_chroma_moist", "designation"), "p. 79",
             layers = bv$layers)
}


# ---- type gates (Tables 6.2.1-6.2.12, pp. 80-88) ----------------------------

#' @noRd
antrosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  ap <- .srts_ant_paths(x)
  .srts_gate("hortic, anthraquic, aric or eroded (AT)", .srts_any(c(ap$hortic, ap$anthraquic, ap$aric, ap$eroded)), x,
             c("p_olsen_mg_kg", "site$erosion_degree"), "p. 80")
}

#' @noRd
eutricambosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  bv <- .srts_cambic(x)
  rows <- bv$layers
  v <- if (!length(rows)) NA else {
    t0 <- min(x$top[rows]); t1 <- max(x$bot[rows])
    up <- rows[x$top[rows] < t0 + (t1 - t0) / 2]
    k <- .srts_eudi(x)[up]
    if (any(k %in% "di")) FALSE else if (any(is.na(k))) NA else TRUE
  }
  .srts_gate("eutric (or calcareous) Bv (EC)", v, x, c("bs_pct", "sum_bases_cmol", "cec_ph82_cmol", "al_kcl_cmol"), "p. 81")
}

# The Am chroma (moist): the highest of the A rows.
.srts_a_chroma <- function(x) {
  a <- .srts_dark_a(x, "m")$rows
  c <- .srts_chroma(x)[a]
  if (!length(c) || all(is.na(c))) NA_real_ else max(c, na.rm = TRUE)
}
.srts_a_coarse <- function(x) {
  a <- .srts_a_rows(x)
  .srts_all(.srts_coarse(x)[a])
}

# Cca or secondary carbonate concentrations within 125 cm (200 cm coarse).
.srts_carb_accum <- function(x) {
  lim <- if (isTRUE(.srts_a_coarse(x))) 200 else 125
  .srts_or(.srts_cca(x, top_max = lim)$passed,
           .srts_runs(x, .srts_secondary_rows(x), min_th = 0.1, top_max = lim)$passed)
}

#' @noRd
rendzina_srts <- function(pedon) {
  x <- .srts_x(pedon)
  # calcareous rock or material appearing within 75 cm (the key's 25-75 cm:
  # shallower ones are Protisoluri), without secondary CaCO3
  r <- x$ord[x$rock[x$ord]]
  rock_ok <- if (length(r) && x$d[r[1L]] <= 75) .srts_calc_rock(x, r[1L]) else FALSE
  ca <- .srts_num(x$h$caco3_pct, x$n)
  mat <- ifelse(is.na(ca), NA, ca >= 40) & !is.na(x$master) & x$master %in% c("C") | .srts_mk_rows(x) %in% TRUE
  mat_ok <- .srts_runs(x, mat, min_th = 0.1, top_max = 75, open = FALSE)$passed
  sec <- .srts_any(c(.srts_cca(x)$passed, .srts_runs(x, .srts_secondary_rows(x), min_th = 0.1)$passed))
  v <- .srts_and(.srts_or(rock_ok, mat_ok), .srts_not(sec))
  .srts_gate("calcareous rock or material within 75 cm, no secondary CaCO3 (RZ)", v, x,
             c("rock_origin", "caco3_pct", "secondary_carbonates_pct"), "p. 82")
}

#' @noRd
kastanoziom_srts <- function(pedon) {
  x <- .srts_x(pedon)
  ch <- .srts_a_chroma(x)
  v <- .srts_and(if (is.na(ch)) NA else ch > 2, .srts_carb_accum(x))
  .srts_gate("Am chroma above 2, Cca or secondary carbonates within 125 cm (KZ)", v, x,
             c("munsell_chroma_moist", "caco3_pct", "secondary_carbonates_pct"), "p. 82")
}

#' @noRd
cernoziom_srts <- function(pedon) {
  x <- .srts_x(pedon)
  ch <- .srts_a_chroma(x)
  lim <- if (isTRUE(.srts_a_coarse(x))) 3 else 2.0001
  p1 <- .srts_and(if (is.na(ch)) NA else ch < lim, .srts_carb_accum(x))
  p2 <- .srts_and(.srts_amf(x), .srts_cca(x, top_max = 90)$passed)
  .srts_gate("Am chroma 2 or less and Cca or secondary carbonates; or Amf and Cca from 90 cm (CZ)", .srts_or(p1, p2), x,
             c("munsell_chroma_moist", "caco3_pct", "secondary_carbonates_pct"), "p. 82")
}

#' @noRd
limnosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("submerged (LM)", .srts_submerged(x), x, c("site$subaqueous"), "p. 83")
}

#' @noRd
gleiosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  r <- .srts_redox_within(x, "Gr", 50)
  .srts_gate("Gr within 50 cm (GS)", r$passed, x,
             c("reduction_colours_pct", "site$groundwater_depth_cm", "redox_segregations_location"), "p. 83", layers = r$layers)
}

#' @noRd
stagnosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  r <- .srts_redox_within(x, "W", 50, min_th = 50)
  v <- .srts_and(r$passed, .srts_not(.srts_abrupt(x)$abrupt))
  .srts_gate("W within 50 cm, 50 cm thick, no abrupt textural change (SG)", v, x,
             c("reduction_colours_pct", "site$groundwater_kind", "redox_segregations_location"), "p. 83", layers = r$layers)
}

# Alosol (item 16, p. 84): clay CEC above 24 me/100 g clay (CEC / clay x
# 100, no OM correction) and V below 53 % in the upper half of the Bt within
# 100 cm.
.srts_alic_rows <- function(x) {
  cec <- .srts_num(x$h$cec_cmol, x$n)
  cc <- ifelse(is.na(cec) | is.na(x$clay) | x$clay <= 0, NA, 100 * cec / x$clay)
  .srts_and(.srts_gt(cc, 24), .srts_lt(.srts_v(x), 53))
}
.srts_alosol <- function(x) {
  bt <- .srts_argic(x)
  rows <- bt$layers[x$d[bt$layers] < 100]
  if (!length(rows)) return(if (is.na(bt$passed)) NA else FALSE)
  t0 <- min(x$d[rows]); t1 <- min(100, max(x$db[rows]))
  up <- rows[x$d[rows] < t0 + (t1 - t0) / 2]
  .srts_all(.srts_alic_rows(x)[up])
}

#' @noRd
alosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("clay CEC above 24 and V below 53 % in the upper Bt (AL)", .srts_alosol(x), x,
             c("cec_cmol", "clay_pct", "bs_pct"), "p. 84")
}

#' @noRd
planosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("abrupt textural change E/Bt (PL)", .srts_abrupt(x)$abrupt, x,
             c("clay_pct", "boundary_distinctness"), "p. 84")
}

#' @noRd
preluvosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("no E (EL)", .srts_not(.srts_e_present(x)), x, c("designation"), "p. 84")
}

#' @noRd
litosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  p1 <- .srts_rock_depth(x) <= 25
  p2 <- .srts_runs(x, .srts_qq_rows(x), min_th = 0.1, top_max = 25)$passed
  p3 <- .srts_runs(x, .srts_mk_rows(x), min_th = 0.1, top_max = 25)$passed
  .srts_gate("rock, skeletal or calcareous skeletal material from 25 cm (LS)", .srts_any(c(p1, p2, p3)), x,
             c("coarse_fragments_pct", "caco3_pct"), "p. 85")
}

#' @noRd
aluviosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 29, pp. 42, 59, 85): the
  # alluvial origin or a stratification recorded; otherwise undecided
  .srts_gate("recent alluvial material (AS)", .srts_fluvic(x), x, c("layer_origin", "site$parent_material", "stratification_pattern"), "p. 85")
}

#' @noRd
psamosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  co <- .srts_all(.srts_coarse(x)[x$mineral])
  .srts_gate("coarse aeolian material (PS)", .srts_and(co, .srts_origin(x, .SRTS_AEOLIAN_RE)), x,
             c("clay_pct", "layer_origin", "site$parent_material"), "p. 85")
}

#' @noRd
solonet_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("Btna, or na within 50 cm (SN)", .srts_or(.srts_btna(x)$passed, .srts_salsodic_within(x, "na", 50)), x,
             c("esp_pct", "na_cmol", "cec_cmol"), "p. 86")
}

#' @noRd
solonceac_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("sa within 50 cm (SC)", .srts_salsodic_within(x, "sa", 50), x, c("ec_dS_m", "soluble_salts_pct"), "p. 86")
}

# A continuous Es of 1 cm or more over the spodic B (item 18, p. 87): an E
# directly above the B whose lower boundary is not broken.
.srts_es_continuous <- function(x) {
  sp <- .srts_or(.srts_spodic(x)$passed, .srts_bcp(x)$passed)
  e <- .srts_e_rows(x)
  if (!length(e)) return(if (all(is.na(x$master[x$mineral]))) NA else FALSE)
  i <- e[which.max(x$top[e])]
  th <- x$bot[i] - x$top[i]
  bt <- .srts_chr(x$h$boundary_topography, x$n)[i]
  disc <- x$srts && grepl("disc", x$pp[[i]]$designation)
  if (is.na(th) || th < 1 || disc) return(FALSE)
  if (!is.na(bt) && grepl("broken|discontinuous|interrupted", bt)) return(FALSE)
  TRUE
}

#' @noRd
prepodzol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("spodic B without a continuous Es (EP)", .srts_not(.srts_es_continuous(x)), x,
             c("designation", "boundary_topography"), "p. 87")
}

# Segregable humified OM in the Au (item 20, p. 41, 87): the SRTS os, or a
# humus form with OM not mixed with the mineral part (moder, mor and their
# kinds). v0.9.509 (Hugo's rules, 2026-12-09, ro_srts2012 item 20): the key
# of the types (Table 6.2.11, p. 87) makes the Nigrosol the other
# Umbrisoluri ("Alte UMB"), so the Humosiosol needs positive evidence; with
# none recorded the type is Nigrosol, with a note.
.srts_segregable_recorded <- function(x) {
  (x$srts && any(.srts_has_v(x, "os", TRUE)[.srts_a_rows(x)])) || !is.na(.srts_site_chr(x, "humus_form"))
}
.srts_segregable <- function(x) {
  os <- x$srts && any(.srts_has_v(x, "os", TRUE)[.srts_a_rows(x)])
  if (os) return(TRUE)
  hf <- .srts_site_chr(x, "humus_form")
  !is.na(hf) && grepl("moder|mor|tangel|amphi", hf) && !grepl("mull", hf)
}

#' @noRd
humosiosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  .srts_gate("segregable humified OM in the Au (HS)", .srts_segregable(x), x, c("site$humus_form"), "p. 87")
}

#' @noRd
vertosol_srts <- function(pedon) {
  x <- .srts_x(pedon)
  bzy <- .srts_runs(x, .srts_bzy_rows(x), min_th = 25, open = FALSE)$passed
  a <- .srts_a_rows(x)
  ch <- .srts_chroma(x)[a]
  dark <- if (!length(a)) FALSE else .srts_all(.srts_le(ch, 2))
  .srts_gate("Bzy and a dark humus horizon, chroma 2 or less (VS)", .srts_and(bzy, dark), x,
             c("slickensides", "munsell_chroma_moist"), "p. 88")
}


# ---- the classifier --------------------------------------------------------------

#' Classify a profile in the Romanian soil taxonomy (SRTS 2012)
#'
#' Keys a profile through the Romanian soil taxonomy (Sistemul Roman de
#' Taxonomie a Solurilor, SRTS 2012; Florea and Munteanu, coord.): the 12
#' classes of the key (Table 6.1, pp. 78-79) and the 29 types (Tables
#' 6.2.1-6.2.12, pp. 80-88), then the subtype, reported as the set of
#' qualifiers of the type's list that apply (Table 5.3, pp. 69-75), in the
#' printed order, with "tipic" only when no other applies. The SRTS lets the
#' user choose 1 to 3 of them (pp. 77, 199-200); soilKey gives them all and
#' leaves the choice. Species, family, variant and the quantitative
#' varieties are not given. The text read is the pre-editorial version of
#' 2012; its page numbers may differ from the printed book.
#'
#' The diagnostics are the SRTS ones (chapter 3), with organic matter taken
#' as organic carbon x 1.724, base saturation at pH 8.3 where it is
#' recorded, and depths from the mineral surface. The Romanian horizon
#' notation is read when \code{site$designation_system} declares it
#' (\code{"ro"}, \code{"srts"}, \code{"srts2012"}, \code{"romanian"}) or the
#' designations hold two symbols only it writes (Gox, Elv, Bcp, Amf, Ame,
#' Bpp, Btna, Cca, sc, ac); never from the country. Every reading of the
#' text is in \code{inst/rules/ro_srts2012/readings.yaml}; readings that take
#' something not recorded as met are reported in the warnings.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional rule set (default \code{load_rules("ro_srts2012")}).
#' @param on_missing What to do when a test lacks data: \code{"warn"},
#'   \code{"silent"} or \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}}: the class and type in
#'   \code{levels}, then one row per qualifier of the subtype; \code{name}
#'   is the Romanian name (type and qualifiers); \code{qualifiers} holds the
#'   qualifiers, the subtype code (as CZcb-gc) and the status of every
#'   qualifier of the type (TRUE, FALSE or NA).
#' @references Florea N., Munteanu I. (coord.) (2012). Sistemul Roman de
#'   Taxonomie a Solurilor (SRTS). ICPA Bucuresti; Editura Sitech, Craiova.
#' @examples
#' res <- classify_ro_srts2012(make_ro_srts2012_example("luvisoluri"), on_missing = "silent")
#' res$name
#' @export
classify_ro_srts2012 <- function(pedon, rules = NULL,
                                 on_missing = c("warn", "silent", "error"),
                                 gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  rules <- rules %||% load_rules("ro_srts2012")
  res <- classify_hierarchical("ro_srts2012", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)
  if (!inherits(pedon, "PedonRecord")) return(res)
  x <- .srts_x(pedon)
  # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 9, Table 5.4 p. 76): hard
  # rock in the top 4 cm is ground without soil, with no class
  rk <- x$ord[x$rock[x$ord]]
  if (length(rk) && (x$top[rk[1L]] - x$surface) < 4) {
    res$name <- NA_character_
    res$rsg_or_order <- NA_character_
    res$levels <- res$levels[0, , drop = FALSE]
    res$warnings <- c(res$warnings, "Hard rock within 4 cm of the surface: ground without soil, no class (Table 5.4, p. 76; item 9).")
    return(res)
  }
  res <- .srts_add_subtypes(res, pedon)
  # v0.9.509 (Hugo's rules, 2026-12-09, ro_srts2012 reading R6): a result
  # that rests on the andic proxy (Al_ox + Fe_ox / 2) is graded C at best
  if (isTRUE(res$qualifiers$andic_proxy)) {
    g <- as.character(res$evidence_grade %||% NA)
    if (!is.na(g) && g %in% c("A", "B")) res$evidence_grade <- "C"
    res$warnings <- c(res$warnings, paste("The andic qualifier rests on the proxy Al_ox + Fe_ox/2 of 1 % or more,",
                                          "not on the andic properties: evidence grade C at best (reading R6)."))
  }
  res$warnings <- c(res$warnings, sprintf("Horizon notation: %s.", x$notation$why))
  ty <- res$levels$code[res$levels$level == "types"][1L]
  if (identical(ty, "NS") && !.srts_segregable_recorded(x))
    res$warnings <- c(res$warnings, paste("Segregable organic matter not recorded (no os suffix, no humus form):",
                                          "Nigrosol, the other Umbrisoluri of the key (Table 6.2.11, p. 87; item 20)."))
  # v0.9.509 (Hugo's rules, 2026-12-09): a decision resting on a number the
  # text does not give is graded C at best
  cp <- ls(x$caps)
  if (length(cp)) {
    g <- as.character(res$evidence_grade %||% NA)
    if (!is.na(g) && g %in% c("A", "B")) res$evidence_grade <- "C"
    res$warnings <- c(res$warnings, paste("Rests on a number the text does not give (evidence grade C at best):", sort(cp)))
  }
  fl <- ls(x$flags)
  # v0.9.512 (Hugo, 2026-12-11, item 15): readings R14 and R15 take nothing
  # unrecorded as met; they are reported as readings
  rd <- grepl("\\(reading R1[45]\\)$", fl)
  if (any(rd)) res$warnings <- c(res$warnings, paste("Reading of the key (Hugo, 2026-12-11):", sort(fl[rd])))
  fl <- fl[!rd]
  if (length(fl)) res$warnings <- c(res$warnings, paste("Read as met although not recorded:", sort(fl)))
  res
}


#' Example pedons for the Romanian soil taxonomy (SRTS 2012)
#'
#' Small, plausible profiles written from the definitions of the Romanian
#' soil taxonomy (SRTS 2012), one per class of the key, with designations in
#' the Romanian notation (declared in \code{site$designation_system}) and the
#' properties the key reads, so that the classes before each one are
#' decided. They are not real profiles and hold no third-party data.
#'
#' @param class One of \code{"histisoluri"} (a Histosol), \code{"antrisoluri"}
#'   (an eroded Antrosol), \code{"vertisoluri"} (a Vertosol),
#'   \code{"protisoluri"} (an Aluviosol), \code{"salsodisoluri"} (a
#'   Solonceac), \code{"spodisoluri"} (a Podzol), \code{"andisoluri"} (an
#'   Andosol), \code{"hidrisoluri"} (a Gleiosol), \code{"cernisoluri"} (a
#'   Cernoziom), \code{"umbrisoluri"} (a Nigrosol), \code{"luvisoluri"} (a
#'   Luvosol), \code{"cambisoluri"} (an Eutricambosol).
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_ro_srts2012_example("cernisoluri")
#' p$horizons[, c("designation", "top_cm", "bottom_cm")]
#' @export
make_ro_srts2012_example <- function(class = c("histisoluri", "antrisoluri", "vertisoluri", "protisoluri",
                                               "salsodisoluri", "spodisoluri", "andisoluri", "hidrisoluri",
                                               "cernisoluri", "umbrisoluri", "luvisoluri", "cambisoluri")) {
  class <- match.arg(class)
  pm <- c(histisoluri = "organic deposits", antrisoluri = "loess-like loam", vertisoluri = "swelling clay",
          protisoluri = "alluvium", salsodisoluri = "loess-like loam", spodisoluri = "granite saprolite",
          andisoluri = "andesite tuff", hidrisoluri = "alluvium", cernisoluri = "loess",
          umbrisoluri = "crystalline schist", luvisoluri = "loess-like loam", cambisoluri = "clay loam deluvium")
  site <- list(id = paste0("srts-", class), country = "RO", designation_system = "srts2012",
               groundwater_kind = "none observed", parent_material = pm[[class]])
  # what the earlier classes read, so that they are decided: no artefacts,
  # no reduction colours, no salts, no sodium, no coarse fragments, no
  # slickensides or cracks
  base <- list(artefacts_pct = 0, reduction_colours_pct = 0, ec_dS_m = 0.4, esp_pct = 2,
               coarse_fragments_pct = 0, slickensides = "none", cracks_width_cm = 0,
               al_ox_pct = 0.1, fe_ox_pct = 0.2, phosphate_retention_pct = 10,
               carbonate_soft_pct = 0, secondary_carbonates_pct = 0, s_total_pct = 0.02)
  mk <- function(h, s = site) {
    h <- utils::modifyList(base, h)
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    if (is.null(h$munsell_value_dry)) h$munsell_value_dry <- h$munsell_value_moist + 1
    if (is.null(h$munsell_chroma_dry)) h$munsell_chroma_dry <- h$munsell_chroma_moist
    # the description reaches 200 cm (or rock), so that the deep windows of
    # the qualifiers (bati-, 100-200 cm) are decided
    if (!grepl("^R", h$designation[n]) && h$bottom_cm[n] < 200) h$bottom_cm[n] <- 200
    PedonRecord$new(site = s, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  switch(class,
    histisoluri = mk(list(
      designation = c("T1", "T2", "T3", "CGr"), top_cm = c(0, 30, 70, 120), bottom_cm = c(30, 70, 120, 150),
      oc_pct = c(40, 45, 48, 1), water_saturation_days = c(200, 365, 365, 365),
      clay_pct = c(NA, NA, NA, 30), reduction_colours_pct = c(0, 0, 0, 80), bs_pct = c(70, 70, 70, 80),
      munsell_hue_moist = c("10YR", "7.5YR", "7.5YR", "5GY"), munsell_value_moist = c(2, 2, 3, 5),
      munsell_chroma_moist = c(1, 2, 2, 1)),
      s = utils::modifyList(site, list(groundwater_kind = "observed", groundwater_depth_cm = 30))),
    antrisoluri = mk(list(
      designation = c("Bt1", "Bt2", "C"), top_cm = c(0, 30, 80), bottom_cm = c(30, 80, 150),
      oc_pct = c(0.5, 0.3, 0.1), clay_pct = c(32, 34, 25), bs_pct = c(75, 80, 95),
      sum_bases_cmol = c(15, 17, 18), cec_ph82_cmol = c(20, 21, 19), caco3_pct = c(0, 0, 8),
      cec_cmol = c(18, 19, 15),
      structure_type = c("subangular blocky", "prismatic", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(4, 4, 4)),
      s = utils::modifyList(site, list(erosion_degree = "Eg5", landform = "hill slope"))),
    vertisoluri = mk(list(
      designation = c("Az", "Bzy1", "Bzy2", "Cz"), top_cm = c(0, 30, 70, 120), bottom_cm = c(30, 70, 120, 160),
      oc_pct = c(2.2, 1.2, 0.6, 0.3), clay_pct = c(48, 55, 56, 52), bs_pct = c(85, 90, 92, 95),
      sum_bases_cmol = c(34, 36, 37, 36), cec_ph82_cmol = c(39, 39, 39, 37),
      cec_cmol = c(36, 38, 38, 36), caco3_pct = c(0, 0, 1, 6),
      cracks_width_cm = c(2, 2, 1.5, 1), slickensides = c("few", "many", "common", "few"),
      structure_type = c("granular", "wedge-shaped", "wedge-shaped", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 3, 4), munsell_chroma_moist = c(1, 2, 2, 2))),
    protisoluri = mk(list(
      designation = c("Ao", "C1", "C2"), top_cm = c(0, 15, 60), bottom_cm = c(15, 60, 150),
      oc_pct = c(0.9, 0.3, 0.2), clay_pct = c(18, 15, 20), bs_pct = c(90, 95, 95),
      sum_bases_cmol = c(14, 12, 14), cec_ph82_cmol = c(15, 12.5, 14.5), caco3_pct = c(4, 6, 5),
      layer_origin = c("fluvic", "fluvic", "fluvic"), stratification_pattern = c(NA, "continuous", "continuous"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 3, 3)),
      s = utils::modifyList(site, list(landform = "floodplain"))),
    salsodisoluri = mk(list(
      designation = c("Asa", "ACsa", "Csc"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 120),
      oc_pct = c(1.4, 0.7, 0.3), clay_pct = c(28, 30, 30), bs_pct = 100, caco3_pct = c(4, 6, 8),
      ec_dS_m = c(32, 26, 10), ph_h2o = c(8.2, 8.4, 8.4), esp_pct = c(8, 10, 9),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(2, 2, 3))),
    spodisoluri = mk(list(
      designation = c("Ao", "Es", "Bhs", "Bs", "C"), top_cm = c(0, 8, 20, 30, 60), bottom_cm = c(8, 20, 30, 60, 120),
      oc_pct = c(4, 0.5, 2.5, 1.2, 0.2), clay_pct = c(6, 4, 7, 7, 5), bs_pct = c(15, 10, 12, 15, 25),
      al_ox_pct = c(0.15, 0.05, 0.9, 0.8, 0.2), fe_ox_pct = c(0.2, 0.05, 0.8, 0.6, 0.2),
      boundary_topography = c("smooth", "smooth", "wavy", "smooth", NA),
      munsell_hue_moist = c("10YR", "10YR", "5YR", "7.5YR", "10YR"), munsell_value_moist = c(3, 6, 3, 4, 6),
      munsell_chroma_moist = c(2, 2, 3, 4, 4), munsell_value_dry = c(4, 7, 4, 5, 7), munsell_chroma_dry = c(2, 2, 3, 4, 4))),
    andisoluri = mk(list(
      designation = c("Au", "Bv", "C"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 120),
      oc_pct = c(8, 3, 1), clay_pct = c(15, 18, 12), bs_pct = c(30, 25, 30),
      al_ox_pct = c(2.5, 3, 1.5), fe_ox_pct = c(1.5, 2, 1), bulk_density_g_cm3 = c(0.7, 0.8, 1),
      phosphate_retention_pct = c(90, 92, 70),
      munsell_hue_moist = c("10YR", "10YR", "10YR"), munsell_value_moist = c(2, 3, 4), munsell_chroma_moist = c(2, 3, 4))),
    hidrisoluri = mk(list(
      designation = c("Am", "AGox", "CGr"), top_cm = c(0, 30, 45), bottom_cm = c(30, 45, 130),
      oc_pct = c(2.5, 1.0, 0.4), clay_pct = c(35, 36, 34), bs_pct = c(80, 85, 90),
      sum_bases_cmol = c(26, 25, 24), cec_ph82_cmol = c(31, 29, 26), caco3_pct = 0,
      reduction_colours_pct = c(0, 30, 80),
      munsell_hue_moist = c("10YR", "2.5Y", "5GY"), munsell_value_moist = c(2, 4, 5), munsell_chroma_moist = c(1, 2, 1)),
      s = utils::modifyList(site, list(groundwater_kind = "observed", groundwater_depth_cm = 80))),
    cernisoluri = mk(list(
      designation = c("Am", "AC", "Cca", "C"), top_cm = c(0, 40, 65, 120), bottom_cm = c(40, 65, 120, 180),
      oc_pct = c(2.3, 1.2, 0.4, 0.2), clay_pct = c(30, 30, 28, 27), bs_pct = c(92, 95, 100, 100),
      sum_bases_cmol = c(28, 27, 25, 24), cec_ph82_cmol = c(30, 28, 25, 24), caco3_pct = c(0, 2, 18, 11),
      secondary_carbonates_pct = c(0, 0, 10, 2),
      structure_type = c("granular", "subangular blocky", "massive", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 5, 6), munsell_chroma_moist = c(2, 2, 3, 3))),
    umbrisoluri = mk(list(
      designation = c("Au", "AB", "Bv", "R"), top_cm = c(0, 30, 45, 80), bottom_cm = c(30, 45, 80, 100),
      oc_pct = c(6, 3, 1, NA), clay_pct = c(18, 20, 20, NA), bs_pct = c(25, 22, 20, NA),
      sum_bases_cmol = c(6, 5, 4, NA), cec_ph82_cmol = c(25, 22, 18, NA), caco3_pct = c(0, 0, 0, NA),
      structure_type = c("granular", "subangular blocky", "subangular blocky", NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 3, 4, NA), munsell_chroma_moist = c(2, 2, 4, NA)),
      s = utils::modifyList(site, list(humus_form = "mull"))),
    luvisoluri = mk(list(
      designation = c("Ao", "Elv", "Bt1", "Bt2", "C"), top_cm = c(0, 20, 40, 80, 130), bottom_cm = c(20, 40, 80, 130, 170),
      oc_pct = c(1.5, 0.5, 0.4, 0.2, 0.1), clay_pct = c(18, 17, 32, 30, 24), bs_pct = c(60, 58, 70, 80, 90),
      sum_bases_cmol = c(9, 8, 16, 18, 18), cec_ph82_cmol = c(15, 13, 22, 22, 20), caco3_pct = 0,
      cec_cmol = c(12, 10, 18, 18, 15), al_kcl_cmol = c(0.5, 0.8, 0.3, 0.1, 0),
      clay_films_amount = c("none", "none", "many", "common", "none"),
      boundary_distinctness = c("clear", "gradual", "gradual", "gradual", NA),
      structure_type = c("granular", "platy", "prismatic", "subangular blocky", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 4, 4, 5), munsell_chroma_moist = c(3, 3, 4, 4, 4),
      munsell_value_dry = c(5, 6, 5, 5, 6), munsell_chroma_dry = c(3, 3, 4, 4, 4))),
    cambisoluri = mk(list(
      designation = c("Ao", "Bv1", "Bv2", "C"), top_cm = c(0, 20, 50, 90), bottom_cm = c(20, 50, 90, 150),
      oc_pct = c(1.8, 0.6, 0.3, 0.1), clay_pct = c(22, 25, 24, 20), bs_pct = c(70, 75, 80, 85),
      sum_bases_cmol = c(12, 13, 13, 12), cec_ph82_cmol = c(17, 17, 16, 14), caco3_pct = 0,
      al_kcl_cmol = c(0.2, 0.1, 0, 0),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5, 5), munsell_chroma_moist = c(3, 4, 4, 4))))
}
