# =============================================================================
# v0.9.502 -- the key of the Polish soil classification (Systematyka gleb
# Polski, 6th ed., 2019; SGP6), chapter 4, pp. 55-70: the 9 orders and 30
# types (inst/rules/sgp6/key.yaml, types/*.yaml), read by
# classify_hierarchical() with the gates below; the subtypes and varieties
# in R/sgp6-subtypes.R.
#
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 2): the levels are the order,
# the type and the subtype with the naming rules of pp. 15-16, and the
# computable varieties as an additive level (as the KA5 key does); the genus
# (rodzaj) and species (gatunek) are left out.
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 3): a class the key leaves
# undecided does not stop it: the key goes on and gives a provisional name
# (grade C), as classify_hierarchical() does for every system.
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 7): buried soils are classified
# with the whole profile; the cover becomes the variety pz or bxx.
# =============================================================================

# A gate result from a three-valued value, with the attributes it reads.
.sgp6_gate <- function(name, passed, x, missing = character(0), where = "", layers = integer(0),
                       evidence = list()) {
  .sgp6_result(name, passed, layers = layers, evidence = evidence, missing = missing, where = where, x = x)
}

# Lithology words of carbonate and gypsum rock.
.SGP6_CARB_RE <- "limest|dolom|chalk|marl|carbonat|calcar|calcit|travert|tufa|gyps|wapie|dolomit|kreda|margl|margiel|gips|weglan|opoka|rendz"
.SGP6_GYPS_RE <- "gyps|gips"

# The lithology of the rock (or of the coarse fragments) of a row: TRUE
# carbonate or gypsum, FALSE another rock, NA not recorded (item 38: the
# rock_origin of the row, else the site's parent_material).
.sgp6_carbonate_lith <- function(x, i, re = .SGP6_CARB_RE) {
  ro <- .sgp6_fold(.sgp6_chr(x$h$rock_origin, x$n)[i])
  pm <- .sgp6_fold(paste(unlist(x$site$parent_material %||% NA), collapse = " "))
  txt <- if (!is.na(ro)) ro else if (!is.na(pm) && !grepl("^na$", pm)) pm else NA_character_
  if (is.na(txt) || !nzchar(txt)) return(NA)
  grepl(re, txt)
}

# Depth (cm from the soil surface) of the top of the shallowest continuous
# (or weathered, Cr) carbonate or gypsum rock, and of any continuous rock;
# NA when there is none in the description. lith: TRUE / FALSE / NA.
.sgp6_rock_depth <- function(x) {
  r0 <- .sgp6_ref(x, "surface")
  cr <- !is.na(x$p$masters) & x$p$masters %in% c("CR") | (!is.na(x$master) & x$master == "C" & x$p$r & !isTRUE(x$pl))
  rows <- x$ord[(x$rock | cr)[x$ord]]
  if (!length(rows)) return(list(depth = NA_real_, lith = NA, row = NA_integer_))
  i <- rows[1L]
  list(depth = x$top[i] - r0, lith = .sgp6_carbonate_lith(x, i), row = i)
}

# Carbonates in the fine earth per row: CaCO3 above 0, or effervescence
# recorded (item 38); NA when neither.
.sgp6_carb_fine <- function(x) {
  ca <- .sgp6_num(x$h$caco3_pct, x$n)
  ef <- .sgp6_chr(x$h$effervescence_class, x$n)
  ifelse(!is.na(ca), ca > 0, ifelse(!is.na(ef), !grepl("^(none|no|non)", ef), ifelse(x$p$k, TRUE, NA)))
}

# Carbonate (or gypsum) rock fragments 10 % or more per row (item 38: the
# volume is accepted as the weight, flagged; the lithology from rock_origin
# or parent_material).
.sgp6_carb_fragments <- function(x, min_pct = 10) {
  cf <- .sgp6_num(x$h$coarse_fragments_pct, x$n)
  lith <- vapply(seq_len(x$n), function(i) .sgp6_carbonate_lith(x, i), NA)
  out <- ifelse(is.na(cf), NA, ifelse(cf < min_pct, FALSE, lith))
  if (any(out %in% TRUE)) .sgp6_flag(x, "rendzina: rock fragments by volume read as by weight (item 38)")
  out
}

# The rendzina condition (b): in the layer `from`-`to` cm (or directly under
# the humus horizon, `under_humus`, 30 cm thick), carbonates in the fine
# earth and 10 % carbonate rock fragments (or carbonate concretions).
.sgp6_rendzina_b <- function(x, from = 30, to = 60, under_humus = FALSE) {
  ok <- .sgp6_and(.sgp6_carb_fine(x), .sgp6_carb_fragments(x))
  conc <- !is.na(x$master) & x$master %in% c("B", "C") & x$p$k & x$p$c
  ok[conc %in% TRUE & !(ok %in% FALSE)] <- TRUE
  if (under_humus) {
    th <- .sgp6_humus_thickness(x)[["thick"]]
    from <- th; to <- th + 30
  }
  rk <- .sgp6_rock_depth(x)
  if (!is.na(rk$depth)) to <- min(to, rk$depth + .sgp6_ref(x, "surface") - .sgp6_ref(x, "ms"))
  if (to <= from) return(FALSE)
  s <- .sgp6_sum_th(x, ok, from, to, ref = "ms")
  need <- to - from
  if (s[["sure"]] >= need - 1e-6) TRUE else if (s[["possible"]] >= need - 1e-6) NA else FALSE
}

# Total thickness of organic material between `from` and `to` cm from the
# organic surface (or soil surface), by kind.
.sgp6_org_th <- function(x, kinds, from = 0, to = 100, ref = "os") {
  k <- .sgp6_organic_kind(x)
  ok <- ifelse(is.na(k), NA, k %in% kinds)
  ok[!(x$organic %in% TRUE) & !is.na(x$organic)] <- FALSE
  .sgp6_sum_th(x, ok, from, to, ref = ref)
}


# ---- order gates (pp. 55-67) -----------------------------------------------------

#' @noRd
organic_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  org <- x$organic
  r0 <- .sgp6_ref(x, "surface")
  first <- x$ord[!(org[x$ord] %in% FALSE)][1L]
  start_ok <- !is.na(first) && x$top[first] - r0 <= 30
  s <- .sgp6_sum_th(x, org, 0, 60, ref = "surface")
  c1 <- if (!start_ok) FALSE else if (s[["sure"]] >= 30) TRUE else if (s[["possible"]] >= 30) NA else FALSE
  # 1.2: 10 cm or more at the surface, directly on rock (or on rock
  # fragments whose voids are filled with organic material: undecided)
  run <- .sgp6_runs(x, org, min_th = 10, top_max = 0.5, ref = "surface", open = FALSE)
  c2 <- FALSE
  if (!isFALSE(run$passed) && length(run$layers)) {
    b <- .sgp6_below(x, run$layers[length(run$layers)])
    cm <- .sgp6_coarse_material(x)
    if (!is.na(b) && (x$rock[b] || x$tech[b])) c2 <- run$passed
    else if (!is.na(b) && cm[b] %in% TRUE) c2 <- if (!is.na(x$oc[b]) && x$oc[b] >= 12) run$passed else NA
  }
  .sgp6_gate("organic order (SGP6 1)", .sgp6_or(c1, c2), x, c("oc_pct", "water_saturation_days"), "p. 55")
}

#' @noRd
anthropogenic_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  hk <- .sgp6_hortik(x, 50)$passed; an <- .sgp6_antrik(x, 50)$passed
  bar <- .sgp6_barrier(x, 100)$passed
  fill <- .sgp6_deep_fill(x)
  mix <- .sgp6_deep_mixing(x)
  # 2.3: fill and mixed layer together over 50 cm
  mixed_cm <- suppressWarnings(as.numeric(x$site$mechanical_mixing_depth_cm %||% NA))[1L]
  sum_ok <- if (fill$fill_cm > 0 && !is.na(mixed_cm)) fill$fill_cm + mixed_cm > 50 else FALSE
  am <- .sgp6_artefact_means(x)
  art <- if (am[["all"]] >= 20 || am[["reactive_lo"]] >= 10) TRUE else if (am[["reactive_hi"]] >= 10) NA else FALSE
  v <- .sgp6_any(c(hk, an, bar, fill$passed, mix$passed, sum_ok, art))
  .sgp6_gate("anthropogenic order (SGP6 2)", v, x,
             c("p_olsen_mg_kg", "worm_holes_pct", "boundary_distinctness", "artefacts_pct"), "pp. 57-58")
}

#' @noRd
swelling_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  w <- .sgp6_wertik(x, top_max = 100)
  if (w$passed %in% FALSE) return(.sgp6_gate("swelling order (SGP6 3)", FALSE, x))
  cl <- .sgp6_num(x$h$clay_pct, x$n)
  r0 <- .sgp6_ref(x, "surface")
  above <- if (length(w$layers)) x$ord[x$top[x$ord] < min(x$top[w$layers]) & x$mineral[x$ord]] else integer(0)
  clay_ok <- if (!length(above)) TRUE else .sgp6_all(ifelse(is.na(cl[above]), NA, cl[above] >= 30))
  .sgp6_gate("swelling order (SGP6 3)", .sgp6_and(w$passed, clay_ok), x,
             c("clay_pct", "slickensides", "cracks_width_cm"), "p. 59", layers = w$layers)
}

#' @noRd
chernozemic_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  v <- .sgp6_or(.sgp6_mollic(x, "any", 30)$passed, .sgp6_arenimurszik(x, 30)$passed)
  .sgp6_gate("chernozemic order (SGP6 4)", v, x,
             c("munsell_value_moist", "munsell_chroma_moist", "oc_pct", "structure_type"), "p. 59")
}

#' @noRd
argik_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  a <- .sgp6_argik(x, top_max = 100)
  .sgp6_gate("argik from 100 cm (SGP6 5)", a$passed, x, c("clay_pct", "clay_films_amount"), "p. 62", layers = a$layers)
}

#' @noRd
spodik_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  cm <- .sgp6_coarse_material(x)
  coarse_top <- length(x$ord) && cm[x$ord[x$mineral[x$ord]][1L]] %in% TRUE
  s <- .sgp6_spodik(x, pedon, top_max = if (coarse_top) 75 else 100)
  g <- .sgp6_gate("spodik from 100 cm (SGP6 6)", s$passed, x,
                  c("munsell_hue_moist", "ph_h2o", "oc_pct", "al_ox_pct", "fe_ox_pct"), "p. 63", layers = s$layers)
  # v0.9.512 (Hugo, 2026-12-11, item 14): the gate failed only by reading 50
  # (path 3b of the spodik, pp. 32-33, with none of its tests recorded)
  if (length(s$read_50)) {
    g$notes <- sprintf(paste(
      "Reading 50 (item 14): path 3b of the spodik (pp. 32-33) has none of its tests recorded",
      "(cementation, cracked coatings, Alo + 1/2 Feo, ODOE) in row(s) %s and is read as not met;",
      "undecided otherwise. The grade is at most B."), paste(s$read_50, collapse = ", "))
    g$evidence$reading_50 <- s$read_50
  }
  g
}

# Gley (groundwater) and stagnic gley layers, with the depth windows of the
# key, from the mineral surface (item 8).
.sgp6_gley_window <- function(x, pedon, kind = c("gley", "stag"), min_th = 25, top_max = 80, min_area = 0) {
  kind <- match.arg(kind)
  rd <- .sgp6_redox(x, pedon)
  ok <- if (kind == "gley") rd$gley else rd$stag
  if (min_area > 0) ok <- .sgp6_and(ok, ifelse(is.na(rd$area), NA, rd$area >= min_area))
  .sgp6_runs(x, ok, min_th = min_th, top_max = top_max)
}

#' @noRd
gley_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  g1 <- .sgp6_gley_window(x, pedon, "gley", min_th = 0.1, top_max = 30)$passed
  st <- .sgp6_gley_window(x, pedon, "stag", min_th = 0.1, top_max = 25, min_area = 50)
  g2 <- FALSE; g3 <- FALSE
  if (!(st$passed %in% FALSE) && length(st$layers)) {
    rd <- .sgp6_redox(x, pedon)
    last <- st$layers[length(st$layers)]
    b <- .sgp6_below(x, last)
    g2 <- if (!is.na(b)) .sgp6_and(st$passed, rd$gley[b]) else FALSE
    th <- st$bottom - st$top
    slow <- if (!is.na(b)) .sgp6_slow_permeable(x, .sgp6_argik_rows(x))[b] else NA
    over <- if (!is.na(b) && (x$rock[b] || x$tech[b])) TRUE else slow
    g3 <- .sgp6_and(st$passed, if (th >= 50) TRUE else if (th >= 25) over else FALSE)
  }
  .sgp6_gate("gley order (SGP6 7)", .sgp6_any(c(g1, g2, g3)), x,
             c("redoximorphic_features_pct", "munsell_hue_moist", "munsell_chroma_moist"), "p. 64")
}

#' @noRd
brown_order_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  k <- .sgp6_kambik(x, pedon)$passed
  s <- .sgp6_siderik(x, pedon)$passed
  r <- .sgp6_rubik(x, pedon)$passed
  # v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 26): a B that meets the kambik
  # but for the texture: kambik criteria 2-5 on B rows partly sandy (pl, ps,
  # pg) and partly gp or finer.
  kr <- .sgp6_kambik_rows(x, pedon, texture = FALSE)
  run <- .sgp6_runs(x, kr, min_th = 15, open = FALSE)
  b8 <- FALSE
  if (!(run$passed %in% FALSE) && length(run$layers)) {
    sandy <- .sgp6_tex_in(x, .SGP6_SANDS)[run$layers]
    b8 <- .sgp6_and(run$passed, .sgp6_and(.sgp6_any(sandy), .sgp6_any(!sandy)))
  }
  .sgp6_gate("brown order (SGP6 8)", .sgp6_any(c(k, s, r, b8)), x,
             c("structure_type", "munsell_chroma_moist", "clay_pct"), "p. 65")
}


# ---- type gates -------------------------------------------------------------------

#' @noRd
murszowe_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  ok <- .sgp6_murszik_rows(x)
  r <- .sgp6_runs(x, ok, min_th = 30, top_max = 0.5, ref = "os", open = FALSE)
  .sgp6_gate("murszik 30 cm (OM)", r$passed, x, c("fiber_content_unrubbed_pct", "structure_type"), "p. 55", layers = r$layers)
}

#' @noRd
torfowe_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  # under a murszik thinner than 30 cm, peat > 50 % of the organic material
  # to 100 cm (or of all of it)
  mur <- .sgp6_murszik(x)
  from <- if (isTRUE(mur$passed)) mur$bottom - (.sgp6_ref(x, "os") - .sgp6_ref(x, "surface")) else 0
  peat <- .sgp6_org_th(x, "peat", from, 100)
  all <- .sgp6_org_th(x, c("peat", "gyttja", "mul", "mursz", "litter"), from, 100)
  orgtot <- .sgp6_sum_th(x, x$organic, from, 100, ref = "os")
  v <- if (orgtot[["sure"]] <= 0) FALSE
       else if (peat[["sure"]] > 0.5 * orgtot[["possible"]]) TRUE
       else if (peat[["possible"]] > 0.5 * orgtot[["sure"]]) NA else FALSE
  .sgp6_gate("peat > 50 % (OT)", v, x, c("fiber_content_unrubbed_pct", "von_post_index", "layer_origin"), "p. 56")
}

#' @noRd
limnowe_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  k <- .sgp6_organic_kind(x)
  lim <- .sgp6_limnic_rows(x)
  v <- if (any(k %in% c("gyttja", "mul")) || any(lim & x$organic %in% TRUE)) TRUE
       else if (any(is.na(k) & x$organic %in% TRUE)) NA else FALSE
  .sgp6_gate("limnic material (OJ)", v, x, c("layer_origin", "designation"), "p. 56")
}

#' @noRd
kulturoziemne_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  hk <- .sgp6_hortik(x, 50)$passed; an <- .sgp6_antrik(x, 50)$passed
  mix <- .sgp6_deep_mixing(x, agri = TRUE)$passed
  am <- .sgp6_artefact_means(x)
  a <- .sgp6_or(.sgp6_or(hk, an), .sgp6_and(mix, am[["all"]] < 20))
  b <- !isTRUE(.sgp6_barrier(x, 100)$passed)
  .sgp6_gate("kulturoziemne (AK)", .sgp6_and(a, b), x, c("p_olsen_mg_kg", "worm_holes_pct"), "p. 57")
}

#' @noRd
arenimurszik_type_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  .sgp6_gate("arenimurszik (CU)", .sgp6_arenimurszik(x, 30)$passed, x, c("uncoated_grains_pct", "designation"), "p. 59")
}

# Mady: a Holocene river terrace, polder or flat sea or lake coast (item 36)
# with fluvial material in the profile (or within `max_top` cm).
#' @noRd
mady_sgp6 <- function(pedon, max_top = Inf) {
  x <- .sgp6_x(pedon)
  set <- .sgp6_holocene_setting(x)
  fl <- .sgp6_fluvial_rows(x)
  r0 <- .sgp6_ref(x, "ms")
  sel <- (x$top - r0) <= max_top
  f <- .sgp6_any(fl[sel %in% TRUE])
  .sgp6_gate("mady (fluvial material, Holocene setting)", .sgp6_and(set, f), x,
             c("site$landform", "layer_origin", "stratification_pattern"), "pp. 60, 65, 68")
}

# Rendzinas: (a) carbonate or gypsum rock within `rock_cm`; (b) carbonates
# with 10 % carbonate fragments directly under the humus horizon (C) or in
# 30-60 cm (B, S); (c) limnic material of 40 % CaCO3 (C: 30 cm directly under
# the humus horizon; S: 30 cm starting within 30 cm).
#' @noRd
redziny_sgp6 <- function(pedon, rock_cm = 40, variant = c("C", "B", "S")) {
  variant <- match.arg(variant)
  x <- .sgp6_x(pedon)
  rk <- .sgp6_rock_depth(x)
  a <- if (is.na(rk$depth) || rk$depth > rock_cm) FALSE else rk$lith
  b <- .sgp6_rendzina_b(x, under_humus = variant == "C")
  lc <- .sgp6_limnic_carbonate(x, 40)
  c <- switch(variant,
    C = { th <- .sgp6_humus_thickness(x)[["thick"]]; .sgp6_runs(x, lc, min_th = 30, top_max = th + 0.5)$passed },
    B = FALSE,
    S = .sgp6_runs(x, lc, min_th = 30, top_max = 30)$passed)
  v <- .sgp6_any(c(a, b, c))
  if (variant == "C") v <- .sgp6_and(.sgp6_mollic(x, "mollik", 30)$passed, v)
  .sgp6_gate("rendzina", v, x, c("caco3_pct", "coarse_fragments_pct", "rock_origin", "site$parent_material"), "pp. 60, 66, 68")
}

# Deluvial soils: a surface layer of deluvial material 50 cm thick, or 30 cm
# over organic material.
.sgp6_deluvial_cover <- function(x) {
  d <- .sgp6_deluvial_rows(x)
  r <- .sgp6_runs(x, d, min_th = 30, top_max = 0.5, open = FALSE)
  if (r$passed %in% FALSE) return(FALSE)
  th <- r$bottom - r$top
  if (th >= 50) return(r$passed)
  b <- .sgp6_below(x, r$layers[length(r$layers)])
  if (!is.na(b) && x$organic[b] %in% TRUE) return(r$passed)
  if (!x$ends_on_rock && r$layers[length(r$layers)] == x$last) return(NA)
  FALSE
}

#' @noRd
deluwialne_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  .sgp6_gate("deluvial material 50 cm", .sgp6_deluvial_cover(x), x,
             c("layer_origin", "site$landform_element"), "pp. 60, 69")
}

#' @noRd
czarne_ziemie_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  mol <- .sgp6_mollic(x, "mollik", 30)
  ph <- .sgp6_ph(x)
  # v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 35): pHw 5.5 or more
  # "predominant" to 100 cm = more than 50 % of the thickness 0-100 cm.
  s <- .sgp6_sum_th(x, ifelse(is.na(ph), NA, ph >= 5.5), 0, 100, ref = "surface")
  covered <- .sgp6_sum_th(x, rep(TRUE, x$n), 0, 100, ref = "surface")[["sure"]]
  ph_ok <- if (s[["sure"]] > 50) TRUE else if (s[["possible"]] > 50) NA else FALSE
  hum <- .sgp6_humus_thickness(x)[["thick"]]
  top_max <- if (hum > 80) hum else 80
  g <- .sgp6_gley_window(x, pedon, "gley", min_th = 0.1, top_max = top_max)$passed
  st <- .sgp6_gley_window(x, pedon, "stag", min_th = 25, top_max = top_max, min_area = 80.0001)$passed
  .sgp6_gate("czarne ziemie (CD)", .sgp6_all(c(mol$passed, ph_ok, .sgp6_or(g, st))), x,
             c("ph_h2o", "redoximorphic_features_pct"), "p. 61")
}

#' @noRd
czarnoziemy_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  mol <- .sgp6_mollic(x, "mollik", 30)$passed
  k <- .sgp6_kalcik(x, top_max = 150)$passed
  # v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 29): secondary carbonates from
  # secondary_carbonates_pct or a k suffix; a description that ends above
  # 150 cm without them is undecided.
  sc <- .sgp6_sec_carb(x, min_pct = 0.0001)
  r0 <- .sgp6_ref(x, "ms")
  in150 <- (x$top - r0) <= 150
  scv <- if (any(sc[in150] %in% TRUE)) TRUE else if (any(is.na(sc[in150] & x$mineral[in150]))) NA else FALSE
  if (identical(scv, FALSE) && !x$ends_on_rock && (is.na(x$deepest) || x$deepest - r0 < 150)) scv <- NA
  .sgp6_gate("czarnoziemy (CC)", .sgp6_and(mol, .sgp6_or(k, scv)), x,
             c("secondary_carbonates_pct", "ph_h2o"), "p. 61")
}

#' @noRd
gruntowo_glejowe_type_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  .sgp6_gate("gley from 30 cm (GG)", .sgp6_gley_window(x, pedon, "gley", min_th = 0.1, top_max = 30)$passed, x,
             c("redoximorphic_features_pct"), "p. 64")
}

#' @noRd
rubik_type_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  .sgp6_gate("rubik (BH)", .sgp6_rubik(x, pedon)$passed, x, c("munsell_hue_moist", "munsell_chroma_moist"), "p. 65")
}

#' @noRd
kambik_type_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  .sgp6_gate("kambik (BB)", .sgp6_kambik(x, pedon)$passed, x, c("structure_type", "munsell_chroma_moist"), "p. 66")
}

#' @noRd
inicjalne_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  r0 <- .sgp6_ref(x, "surface")
  rk <- x$ord[(x$rock | x$tech)[x$ord]][1L]
  a <- if (!is.na(rk)) x$top[rk] - r0 <= 10 else FALSE
  # (b) O + A + E + B + BC in loose material, 10 cm or less
  sol <- !is.na(x$master) & x$master %in% c("O", "A", "E", "B") | x$p$masters %in% c("BC")
  sol[is.na(x$master)] <- NA
  s <- .sgp6_sum_th(x, sol, 0, 1000, ref = "surface")
  b <- if (is.na(rk)) { if (s[["possible"]] <= 10) TRUE else if (s[["sure"]] <= 10) NA else FALSE } else FALSE
  .sgp6_gate("inicjalne (SI)", .sgp6_or(a, b), x, c("designation"), "p. 67")
}

#' @noRd
rankery_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  r0 <- .sgp6_ref(x, "surface")
  rk <- x$ord[x$rock[x$ord]][1L]
  v <- if (!is.na(rk)) x$top[rk] - r0 <= 50 else if (!is.na(x$deepest) && x$deepest - r0 < 50 && !x$ends_on_rock) NA else FALSE
  .sgp6_gate("rock within 50 cm (SQ)", v, x, c("bottom_cm"), "p. 69")
}

#' @noRd
arenosole_sgp6 <- function(pedon) {
  x <- .sgp6_x(pedon)
  sand <- .sgp6_tex_in(x, .SGP6_SANDS)
  r0 <- .sgp6_ref(x, "ms")
  s <- .sgp6_sum_th(x, sand, 0, 100)
  fine <- .sgp6_sum_th(x, .sgp6_not(sand), 0, 100)
  a <- if (fine[["sure"]] > 10) FALSE else if (s[["sure"]] >= 90 && fine[["possible"]] <= 10) TRUE else NA
  if (x$ends_on_rock && !is.na(x$deepest) && x$deepest - r0 < 100) a <- FALSE
  cf <- .sgp6_num(x$h$coarse_fragments_pct, x$n)
  pav <- isTRUE(x$pl) & x$p$caret
  sk <- ifelse(is.na(cf), FALSE, cf > 40) & !pav
  b <- !any(sk[(x$top - r0) < 100] %in% TRUE)
  ca <- .sgp6_num(x$h$caco3_pct, x$n)
  c2 <- ifelse(is.na(ca), NA, ca >= 2)
  c2[x$rock | x$tech] <- FALSE
  t50 <- .sgp6_sum_th(x, c2, 0, 50); t100 <- .sgp6_sum_th(x, c2, 0, 100)
  c <- if (t50[["sure"]] >= 10 || t100[["sure"]] >= 30) FALSE
       else if (t50[["possible"]] < 10 && t100[["possible"]] < 30) TRUE else NA
  if (is.na(c) && all(is.na(ca[x$mineral]))) {
    ef <- .sgp6_carb_fine(x)
    c <- if (!any(ef[x$mineral] %in% TRUE) && any(ef[x$mineral] %in% FALSE)) TRUE else NA
  }
  .sgp6_gate("arenosole (SN)", .sgp6_all(c(a, b, c)), x, c("clay_pct", "sand_pct", "caco3_pct"), "pp. 69-70")
}


# ---- the classifier ------------------------------------------------------------------

#' Classify a profile in the Polish soil classification (SGP6, 2019)
#'
#' Keys a profile through the Polish soil classification, 6th edition
#' (Systematyka gleb Polski, Polskie Towarzystwo Gleboznawcze, 2019): the 9
#' orders and 30 types of the key (chapter 4, pp. 55-70), then the subtypes
#' of the type with the naming rules of pp. 15-16 (at most two subtypes,
#' "typowe" never combined, priority subtypes replace the type name, a third
#' subtype goes to the varieties) and the computable varieties (chapter 5).
#' The genus and species are not given.
#'
#' The diagnostics are the Polish ones (chapter 3), written for soilKey with
#' its WRB layer readers; depths are counted from the mineral soil surface,
#' except in the test of the organic order (from the soil surface) and in
#' organic soils (from the organic surface). The Polish horizon notation is
#' read when \code{site$designation_system} declares it (\code{"pl_sgp6"},
#' \code{"sgp"}, \code{"ptg"}) or a designation carries a sign only it
#' writes (gg, Lc, Ll, Lm, Au, Bo, Ofh, @, ^, #). Every reading of the text
#' is listed in \code{inst/rules/sgp6/readings.yaml}; readings that take
#' something not recorded as met are reported in the warnings.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional rule set (default \code{load_rules("sgp6")}).
#' @param on_missing What to do when a test lacks data: \code{"warn"},
#'   \code{"silent"} or \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}}: the order and type in
#'   \code{levels}, then the subtypes and varieties; \code{name} is the full
#'   Polish name; \code{qualifiers} holds the subtypes, the varieties and
#'   their status (TRUE, FALSE or NA for every subtype of the type).
#' @references Polskie Towarzystwo Gleboznawcze (2019). Systematyka gleb
#'   Polski, wydanie 6. Polskie Towarzystwo Gleboznawcze and Wydawnictwo
#'   Uniwersytetu Przyrodniczego we Wroclawiu, Wroclaw - Warszawa. ISBN
#'   978-83-7717-321-3.
#'
#'   Kabala C. et al. (2019). Polish Soil Classification, 6th edition. Soil
#'   Science Annual 70(2): 71-97. \doi{10.2478/ssa-2019-0009}.
#' @examples
#' res <- classify_sgp6(make_sgp6_example("plowoziemne"), on_missing = "silent")
#' res$name
#' @export
classify_sgp6 <- function(pedon, rules = NULL,
                          on_missing = c("warn", "silent", "error"),
                          gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  rules <- rules %||% load_rules("sgp6")
  res <- classify_hierarchical("sgp6", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)
  if (inherits(pedon, "PedonRecord")) {
    res <- .sgp6_add_subtypes(res, pedon)
    x <- .sgp6_x(pedon)
    if (is.na(x$pl))
      res$warnings <- c(res$warnings, paste(
        "The designations mix signs of the Polish notation and of another one:",
        "the readings that hold only in the Polish notation (M, Lc, Ll, Lm, Au, g vs gg, o, q, #) are undecided (item 9)."))
    fl <- ls(x$flags)
    fl <- fl[!startsWith(fl, "\001")]
    # v0.9.512 (Hugo, 2026-12-11, item 14): readings that take something not
    # recorded as not met are flagged with a leading \002; reading 50 (the
    # spodik, path 3b) caps the evidence grade at B
    nm <- fl[startsWith(fl, "\002")]
    fl <- setdiff(fl, nm)
    if (length(fl))
      res$warnings <- c(res$warnings, paste("Read as met although not recorded:", sort(fl)))
    if (length(nm)) {
      res$warnings <- c(res$warnings, paste("Read as not met although not recorded:",
                                            sort(substring(nm, 2L))))
      if (any(grepl("reading 50", nm, fixed = TRUE)) && !is.na(res$evidence_grade) &&
          res$evidence_grade == "A")
        res$evidence_grade <- "B"
    }
  }
  res
}


#' Example pedons for the Polish soil classification (SGP6)
#'
#' Small, plausible profiles written from the definitions of the Polish
#' soil classification, 6th edition (2019), one per order of the key and
#' one more for the rusty soils (gleby rdzawe), with designations in the
#' Polish notation (declared in \code{site$designation_system}) and the
#' properties the key reads, so that the orders and types before each one
#' are decided. They are not real profiles and hold no third-party data.
#'
#' @param type One of \code{"organiczne"} (a peat soil), \code{"antropogeniczne"}
#'   (an urbisol), \code{"peczniejace"} (a vertisol), \code{"czarnoziemne"}
#'   (a chernozem), \code{"plowoziemne"} (a lessive soil),
#'   \code{"bielicoziemne"} (a podzol), \code{"glejoziemne"} (a groundwater
#'   gley soil), \code{"brunatnoziemne"} (a brown soil),
#'   \code{"slabo_uksztaltowane"} (an arenosol), \code{"rdzawe"} (a rusty
#'   soil).
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_sgp6_example("bielicoziemne")
#' p$horizons[, c("designation", "top_cm", "bottom_cm")]
#' @export
make_sgp6_example <- function(type = c("organiczne", "antropogeniczne", "peczniejace", "czarnoziemne",
                                       "plowoziemne", "bielicoziemne", "glejoziemne", "brunatnoziemne",
                                       "slabo_uksztaltowane", "rdzawe")) {
  type <- match.arg(type)
  site <- list(id = paste0("sgp6-", type), country = "PL", designation_system = "pl_sgp6",
               landform = "plain", groundwater_kind = "none observed")
  # what the earlier orders and types read, so that they are decided: no
  # artefacts, no mottles, no coarse fragments, no carbonates, no
  # slickensides, no clay films
  base <- list(redoximorphic_features_pct = 0, coarse_fragments_pct = 0, caco3_pct = 0,
               artefacts_pct = 0, slickensides = "none", clay_films_amount = "none",
               boundary_topography = "smooth")
  mk <- function(h, s = site) {
    h <- utils::modifyList(base, h)
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    # dry colours (one value lighter, one chroma more) and a bulk density of
    # mineral rows, so that the claric and dense-layer readings are decided
    if (is.null(h$munsell_value_dry)) h$munsell_value_dry <- h$munsell_value_moist + 1
    if (is.null(h$munsell_chroma_dry)) h$munsell_chroma_dry <- h$munsell_chroma_moist + 1
    if (is.null(h$bulk_density_g_cm3))
      h$bulk_density_g_cm3 <- ifelse(is.na(h$oc_pct) | h$oc_pct < 12, 1.4, NA)
    PedonRecord$new(site = s, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  switch(type,
    organiczne = mk(list(
      designation = c("Oe1", "Oe2", "Oi", "Cgg"), top_cm = c(0, 30, 80, 120), bottom_cm = c(30, 80, 120, 150),
      oc_pct = c(45, 48, 50, 0.5), von_post_index = c(5, 6, 2, NA), water_saturation_days = c(200, 365, 365, 365),
      peat_moor_type = c("low-moor", "low-moor", "low-moor", NA),
      clay_pct = c(NA, NA, NA, 3), silt_pct = c(NA, NA, NA, 5), sand_pct = c(NA, NA, NA, 92),
      munsell_hue_moist = c("10YR", "7.5YR", "7.5YR", "5Y"), munsell_value_moist = c(2, 2, 3, 5),
      munsell_chroma_moist = c(1, 2, 2, 1)),
      s = utils::modifyList(site, list(groundwater_kind = "observed", groundwater_depth_cm = 20, landform = "valley floor"))),
    antropogeniczne = mk(list(
      designation = c("A", "C1", "C2", "C3"), top_cm = c(0, 20, 70, 120), bottom_cm = c(20, 70, 120, 150),
      oc_pct = c(2, 0.8, 0.4, 0.2), ph_h2o = c(7.5, 7.8, 7.8, 7.6),
      clay_pct = c(12, 10, 10, 8), silt_pct = c(30, 25, 25, 20), sand_pct = c(58, 65, 65, 72),
      artefacts_pct = c(25, 30, 15, 0), artefacts_urbic_pct = c(25, 30, 15, 0),
      layer_origin = c("urban fill", "urban fill", "urban fill", NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5, 6), munsell_chroma_moist = c(2, 3, 3, 4))),
    peczniejace = mk(list(
      designation = c("Ap", "Bi", "C"), top_cm = c(0, 25, 80), bottom_cm = c(25, 80, 130),
      clay_pct = c(50, 55, 50), silt_pct = c(35, 30, 35), sand_pct = c(15, 15, 15), oc_pct = c(2, 0.8, 0.4),
      ph_h2o = c(7.0, 7.4, 7.6), slickensides = c("none", "many", "common"),
      structure_grade = c("moderate", "strong", "moderate"),
      structure_type = c("granular", "wedge-shaped", "prismatic"), cracks_width_cm = c(1, 1.5, NA),
      p_olsen_mg_kg = c(20, NA, NA), worm_holes_pct = c(10, 5, 0),
      munsell_hue_moist = "10YR", munsell_value_moist = c(3, 4, 5), munsell_chroma_moist = c(2, 2, 2))),
    czarnoziemne = mk(list(
      designation = c("Ap", "A", "ACk", "Ck"), top_cm = c(0, 28, 45, 70), bottom_cm = c(28, 45, 70, 140),
      oc_pct = c(2.2, 1.5, 0.6, 0.2), ph_h2o = c(7.0, 7.3, 7.8, 8.1),
      clay_pct = 18, silt_pct = 70, sand_pct = 12, caco3_pct = c(0, 0, 8, 18),
      secondary_carbonates_pct = c(0, 0, 3, 10),
      structure_grade = c("moderate", "moderate", "weak", "structureless"),
      structure_type = c("granular", "granular", "subangular blocky", "massive"),
      worm_holes_pct = c(30, 30, 20, 5), p_olsen_mg_kg = c(25, 15, NA, NA), boundary_distinctness = c("clear", "gradual", "gradual", NA),
      munsell_hue_moist = "10YR", munsell_value_moist = c(2, 2, 4, 6), munsell_chroma_moist = c(1, 2, 3, 3)),
      s = utils::modifyList(site, list(landform = "loess plateau", land_use = "arable"))),
    plowoziemne = mk(list(
      designation = c("Ap", "Et", "Bt1", "Bt2", "Ck"), top_cm = c(0, 28, 45, 90, 130), bottom_cm = c(28, 45, 90, 130, 160),
      oc_pct = c(1.2, 0.4, 0.3, 0.2, 0.1), ph_h2o = c(6.0, 5.8, 5.6, 6.2, 7.8),
      clay_pct = c(11, 10, 24, 22, 18), silt_pct = c(70, 72, 62, 64, 68), sand_pct = c(19, 18, 14, 14, 14),
      caco3_pct = c(0, 0, 0, 0, 5), clay_films_amount = c("none", "none", "many", "common", "none"),
      structure_grade = c("weak", "weak", "moderate", "moderate", "structureless"),
      structure_type = c("granular", "platy", "subangular blocky", "prismatic", "massive"),
      boundary_distinctness = c("abrupt", "gradual", "gradual", "gradual", NA),
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "7.5YR", "10YR"), munsell_value_moist = c(4, 6, 5, 5, 6),
      munsell_chroma_moist = c(3, 3, 4, 4, 3), munsell_value_dry = c(5, 7, 6, 6, 7),
      munsell_chroma_dry = c(3, 3, 4, 4, 4)),
      s = utils::modifyList(site, list(land_use = "arable"))),
    bielicoziemne = mk(list(
      designation = c("Ofh", "Es", "Bhs", "Bs", "C"), top_cm = c(0, 6, 20, 30, 55), bottom_cm = c(6, 20, 30, 55, 150),
      oc_pct = c(35, 0.6, 1.5, 0.6, 0.1), ph_h2o = c(3.6, 3.9, 4.2, 4.5, 4.8),
      clay_pct = c(NA, 2, 3, 3, 2), silt_pct = c(NA, 5, 6, 5, 4), sand_pct = c(NA, 93, 91, 92, 94),
      structure_type = c(NA, "single grain", "single grain", "single grain", "single grain"),
      munsell_hue_moist = c("10YR", "10YR", "5YR", "7.5YR", "10YR"), munsell_value_moist = c(2, 6, 3, 5, 6),
      munsell_chroma_moist = c(1, 1, 3, 6, 4), munsell_value_dry = c(NA, 7, 4, 6, 7), munsell_chroma_dry = c(NA, 1, 3, 6, 3)),
      s = utils::modifyList(site, list(land_use = "forest"))),
    glejoziemne = mk(list(
      designation = c("A", "Bgg", "Cgg"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 120),
      oc_pct = c(1.5, 0.4, 0.2), ph_h2o = c(6.0, 6.4, 6.8),
      clay_pct = c(12, 12, 10), silt_pct = c(40, 40, 40), sand_pct = c(48, 48, 50),
      redoximorphic_features_pct = c(0, 30, 5),
      munsell_hue_moist = c("10YR", "2.5Y", "5Y"), munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(1, 2, 1)),
      s = utils::modifyList(site, list(groundwater_kind = "observed", groundwater_depth_cm = 60, landform = "valley floor"))),
    brunatnoziemne = mk(list(
      designation = c("A", "Bw", "BC", "C"), top_cm = c(0, 25, 60, 90), bottom_cm = c(25, 60, 90, 150),
      oc_pct = c(1.5, 0.4, 0.2, 0.1), ph_h2o = c(5.0, 4.8, 5.0, 5.5),
      clay_pct = c(14, 15, 14, 14), silt_pct = c(30, 30, 30, 30), sand_pct = c(56, 55, 56, 56),
      structure_grade = c("weak", "moderate", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "massive"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 5, 5, 6), munsell_chroma_moist = c(3, 6, 4, 3)),
      s = utils::modifyList(site, list(landform = "hill slope", land_use = "forest"))),
    slabo_uksztaltowane = mk(list(
      designation = c("A", "C1", "C2"), top_cm = c(0, 15, 60), bottom_cm = c(15, 60, 150),
      oc_pct = c(0.8, 0.1, 0.05), ph_h2o = c(5.2, 5.6, 5.8),
      clay_pct = c(3, 2, 2), silt_pct = c(5, 3, 3), sand_pct = c(92, 95, 95),
      structure_type = c("granular", "single grain", "single grain"),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 6, 7), munsell_chroma_moist = c(2, 4, 3)),
      s = utils::modifyList(site, list(landform = "dune", land_use = "forest"))),
    rdzawe = mk(list(
      designation = c("A", "Bv", "BC", "C"), top_cm = c(0, 20, 60, 90), bottom_cm = c(20, 60, 90, 150),
      oc_pct = c(1.2, 0.3, 0.1, 0.05), ph_h2o = c(4.5, 5.0, 5.2, 5.4),
      clay_pct = c(3, 3, 2, 2), silt_pct = c(5, 5, 4, 3), sand_pct = c(92, 92, 94, 95), sand_grade = "medium",
      structure_grade = c("weak", "weak", "structureless", "structureless"),
      structure_type = c("granular", "subangular blocky", "single grain", "single grain"),
      munsell_hue_moist = c("10YR", "7.5YR", "10YR", "10YR"), munsell_value_moist = c(4, 5, 6, 7),
      munsell_chroma_moist = c(2, 6, 4, 4)),
      s = utils::modifyList(site, list(landform = "outwash plain", land_use = "forest"))))
}
