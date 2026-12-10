# =============================================================================
# v0.9.502 -- the subtypes (podtypy) and varieties (odmiany) of the Polish
# soil classification (Systematyka gleb Polski, 6th ed., 2019; SGP6): the
# lists of the key (pp. 55-70), the naming rules (pp. 15-16) and the
# varieties of chapter 5 (pp. 73-77). The names and kinds are read from
# inst/rules/sgp6/subtypes.yaml and varieties.yaml.
#
# Naming (p. 15-16): at most two subtypes, in the order of the type's list;
# "typowe" only when no other subtype holds, never combined; a priority
# subtype (marked * in the key) replaces the type name and is not combined
# with another priority subtype; a subtype that collides with one already
# named is dropped (item 4: the table "exclusive" of subtypes.yaml); a third
# and later subtype goes first among the varieties.
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 4): the exclusive pairs are the
# table of subtypes.yaml, read from the definitions.
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 5): in the brown soils (BB) the
# subtype b contains kw; only "zbielicowane" is named.
# =============================================================================

.sgp6_tables <- function() {
  key <- "\001sgp6_tables"
  if (!is.null(.rules_cache[[key]])) return(.rules_cache[[key]])
  f <- function(n) yaml::read_yaml(system.file("rules", "sgp6", n, package = "soilKey"))
  v <- list(sub = f("subtypes.yaml"), var = f("varieties.yaml"))
  assign(key, v, envir = .rules_cache)
  v
}


# ---- shared readings of the subtypes ------------------------------------------

# Water table within 100 cm at least periodically (item 34): site
# groundwater_depth_cm; "none observed" or a deeper record is FALSE; nothing
# recorded is undecided.
.sgp6_water_table_100 <- function(x) {
  d <- suppressWarnings(as.numeric(x$site$groundwater_depth_cm %||% NA))[1L]
  k <- tolower(as.character(x$site$groundwater_kind %||% NA)[1L])
  if (!is.na(d)) return(d <= 100)
  if (!is.na(k) && grepl("none", k)) return(FALSE)
  NA
}

# Permanently under 10-150 cm of water (pw).
.sgp6_under_water <- function(x) {
  w <- suppressWarnings(as.numeric(x$site$water_table_cm_above_surface %||% NA))[1L]
  if (!is.na(w)) return(w >= 10 && w <= 150)
  if (isTRUE(as.logical(x$site$subaqueous %||% NA))) return(NA)
  FALSE
}

# No A horizon (bi, sbi): no mineral A row; undecided without designations.
.sgp6_no_a <- function(x) {
  if (all(is.na(x$master))) return(NA)
  !any(!is.na(x$master) & x$master == "A" & x$mineral & !x$p$b)
}

# An illuvial Bs (Bhs) 2.5 cm thick or more: a B row with an s suffix (not
# Bt), or spodik rows.
.sgp6_bs <- function(x, pedon) {
  bs <- !is.na(x$master) & x$master == "B" & x$p$s & !x$p$t
  ok <- bs | .sgp6_spodik_rows(x, pedon) %in% TRUE
  isTRUE(.sgp6_runs(x, ok, min_th = 2.5, open = FALSE)$passed)
}

# AE or albik.
.sgp6_ae_or_albik <- function(x, min_albik = 1) {
  ae <- any(x$p$masters %in% c("AE") & !x$p$b)
  if (ae) return(TRUE)
  .sgp6_albik(x, min_th = min_albik)$passed
}

# Subtype b (zbielicowane): (AE or albik) and a Bs of 2.5 cm; `or_albik10`:
# or an albik 10 cm thick.
.sgp6_b_sub <- function(x, pedon, or_albik10 = FALSE) {
  a <- .sgp6_and(.sgp6_ae_or_albik(x), .sgp6_bs(x, pedon))
  if (or_albik10) a <- .sgp6_or(a, .sgp6_albik(x, 10)$passed)
  a
}

# pHw in 25-100 cm (or to rock) below 4.7: "all", "part" or "none" of the
# thickness, as c(sure_below, possible_below, covered).
.sgp6_ph47 <- function(x) {
  ph <- .sgp6_ph(x)
  r0 <- .sgp6_ref(x, "ms")
  rk <- x$ord[(x$rock | x$tech)[x$ord]][1L]
  to <- if (!is.na(rk)) min(100, x$top[rk] - r0) else 100
  if (to <= 25) return(list(all = NA, part = NA, none = NA))
  below <- .sgp6_sum_th(x, ifelse(is.na(ph), NA, ph < 4.7), 25, to)
  above <- .sgp6_sum_th(x, ifelse(is.na(ph), NA, ph >= 4.7), 25, to)
  need <- to - 25
  all <- if (below[["sure"]] >= need - 1e-6) TRUE else if (below[["possible"]] >= need - 1e-6) NA else FALSE
  none <- if (above[["sure"]] >= need - 1e-6) TRUE else if (above[["possible"]] >= need - 1e-6) NA else FALSE
  part <- .sgp6_and(.sgp6_not(all), .sgp6_not(none))
  list(all = all, part = part, none = none)
}

# No carbonates to 100 cm (wy): CaCO3 0 or no effervescence in every row to
# 100 cm; undecided where not recorded or the description stops above.
.sgp6_no_carb_100 <- function(x) {
  cf <- .sgp6_carb_fine(x)
  s <- .sgp6_sum_th(x, cf, 0, 100)
  if (s[["sure"]] > 0) return(FALSE)
  if (s[["possible"]] > 0) return(NA)
  TRUE
}

# Coarse material from the (mineral) surface to 50 cm or to rock (rm);
# `lith`: TRUE carbonate only, FALSE non-carbonate only, NULL either.
.sgp6_rm <- function(x, lith = NULL) {
  cm <- .sgp6_coarse_material(x)
  rk <- .sgp6_rock_depth(x)
  r0s <- .sgp6_ref(x, "ms")
  to <- if (!is.na(rk$depth)) min(50, rk$depth + .sgp6_ref(x, "surface") - r0s) else 50
  if (to <= 0) return(FALSE)
  s <- .sgp6_sum_th(x, cm, 0, to)
  v <- if (s[["sure"]] >= to - 1e-6) TRUE else if (s[["possible"]] >= to - 1e-6) NA else FALSE
  if (is.null(lith) || v %in% FALSE) return(v)
  first <- x$ord[cm[x$ord] %in% TRUE][1L]
  l <- if (is.na(first)) NA else .sgp6_carbonate_lith(x, first)
  .sgp6_and(v, if (is.na(l)) NA else l == lith)
}

# No histik and no murszik.
.sgp6_no_org_surface <- function(x) .sgp6_not(.sgp6_or(.sgp6_histik(x)$passed, .sgp6_murszik(x)$passed))

# Subtype tf (torfiaste): no histik or murszik, and a surface layer 20 cm
# thick with 10 % peaty plant fragments or peat (or muck) lumps: read from a
# peat composition or a peaty origin recorded in the mineral surface rows
# (a feature recorded when present).
.sgp6_tf <- function(x) {
  n <- x$n
  bot <- .sgp6_chr(x$h$peat_botanical_composition, n)
  orig <- .sgp6_fold(paste(.sgp6_chr(x$h$layer_origin, n), .sgp6_chr(x$h$field_texture, n)))
  ok <- (!is.na(bot) | grepl("peaty|torfiast|peat lumps", orig)) & x$mineral
  r <- .sgp6_runs(x, ok, min_th = 20, top_max = 0.5, open = FALSE)
  .sgp6_and(.sgp6_no_org_surface(x), r$passed)
}

# Dominant peat class in a window (fi, he, sa).
.sgp6_peat_dominant <- function(x, from = 0, to = 100) {
  pc <- .sgp6_peat_class(x)
  k <- .sgp6_organic_kind(x)
  peat <- k %in% "peat"
  th <- function(cls) .sgp6_sum_th(x, peat & pc %in% cls, from, to, ref = "os")[["sure"]]
  t <- c(fibric = th("fibric"), hemic = th("hemic"), sapric = th("sapric"))
  u <- .sgp6_sum_th(x, peat & is.na(pc), from, to, ref = "os")[["sure"]]
  out <- vapply(names(t), function(c) {
    o <- max(t[names(t) != c])
    if (t[[c]] > o + u) TRUE else if (t[[c]] + u <= o) FALSE else NA
  }, NA)
  if (all(t == 0) && u == 0) out[] <- FALSE
  list(dom = out, th = t, unknown = u)
}

# Mineral cover on the organic soil, 10 cm or more (nm, nt of OM and OT).
.sgp6_mineral_cover <- function(x) {
  if (is.na(x$os)) return(FALSE)
  above <- x$ord[x$top[x$ord] < x$os & x$mineral[x$ord]]
  th <- sum(x$thick[above], na.rm = TRUE)
  th >= 10
}

# The window below the murszik (OM): from its bottom (organic surface).
.sgp6_below_murszik <- function(x) {
  m <- .sgp6_murszik(x)
  if (isTRUE(m$passed) || is.na(m$passed)) {
    if (length(m$layers)) return(max(x$bot[m$layers]) - .sgp6_ref(x, "os"))
  }
  0
}

# The tests of the subtypes: TRUE, FALSE or NA.
.sgp6_subtype_value <- function(type, id, x, pedon) {
  gl <- function(top_max = 80) .sgp6_gley_window(x, pedon, "gley", 25, top_max)$passed
  sg <- function(top_max = 80) .sgp6_gley_window(x, pedon, "stag", 25, top_max)$passed
  areni_types <- c("AX", "PP", "BH", "BF", "BV", "SF", "SQ", "SL", "LA", "CU")
  org <- substr(type, 1, 1) == "O"
  switch(id,
    # -- organic soils
    nm = , nt = if (org) .sgp6_mineral_cover(x)
                else .sgp6_runs(x, x$organic, min_th = 30, top_max = 100, open = FALSE)$passed,
    fi = , he = , sa = {
      from <- if (type == "OM") .sgp6_below_murszik(x) else 0
      .sgp6_peat_dominant(x, from, 100)$dom[[c(fi = "fibric", he = "hemic", sa = "sapric")[[id]]]]
    },
    gy = if (type == "OJ") {
      k <- .sgp6_organic_kind(x)
      g <- .sgp6_org_th(x, "gyttja", 0, 1000); a <- .sgp6_sum_th(x, x$organic, 0, 1000, ref = "os")
      if (g[["sure"]] > a[["possible"]] / 2) TRUE else if (g[["possible"]] > a[["sure"]] / 2) NA else FALSE
    } else { g <- .sgp6_org_th(x, "gyttja", 0, 100, ref = if (org) "os" else "ms"); if (g[["sure"]] >= 30) TRUE else if (g[["possible"]] >= 30 && any(is.na(.sgp6_organic_kind(x)))) NA else FALSE },
    ml = if (type == "OJ") {
      g <- .sgp6_org_th(x, "mul", 0, 1000); a <- .sgp6_sum_th(x, x$organic, 0, 1000, ref = "os")
      if (g[["sure"]] > a[["possible"]] / 2) TRUE else if (g[["possible"]] > a[["sure"]] / 2) NA else FALSE
    } else if (type == "GG") {
      hs <- .sgp6_histik(x)
      if (hs$passed %in% FALSE) FALSE else {
        k <- .sgp6_organic_kind(x)[hs$layers]; th <- x$thick[hs$layers]
        if (sum(th[k %in% "mul"]) > sum(th) / 2) TRUE else if (sum(th[k %in% "mul" | is.na(k)]) > sum(th) / 2) NA else FALSE
      }
    } else { g <- .sgp6_org_th(x, "mul", 0, 100); if (g[["sure"]] >= 30) TRUE else FALSE },
    p = { a <- .sgp6_sum_th(x, x$organic, 0, 1000, ref = "os"); if (a[["possible"]] <= 50) TRUE else if (a[["sure"]] <= 50 && !x$ends_on_rock) NA else FALSE },
    mu = if (type %in% c("OT", "OJ")) { m <- .sgp6_murszik(x); if (isTRUE(m$passed)) (m$bottom - m$top) < 30 else m$passed }
         else .sgp6_murszik(x)$passed,
    pw = .sgp6_under_water(x),
    to = if (type == "OJ") { g <- .sgp6_org_th(x, "peat", 0, 100); if (g[["sure"]] >= 30) TRUE else if (g[["possible"]] >= 30) NA else FALSE }
         else if (type == "GG") {
           hs <- .sgp6_histik(x)
           if (hs$passed %in% FALSE) FALSE else {
             k <- .sgp6_organic_kind(x)[hs$layers]; th <- x$thick[hs$layers]
             if (sum(th[k %in% "peat"]) > sum(th) / 2) TRUE else if (sum(th[k %in% "peat" | is.na(k)]) > sum(th) / 2) NA else FALSE
           }
         } else .sgp6_histik(x)$passed,
    sk = if (type == "OE") {
      run <- .sgp6_runs(x, x$organic, min_th = 0.1, top_max = 0.5, ref = "surface", open = FALSE)
      b <- if (length(run$layers)) .sgp6_below(x, run$layers[length(run$layers)]) else NA
      !is.na(b) && x$rock[b]
    } else { rk <- .sgp6_rock_depth(x); if (is.na(rk$depth) || rk$depth > 10) FALSE else .sgp6_not(rk$lith) },
    rm = if (type == "OE") {
      cm <- .sgp6_coarse_material(x); any(cm %in% TRUE | (x$organic %in% TRUE & .sgp6_num(x$h$coarse_fragments_pct, x$n) > 60))
    } else if (type == "SI") .sgp6_rm(x, lith = FALSE) else .sgp6_rm(x),
    re = {
      rk <- .sgp6_rock_depth(x); cm <- which(.sgp6_coarse_material(x))
      l <- c(if (!is.na(rk$row)) rk$lith, vapply(cm, function(i) .sgp6_carbonate_lith(x, i), NA))
      if (!length(l)) FALSE else .sgp6_any(l)
    },
    # -- anthropogenic soils
    ho = .sgp6_hortik(x, 30)$passed,
    an = .sgp6_antrik(x, 30)$passed,
    rg = .sgp6_deep_mixing(x, agri = TRUE)$passed,
    ek = { b <- .sgp6_barrier(x, 5); r0 <- .sgp6_ref(x, "surface")
           t <- x$ord[x$tech[x$ord]][1L]
           !is.na(t) && x$top[t] - r0 <= 5 && !b$building },
    ur = , `in` = {
      am <- .sgp6_artefact_means(x)
      art <- if (am[["all"]] >= 20 || am[["reactive_lo"]] >= 10) TRUE else if (am[["reactive_hi"]] >= 10) NA else FALSE
      u <- sum(.sgp6_num(x$h$artefacts_urbic_pct, x$n) * x$thick, na.rm = TRUE)
      i <- sum((.sgp6_num(x$h$artefacts_industrial_pct, x$n) + 0) * x$thick, na.rm = TRUE)
      dom <- if (u == 0 && i == 0) NA else if (id == "ur") u > i else i >= u
      .sgp6_and(art, dom)
    },
    ed = { b <- .sgp6_barrier(x, 100); r0 <- .sgp6_ref(x, "surface")
           t <- x$ord[x$tech[x$ord]][1L]
           b$building && !is.na(t) && x$top[t] - r0 >= 1 && x$top[t] - r0 <= 30 },
    ko = { b <- .sgp6_barrier(x, 100)
           if (!isTRUE(b$passed) || is.na(b$depth)) FALSE else b$depth > (if (b$building) 30 else 5) },
    ag = { bar <- isTRUE(.sgp6_barrier(x, 100)$passed); f <- .sgp6_deep_fill(x)
           mixed_cm <- suppressWarnings(as.numeric(x$site$mechanical_mixing_depth_cm %||% NA))[1L]
           sum_ok <- f$fill_cm > 0 && !is.na(mixed_cm) && f$fill_cm + mixed_cm > 50
           .sgp6_and(.sgp6_or(f$passed, sum_ok), !bar) },
    tu = { am <- .sgp6_artefact_means(x)
           .sgp6_and(.sgp6_deep_mixing(x)$passed, am[["all"]] < 20 && !isTRUE(.sgp6_barrier(x, 100)$passed)) },
    h = .sgp6_h_subtype(x, areni = type %in% areni_types),
    gg = gl(80),
    og = sg(80),
    # -- swelling and chernozemic soils
    cz = .sgp6_mollic(x, "mollik", 30)$passed,
    ms = { a <- .sgp6_arenimurszik(x, 30); if (is.na(a$oc30)) NA else a$oc30 < 6 },
    rd = switch(type,
      PP = { a <- .sgp6_argik(x); s <- .sgp6_siderik(x, pedon)
             if (isTRUE(s$passed) && length(a$layers)) s$top < a$top else if (s$passed %in% FALSE) FALSE else NA },
      SN = .sgp6_siderik(x, pedon, min_th = 0.1, structure = FALSE)$passed,
      CF = , BF = .sgp6_or(.sgp6_siderik(x, pedon)$passed, .sgp6_varied_b(x, mixed_sandy = type == "CF")),
      .sgp6_siderik(x, pedon)$passed),
    bc = .sgp6_spodik(x, pedon)$passed,
    ru = .sgp6_ruda(x)$passed,
    pm = .sgp6_and(gl(50), .sgp6_water_table_100(x)),
    br = if (type %in% c("SQ", "SY")) {
      bb <- any(!is.na(x$master) & x$master == "B" & !x$p$b & x$mineral)
      bb && !isTRUE(.sgp6_kambik(x, pedon)$passed)
    } else if (type == "PP") {
      k <- .sgp6_kambik(x, pedon); a <- .sgp6_argik(x)
      if (isTRUE(k$passed) && length(a$layers)) k$top < a$top else if (k$passed %in% FALSE) FALSE else NA
    } else .sgp6_kambik(x, pedon)$passed,
    li = { lc <- .sgp6_limnic_carbonate(x, if (type == "SR") 40.0001 else 40)
           if (type == "SR") .sgp6_runs(x, lc, min_th = 30, top_max = 30)$passed
           else .sgp6_runs(x, lc, min_th = 30, top_max = .sgp6_humus_thickness(x)[["thick"]] + 0.5)$passed },
    mt = if (type == "CD") .sgp6_arenimurszik(x, 30, texture = FALSE)$passed
         else if (type == "SN") .sgp6_arenimurszik(x, 20)$passed
         else .sgp6_and(.sgp6_no_org_surface(x), .sgp6_arenimurszik(x, 20)$passed),
    wy = if (type == "BB") .sgp6_ph47(x)$part else .sgp6_no_carb_100(x),
    il = .sgp6_argik(x, top_max = 100)$passed,
    v = .sgp6_runs(x, .sgp6_vertic_rows(x), min_th = 25, top_max = 100)$passed,
    ck = .sgp6_kalcik(x, top_max = 100)$passed,
    um = .sgp6_mollic(x, "umbrik", 30)$passed,
    # -- luvisolic soils
    er = { a <- .sgp6_argik(x)
           if (!isTRUE(a$passed)) a$passed else {
             ab <- .sgp6_above(x, a$layers[1L])
             if (is.na(ab)) TRUE else (.sgp6_humus_rows(x)[ab] %in% TRUE) || x$ap[ab] } },
    dw = .sgp6_dw(x),
    ll = { a <- .sgp6_argik(x); if (!isTRUE(a$passed)) a$passed else isTRUE(a$lamellae) },
    b = switch(type,
      BB = .sgp6_and(.sgp6_ph47(x)$all, .sgp6_b_sub(x, pedon, or_albik10 = TRUE)),
      BV = , SN = , SY = .sgp6_b_sub(x, pedon, or_albik10 = TRUE),
      .sgp6_b_sub(x, pedon)),
    zc = { a <- .sgp6_argik(x); if (!isTRUE(a$passed)) a$passed else .sgp6_tongues(x, a) },
    # -- podzolic soils
    bi = .sgp6_and(.sgp6_no_a(x), .sgp6_e_albik(x)),
    gbi = .sgp6_all(c(.sgp6_no_a(x), .sgp6_e_albik(x), gl(80))),
    gb = gl(80),
    sbi = .sgp6_and(.sgp6_no_a(x), .sgp6_stagno(x, pedon)),
    sb = .sgp6_stagno(x, pedon),
    tf = .sgp6_tf(x),
    or = any(.sgp6_orsztyn_rows(x, pedon)),
    sy = { al <- .sgp6_albik(x)$passed
           sp <- .sgp6_spodik(x, pedon)
           if (!isTRUE(sp$passed)) sp$passed else {
             ab <- .sgp6_above(x, sp$layers[1L])
             .sgp6_and(.sgp6_not(al), !is.na(ab) && !is.na(x$master[ab]) && x$master[ab] == "A") } },
    # -- gleyic soils
    eg = .sgp6_epigley(x, pedon),
    am = { st <- .sgp6_gley_window(x, pedon, "stag", 0.1, 25, min_area = 50)
           if (st$passed %in% FALSE || !length(st$layers)) FALSE else {
             b <- .sgp6_below(x, st$layers[length(st$layers)])
             .sgp6_and(st$passed, if (is.na(b)) NA else .sgp6_redox(x, pedon)$gley[b]) } },
    # -- brown soils
    pa = .sgp6_pararendzina(x, exclude_limnic = type == "SR"),
    w = .sgp6_ph47(x)$none,
    kw = .sgp6_ph47(x)$all,
    rb = .sgp6_rb(x, pedon),
    # -- weakly developed soils
    rs = { rk <- .sgp6_rock_depth(x); if (is.na(rk$depth) || rk$depth > 10) FALSE else rk$lith },
    rr = .sgp6_rm(x, lith = TRUE),
    md = mady_sgp6(pedon, max_top = 50)$passed,
    lu = { rk <- .sgp6_rock_depth(x)
           .sgp6_and(is.na(rk$depth) || rk$depth > 10, .sgp6_not(.sgp6_rm(x))) },
    bt = .sgp6_folik(x)$passed,
    t = NA,
    NA)
}

# An E horizon that meets the albik (bi, gbi).
.sgp6_e_albik <- function(x) {
  e <- !is.na(x$master) & x$master == "E"
  ok <- .sgp6_albik_rows(x) & e
  .sgp6_any(ok[e])
}

# Stagnic gley and reducing conditions in the albik over a slowly permeable
# layer (sbi, sb), item 33.
.sgp6_stagno <- function(x, pedon) {
  alb <- .sgp6_albik_rows(x)
  rd <- .sgp6_redox(x, pedon)
  red <- .sgp6_reducing(x, pedon)
  rows <- which(alb %in% TRUE)
  if (!length(rows)) return(if (any(is.na(alb))) NA else FALSE)
  ok <- .sgp6_and(rd$stag[rows], red[rows])
  slow <- .sgp6_slow_permeable(x, .sgp6_argik_rows(x))
  below <- x$ord[x$top[x$ord] >= max(x$bot[rows]) - 0.5]
  sl <- .sgp6_any(slow[below])
  .sgp6_and(.sgp6_any(ok), sl)
}

# Epigley (eg): stagnic gley and reducing conditions over a slowly permeable
# layer, with no gley or stagnic gley below it.
.sgp6_epigley <- function(x, pedon) {
  rd <- .sgp6_redox(x, pedon)
  red <- .sgp6_reducing(x, pedon)
  slow <- .sgp6_slow_permeable(x, .sgp6_argik_rows(x))
  st <- .sgp6_and(rd$stag, red)
  s_rows <- which(slow %in% TRUE)
  if (!length(s_rows)) return(if (any(is.na(slow))) NA else FALSE)
  i <- x$ord[x$ord %in% s_rows][1L]
  above <- x$ord[x$bot[x$ord] <= x$top[i] + 0.5 & x$top[x$ord] < x$top[i]]
  below <- x$ord[x$top[x$ord] >= x$bot[i] - 0.5]
  a <- .sgp6_any(st[above])
  b <- .sgp6_not(.sgp6_any(.sgp6_or(rd$gley[below], rd$stag[below])))
  if (!length(below)) b <- NA
  .sgp6_and(a, b)
}

# PP dw (dwudzielne): a surface sand layer (pl, ps, pg) 50 cm thick, and at
# least a doubling of clay within 5 cm at its contact with an argik not
# made of lamellae (the boundary abrupt or clear; undecided when not
# recorded).
.sgp6_dw <- function(x) {
  a <- .sgp6_argik(x)
  if (!isTRUE(a$passed)) return(a$passed)
  if (isTRUE(a$lamellae)) return(FALSE)
  sand <- .sgp6_tex_in(x, .SGP6_SANDS)
  s <- .sgp6_sum_th(x, sand, 0, a$top)
  if (a$top < 50) return(FALSE)
  sand_ok <- if (s[["sure"]] >= a$top - 1e-6) TRUE else if (s[["possible"]] >= a$top - 1e-6) NA else FALSE
  i <- a$layers[1L]; ab <- .sgp6_above(x, i)
  cl <- .sgp6_num(x$h$clay_pct, x$n)
  dbl <- if (is.na(ab) || is.na(cl[i]) || is.na(cl[ab])) NA else cl[i] >= 2 * cl[ab]
  bd <- if (is.na(ab)) NA_character_ else .sgp6_chr(x$h$boundary_distinctness, x$n)[ab]
  sharp <- if (is.na(bd)) NA else grepl("abrupt|sharp|clear|ostr|wyra", bd)
  .sgp6_all(c(sand_ok, dbl, sharp))
}

# A B whose sub-horizons differ in texture (CF rd, BF rd): sandy and finer B
# rows; for CF the thickness-weighted texture of the B rows falls in the
# sands.
.sgp6_varied_b <- function(x, mixed_sandy = FALSE) {
  b <- which(!is.na(x$master) & x$master == "B" & !x$p$b & x$mineral)
  if (length(b) < 2L) return(FALSE)
  sandy <- .sgp6_tex_in(x, .SGP6_SANDS)[b]
  varied <- .sgp6_and(.sgp6_any(sandy), .sgp6_any(!sandy))
  if (!mixed_sandy) return(varied)
  w <- x$thick[b]
  f <- function(v) { v <- .sgp6_num(v, x$n)[b]; if (anyNA(v)) NA_real_ else sum(v * w) / sum(w) }
  m <- .sgp6_ptg_from_pct(f(x$h$clay_pct), f(x$h$silt_pct), f(x$h$sand_pct))
  .sgp6_and(varied, if (is.na(m)) NA else m %in% .SGP6_SANDS)
}

# Pararendzinas (pa): no carbonate or gypsum rock to 150 cm and a loose
# sedimentary parent material (SR: not limnic material, not a weathered
# carbonate rock).
.sgp6_pararendzina <- function(x, exclude_limnic = FALSE) {
  rk <- .sgp6_rock_depth(x)
  pm <- .sgp6_fold(paste(unlist(x$site$parent_material %||% NA), collapse = " "))
  loose <- grepl("loess|till|moraine|sand|gravel|loam|clay|silt|glacial|fluvio|aeolian|eolian|loose|sediment|less|glina|piasek|pyl", pm)
  no_rock <- if (!is.na(rk$depth)) (rk$depth > 150 || isFALSE(rk$lith)) else
             if (!is.na(x$deepest) && x$deepest - .sgp6_ref(x, "surface") >= 150) TRUE else if (loose) TRUE else NA
  ok <- .sgp6_and(no_rock, if (loose) TRUE else if (grepl("^na$|^$", pm)) NA else FALSE)
  if (exclude_limnic) {
    lim <- any(.sgp6_limnic_rows(x) & x$mineral)
    ok <- .sgp6_and(ok, !lim && !grepl("weathered (lime|chalk|dolom)|zwietrzelin", pm))
  }
  ok
}

# BV rb (rdzawo-brunatne): a siderik with (a) at least moderately stable
# structure, (b) loamy sand (pg), (c) fine or very fine pl / ps sand, (d) 10 %
# silt or more, or (e) layers finer than pg more than 20 cm thick to 100 cm.
.sgp6_rb <- function(x, pedon) {
  s <- .sgp6_siderik(x, pedon)
  if (!isTRUE(s$passed)) {
    fine <- .sgp6_sum_th(x, .sgp6_not(.sgp6_tex_in(x, .SGP6_SANDS)), 0, 100)
    e <- if (fine[["sure"]] > 20) TRUE else FALSE
    return(if (s$passed %in% FALSE) FALSE else .sgp6_or(NA, e))
  }
  r <- s$layers
  gr <- .sgp6_chr(x$h$structure_grade, x$n)[r]
  a <- .sgp6_any(ifelse(is.na(gr), NA, grepl("moderate|strong", gr)))
  b <- .sgp6_any(.sgp6_tex_in(x, "pg")[r])
  c <- .sgp6_any(.sgp6_and(.sgp6_tex_in(x, c("pl", "ps"))[r], .sgp6_fine_sand(x)[r]))
  si <- .sgp6_num(x$h$silt_pct, x$n)[r]
  d <- .sgp6_any(ifelse(is.na(si), NA, si >= 10))
  fine <- .sgp6_sum_th(x, .sgp6_not(.sgp6_tex_in(x, .SGP6_SANDS)), 0, 100)
  e <- if (fine[["sure"]] > 20) TRUE else if (fine[["possible"]] > 20) NA else FALSE
  .sgp6_any(c(a, b, c, d, e))
}


# ---- varieties ------------------------------------------------------------------

# The tests of the computable varieties (chapter 5): TRUE, FALSE or NA.
.sgp6_variety_value <- function(id, x, pedon, order, type, depth = 0L) {
  r0 <- .sgp6_ref(x, "ms")
  in100 <- (x$top - r0) < 100
  rd <- function() .sgp6_redox(x, pedon)
  top_of <- function(ok) { i <- x$ord[ok[x$ord] %in% TRUE][1L]; if (is.na(i)) NA_real_ else x$top[i] - r0 }
  switch(id,
    fr = any(.sgp6_fragipan_rows(x) & in100),
    pc = any(.sgp6_placik_rows(x) & in100),
    ru = .sgp6_ruda(x, top_max = 100)$passed,
    or = any(.sgp6_orsztyn_rows(x, pedon)),
    zg = any(vapply(which(x$ap), function(i) {
      b <- .sgp6_below(x, i)
      if (is.na(b)) return(FALSE)
      bd <- .sgp6_num(x$h$bulk_density_g_cm3, x$n)[b]
      (x$p$d[b] && !(x$master[b] %in% c("A", "M"))) || (!is.na(bd) && bd >= 1.65)
    }, NA)),
    sl = {
      lam <- .sgp6_num(x$h$lamellae_cumulative_cm, x$n)
      any(!is.na(lam) & lam > 0 & lam < 15 & in100) && !isTRUE(.sgp6_argik(x)$lamellae)
    },
    lw = .sgp6_runs(x, .sgp6_limnic_carbonate(x, 20), min_th = 20, top_max = 80, open = FALSE)$passed,
    ca = {
      ca <- .sgp6_num(x$h$caco3_pct, x$n); c2 <- ifelse(is.na(ca), NA, ca >= 2)
      c2[x$rock | x$tech] <- FALSE
      a <- .sgp6_sum_th(x, c2, 0, 50); b <- .sgp6_sum_th(x, c2, 0, 100)
      if (a[["sure"]] >= 10 || b[["sure"]] >= 20) TRUE else if (a[["possible"]] >= 10 || b[["possible"]] >= 20) NA else FALSE
    },
    gw = {
      ca <- .sgp6_num(x$h$caco3_pct, x$n); c2 <- ifelse(is.na(ca), NA, ca >= 2)
      c2[x$rock | x$tech] <- FALSE
      t <- top_of(c2)
      if (is.na(t)) { if (any(is.na(c2) & x$mineral)) NA else FALSE }
      else if (t > 100) { if (any(is.na(c2[in100] & x$mineral[in100]))) NA else TRUE } else FALSE
    },
    gi = if (type %in% c("CR", "BR", "SR", "SI")) {
      rk <- .sgp6_rock_depth(x)
      if (is.na(rk$depth) || rk$depth > 150) FALSE else
        if (is.na(rk$row)) NA else .sgp6_carbonate_lith(x, rk$row, .SGP6_GYPS_RE)
    } else FALSE,
    pz = if (order == "A" || type %in% c("CL", "SL")) FALSE else .sgp6_cover(x, c(10, 50)),
    bxx = if (order == "A" || type %in% c("CL", "SL")) !is.na(.sgp6_buried_type(pedon, x, depth)) else FALSE,
    cz = {
      col <- .sgp6_colour(x)
      s <- .sgp6_sum_th(x, ifelse(is.na(col$hu), NA, col$hu < 15), 0, 50)
      if (s[["sure"]] >= 50) TRUE else if (s[["possible"]] >= 50) NA else FALSE
    },
    gh = .sgp6_humus_thickness(x, transitional = FALSE)[["thick"]] > 50,
    zs = .sgp6_runs(x, .sgp6_salinity_rows(x, "saline"), 15, 85, open = FALSE)$passed,
    ss = .sgp6_runs(x, .sgp6_salinity_rows(x, "saline_sodic"), 15, 85, open = FALSE)$passed,
    sd = .sgp6_runs(x, .sgp6_salinity_rows(x, "sodic"), 15, 85, open = FALSE)$passed,
    ks = .sgp6_runs(x, .sgp6_thionic_rows(x, pedon), 15, 85, open = FALSE)$passed,
    sr = .sgp6_any(.sgp6_sulfidic_rows(x, pedon)[in100]),
    sgg = , ggg = {
      g <- rd()$gley; t <- top_of(g)
      if (is.na(t)) FALSE else if (id == "sgg") t > 80 && t <= 130 else t > 130
    },
    sog = , gog = {
      g <- rd()$stag; t <- top_of(g)
      if (is.na(t)) FALSE else if (id == "sog") t > 80 && t <= 130 else t > 130
    },
    slg = , slo = {
      z <- rd()
      mot <- .sgp6_mottled(x) & !(z$gley %in% TRUE) & !(z$stag %in% TRUE) & (x$top - r0) <= 80
      if (!any(mot)) FALSE else {
        gw <- .sgp6_water_table_100(x)
        k <- tolower(as.character(x$site$groundwater_kind %||% NA)[1L])
        if (id == "slg") { if (!is.na(gw)) gw else NA }
        else { if (!is.na(k) && grepl("perched", k)) TRUE else if (isTRUE(gw)) FALSE else NA }
      }
    },
    ns = if (order == "A") FALSE else .sgp6_sum_th(x, .sgp6_fill_rows(x), 0, 1000, ref = "surface")[["sure"]] >= 20,
    kz = {
      a30 <- .sgp6_or(.sgp6_antrik(x, 30)$passed, .sgp6_hortik(x, 30)$passed)
      a50 <- .sgp6_or(.sgp6_antrik(x, 50)$passed, .sgp6_hortik(x, 50)$passed)
      .sgp6_and(a30, .sgp6_not(a50))
    },
    az = any(.sgp6_num(x$h$artefacts_synthetic_gypsum_pct, x$n) > 0 & in100, na.rm = TRUE),
    om = , fw = {
      ws <- tolower(as.character(x$site$mire_water_supply %||% NA)[1L])
      orgish <- order == "O" || any(x$organic %in% TRUE)
      if (!orgish || is.na(ws)) FALSE else if (id == "om") grepl("rain", ws) else grepl("flowing|river", ws)
    },
    pt = if (order != "O" || type == "OE") FALSE else {
      # the organic material of the description; it may go on below a
      # description that ends in it (not on rock)
      end <- x$deepest - .sgp6_ref(x, "os")
      a <- .sgp6_sum_th(x, x$organic, 0, if (is.na(end)) 1000 else end, ref = "os")
      open_below <- !is.na(x$last) && !(x$organic[x$last] %in% FALSE) && !x$ends_on_rock
      lim <- if (type == "OT" && isTRUE(.sgp6_peat_dominant(x)$dom[["fibric"]])) 60 else 40
      if (a[["sure"]] > lim) FALSE else if (a[["possible"]] <= lim && !open_below) TRUE else NA
    },
    tw = , tp = , tn = , tnm = , tnt = , tns = , tno = .sgp6_moor_variety(x, id),
    FALSE)
}

# A mineral cover over a buried soil (pz; item 7): the depth of the first
# buried (b) row from the mineral surface within `range` (exclusive of the
# lower bound); a fluvial cover counts only over a soil of non-fluvial
# material.
.sgp6_cover <- function(x, range) {
  b <- x$ord[x$p$b[x$ord] & x$mineral[x$ord]][1L]
  if (is.na(b)) return(FALSE)
  d <- x$top[b] - .sgp6_ref(x, "ms")
  if (!(d > range[1L] && d <= range[2L])) return(FALSE)
  above <- x$ord[x$top[x$ord] < x$top[b] & x$mineral[x$ord]]
  orig <- .sgp6_fold(paste(.sgp6_chr(x$h$layer_origin, x$n)[above], collapse = " "))
  if (grepl("fluv|alluv", orig)) {
    bo <- .sgp6_fold(paste(.sgp6_chr(x$h$layer_origin, x$n)[b], collapse = " "))
    return(!grepl("fluv|alluv", bo))
  }
  TRUE
}

# The type of the buried soil (bxx, item 7): the profile from the first
# buried row down, its b suffixes dropped, keyed to the type; NA when none.
.sgp6_buried_type <- function(pedon, x, depth = 0L) {
  if (depth > 0L) return(NA_character_)
  b <- x$ord[x$p$b[x$ord] & x$mineral[x$ord]][1L]
  if (is.na(b)) return(NA_character_)
  h <- as.data.frame(pedon$horizons, stringsAsFactors = FALSE)
  keep <- which(!is.na(h$top_cm) & h$top_cm >= h$top_cm[b])
  h <- h[keep, , drop = FALSE]
  h$designation <- sub("b([0-9]*)$", "\\1", h$designation)
  p2 <- tryCatch(PedonRecord$new(site = pedon$site, horizons = data.table::as.data.table(h)), error = function(e) NULL)
  if (is.null(p2)) return(NA_character_)
  r <- tryCatch(.sgp6_classify(p2, on_missing = "silent", depth = depth + 1L), error = function(e) NULL)
  if (is.null(r) || is.null(r$levels) || !any(r$levels$level == "types")) return(NA_character_)
  tolower(r$levels$code[r$levels$level == "types"][1L])
}

# Peat-moor varieties (tw ... tno): the peat type dominant in 0-50 cm of the
# organic soil (peat_moor_type: high-moor, transitional, low-moor; the low
# moor by its plants from peat_botanical_composition: moss, sedge, reed,
# alder or wood).
.sgp6_moor_variety <- function(x, id) {
  pk <- .sgp6_organic_kind(x) %in% "peat"
  if (!any(pk)) return(FALSE)
  mt <- .sgp6_chr(x$h$peat_moor_type, x$n)
  bot <- .sgp6_chr(x$h$peat_botanical_composition, x$n)
  r0 <- .sgp6_ref(x, "os")
  t <- pmax(x$top - r0, 0); b <- pmin(x$bot - r0, 50)
  th <- ifelse(is.na(t) | is.na(b), 0, pmax(0, b - t)) * pk
  if (sum(th) <= 0) return(FALSE)
  dom <- function(lab) {
    s <- tapply(th, lab, sum)
    s <- s[!is.na(names(s))]
    if (!length(s) || sum(s) < sum(th) / 2) return(NA_character_)
    names(s)[which.max(s)]
  }
  m <- dom(mt)
  if (id %in% c("tw", "tp", "tn")) {
    want <- c(tw = "high-moor", tp = "transitional", tn = "low-moor")[[id]]
    return(if (is.na(m)) FALSE else m == want)
  }
  if (!identical(m, "low-moor")) return(FALSE)
  plant <- ifelse(is.na(bot), NA_character_,
           ifelse(grepl("moss|bryal|hypn|brown moss", bot), "tnm",
           ifelse(grepl("sedge|carex|turzyc", bot), "tnt",
           ifelse(grepl("reed|phragm|szuwar", bot), "tns",
           ifelse(grepl("alder|alnus|wood|olch|oles", bot), "tno", NA_character_)))))
  p <- dom(plant)
  !is.na(p) && p == id
}


# ---- naming ------------------------------------------------------------------------

# The subtypes and varieties of a classified profile: adds their rows to
# res$levels, sets res$name and res$qualifiers.
.sgp6_add_subtypes <- function(res, pedon, depth = 0L) {
  lv <- res$levels
  if (is.null(lv) || !nrow(lv) || !any(lv$level == "types")) return(res)
  type <- lv$code[lv$level == "types"][1L]
  order <- lv$code[lv$level == "orders"][1L]
  type_name <- lv$name[lv$level == "types"][1L]
  x <- .sgp6_x(pedon)
  # organic soils are measured from the organic surface (item 8)
  if (identical(order, "O") && !is.na(x$os)) x$ms <- x$os
  tb <- .sgp6_tables()
  lst <- tb$sub$subtypes[[type]]
  if (is.null(lst)) return(res)
  ids <- vapply(lst, function(s) s$id, "")
  vals <- vapply(ids, function(i) {
    if (i == "t") return(NA)
    v <- tryCatch(.sgp6_subtype_value(type, i, x, pedon), error = function(e) NA)
    as.logical(v)[1L]
  }, NA)
  others <- vals[ids != "t"]
  if ("t" %in% ids) vals[["t"]] <- if (any(others %in% TRUE)) FALSE else if (any(is.na(others))) NA else TRUE
  kinds <- vapply(lst, function(s) s$kind, "")
  names(kinds) <- ids
  excl <- tb$sub$exclusive$all
  clash <- function(a, b) any(vapply(excl, function(p) all(c(a, b) %in% unlist(p)), NA))
  # naming (pp. 15-16)
  prio <- NA_character_; chosen <- character(0)
  true_ids <- ids[vals %in% TRUE & ids != "t"]
  if (type == "OT") {
    pd <- .sgp6_peat_dominant(x, 0, 100)
    dom <- c(fibric = "fi", hemic = "he", sapric = "sa")[names(which(pd$dom %in% TRUE))]
    second <- c(fibric = "fi", hemic = "he", sapric = "sa")[names(which(pd$th >= 30))]
    second <- setdiff(second, dom)
    chosen <- c(if ("nt" %in% true_ids) character(0), dom,
                intersect(c("mu", "gy", "ml"), true_ids), second)
    if ("nt" %in% true_ids) prio <- "nt"
  } else {
    for (i in true_ids) {
      if (kinds[[i]] == "priority") {
        if (is.na(prio)) prio <- i
        next
      }
      if (any(vapply(c(prio[!is.na(prio)], chosen), function(j) clash(i, j), NA))) next
      chosen <- c(chosen, i)
    }
  }
  n_named <- if (is.na(prio)) 2L else 1L
  named <- utils::head(chosen, n_named)
  extra <- chosen[-seq_len(min(length(chosen), n_named))]
  if (!length(named) && is.na(prio) && isTRUE(vals["t"] %in% TRUE)) named <- "t"
  nm_of <- function(i) { s <- lst[[match(i, ids)]]; s$name }
  # varieties
  vtab <- tb$var$varieties
  vtab <- Filter(function(v) isTRUE(v$computable), vtab)
  vv <- vapply(vtab, function(v) {
    r <- tryCatch(.sgp6_variety_value(v$id, x, pedon, order, type, depth), error = function(e) NA)
    as.logical(r)[1L]
  }, NA)
  names(vv) <- vapply(vtab, function(v) v$id, "")
  # a variety that repeats a subtype already named is not given again
  for (dup in intersect(names(vv), c(prio, chosen))) vv[[dup]] <- FALSE
  # slg and slo are below the deeper gley varieties and do not combine with them
  if (any(vv[c("sgg", "ggg", "sog", "gog")] %in% TRUE)) vv[c("slg", "slo")] <- FALSE
  var_ids <- names(vv)[vv %in% TRUE]
  var_names <- vapply(var_ids, function(i) vtab[[match(i, names(vv))]]$name, "")
  if (identical(var_ids, "bxx") || "bxx" %in% var_ids) {
    bt <- .sgp6_buried_type(pedon, x, depth)
    if (!is.na(bt)) var_names[var_ids == "bxx"] <- paste0("pogrzebane b", bt)
  }
  # the name
  cap <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
  head_name <- if (!is.na(prio)) cap(nm_of(prio)) else type_name
  sub_names <- vapply(named, nm_of, "")
  in_brackets <- c(vapply(extra, nm_of, ""), var_names)
  full <- paste(c(head_name, sub_names), collapse = " ")
  if (length(in_brackets)) full <- paste0(full, " (", paste(in_brackets, collapse = ", "), ")")
  # levels rows
  add <- data.frame(level = character(0), code = character(0), name = character(0), stringsAsFactors = FALSE)
  for (i in c(prio[!is.na(prio)], named)) {
    add <- rbind(add, data.frame(level = "subtypes", code = lst[[match(i, ids)]]$code, name = nm_of(i), stringsAsFactors = FALSE))
  }
  for (i in extra) add <- rbind(add, data.frame(level = "variety", code = lst[[match(i, ids)]]$code, name = nm_of(i), stringsAsFactors = FALSE))
  for (k in seq_along(var_ids)) add <- rbind(add, data.frame(level = "variety",
      code = vtab[[match(var_ids[k], names(vv))]]$code, name = var_names[[k]], stringsAsFactors = FALSE))
  if (nrow(add)) {
    for (cn in setdiff(names(lv), names(add))) add[[cn]] <- NA_character_
    res$levels <- rbind(lv, add[, names(lv), drop = FALSE])
  }
  status <- data.frame(level = c(rep("subtype", length(ids)), rep("variety", length(vv))),
                       id = c(ids, names(vv)),
                       code = c(vapply(lst, function(s) s$code, ""), vapply(vtab, function(v) v$code, "")),
                       value = c(unname(vals), unname(vv)),
                       named = c(ids %in% c(prio, named), rep(FALSE, length(vv))) |
                               c(rep(FALSE, length(ids)), names(vv) %in% var_ids),
                       stringsAsFactors = FALSE)
  res$name <- full
  res$qualifiers <- list(subtypes = c(prio[!is.na(prio)], setdiff(named, character(0))),
                         subtypes_as_varieties = extra, varieties = var_ids, status = status)
  und <- c(ids[is.na(vals) & ids != "t"], names(vv)[is.na(vv)])
  if (length(und))
    res$warnings <- c(res$warnings, paste0("Undecided subtypes or varieties of ", type, ": ",
                                           paste(und, collapse = ", "), "."))
  res
}

# The classification of a pedon (the buried soils are keyed with depth 1, so
# their own buried soils are not).
.sgp6_classify <- function(pedon, on_missing = "silent", depth = 0L) {
  rules <- load_rules("sgp6")
  res <- classify_hierarchical("sgp6", pedon, rules = rules, on_missing = on_missing)
  if (depth == 0L) res <- .sgp6_add_subtypes(res, pedon, depth)
  res
}
