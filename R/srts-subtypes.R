# =============================================================================
# v0.9.509 -- the subtype of the Romanian soil taxonomy (SRTS 2012): the
# qualifiers of Table 5.3 (pp. 69-75) for each type (Table 5.2 and the keys
# 6.2, pp. 59-68, 80-88), as listed in inst/rules/ro_srts2012/subtypes.yaml.
#
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 23, pp. 68, 77, 199-200): the
# subtype is not keyed; the SRTS user picks 1 to 3 qualifiers. soilKey
# reports every qualifier of the type's list that applies, in the printed
# order, "tipic" only when no other applies, and none from outside the list.
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 24, p. 199): the development
# qualifiers that exclude each other are decided by the intermediate
# horizon (Bt argic, Bv cambic, AC with carbonates from the surface
# calcaric, else tipic); albeglosic prevails over albic; a Cernoziom without
# a Cca and no other qualifier is "tipic" with a note.
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 2): the depth prefixes of p.
# 40 (proxi 0-25, epi 25-50, endo 50-100, bati 100-200 cm) are written on
# the qualifiers that take them (Tables 5.3, 6.3, 6.4).
# =============================================================================

.srts_subtype_table <- function() {
  key <- "\001srts_subtypes"
  if (!is.null(.rules_cache[[key]])) return(.rules_cache[[key]])
  v <- yaml::read_yaml(system.file("rules", "ro_srts2012", "subtypes.yaml", package = "soilKey"))
  assign(key, v, envir = .rules_cache)
  v
}

# The depth prefix of a top depth (cm from the mineral surface), p. 40.
.srts_prefix <- function(d) {
  if (is.na(d) || !is.finite(d)) return("")
  if (d < 25) "proxi" else if (d < 50) "epi" else if (d < 100) "endo" else "bati"
}

# The bottom of the A (or of the E under it): where the vertic window starts.
.srts_solum_top <- function(x) {
  a <- .srts_a_rows(x); e <- .srts_e_rows(x)
  rows <- c(a, e)
  if (!length(rows)) 0 else max(x$db[rows], na.rm = TRUE)
}

# The value of qualifier `id` on the profile view x for type `type`: a list
# with value (TRUE / FALSE / NA) and prefix ("" or a depth prefix).
.srts_qualifier <- function(id, type, x, pedon) {
  P <- function(v, prefix = "", name = NA_character_) list(value = as.logical(v)[1L], prefix = prefix, name = name)
  run_top <- function(r) if (isTRUE(r$passed)) .srts_prefix(r$top) else ""
  a <- .srts_a_rows(x)
  k <- .srts_a_kind(x)
  switch(id,
    # -- surface horizon
    mo = P(.srts_dark_a(x, "m")$passed),
    um = P(.srts_dark_a(x, "u")$passed),
    fr = P(.srts_amf(x)),
    gr = {
      # Ame: uncoated quartz grains on the ped faces of the lower Am (p. 31),
      # or the SRTS me
      am <- .srts_dark_a(x, "m")
      if (am$passed %in% FALSE || !length(am$rows)) return(P(FALSE))
      low <- am$rows[length(am$rows)]
      ug <- .srts_num(x$h$uncoated_grains_pct, x$n)[low]
      bl <- x$h$bleached_ped_coatings[low] %||% NA
      des <- x$srts && "me" %in% x$pp[[low]]$tok
      v <- if (des || isTRUE(as.logical(bl))) TRUE else if (!is.na(ug)) ug >= 20 else if (isFALSE(as.logical(bl))) FALSE else NA
      if (is.na(v) && x$srts) v <- FALSE
      P(v)
    },
    ce = {
      # cernic (p. 70): an Am with chroma under 2, mollic colours continuing
      # into the top of the AC or B
      am <- .srts_dark_a(x, "m")
      if (am$passed %in% FALSE) return(P(FALSE))
      ch <- .srts_chroma(x)[am$rows]
      nxt <- if (length(am$rows)) .srts_below(x, am$rows[length(am$rows)]) else NA
      dk <- if (is.na(nxt)) NA else .srts_intermediate_dark(x, nxt)
      P(.srts_all(c(am$passed, .srts_lt(ch, 2), dk)))
    },
    hu = {
      # humic (p. 72): over 15-20 % humus in the upper horizon and over 8-10
      # % in the B; three-valued over the ranges
      om_a <- if (length(a)) x$om[a[1L]] else NA
      b <- which(!is.na(x$master) & x$master == "B" & x$mineral)
      om_b <- if (length(b)) x$om[b[1L]] else NA
      va <- if (is.na(om_a)) NA else if (om_a > 20) TRUE else if (om_a <= 15) FALSE else NA
      vb <- if (!length(b)) TRUE else if (is.na(om_b)) NA else if (om_b > 10) TRUE else if (om_b <= 8) FALSE else NA
      P(.srts_and(va, vb))
    },
    fo = {
      o <- x$ord[x$folic[x$ord] %in% TRUE & x$top[x$ord] < x$ms]
      th <- if (length(o)) sum(x$bot[o] - x$top[o]) else 0
      if (type == "LS") {
        nxt <- if (length(o)) .srts_below(x, o[length(o)]) else NA
        return(P(th > 10 && !is.na(nxt) && x$rock[nxt]))
      }
      P(th > 20)
    },
    # -- E and B horizons
    ab = P(.srts_albic(x, 10)),
    gl = {
      ab <- .srts_albic(x, 10)
      tv <- .srts_num(x$h$tongue_vol_pct, x$n)
      bt <- .srts_argic(x)$layers
      gl <- if (length(bt)) { t1 <- tv[bt[1L]]; if (is.na(t1)) NA else t1 >= 10 } else FALSE
      if (x$srts && any(.srts_has_v(x, "gl", TRUE))) gl <- TRUE
      P(.srts_and(ab, gl))
    },
    lv = {
      ek <- .srts_e_kind(x)
      e <- .srts_e_rows(x)
      thin_ea <- any(ek[e] %in% "a" & (x$bot[e] - x$top[e]) < 10)
      el <- any(ek[e] %in% "lv") || thin_ea
      P(.srts_and(el, .srts_or(.srts_argic(x)$passed, .srts_btna(x)$passed)))
    },
    sd = {
      e <- .srts_e_rows(x)
      P(length(e) > 0 && sum(x$bot[e] - x$top[e]) > 10)
    },
    el = P(.srts_and(.srts_argic(x)$passed, .srts_not(.srts_e_present(x)))),
    ar = P(.srts_argic(x)$passed),
    cb = P(.srts_cambic(x)$passed),
    cr = {
      bv <- .srts_cambic_rows(x); bt <- .srts_argic(x)
      if (!isTRUE(bt$passed)) return(P(if (is.na(bt$passed)) NA else FALSE))
      above <- which(bv %in% TRUE & x$top < min(x$top[bt$layers]))
      P(length(above) > 0)
    },
    ai = {
      if (isTRUE(.srts_alosol(x))) return(P(FALSE))
      bt <- .srts_argic(x)$layers
      P(.srts_any(.srts_alic_rows(x)[bt]))
    },
    la = {
      lam <- .srts_num(x$h$lamellae_cumulative_cm, x$n)
      des <- any(.srts_has_v(x, "la") | (x$srts & !is.na(x$master) & x$master == "B" & .srts_has_v(x, "l")))
      # lamellae are read in sandy B horizons only (pp. 28-29, 72): a B whose
      # clay is above 12 % is not lamelar
      b <- which(!is.na(x$master) & x$master == "B" & x$mineral)
      sandy <- .srts_any(.srts_coarse(x)[b])
      P(if (des || any(lam > 0, na.rm = TRUE)) TRUE else if (isFALSE(sandy) || !length(b)) FALSE
        else if (all(is.na(lam[x$mineral]))) NA else FALSE)
    },
    ep = {
      # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 19, p. 30): only the Bpp
      # of the SRTS notation; undecided without it
      if (x$srts) return(P(any(.srts_has_v(x, "pp"))))
      P(NA)
    },
    cp = P(.srts_bcp(x)$passed),
    fe = {
      sp <- .srts_spodic(x)$layers
      fe <- .srts_num(x$h$fe_dcb_pct, x$n); fe <- ifelse(is.na(fe), .srts_num(x$h$fe_ox_pct, x$n), fe)
      r <- ifelse(is.na(fe) | is.na(x$oc) | x$oc <= 0, NA, fe / x$oc)
      P(if (!length(sp)) FALSE else .srts_any(.srts_gt(r[sp], 6)))
    },
    ro = {
      b <- x$ord[!is.na(x$master[x$ord]) & x$master[x$ord] == "B" & x$mineral[x$ord]]
      hu <- .munsell_hue_units(x$h$munsell_hue_moist %||% rep(NA, x$n))
      if (!length(b)) return(P(FALSE))
      lo <- hu[b[length(b)]]; up <- hu[b[1L]]
      P(if (is.na(lo)) NA else if (lo > 12.5) FALSE else if (is.na(up)) NA else up <= 12.5)
    },
    rs = {
      bt <- .srts_argic(x)$layers
      hu <- .munsell_hue_units(x$h$munsell_hue_moist %||% rep(NA, x$n))
      if (!length(bt)) return(P(FALSE))
      bt <- bt[order(x$top[bt])]
      lo <- bt[length(bt)]; up <- bt[1L]
      ok <- function(i) if (is.na(hu[i]) || is.na(.srts_chroma(x)[i])) NA else (hu[i] > 12.5 && hu[i] <= 15 && .srts_chroma(x)[i] >= 3.5)
      P(.srts_and(ok(lo), ok(up)))
    },
    pl = P(.srts_abrupt(x)$semi),
    # -- carbonates
    ka = {
      # carbonates (effervescence with 1:3 HCl) from the surface or from a
      # depth above the base of the A, 50 cm at most (Table 5.3, p. 69);
      # proxicalcaric when they start within 25 cm, epicalcaric 25-50 cm
      lim <- min(50, if (length(a)) max(x$db[a]) else 25)
      r <- .srts_runs(x, .srts_carb_fine(x), min_th = 0.1, top_max = lim - 0.01)
      P(r$passed, if (isTRUE(r$passed)) .srts_prefix(r$top) else "")
    },
    ca = {
      lim <- if (isTRUE(.srts_a_coarse(x))) 200 else 125
      P(.srts_or(.srts_cca(x, top_max = lim)$passed,
                 .srts_runs(x, .srts_ge(.srts_num(x$h$carbonate_soft_pct, x$n), 5), min_th = 0.1, top_max = lim)$passed))
    },
    rk = {
      # carbonates in a C within 125 cm that is not a Cca (residual
      # carbonates, calcareous fragments or concretions)
      cc <- !is.na(x$master) & x$master == "C" & x$mineral
      ok <- .srts_and(ifelse(cc, .srts_carb_fine(x), FALSE), .srts_not(.srts_cca_rows(x)))
      P(.srts_runs(x, ok, min_th = 0.1, top_max = 125)$passed)
    },
    rz = {
      v <- .srts_v(x)[a]
      r <- x$ord[x$rock[x$ord]]
      cr <- if (length(r) && x$d[r[1L]] <= 75) .srts_calc_rock(x, r[1L]) else FALSE
      mk <- .srts_runs(x, .srts_mk_rows(x), min_th = 0.1, top_max = 75, open = FALSE)$passed
      sec <- .srts_any(c(.srts_cca(x)$passed, .srts_runs(x, .srts_secondary_rows(x), min_th = 0.1)$passed))
      P(.srts_all(c(.srts_all(.srts_gt(v, 53)), .srts_or(cr, mk), sec)))
    },
    pa = {
      am <- .srts_dark_a(x, "m")$passed
      pm <- .srts_site_chr(x, "parent_material")
      ro <- .srts_chr(x$h$rock_origin, x$n)
      txt <- c(pm, ro[x$d < 75])
      marl <- if (all(is.na(txt))) NA else any(grepl("marl|marn|calcareous clay|argil|gyps|gips|tuf", txt[!is.na(txt)]))
      ca <- .srts_num(x$h$caco3_pct, x$n)[!is.na(x$master) & x$master == "C" & x$d < 75]
      lt40 <- if (!length(ca) || all(is.na(ca))) NA else all(ca < 40, na.rm = TRUE)
      P(.srts_all(c(am, marl, lt40)))
    },
    mg = {
      ca <- .srts_num(x$h$ca_cmol, x$n); mg <- .srts_num(x$h$mg_cmol, x$n)
      ok <- ifelse(is.na(ca) | is.na(mg) | mg <= 0, NA, ca / mg < 1)
      to <- min(100, .srts_rock_depth(x))
      s <- .srts_sum_th(x, ok, 0, to)
      P(if (s[["sure"]] > to / 2) TRUE else if (s[["possible"]] > to / 2) NA else FALSE)
    },
    # -- water
    gc = {
      tmin <- if (type %in% c("SC", "SN")) 25 else 50
      r <- .srts_redox_within(x, "Gr", 125, top_min = tmin)
      P(r$passed, run_top(r))
    },
    st = {
      w <- .srts_or(.srts_redox_rows(x, "w"), .srts_redox_rows(x, "W"))
      r <- .srts_runs(x, w, min_th = 0.1, top_max = 100)
      pre <- if (isTRUE(r$passed)) {
        W <- isTRUE(.srts_redox_within(x, "W", 100)$passed)
        if (W && r$top >= 50) "endo" else paste0(.srts_prefix(r$top), "hipo")
      } else ""
      P(r$passed, pre)
    },
    cl = {
      w50 <- .srts_redox_within(x, "w", 50)$passed
      g150 <- .srts_redox_within(x, "Gox", 150)$passed
      sl <- .srts_site_num(x, "slope_pct")
      le <- .srts_site_chr(x, "landform_element")
      slope <- if (!is.na(sl)) sl >= 2 else if (!is.na(le)) grepl("slope|versant|footslope|backslope", le) else NA
      # v0.9.509 (Hugo's rules, 2026-12-09, reading R7): the text (p. 70)
      # names the slope without a number; a decision resting on the 2 %
      # limit caps the grade at C
      if (isTRUE(w50) && isTRUE(g150) && !is.na(sl))
        .srts_cap(x, "clinogleic read from a slope of 2 % or more (reading R7)")
      P(.srts_all(c(w50, g150, slope)))
    },
    tb = {
      pe <- x$peat
      r <- .srts_runs(x, pe, min_th = 20, top_max = 50, ref = "surface", open = FALSE)
      P(if (isTRUE(r$passed)) (r$bottom - r$top) <= 50 else r$passed)
    },
    to = {
      s <- .srts_num(x$h$sulfidic_s_pct, x$n); s <- ifelse(is.na(s), .srts_num(x$h$s_total_pct, x$n), s)
      ph <- .srts_num(x$h$ph_h2o, x$n); ca <- .srts_num(x$h$caco3_pct, x$n)
      ok <- .srts_and(.srts_ge(s, 0.75), .srts_and(.srts_gt(ph, 4), ifelse(is.na(ca), TRUE, ca < 3 * s)))
      if (x$srts) ok[is.na(ok) & .srts_has_v(x, "sf", TRUE)] <- TRUE
      P(.srts_runs(x, ok, min_th = 15, top_max = 125)$passed)
    },
    gs = {
      if (x$srts) return(P(any(.srts_has_v(x, "gs", TRUE))))
      P(NA)
    },
    # -- salts and sodium
    sa = P(.srts_salsodic_within(x, "sa", 50)),
    sc = {
      a1 <- .srts_salsodic_within(x, "sa_or_sc", 100)
      r <- .srts_runs(x, ifelse(is.na(.srts_salt_rows(x)), NA, .srts_salt_rows(x) %in% c("sa", "sc")), min_th = 10, top_max = 100)
      pre <- if (isTRUE(r$passed)) {
        sa <- isTRUE(.srts_salsodic_within(x, "sa", 100, top_min = 50))
        if (sa) "endo" else paste0(.srts_prefix(r$top), "hipo")
      } else ""
      # Table 5.3 p. 74: proxi-, epi-, endohiposalic or endosalic
      P(a1, "", if (nzchar(pre)) paste0(pre, "salic") else NA_character_)
    },
    na = P(.srts_salsodic_within(x, "na", 50)),
    ac = {
      r <- .srts_runs(x, ifelse(is.na(.srts_sod_rows(x)), NA, .srts_sod_rows(x) %in% c("na", "ac")), min_th = 10, top_max = 100)
      pre <- if (isTRUE(r$passed)) {
        nn <- isTRUE(.srts_salsodic_within(x, "na", 100, top_min = 50))
        if (nn) "endo" else paste0(.srts_prefix(r$top), "hipo")
      } else ""
      # Table 5.3 p. 74: proxi-, epi-, endohiponatric or endonatric
      P(r$passed, "", if (nzchar(pre)) paste0(pre, "natric") else NA_character_)
    },
    ss = P(.srts_and(.srts_salsodic_within(x, "sa_or_sc", 100), .srts_salsodic_within(x, "na_or_ac", 100))),
    so = {
      co3 <- .srts_num(x$h$soluble_salts_carbonate_pct, x$n); s <- .srts_num(x$h$soluble_salts_pct, x$n)
      # soda over 10 mg/100 g soil (0.01 %) in the first 50 cm, 10 cm thick
      soda <- ifelse(is.na(co3) | is.na(s), NA, s * co3 / 100 > 0.01)
      P(.srts_runs(x, soda, min_th = 10, top_max = 50)$passed)
    },
    # -- other
    vs = {
      z <- .srts_z_rows(x)
      t0 <- .srts_solum_top(x)
      z[!(x$d >= t0 - 0.5 & x$d < 100)] <- FALSE
      P(.srts_runs(x, z, min_th = 0.1, top_max = 100, open = FALSE)$passed)
    },
    an = {
      st <- .srts_andic_rows(x)
      if (x$srts && any(.srts_has_v(x, "an", TRUE))) return(P(TRUE))
      al <- .srts_num(x$h$al_ox_pct, x$n); fe <- .srts_num(x$h$fe_ox_pct, x$n)
      part <- .srts_ge(al + fe / 2, 1)
      full <- .srts_any(st[x$mineral])
      v <- .srts_or(full, .srts_any(part[x$mineral]))
      q <- P(v)
      q$proxy <- isTRUE(v) && !isTRUE(full)
      q
    },
    qq = {
      lim <- if (is.finite(.srts_rock_depth(x)) && .srts_rock_depth(x) <= 100) 25 else 50
      lim <- if (type == "LS") 0.1 else lim
      q <- .srts_qq_rows(x)
      q[!is.na(x$master) & !(x$master %in% c("A", "E", "B", "C"))] <- FALSE
      r <- .srts_runs(x, q, min_th = lim, top_max = 200)
      P(r$passed, run_top(r))
    },
    pr = {
      q <- .srts_runs(x, .srts_qq_rows(x), min_th = 25, top_max = 200)
      P(.srts_and(q$passed, .srts_fluvic(x)), run_top(q))
    },
    li = {
      d <- .srts_rock_depth(x)
      P(if (is.finite(d)) d > 25 & d <= 50 else if (!x$ends_on_rock && !is.na(x$deepest) && x$deepest < 50) NA else FALSE)
    },
    al = P(.srts_fluvic(x)),
    co = {
      ok <- .srts_and(ifelse(is.na(x$om), NA, x$om < 0.5), rep(.srts_origin(x, "colluv|coluv"), x$n))
      P(.srts_runs(x, ok, min_th = 50, open = FALSE)$passed)
    },
    en = {
      switch(type,
        AS = , PS = { th <- if (length(a)) sum(x$bot[a] - x$top[a]) else 0; P(th < 20) },
        SN = {
          nr <- .srts_runs(x, ifelse(is.na(.srts_sod_rows(x)), NA, .srts_sod_rows(x) == "na"), min_th = 10, top_max = 2)
          P(.srts_and(nr$passed, .srts_not(.srts_btna(x)$passed)))
        },
        LM = { om <- if (length(a)) x$om[a[1L]] else NA; P(if (is.na(om)) NA else om < 3) },
        PE = P(.srts_not(.srts_any(c(.srts_argic(x)$passed, .srts_cambic(x)$passed)))),
        P(NA))
    },
    di = {
      if (type == "LS") { cr <- .srts_calc_rock(x, x$ord[x$rock[x$ord]][1L]); if (isTRUE(cr)) return(P(FALSE)) }
      top <- x$ord[x$mineral[x$ord] | x$peat[x$ord] %in% TRUE][1L]
      k1 <- if (is.na(top)) NA else .srts_eudi(x)[top]
      P(if (is.na(k1)) NA else k1 == "di")
    },
    eu = {
      if (type == "LS") { cr <- .srts_calc_rock(x, x$ord[x$rock[x$ord]][1L]); if (isTRUE(cr)) return(P(FALSE)) }
      top <- x$ord[x$mineral[x$ord] | x$peat[x$ord] %in% TRUE][1L]
      k1 <- if (is.na(top)) NA else .srts_eudi(x)[top]
      P(if (is.na(k1)) NA else k1 == "eu")
    },
    te = {
      m <- x$mineral & !(x$peat %in% TRUE)
      P(.srts_runs(x, m, min_th = 30.01, top_max = 70, ref = "surface", open = FALSE)$passed)
    },
    # -- anthropic
    ho = P(.srts_ant_paths(x)$hortic),
    aq = P(.srts_ant_paths(x)$anthraquic),
    ad = P(.srts_ant_paths(x)$aric),
    er = P(.srts_ant_paths(x)$erosion),
    dc = P(.srts_ant_paths(x)$stripping),
    ru = {
      r <- .srts_runs(x, .srts_and(.srts_anthro_rows(x), .srts_qq_rows(x)), min_th = 30, top_max = 25, open = FALSE)
      P(r$passed, run_top(r))
    },
    ur = P(.srts_any(.srts_gt(.srts_num(x$h$artefacts_urbic_pct, x$n), 35))),
    ga = P(.srts_any(as.logical(x$h$artefacts_organic %||% rep(NA, x$n)))),
    re = P(.srts_any(.srts_gt(.srts_num(x$h$soil_gas_ch4_co2_pct, x$n), 0))),
    sl = {
      am <- .srts_chr(x$h$anthropic_material, x$n)
      P(if (all(is.na(am))) NA else any(grepl("spoil|mine|industr|techno", am, na.rm = TRUE)))
    },
    mi = {
      lo <- .srts_chr(x$h$layer_origin, x$n)
      P(if (all(is.na(lo))) NA else any(grepl("mix", lo, na.rm = TRUE)))
    },
    ct = {
      am <- .srts_anthro_rows(x)
      first <- x$ord[am[x$ord] %in% TRUE][1L]
      th <- if (is.na(first)) 0 else x$d[first]
      P(if (th >= 15) TRUE else if (th < 5) FALSE else NA)
    },
    ap = {
      th <- .srts_num(x$h$technic_hardmaterial_pct, x$n)
      ok <- .srts_ge(th, 95)
      r <- .srts_runs(x, ok, min_th = 0.1, top_max = 150, open = FALSE)
      P(r$passed, run_top(r))
    },
    ek = {
      th <- .srts_num(x$h$technic_hardmaterial_pct, x$n)
      lc <- .srts_num(x$h$lateral_cover_pct, x$n)
      ok <- .srts_and(.srts_ge(th, 95), ifelse(is.na(lc), NA, lc > 90))
      P(.srts_runs(x, ok, min_th = 0.1, top_max = 4, open = FALSE)$passed)
    },
    ti = P(NA),
    P(NA))
}

# The subtype of a classified profile: adds one levels row per qualifier
# that applies, sets res$name and res$qualifiers.
.srts_add_subtypes <- function(res, pedon) {
  lv <- res$levels
  if (is.null(lv) || !nrow(lv) || !any(lv$level == "types")) return(res)
  type <- lv$code[lv$level == "types"][1L]
  type_name <- lv$name[lv$level == "types"][1L]
  x <- .srts_x(pedon)
  tb <- .srts_subtype_table()
  ids <- as.character(unlist(tb$types[[type]]))
  if (!length(ids)) return(res)
  qs <- lapply(ids, function(i) {
    if (i == "ti") return(list(value = NA, prefix = ""))
    tryCatch(.srts_qualifier(i, type, x, pedon), error = function(e) list(value = NA, prefix = ""))
  })
  names(qs) <- ids
  vals <- vapply(qs, function(q) as.logical(q$value)[1L], NA)
  pre <- vapply(qs, function(q) as.character(q$prefix %||% "")[1L], "")
  over <- vapply(qs, function(q) as.character(q$name %||% NA_character_)[1L], "")
  notes <- character(0)
  # item 24: the development qualifiers that exclude each other
  dev <- as.character(unlist(tb$development[[type]]))
  if (length(dev)) {
    if (all(c("ka", "cb", "ar") %in% dev) || identical(dev, c("ka", "cb"))) {
      keep <- if (isTRUE(vals[["ar"]] %||% FALSE)) "ar" else if (isTRUE(vals[["cb"]] %||% FALSE)) "cb"
              else if (isTRUE(vals[["ka"]])) "ka" else character(0)
      for (d in setdiff(dev, keep)) if (isTRUE(vals[[d]])) vals[[d]] <- FALSE
    }
    if (identical(dev, c("ab", "gl")) && isTRUE(vals[["gl"]])) vals[["ab"]] <- FALSE
    if (identical(dev, c("el", "ab", "cr"))) {
      keep <- if (isTRUE(vals[["el"]])) "el" else if (isTRUE(vals[["cr"]])) "cr" else if (isTRUE(vals[["ab"]])) "ab" else character(0)
      for (d in setdiff(dev, keep)) if (isTRUE(vals[[d]])) vals[[d]] <- FALSE
    }
  }
  others <- vals[ids != "ti"]
  if ("ti" %in% ids) {
    vals[["ti"]] <- if (any(others %in% TRUE)) FALSE else if (any(is.na(others))) NA else TRUE
    if (type %in% c("CZ", "KZ") && isTRUE(vals[["ti"]]) && !isTRUE(.srts_cca(x)$passed))
      notes <- c(notes, sprintf("%s tipic without a Cca (secondary carbonates only): tipic given with this note (item 24).", type))
  }
  qn <- tb$qualifiers
  nm <- function(i) if (!is.na(over[[i]])) over[[i]] else paste0(pre[[i]], qn[[i]])
  on <- ids[vals %in% TRUE]
  code <- paste0(type, if (length(on)) paste(on, collapse = "-") else "")
  full <- paste(c(type_name, vapply(on, nm, "")), collapse = " ")
  if (length(on)) {
    add <- data.frame(level = "subtypes", code = paste0(type, on), name = vapply(on, nm, ""), stringsAsFactors = FALSE)
    for (cn in setdiff(names(lv), names(add))) add[[cn]] <- NA_character_
    res$levels <- rbind(lv, add[, names(lv), drop = FALSE])
  }
  status <- data.frame(id = ids, code = paste0(type, ids), name = vapply(ids, function(i) qn[[i]], ""),
                       value = unname(vals), named_as = vapply(ids, nm, ""), stringsAsFactors = FALSE)
  res$name <- full
  res$qualifiers <- list(subtype = on, subtype_code = code, status = status,
                         andic_proxy = "an" %in% on && isTRUE(qs[["an"]]$proxy))
  und <- ids[is.na(vals)]
  if (length(und))
    res$warnings <- c(res$warnings, sprintf("Undecided qualifiers of %s: %s.", type,
                                            paste(vapply(und, function(i) qn[[i]], ""), collapse = ", ")))
  if (type == "AT" && any(c("ad", "er", "dc") %in% on))
    notes <- c(notes, "The aric, erodic and decopertic Antrosols also take the name of the soil left (aric-cernic, erodic-cambic ...); soilKey does not key that soil (p. 70).")
  res$warnings <- c(res$warnings, notes)
  res
}
