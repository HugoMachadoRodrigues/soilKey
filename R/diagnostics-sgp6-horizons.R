# =============================================================================
# v0.9.502 -- the diagnostic horizons of the Polish soil classification
# (Systematyka gleb Polski, 6th ed., 2019; SGP6), chapter 3.2, pp. 22-34,
# and the properties the key asks for (pp. 43-54). Each returns a list:
# passed (TRUE / FALSE / NA), top and bottom (cm below the mineral soil
# surface, item 8), layers, and the per-row status where useful. The key
# (R/key-sgp6.R) wraps them in DiagnosticResults.
# =============================================================================

# pH in water: 1:5 (the method of the text, p. 202), else 1:2.5, else 1:1.
.sgp6_ph <- function(x) {
  n <- x$n; h <- x$h
  v <- .sgp6_num(h$ph_h2o_1to5, n)
  v[is.na(v)] <- .sgp6_num(h$ph_h2o, n)[is.na(v)]
  v[is.na(v)] <- .sgp6_num(h$ph_h2o_1to1, n)[is.na(v)]
  v
}

# Munsell moist and dry value and chroma; the hue in units (lower = redder).
.sgp6_colour <- function(x) {
  n <- x$n; h <- x$h
  list(vm = .sgp6_num(h$munsell_value_moist, n), cm = .sgp6_num(h$munsell_chroma_moist, n),
       vd = .sgp6_num(h$munsell_value_dry, n), cd = .sgp6_num(h$munsell_chroma_dry, n),
       hue = .sgp6_chr(h$munsell_hue_moist, n),
       hu = .munsell_hue_units(h$munsell_hue_moist %||% rep(NA_character_, n)))
}

# Rows of the humus horizon (poziom prochniczny), item 19: A rows by the
# designation (A, Ah, Ap, Au, AE, AB, not buried); without a designation,
# Corg 0.6 % or more with a moist value of 4 or less. Measured data beat the
# letter: an A row with less than 0.6 % Corg and a moist value above 4 is not.
.sgp6_humus_rows <- function(x) {
  col <- .sgp6_colour(x)
  m <- x$p$masters
  a_des <- !is.na(m) & grepl("^A", m) & !x$p$b
  dat <- ifelse(is.na(x$oc) | is.na(col$vm), NA, x$oc >= 0.6 & col$vm <= 4)
  out <- ifelse(a_des, ifelse(dat %in% FALSE & !is.na(x$oc) & x$oc < 0.6, FALSE, TRUE),
         ifelse(is.na(m), dat, FALSE))
  out & x$mineral
}

# The colour criterion of the mollik (and umbrik) per row, p. 26 criterion
# 2: moist value and chroma 3 or less with a dry value 5 or less; or, in
# material of 40 % CaCO3 or more or of loamy sand or coarser, 2.5 % Corg or
# more with a moist value 5 or less and chroma 3 or less. Item 14: a dry
# value not recorded is read as the moist value plus one (flagged).
.sgp6_mollic_colour <- function(x) {
  col <- .sgp6_colour(x)
  vd <- col$vd
  est <- is.na(vd) & !is.na(col$vm)
  vd[est] <- col$vm[est] + 1
  a <- ifelse(is.na(col$vm) | is.na(col$cm), NA, col$vm <= 3 & col$cm <= 3 & vd <= 5)
  ca <- .sgp6_num(x$h$caco3_pct, x$n)
  coarse <- .sgp6_tex_in(x, c("pl", "ps", "pg"))
  cond_b <- .sgp6_or(ifelse(is.na(ca), NA, ca >= 40), coarse)
  b <- .sgp6_and(cond_b, ifelse(is.na(col$vm) | is.na(col$cm) | is.na(x$oc), NA,
                                x$oc >= 2.5 & col$vm <= 5 & col$cm <= 3))
  list(ok = .sgp6_or(a, b), dry_estimated = est)
}

# The structure criterion of the mollik (p. 26 criterion 1): not massive and
# hard or very hard when dry. Item 15: a structure not recorded does not
# block; massive with the dry consistence not recorded is undecided.
.sgp6_mollic_structure <- function(x) {
  n <- x$n
  st <- .sgp6_chr(x$h$structure_type, n)
  rr <- .sgp6_chr(x$h$rupture_resistance, n)
  rr[is.na(rr)] <- .sgp6_chr(x$h$strength_dry, n)[is.na(rr)]
  massive <- !is.na(st) & grepl("massive", st)
  hard <- ifelse(is.na(rr), NA, grepl("hard|firm|strong|rigid|extrem", rr) & !grepl("slightly|weak|soft", rr))
  ifelse(massive, .sgp6_not(hard), TRUE)
}

# The run of humus rows from the mineral soil surface that meets the colour
# (item 12): the adjoining A rows (or humus rows) from the mineral surface.
# Returns the rows of the run where the colour holds (TRUE or NA), and its
# thickness.
.sgp6_dark_run <- function(x, colour = NULL) {
  hum <- .sgp6_humus_rows(x)
  colour <- colour %||% .sgp6_mollic_colour(x)$ok
  ok <- .sgp6_and(hum, colour)
  r0 <- .sgp6_ref(x, "ms")
  rows <- integer(0); end <- r0; sure <- TRUE
  for (i in x$ord) {
    if (!x$mineral[i] && x$top[i] < r0) next
    if (is.na(x$top[i]) || x$top[i] > end + 0.5) break
    if (ok[i] %in% FALSE) break
    rows <- c(rows, i); end <- x$bot[i]
    if (is.na(ok[i])) sure <- FALSE
  }
  sure_rows <- integer(0); e2 <- r0
  for (i in rows) { if (ok[i] %in% TRUE && x$top[i] <= e2 + 0.5) { sure_rows <- c(sure_rows, i); e2 <- x$bot[i] } else break }
  list(rows = rows, thick = if (length(rows)) end - r0 else 0,
       sure_rows = sure_rows, sure_thick = if (length(sure_rows)) e2 - r0 else 0)
}

# Mollik / umbrik (pp. 26-27). kind "any" ignores the pH (order 4 asks for
# a mollik or an umbrik, which differ only by it); "mollik" needs a mean
# pHw of 5.5 or more, "umbrik" less. min_th 30; the subtypes "h" ask for 20
# with every criterion but the thickness. The means are over 0-30 cm from
# the mineral surface (item 12), or over the horizon when it is thinner.
.sgp6_mollic <- function(x, kind = c("any", "mollik", "umbrik"), min_th = 30) {
  kind <- match.arg(kind)
  mc <- .sgp6_mollic_colour(x)
  run <- .sgp6_dark_run(x, mc$ok)
  if (!length(run$rows)) return(list(passed = FALSE, top = NA_real_, bottom = NA_real_, layers = integer(0)))
  win <- min(30, run$thick)
  st <- .sgp6_mollic_structure(x)
  st_ok <- .sgp6_all(st[run$rows])
  oc_m <- .sgp6_wmean(x, x$oc, 0, win, rows = run$rows)
  oc_ok <- if (is.na(oc_m)) NA else oc_m >= 0.6
  ph_m <- .sgp6_wmean(x, .sgp6_ph(x), 0, win, rows = run$rows)
  ph_ok <- switch(kind, any = TRUE,
                  mollik = if (is.na(ph_m)) NA else ph_m >= 5.5,
                  umbrik = if (is.na(ph_m)) NA else ph_m < 5.5)
  th_ok <- if (run$sure_thick >= min_th - 1e-9) TRUE else if (run$thick >= min_th - 1e-9) NA else FALSE
  # the description stops in the run: a run reaching the bottom is open
  if (identical(th_ok, FALSE) && length(run$rows) && run$rows[length(run$rows)] == x$last && !x$ends_on_rock) th_ok <- NA
  passed <- .sgp6_all(c(th_ok, st_ok, oc_ok, ph_ok))
  if (!(passed %in% FALSE) && any(mc$dry_estimated[run$rows]))
    .sgp6_flag(x, "mollik/umbrik: dry colour not recorded, read as the moist value + 1 (item 14)")
  r0 <- .sgp6_ref(x, "ms")
  list(passed = passed, top = 0, bottom = run$thick, layers = run$rows, oc_mean = oc_m, ph_mean = ph_m)
}

# Arenimurszik (pp. 24-25): the colour and Corg of the mollik or umbrik; pl,
# ps or pg; 10 % of the sand grains uncoated and the organic matter
# separating on rubbing (item 16: uncoated_grains_pct 10 or more, or an Au /
# Apu designation in the Polish notation, is the evidence; with neither, the
# horizon is absent); aggregate structure (single grain excludes it); mean
# Corg below 12 %; 30 cm (or min_th). `texture = FALSE` drops criterion 2
# (subtypes mt "except texture"). Returns also the mean Corg of its upper 30
# cm (subtype ms: below 6 %).
.sgp6_arenimurszik <- function(x, min_th = 30, texture = TRUE) {
  n <- x$n
  mc <- .sgp6_mollic_colour(x)
  unc <- .sgp6_num(x$h$uncoated_grains_pct, n)
  au <- .sgp6_pl_only(!is.na(x$master) & x$master == "A" & x$p$u, x$pl)
  ev <- ifelse(!is.na(unc), unc >= 10, ifelse(au %in% TRUE, TRUE, ifelse(is.na(au), NA, FALSE)))
  agg <- .sgp6_aggregated(x)
  st <- .sgp6_chr(x$h$structure_type, n)
  single <- !is.na(st) & grepl("single", st)
  row_ok <- .sgp6_and(mc$ok, ev)
  if (texture) row_ok <- .sgp6_and(row_ok, .sgp6_tex_in(x, .SGP6_SANDS))
  row_ok[single] <- FALSE
  run <- .sgp6_dark_run(x, row_ok)
  if (!length(run$rows)) return(list(passed = FALSE, top = NA_real_, bottom = NA_real_, layers = integer(0), oc30 = NA_real_))
  win <- min(30, run$thick)
  oc_m <- .sgp6_wmean(x, x$oc, 0, win, rows = run$rows)
  oc_all <- .sgp6_wmean(x, x$oc, 0, run$thick, rows = run$rows)
  oc_ok <- if (is.na(oc_m) || is.na(oc_all)) NA else oc_m >= 0.6 && oc_all < 12
  th_ok <- if (run$sure_thick >= min_th - 1e-9) TRUE else if (run$thick >= min_th - 1e-9) NA else FALSE
  passed <- .sgp6_all(c(th_ok, oc_ok))
  if (!(passed %in% FALSE) && any(is.na(unc[run$rows]) & au[run$rows] %in% TRUE))
    .sgp6_flag(x, "arenimurszik: uncoated grains not recorded, read from an Au designation (item 16)")
  list(passed = passed, top = 0, bottom = run$thick, layers = run$rows, oc30 = oc_m)
}

# Phosphorus as P (mg/kg): citric-acid P from p2o5_citric_mg_kg (P2O5 x
# 0.4364, item 18), Olsen P and Mehlich-3 P.
.sgp6_p <- function(x) {
  n <- x$n
  list(cit = .sgp6_num(x$h$p2o5_citric_mg_kg, n) * 0.4364,
       ols = .sgp6_num(x$h$p_olsen_mg_kg, n), m3 = .sgp6_num(x$h$p_mehlich3_mg_kg, n))
}

# The phosphorus criterion: the methods are alternatives for one quantity,
# so the ones measured decide (TRUE if any passes); NA only when none is.
.sgp6_p_test <- function(v) if (any(v %in% TRUE)) TRUE else if (all(is.na(v))) NA else FALSE

# Traces of soil fauna (% by volume): worm holes plus biogenic aggregates;
# NA when neither is recorded (item 18).
.sgp6_fauna <- function(x) {
  n <- x$n
  w <- .sgp6_num(x$h$worm_holes_pct, n); b <- .sgp6_num(x$h$biogenic_aggregates_pct, n)
  ifelse(is.na(w) & is.na(b), NA_real_, rowSums(cbind(w, b), na.rm = TRUE))
}

# Antrik (p. 24): the colour, structure and Corg of the mollik or umbrik;
# a sharp lower boundary, or citric P above 650 or Mehlich-3 P above 430
# mg/kg (lime lumps are not recorded); fauna traces below 5 % in the 5 cm
# under the plough layer (item 18: undecided when not recorded); min_th.
.sgp6_antrik <- function(x, min_th = 30) {
  m <- .sgp6_mollic(x, "any", min_th = min_th)
  if (m$passed %in% FALSE) return(m)
  rows <- m$layers
  last <- rows[length(rows)]
  bd <- .sgp6_chr(x$h$boundary_distinctness, x$n)[last]
  sharp <- if (is.na(bd)) NA else grepl("abrupt|sharp|ostr", bd)
  p <- .sgp6_p(x)
  w <- min(30, m$bottom)
  cit <- .sgp6_wmean(x, p$cit, 0, w, rows = rows); m3 <- .sgp6_wmean(x, p$m3, 0, w, rows = rows)
  p_ok <- .sgp6_p_test(c(cit > 650, m3 > 430))
  c2 <- .sgp6_or(sharp, p_ok)
  b <- .sgp6_below(x, last)
  fa <- .sgp6_fauna(x)
  c3 <- if (is.na(b) || is.na(fa[b])) NA else fa[b] < 5
  m$passed <- .sgp6_all(c(m$passed, c2, c3))
  m
}

# Hortik (pp. 25-26): moist value and chroma 3 or less in 0-30 cm, Corg 1 %
# or more, Olsen P above 43 or Mehlich-3 P above 120 mg/kg in the upper 30
# cm, pHw 5.5 or more, fauna traces 25 % or more (item 18), min_th.
.sgp6_hortik <- function(x, min_th = 30) {
  col <- .sgp6_colour(x)
  colour <- ifelse(is.na(col$vm) | is.na(col$cm), NA, col$vm <= 3 & col$cm <= 3)
  run <- .sgp6_dark_run(x, colour)
  if (!length(run$rows)) return(list(passed = FALSE, top = NA_real_, bottom = NA_real_, layers = integer(0)))
  rows <- run$rows; w <- min(30, run$thick)
  p <- .sgp6_p(x)
  oc <- .sgp6_wmean(x, x$oc, 0, run$thick, rows = rows)
  ols <- .sgp6_wmean(x, p$ols, 0, w, rows = rows); m3 <- .sgp6_wmean(x, p$m3, 0, w, rows = rows)
  ph <- .sgp6_wmean(x, .sgp6_ph(x), 0, run$thick, rows = rows)
  fa <- .sgp6_wmean(x, .sgp6_fauna(x), 0, run$thick, rows = rows)
  th_ok <- if (run$sure_thick >= min_th - 1e-9) TRUE else if (run$thick >= min_th - 1e-9) NA else FALSE
  passed <- .sgp6_all(c(th_ok, if (is.na(oc)) NA else oc >= 1,
                        .sgp6_p_test(c(ols > 43, m3 > 120)),
                        if (is.na(ph)) NA else ph >= 5.5, if (is.na(fa)) NA else fa >= 25))
  list(passed = passed, top = 0, bottom = run$thick, layers = rows)
}

# The humus horizon of the subtypes "h" (prochniczne) and of variety gh:
# its thickness (the humus rows from the mineral surface, transitional AB
# and AE rows excluded for gh).
.sgp6_humus_thickness <- function(x, transitional = TRUE) {
  hum <- .sgp6_humus_rows(x)
  if (!transitional) hum <- hum & !(x$p$masters %in% c("AB", "AE", "AC", "BA", "EA"))
  r0 <- .sgp6_ref(x, "ms"); end <- r0; any_na <- FALSE
  for (i in x$ord) {
    if (!x$mineral[i] && x$top[i] < r0) next
    if (is.na(x$top[i]) || x$top[i] > end + 0.5) break
    if (hum[i] %in% FALSE) break
    if (is.na(hum[i])) any_na <- TRUE
    end <- x$bot[i]
  }
  c(thick = end - r0, uncertain = any_na)
}

# Subtype "h" (prochniczne): a humus horizon 30 cm or more, or 20 cm or more
# meeting mollik / umbrik (and arenimurszik where the type names it) but for
# the thickness.
.sgp6_h_subtype <- function(x, areni = TRUE) {
  th <- .sgp6_humus_thickness(x)
  if (th[["thick"]] >= 30 && !th[["uncertain"]]) return(TRUE)
  m20 <- .sgp6_mollic(x, "any", min_th = 20)$passed
  a20 <- if (areni) .sgp6_arenimurszik(x, min_th = 20)$passed else FALSE
  out <- .sgp6_or(m20, a20)
  if (th[["thick"]] >= 30) out <- .sgp6_or(out, NA)
  out
}


# ---- eluvial horizons ----------------------------------------------------------

# Albik (pp. 27-28) per row: the dry and moist colours of the text; 50 % of
# the sand grains uncoated and less humus or Fe and Al than below (item 28:
# data where measured, otherwise an E designation, Es, Et, AE, EB, is the
# evidence). Item 14: a dry colour not recorded is read as the moist value
# plus one with the moist chroma (flagged).
.sgp6_albik_rows <- function(x, eluwik = FALSE) {
  col <- .sgp6_colour(x)
  vd <- col$vd; cd <- col$cd
  est <- is.na(vd) & !is.na(col$vm)
  vd[est] <- col$vm[est] + 1; cd[is.na(cd)] <- col$cm[is.na(cd)]
  dry <- ifelse(is.na(vd) | is.na(cd), NA,
                (vd >= 7 & cd <= 3) | (vd >= 5 & vd < 7 & (if (eluwik) cd < 2 else cd <= 2)))
  moist <- ifelse(is.na(col$vm) | is.na(col$cm), NA,
                  (col$vm >= 6 & col$cm <= 4) | (col$vm >= 5 & col$cm <= 3) | (col$vm >= 4 & col$cm <= 2))
  ms <- x$p$masters
  e_des <- !is.na(ms) & (grepl("^E", ms) | ms %in% c("AE", "EB", "BE")) & !x$p$b
  unc <- .sgp6_num(x$h$uncoated_grains_pct, x$n)
  oc <- x$oc
  less_below <- vapply(seq_len(x$n), function(i) {
    b <- .sgp6_below(x, i)
    if (is.na(b)) return(NA)
    if (eluwik) {
      cl <- .sgp6_num(x$h$clay_pct, x$n)
      return(if (is.na(cl[i]) || is.na(cl[b])) NA else cl[i] < cl[b])
    }
    fe <- .sgp6_num(x$h$fe_ox_pct, x$n)
    a <- if (!is.na(oc[i]) && !is.na(oc[b])) oc[i] < oc[b] else NA
    f <- if (!is.na(fe[i]) && !is.na(fe[b])) fe[i] < fe[b] else NA
    .sgp6_or(a, f)
  }, NA)
  dat <- if (eluwik) less_below else .sgp6_and(ifelse(is.na(unc), NA, unc >= 50), less_below)
  ev <- ifelse(dat %in% TRUE, TRUE, ifelse(e_des, TRUE, dat))
  ok <- .sgp6_and(.sgp6_and(dry, moist), ev)
  # an eluvial horizon, not a humus (A) horizon (AE counts)
  ok[!is.na(ms) & grepl("^A", ms) & ms != "AE"] <- FALSE
  ok <- ok & x$mineral
  if (any(ok %in% TRUE & est)) .sgp6_flag(x, "albik/eluwik: dry colour not recorded, read from the moist colour (item 14)")
  if (any(ok %in% TRUE & is.na(dat) & e_des)) .sgp6_flag(x, "albik/eluwik: criteria 3-4 read from an E designation (item 28)")
  as.logical(ok)
}

.sgp6_albik <- function(x, min_th = 1) .sgp6_runs(x, .sgp6_albik_rows(x), min_th = min_th, open = FALSE)


# ---- argik ---------------------------------------------------------------------

# Argik rows (pp. 28-29), items 20-21: loamy sand or finer with 8 % clay or
# more; illuviation by clay films on 20 % or more of the ped faces ("many"
# or more) or clay bridges, or (an eluvial layer kept, no discontinuity)
# a clay increase over it: +4 points under 10 % clay, x 1.4 from 10 %.
# The eluvial layer is the E, AE or EB directly above the run of B rows;
# without one, the A directly above; without either, only the morphology.
.sgp6_argik_rows <- function(x) {
  .memo_value(x, "argik_rows", {
    n <- x$n; h <- x$h
    cl <- .sgp6_num(h$clay_pct, n)
    tex <- .sgp6_tex_in(x, setdiff(.SGP6_PTG, c("pl", "ps")))
    c1 <- .sgp6_and(tex, ifelse(is.na(cl), NA, cl >= 8))
    films <- .sgp6_chr(h$clay_films_amount, n)
    fcls <- .clay_films_class(.field_term(films))
    mic <- .sgp6_num(h$micromorph_argillans_pct, n)
    br <- h$clay_bridges %||% rep(NA, n)
    morph <- ifelse(!is.na(fcls) & fcls >= 4, TRUE, ifelse(!is.na(mic) & mic >= 20, TRUE,
             ifelse(br %in% TRUE, TRUE, ifelse(!is.na(fcls) | br %in% FALSE, FALSE, NA))))
    ms <- x$p$masters
    eluv <- !is.na(ms) & (grepl("^E", ms) | ms %in% c("AE", "EB"))
    a_row <- !is.na(ms) & grepl("^A", ms) & !(ms %in% c("AE"))
    incr <- rep(NA, n)
    for (i in seq_len(n)) {
      # the eluvial layer above: the first row above this one that is not a
      # B (the B rows above belong to the same illuvial run)
      j <- .sgp6_above(x, i)
      while (!is.na(j) && !is.na(x$master[j]) && x$master[j] == "B" && !eluv[j]) j <- .sgp6_above(x, j)
      if (is.na(j) || !(eluv[j] || a_row[j])) { incr[i] <- NA; next }
      if (x$p$prefix[j] != x$p$prefix[i]) { incr[i] <- NA; next }
      if (is.na(cl[i]) || is.na(cl[j])) next
      incr[i] <- if (cl[j] < 10) cl[i] - cl[j] >= 4 else cl[i] >= round(1.4 * cl[j])
    }
    # a Bt with neither films nor clay data is undecided (item 21)
    c2 <- .sgp6_or(morph, incr)
    bt <- !is.na(x$master) & x$master == "B" & x$p$t
    c2[is.na(c2) & !bt & is.na(fcls) & !(br %in% TRUE) & is.na(incr)] <- NA
    ok <- .sgp6_and(c1, c2)
    # an argik is a B (or a row with no designation)
    ok[!(is.na(ms) | grepl("B", ms))] <- FALSE
    # lamellae (pp. 45-46): their sum of 15 cm or more makes an argik row;
    # the clay of the lamellae, not of the bulk row, meets criterion 1
    lam <- .sgp6_num(h$lamellae_cumulative_cm, n)
    ok[!is.na(lam) & lam >= 15] <- TRUE
    ok[!x$mineral] <- FALSE
    as.logical(ok)
  })
}

# Argik: a run of argik rows 15 cm or more and 1/10 of the mineral material
# above it (or lamellae summing to 15 cm). Its top below the mineral surface.
.sgp6_argik <- function(x, top_max = Inf) {
  ok <- .sgp6_argik_rows(x)
  lam <- .sgp6_num(x$h$lamellae_cumulative_cm, x$n)
  r <- .sgp6_runs(x, ok, min_th = 15, top_max = top_max)
  if (isTRUE(r$passed) || is.na(r$passed)) {
    if (length(r$layers)) {
      th <- r$bottom - r$top
      if (th < r$top / 10) r$passed <- FALSE
    }
  }
  # a run made of lamellae counts by their summed thickness
  if (!isTRUE(r$passed)) {
    li <- which(!is.na(lam) & lam >= 15 & ok %in% TRUE & (x$top - .sgp6_ref(x)) <= top_max)
    if (length(li)) r <- list(passed = TRUE, layers = li[1L], top = x$top[li[1L]] - .sgp6_ref(x), bottom = x$bot[li[1L]] - .sgp6_ref(x))
  }
  r$lamellae <- length(r$layers) > 0 && any(!is.na(lam[r$layers]) & lam[r$layers] > 0 & !(.sgp6_num(x$h$clay_pct, x$n)[r$layers] %in% NA) |
                                             (.sgp6_pl_only(x$p$l & x$master %in% "B", x$pl)[r$layers] %in% TRUE))
  r
}


# ---- kalcik, kambik, siderik, rubik ---------------------------------------------

# Secondary carbonates per row: secondary_carbonates_pct (or soft carbonate
# %) recorded, or a k suffix (item 29). Returns TRUE where 5 % or more (or a
# k suffix), FALSE where recorded below, NA where not recorded.
.sgp6_sec_carb <- function(x, min_pct = 5) {
  n <- x$n
  s <- .sgp6_num(x$h$secondary_carbonates_pct, n)
  s[is.na(s)] <- .sgp6_num(x$h$carbonate_soft_pct, n)[is.na(s)]
  ifelse(!is.na(s), s >= min_pct, ifelse(x$p$k & !is.na(x$master) & x$master %in% c("B", "C", "A"), TRUE, NA))
}

# Kalcik (p. 30): 15 % CaCO3 or more and 5 % or more secondary carbonates,
# 15 cm.
.sgp6_kalcik_rows <- function(x) {
  ca <- .sgp6_num(x$h$caco3_pct, x$n)
  out <- .sgp6_and(ifelse(is.na(ca), NA, ca >= 15), .sgp6_sec_carb(x))
  out[is.na(out) & is.na(ca) & !x$p$k] <- FALSE   # neither CaCO3 nor a k: none recorded
  out & x$mineral
}
.sgp6_kalcik <- function(x, top_max = Inf) .sgp6_runs(x, .sgp6_kalcik_rows(x), min_th = 15, top_max = top_max)

# Colour comparisons with the row below and above (same discontinuity
# number), for the kambik (criterion 3a-c): TRUE when stronger chroma, lower
# value or redder hue than below; stronger chroma or redder hue than above;
# or 5 % less CaCO3 than below.
.sgp6_colour_change <- function(x) {
  col <- .sgp6_colour(x)
  ca <- .sgp6_num(x$h$caco3_pct, x$n)
  vapply(seq_len(x$n), function(i) {
    b <- .sgp6_below(x, i); a <- .sgp6_above(x, i)
    res <- c()
    if (!is.na(b) && x$p$prefix[b] == x$p$prefix[i] && x$mineral[b]) {
      res <- c(res,
        if (is.na(col$cm[i]) || is.na(col$cm[b])) NA else col$cm[i] > col$cm[b],
        if (is.na(col$vm[i]) || is.na(col$vm[b])) NA else col$vm[i] < col$vm[b],
        if (is.na(col$hu[i]) || is.na(col$hu[b])) NA else col$hu[i] < col$hu[b],
        if (is.na(ca[i]) || is.na(ca[b])) NA else ca[b] - ca[i] >= 5)
    }
    if (!is.na(a) && x$p$prefix[a] == x$p$prefix[i] && x$mineral[a] && !(.sgp6_humus_rows(x)[a] %in% NA)) {
      res <- c(res,
        if (is.na(col$cm[i]) || is.na(col$cm[a])) NA else col$cm[i] > col$cm[a],
        if (is.na(col$hu[i]) || is.na(col$hu[a])) NA else col$hu[i] < col$hu[a])
    }
    if (!length(res)) return(NA)
    .sgp6_any(res)
  }, NA)
}

# Rows that are part of a horizon the kambik and siderik exclude (criterion
# 4): the surface humus horizon, the plough layer, a mollik, umbrik, antrik,
# hortik, argik, kalcik, rubik, spodik, fragipan (item 23) or wertik.
.sgp6_excluded_rows <- function(x, pedon, which = c("kambik", "siderik")) {
  which <- match.arg(which)
  ex <- .sgp6_humus_rows(x) %in% TRUE | x$ap
  ex <- ex | (.sgp6_argik_rows(x) %in% TRUE) | (.sgp6_spodik_rows(x, pedon) %in% TRUE)
  if (which == "kambik") {
    ex <- ex | (.sgp6_kalcik_rows(x) %in% TRUE) | (.sgp6_fragipan_rows(x) %in% TRUE) |
      (.sgp6_vertic_rows(x) %in% TRUE)
  } else {
    ex <- ex | (.sgp6_albik_rows(x) %in% TRUE) | (.sgp6_albik_rows(x, eluwik = TRUE) %in% TRUE)
  }
  ex
}

# Kambik rows (pp. 30-31): gp or finer, aggregate structure (not rock
# structure) in 50 % or more (item 15: undecided when not recorded), a
# colour or carbonate change, not an excluded horizon. Rubik rows are
# excluded by the caller. `texture = FALSE` drops criterion 1 (order 8 "B
# meeting kambik except texture", item 26).
.sgp6_kambik_rows <- function(x, pedon, texture = TRUE) {
  tex <- .sgp6_tex_in(x, setdiff(.SGP6_PTG, .SGP6_SANDS))
  agg <- .sgp6_aggregated(x)
  chg <- .sgp6_colour_change(x)
  ok <- .sgp6_and(agg, chg)
  if (texture) ok <- .sgp6_and(tex, ok)
  ex <- .sgp6_excluded_rows(x, pedon, "kambik")
  ok[ex] <- FALSE
  b_like <- is.na(x$master) | x$master == "B"
  ok[!b_like] <- FALSE
  ok[!x$mineral] <- FALSE
  as.logical(ok)
}
.sgp6_kambik <- function(x, pedon, top_max = Inf) {
  ok <- .sgp6_kambik_rows(x, pedon)
  rub <- .sgp6_rubik_rows(x, pedon)
  ok[rub %in% TRUE] <- FALSE
  .sgp6_runs(x, ok, min_th = 15, top_max = top_max, open = FALSE)
}

# The colour of the parent material of a row (item 24): hue units, value,
# chroma; NULL when no C (or BC) row with the same numeral is described.
.sgp6_parent_colour <- function(x, i) {
  j <- .sgp6_parent_row(x, i)
  if (is.na(j)) return(NULL)
  col <- .sgp6_colour(x)
  list(hu = col$hu[j], vm = col$vm[j], cm = col$cm[j], hue = col$hue[j])
}

# Siderik rows (p. 32): sands pl, ps, pg; moist hue 7.5YR or 10YR, value 4-6,
# chroma 3 or more and, where the parent material has such a colour, a
# stronger chroma, lower value or redder hue than it (item 24: undecided
# when no parent material is described); pedogenic structure in > 50 %
# (item 15); not an excluded horizon. `structure = FALSE` drops criterion 3
# (subtype SN rd).
.sgp6_siderik_rows <- function(x, pedon, structure = TRUE) {
  col <- .sgp6_colour(x)
  tex <- .sgp6_tex_in(x, .SGP6_SANDS)
  hue_ok <- ifelse(is.na(col$hue), NA, grepl("^(7\\.5|10)yr$", gsub(" ", "", col$hue)))
  c2 <- .sgp6_and(hue_ok, ifelse(is.na(col$vm) | is.na(col$cm), NA, col$vm >= 4 & col$vm <= 6 & col$cm >= 3))
  vs_parent <- vapply(seq_len(x$n), function(i) {
    if (!(c2[i] %in% TRUE)) return(NA)
    pc <- .sgp6_parent_colour(x, i)
    if (is.null(pc) || is.na(pc$hue)) return(NA)
    parent_same <- grepl("^(7\\.5|10)yr$", gsub(" ", "", pc$hue)) && !is.na(pc$vm) && pc$vm >= 4 && pc$vm <= 6 && !is.na(pc$cm) && pc$cm >= 3
    if (!parent_same) return(TRUE)
    (!is.na(col$cm[i]) && col$cm[i] > pc$cm) || (!is.na(col$vm[i]) && col$vm[i] < pc$vm) ||
      (!is.na(col$hu[i]) && !is.na(pc$hu) && col$hu[i] < pc$hu)
  }, NA)
  ok <- .sgp6_and(.sgp6_and(tex, c2), vs_parent)
  if (structure) ok <- .sgp6_and(ok, .sgp6_aggregated(x))
  ex <- .sgp6_excluded_rows(x, pedon, "siderik")
  ok[ex | (.sgp6_rubik_rows(x, pedon) %in% TRUE)] <- FALSE
  ok[!(!is.na(x$master) & x$master %in% c("B")) & !is.na(x$master)] <- FALSE
  ok[!x$mineral] <- FALSE
  as.logical(ok)
}
.sgp6_siderik <- function(x, pedon, top_max = Inf, min_th = 15, structure = TRUE)
  .sgp6_runs(x, .sgp6_siderik_rows(x, pedon, structure = structure), min_th = min_th, top_max = top_max, open = FALSE)

# Rubik rows (p. 31): gp or coarser (gl excluded); hue redder than 7.5YR
# with chroma 5 or more; two hue pages redder than the parent material
# (item 25: 5 hue units; undecided when it is not described); not sod iron
# ore.
.sgp6_rubik_rows <- function(x, pedon) {
  .memo_value(x, "rubik_rows", {
    col <- .sgp6_colour(x)
    tex <- .sgp6_tex_in(x, .SGP6_GP_OR_COARSER)
    c2a <- ifelse(is.na(col$hu) | is.na(col$cm), NA, col$hu < 15 & col$cm >= 5)
    c2b <- vapply(seq_len(x$n), function(i) {
      if (!(c2a[i] %in% TRUE)) return(NA)
      pc <- .sgp6_parent_colour(x, i)
      if (is.null(pc) || is.na(pc$hu)) return(NA)
      pc$hu - col$hu[i] >= 5
    }, NA)
    ore <- .sgp6_ruda_rows(x)
    ok <- .sgp6_and(.sgp6_and(tex, c2a), c2b)
    ok[ore %in% TRUE] <- FALSE
    ok[!(!is.na(x$master) & x$master %in% c("B")) & !is.na(x$master)] <- FALSE
    if (isTRUE(x$pl)) ok[x$p$o & x$master %in% "B" & is.na(ok)] <- TRUE
    ok[!x$mineral] <- FALSE
    as.logical(ok)
  })
}
.sgp6_rubik <- function(x, pedon, top_max = Inf) .sgp6_runs(x, .sgp6_rubik_rows(x, pedon), min_th = 15, top_max = top_max, open = FALSE)

# Sod iron ore (ruda darniowa, p. 49): Fe or Fe-Mn nodules > 20 % in a layer
# of 15 cm (cemented nodules with little organic matter).
.sgp6_ruda_rows <- function(x) {
  n <- x$n
  a <- .sgp6_num(x$h$fe_mn_nodules_pct, n); b <- .sgp6_num(x$h$ferric_nodules_pct, n)
  v <- pmax(ifelse(is.na(a), -1, a), ifelse(is.na(b), -1, b))
  out <- v > 20 & (is.na(x$oc) | x$oc < 2)
  out & x$mineral
}
.sgp6_ruda <- function(x, top_max = Inf) .sgp6_runs(x, .sgp6_ruda_rows(x), min_th = 15, top_max = top_max, open = FALSE)


# ---- spodik --------------------------------------------------------------------

# Spodik rows (pp. 32-33), item 27: pHw below 5.9 (waived in cultivated
# soils: land use arable or an Ap present); Corg 0.5 % or ODOE 0.25 or more;
# and the colour with an albik directly above (path 3a), or the colour of
# 3b with cementation, cracked coatings on 10 % of the grains, Alo + 1/2 Feo
# 0.5 % and twice the layer above, or ODOE 0.25 and twice the layer above.
# Continuity of 85 % is assumed unless the horizon is recorded as patchy
# or its lower boundary broken.
.sgp6_spodik_rows <- function(x, pedon) {
  .memo_value(x, "spodik_rows", {
    n <- x$n; h <- x$h
    col <- .sgp6_colour(x)
    ph <- .sgp6_ph(x)
    c1 <- if (x$cultivated) rep(TRUE, n) else ifelse(is.na(ph), NA, ph < 5.9)
    od <- .sgp6_num(h$odoe, n)
    c2 <- .sgp6_or(ifelse(is.na(x$oc), NA, x$oc >= 0.5), ifelse(is.na(od), NA, od >= 0.25))
    hue <- gsub(" ", "", col$hue)
    vm <- col$vm; cm <- col$cm; hu <- col$hu
    colA <- ifelse(is.na(hue) | is.na(vm), NA,
            (!is.na(hu) & hu <= 12.5) |
            (hue == "7.5yr" & vm <= 5 & !is.na(cm) & cm <= 4) |
            (hue == "10yr" & vm <= 2 & !is.na(cm) & cm <= 2) |
            (hue == "10yr" & vm == 3 & !is.na(cm) & cm == 1) |
            (grepl("^n", hue) & vm <= 2))
    colB <- .sgp6_or(colA, ifelse(is.na(hue) | is.na(vm) | is.na(cm), NA, hue == "7.5yr" & vm <= 5 & cm %in% c(5, 6)))
    alb <- .sgp6_albik_rows(x)
    alb_above <- vapply(seq_len(n), function(i) {
      a <- .sgp6_above(x, i)
      if (is.na(a)) return(FALSE)
      if (x$p$prefix[a] != x$p$prefix[i]) return(FALSE)
      alb[a]
    }, NA)
    cem <- .sgp6_chr(h$cementation_class, n)
    cemented <- !is.na(cem) & grepl("moderately|strongly|indurat|cemented", cem) & !grepl("^(non|weak|not)", cem)
    cc <- .sgp6_num(h$cracked_coatings_pct, n)
    alfe <- .sgp6_num(h$al_ox_pct, n) + 0.5 * .sgp6_num(h$fe_ox_pct, n)
    above_ratio <- function(v) vapply(seq_len(n), function(i) {
      a <- .sgp6_above(x, i)
      if (is.na(a) || is.na(v[i]) || is.na(v[a])) return(NA)
      v[i] >= 2 * v[a]
    }, NA)
    b_extra <- .sgp6_or(.sgp6_or(cemented, ifelse(is.na(cc), NA, cc >= 10)),
                        .sgp6_or(.sgp6_and(ifelse(is.na(alfe), NA, alfe >= 0.5), above_ratio(alfe)),
                                 .sgp6_and(ifelse(is.na(od), NA, od >= 0.25), above_ratio(od))))
    # v0.9.512 (Hugo, 2026-12-11, item 14): path 3b (pp. 32-33) with none of
    # its four laboratory or micromorphological tests recorded (cementation,
    # cracked coatings, Alo + 1/2 Feo, ODOE) is read as not met: reading 50 of
    # readings.yaml, option (a). A row it decides is kept in
    # "spodik_read_rows"; classify_sgp6() then caps the grade at B and the
    # spodik gates name the reading in their notes. A partial record is
    # tested as it stands (undecided where it does not decide).
    unrec <- is.na(b_extra) & !cemented & is.na(cc) & is.na(alfe) & is.na(od)
    strict_b <- b_extra
    b_extra[unrec] <- FALSE
    c3 <- .sgp6_or(.sgp6_and(alb_above, colA), .sgp6_and(colB, b_extra))
    c3_strict <- .sgp6_or(.sgp6_and(alb_above, colA), .sgp6_and(colB, strict_b))
    # a Bs or Bhs (FAO notation too) under an E is the evidence where the
    # colour is not recorded
    bs <- !is.na(x$master) & x$master == "B" & x$p$s & !x$p$t
    c3[is.na(c3) & bs & alb_above %in% TRUE & is.na(vm)] <- NA
    c3_strict[is.na(c3_strict) & bs & alb_above %in% TRUE & is.na(vm)] <- NA
    ok <- .sgp6_and(.sgp6_and(c1, c2), c3)
    ok_strict <- .sgp6_and(.sgp6_and(c1, c2), c3_strict)
    cont <- .sgp6_chr(h$horizon_continuity, n)
    lat <- .sgp6_num(h$lateral_cover_pct, n)
    bt <- .sgp6_chr(h$boundary_topography, n)
    broken <- (!is.na(cont) & grepl("patch|discont|interrupt|broken", cont)) | (!is.na(lat) & lat < 85) |
              (!is.na(bt) & grepl("broken|interrupt", bt))
    ok[broken] <- FALSE
    ok[!x$mineral] <- FALSE
    read <- which(is.na(ok_strict) & ok %in% FALSE & !broken & x$mineral)
    if (!is.null(x$flags)) assign("\001spodik_read_rows", read, envir = x$flags)
    as.logical(ok)
  })
}
.sgp6_spodik <- function(x, pedon, top_max = Inf, ref = "ms") {
  out <- .sgp6_runs(x, .sgp6_spodik_rows(x, pedon), min_th = 2.5, top_max = top_max, ref = ref)
  # v0.9.512 (Hugo, 2026-12-11, item 14): a spodik that fails only because
  # reading 50 took the unrecorded tests of path 3b as not met: the same
  # rows with those rows undecided would leave it undecided.
  read <- .sgp6_spodik_read_rows(x)
  if (isFALSE(out$passed) && length(read)) {
    rows <- .sgp6_spodik_rows(x, pedon)
    rows[read] <- NA
    alt <- .sgp6_runs(x, rows, min_th = 2.5, top_max = top_max, ref = ref)
    if (is.na(alt$passed)) {
      out$read_50 <- read
      .sgp6_flag(x, paste0("\002spodik, path 3b: cementation, cracked coatings, Alo + 1/2 Feo and ",
                           "ODOE not recorded, read as not met (reading 50, item 14; grade at most B)"))
    }
  }
  out
}
# The rows whose spodik status reading 50 decided (item 14).
.sgp6_spodik_read_rows <- function(x) {
  if (is.null(x$flags)) return(integer(0))
  k <- "\001spodik_read_rows"
  if (exists(k, envir = x$flags, inherits = FALSE)) get(k, envir = x$flags) else integer(0)
}


# ---- wertik, fragipan, lamellae, tongues -------------------------------------------

# Wertik rows (pp. 33-34), item 30: soilKey's reading of the WRB vertic
# layer (30 % clay; wedge aggregates or slickensides "common" or more, read
# as 10 % of the volume; shrink-swell cracks).
.sgp6_vertic_rows <- function(x) {
  .memo_value(x, "vertic_rows", {
    st <- tryCatch(.vertic_layer_status(x$h, min_clay = 30), error = function(e) NULL)
    if (is.null(st)) return(rep(NA, x$n))
    v <- st$status
    v[!x$mineral] <- FALSE
    as.logical(v)
  })
}
.sgp6_wertik <- function(x, top_max = Inf) .sgp6_runs(x, .sgp6_vertic_rows(x), min_th = 25, top_max = top_max, ref = "surface")

# Fragipan rows (pp. 43-44): an x suffix, or a penetration resistance of 4
# MPa or more with Corg below 0.5 % and no effervescence; a feature recorded
# when present, so FALSE otherwise.
.sgp6_fragipan_rows <- function(x) {
  n <- x$n
  pr <- .sgp6_num(x$h$penetration_resistance_kpa, n)
  ef <- .sgp6_chr(x$h$effervescence_class, n)
  noef <- is.na(ef) | grepl("^(none|no|non)", ef)
  out <- (x$p$x & x$master %in% c("B", "E", "C")) | (!is.na(pr) & pr >= 4000 & !is.na(x$oc) & x$oc < 0.5 & noef)
  out & x$mineral
}

# Placic layers (placik, p. 48): pan_type naming a placic or thin iron pan,
# or (Polish notation) a pl suffix.
.sgp6_placik_rows <- function(x) {
  pt <- .sgp6_chr(x$h$pan_type, x$n)
  (!is.na(pt) & grepl("placic|thin iron|iron pan|placik", pt)) | .sgp6_pl_only(x$p$pl, x$pl) %in% TRUE
}

# Orsztyn (p. 48): a spodik cemented in 50 % or more (cementation_class
# cemented, pan_type ortstein, or an m suffix on the Bs).
.sgp6_orsztyn_rows <- function(x, pedon) {
  sp <- .sgp6_spodik_rows(x, pedon)
  cem <- .sgp6_chr(x$h$cementation_class, x$n)
  pt <- .sgp6_chr(x$h$pan_type, x$n)
  c <- (!is.na(cem) & grepl("moderately|strongly|indurat|cemented", cem) & !grepl("^(non|weak|not)", cem)) |
       (!is.na(pt) & grepl("ortstein|orsztyn", pt)) | (x$p$m & x$master %in% "B")
  sp %in% TRUE & c
}

# Tongues of eluvial material at the top of the argik (zaciekowosc
# eluwialna, p. 53): tongues 10 cm or more deep taking 10-90 % of the upper
# 10 cm, or a tongued or retic boundary recorded; undecided where nothing is
# recorded on the argik's upper boundary.
.sgp6_tongues <- function(x, argik) {
  if (!length(argik$layers)) return(FALSE)
  i <- argik$layers[1L]
  a <- .sgp6_above(x, i)
  n <- x$n
  tv <- .sgp6_num(x$h$tongue_vol_pct, n); td <- .sgp6_num(x$h$tongue_depth_cm, n)
  bt <- .sgp6_chr(x$h$boundary_topography, n)
  rows <- c(i, a); rows <- rows[!is.na(rows)]
  if (any(!is.na(tv[rows]) & tv[rows] >= 10 & tv[rows] <= 90 & (is.na(td[rows]) | td[rows] >= 10))) return(TRUE)
  if (!is.na(a) && !is.na(bt[a]) && grepl("tongu|glossic|retic|irregular", bt[a])) return(TRUE)
  if (any(!is.na(x$p$masters[rows]) & x$p$masters[rows] %in% c("E/B", "EB") & grepl("/", x$p$designation[rows]))) return(TRUE)
  if (all(is.na(tv[rows])) && (is.na(a) || is.na(bt[a]))) return(NA)
  FALSE
}
