# =============================================================================
# v0.9.510 (Hugo, 2026-12-09, ie_sis2014) -- the criteria of the Irish Soil
# Classification (Irish Soil Information System; Simo et al. 2014, STRIVE
# Technical Report 10, "TR10"): the questions of the key to the Great Soil
# Groups (Figure 5, p. 17) and the diagnostic features of the subgroups
# (pp. 29-31, Table 2 p. 33), read as inst/rules/ie_sis2014/readings.yaml
# records (the 27 items of the decision sheet, all decided by Hugo on
# 2026-12-09 as recommended). Pages are the printed pages of TR10.
#
# The thresholds are the Irish ones (30 cm for shallow soils, 80 cm for the
# peat window, 7.5 cm for the histic feature, the humose line of Annex III,
# 35 % base saturation for the Luvisols), so the WRB diagnostics of soilKey
# are not called; the computation is written here on the horizon table.
#
# Every criterion is computed once per pedon (.ie_analyse(), memoised in a
# classification scope) as a three-valued result: TRUE, FALSE or NA with the
# attributes that would decide it. A result that rests on a stand-in the
# decisions allow only provisionally (a designation for a measurement, the
# oxalate test for pyrophosphate, the landform for the parent material)
# carries it in `caps`; classify_ie_sis2014() caps the evidence grade at C
# when such a reading decided the name. The key reads them through one
# predicate, criterion_iesis().
# =============================================================================


# ---- three-valued results ---------------------------------------------------------

# One criterion: value, the attributes that would decide it, the provisional
# readings it rests on (capping the grade) and other notes.
.ie_tv <- function(value, missing = character(0), caps = character(0), notes = character(0)) {
  list(value = as.logical(value)[1L], missing = unique(as.character(missing)),
       caps = unique(as.character(caps)), notes = unique(as.character(notes)))
}

# A decided result keeps only the provisional readings of the parts that
# decided it (none if one of them needed none); an undecided one keeps all.
.ie_pick <- function(parts) {
  if (!length(parts)) return(character(0))
  cp <- lapply(parts, `[[`, "caps")
  if (any(lengths(cp) == 0L)) character(0) else unique(unlist(cp))
}
.ie_and <- function(...) {
  p <- Filter(Negate(is.null), list(...))
  v <- vapply(p, function(e) e$value, NA)
  notes <- unique(unlist(lapply(p, `[[`, "notes")))
  if (any(v %in% FALSE)) return(.ie_tv(FALSE, character(0), .ie_pick(p[v %in% FALSE]), notes))
  miss <- unique(unlist(lapply(p, `[[`, "missing")))
  caps <- unique(unlist(lapply(p, `[[`, "caps")))
  if (any(is.na(v))) return(.ie_tv(NA, miss, caps, notes))
  .ie_tv(TRUE, character(0), caps, notes)
}
.ie_or <- function(...) {
  p <- Filter(Negate(is.null), list(...))
  v <- vapply(p, function(e) e$value, NA)
  notes <- unique(unlist(lapply(p, `[[`, "notes")))
  if (any(v %in% TRUE)) return(.ie_tv(TRUE, character(0), .ie_pick(p[v %in% TRUE]), notes))
  miss <- unique(unlist(lapply(p, `[[`, "missing")))
  caps <- unique(unlist(lapply(p, `[[`, "caps")))
  if (any(is.na(v))) return(.ie_tv(NA, miss, caps, notes))
  .ie_tv(FALSE, character(0), caps, notes)
}
.ie_not <- function(x) { x$value <- !x$value; x }

# Any of a list of row results: TRUE if one is TRUE (with its readings),
# FALSE if all are FALSE (or none), NA otherwise.
.ie_any <- function(rows, none = .ie_tv(FALSE)) {
  if (!length(rows)) return(none)
  do.call(.ie_or, rows)
}

# Three-valued comparison of an interval [lo, hi] with a limit.
.ie_ge <- function(lo, hi, lim) if (!is.na(lo) && lo >= lim) TRUE else if (!is.na(hi) && hi < lim) FALSE else NA
.ie_gt <- function(lo, hi, lim) if (!is.na(lo) && lo > lim) TRUE else if (!is.na(hi) && hi <= lim) FALSE else NA


# ---- the horizons -------------------------------------------------------------------------

# Words of a free-text field, lower case.
.ie_txt <- function(x) {
  x <- tolower(trimws(as.character(unlist(x))))
  x[is.na(x)] <- ""
  paste(x, collapse = " ")
}

# The rows read by the Irish key, from the soil surface (rows wholly above it
# are dropped; L and F litter at the top is set aside and depths are counted
# from the first horizon below it), with the designations read and the
# properties the key needs.
.ie_rows <- function(pedon) {
  h <- as.data.frame(pedon$horizons)
  h <- h[order(h$top_cm), , drop = FALSE]
  h <- h[!(is.finite(h$bottom_cm) & h$bottom_cm <= 0), , drop = FALSE]
  declared <- .ie_declared(pedon$site)
  g0 <- function(d, nm) if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
  d0 <- .ie_parse_designation(g0(h, "designation"), declared = declared)
  # litter (L, F) at the top of the profile
  k <- 0L
  while (k < nrow(h) && isTRUE(d0$known[k + 1L]) && d0$master[k + 1L] %in% c("L", "F")) k <- k + 1L
  surf <- if (k > 0L) as.numeric(h$bottom_cm[k]) else 0
  if (k > 0L) h <- h[-seq_len(k), , drop = FALSE]
  n <- nrow(h)
  g <- function(nm) if (nm %in% names(h)) h[[nm]] else rep(NA, n)
  d <- .ie_parse_designation(g("designation"), declared = declared)
  x <- list(n = n, d = d, declared = declared, surf = if (is.finite(surf)) surf else 0)
  x$top <- pmax(as.numeric(g("top_cm")) - x$surf, 0)
  x$bot <- as.numeric(g("bottom_cm")) - x$surf
  x$thick <- x$bot - x$top
  x$des_any <- any(d$known)
  x$raw_des <- as.character(g("designation"))
  x$M <- function(m) d$known & d$master == m
  x$rock <- d$known & (d$master == "R" | (d$master == "C" & !d$trans & .ie_has(d$suffix, "r")))

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 3): organic carbon: oc_pct, else the two factors 0.5 and 0.58 on LOI
  oc <- as.numeric(g("oc_pct"))
  loi <- as.numeric(g("loi_pct"))
  x$oc_lo <- ifelse(!is.na(oc), oc, loi * 0.5)
  x$oc_hi <- ifelse(!is.na(oc), oc, loi * 0.58)
  x$oc_from_loi <- is.na(oc) & !is.na(loi)
  x$clay <- as.numeric(g("clay_pct"))

  # peat (organic material, OC > 20 %, pp. 11, 29; items 3, 4, 19): measured
  # (or both LOI factors agree); else an O is peat (provisional) and a
  # mineral master (A, E, B, C, R, T) is not
  x$peat <- rep(NA, n)
  x$peat_cap <- rep(FALSE, n)
  for (i in seq_len(n)) {
    v <- .ie_gt(x$oc_lo[i], x$oc_hi[i], 20)
    if (!is.na(v)) { x$peat[i] <- v; next }
    if (!is.na(x$oc_lo[i])) next
    if (d$known[i] && d$master[i] == "O") { x$peat[i] <- TRUE; x$peat_cap[i] <- TRUE }
    else if (d$known[i] && d$master[i] %in% c("A", "E", "B", "C", "R", "T")) x$peat[i] <- FALSE
  }
  x$mineral <- !x$rock & x$peat %in% FALSE

  x$hue <- as.character(g("munsell_hue_moist"))
  x$val <- as.numeric(g("munsell_value_moist"))
  x$chr <- as.numeric(g("munsell_chroma_moist"))
  x$val_r <- as.numeric(g("munsell_value_rubbed"))
  x$chr_r <- as.numeric(g("munsell_chroma_rubbed"))
  x$caco3 <- as.numeric(g("caco3_pct"))
  x$eff <- tolower(trimws(as.character(g("effervescence_class"))))
  x$cf <- as.numeric(g("coarse_fragments_pct"))
  x$ph_ca <- as.numeric(g("ph_cacl2"))
  x$ph_w <- as.numeric(g("ph_h2o"))
  x$bs <- as.numeric(g("bs_pct"))
  x$fe_py <- as.numeric(g("fe_pyro_pct"))
  x$al_py <- as.numeric(g("al_pyro_pct"))
  x$fe_ox <- as.numeric(g("fe_ox_pct"))
  x$al_ox <- as.numeric(g("al_ox_pct"))
  x$fibre <- as.numeric(g("fiber_content_rubbed_pct"))
  x$artefacts <- as.numeric(g("artefacts_pct"))
  x$anthropic <- tolower(trimws(as.character(g("anthropic_material"))))
  x$pan <- tolower(trimws(as.character(g("pan_type"))))
  x$packing <- tolower(trimws(as.character(g("packing_degree"))))
  x$aircap <- as.numeric(g("air_capacity_pct"))
  x$clay_films <- tolower(trimws(as.character(g("clay_films_amount"))))
  x$clay_bridges <- as.logical(g("clay_bridges"))
  x$redox <- as.numeric(g("redoximorphic_features_pct"))
  x$mottles_present <- as.logical(g("mottles_present"))
  x$mottle_colors <- as.character(g("mottle_colors"))
  # contrast of the mottles: recorded, else the word in the mottle description
  x$contrast <- tolower(trimws(as.character(g("mottle_contrast"))))
  w <- is.na(x$contrast) & !is.na(x$mottle_colors)
  x$contrast[w] <- ifelse(grepl("prominent", tolower(x$mottle_colors[w])), "prominent",
                   ifelse(grepl("distinct", tolower(x$mottle_colors[w])), "distinct",
                   ifelse(grepl("faint", tolower(x$mottle_colors[w])), "faint", NA)))
  x$redox_loc <- tolower(trimws(as.character(g("redox_segregations_location"))))
  x$bleached <- as.logical(g("bleached_ped_coatings"))
  x$childs <- tolower(trimws(as.character(g("childs_test"))))
  x$origin <- tolower(paste(as.character(g("layer_origin")), as.character(g("rock_origin"))))
  x$origin_rec <- !is.na(g("layer_origin")) | !is.na(g("rock_origin"))
  # mottles: an amount, else recorded as present or absent, else colours
  x$mottles <- ifelse(!is.na(x$redox), x$redox > 0,
               ifelse(!is.na(x$mottles_present), x$mottles_present,
               ifelse(!is.na(x$mottle_colors) & nzchar(trimws(x$mottle_colors)), TRUE, NA)))
  # overlap of each row with a depth interval, and the part no row covers
  x$ov <- function(from, to) {
    b <- ifelse(is.na(x$bot), x$top, x$bot)
    pmax(0, pmin(b, to) - pmax(x$top, from))
  }
  x$gap <- function(from, to) max(0, (to - from) - sum(x$ov(from, to)))
  x
}


# v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 9, 22): The gley colours of a row (pp. 23, 29, 37): hue 7.5YR with
# chroma 1 or less; 10YR or yellower with chroma 2 or less; N, GY, G, BG or B
# at any chroma; 5YR or redder only with a g in the designation and mottles
# recorded. The dominant (matrix) moist colour.
.ie_gley_colour <- function(x, i) .ie_or(.ie_gley_hue(x, i), .ie_bg_colour(x, i))

# v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 9): the colour requirements of
# the Bg horizon (TR10 p. 23, printed; text p. 22), read as a second way to a
# gleyed horizon: moist chroma 1 or less; chroma 2 or less with distinct or
# prominent mottles; value 5 and chroma 3, or value 6 or more and chroma 4 or
# less, with common or many (5 % or more) prominent mottles; hue 5YR or redder
# with common or many distinct or prominent mottles. A contrast or an
# abundance not recorded is read as absent (Hugo's standing rule: a field
# observation not recorded is absent). The other Bg requirements (peds, clay
# or CaCO3 against the horizon below) are not asked.
.ie_bg_colour <- function(x, i) {
  ch <- x$chr[i]; va <- x$val[i]
  if (is.na(ch)) return(.ie_tv(NA, "munsell_chroma_moist"))
  if (ch <= 1) return(.ie_tv(TRUE))
  con <- x$contrast[i]
  prom <- !is.na(con) && grepl("prominent", con)
  dist <- prom || (!is.na(con) && grepl("distinct", con))
  ab <- x$redox[i]
  common <- !is.na(ab) && ab >= 5
  mot <- x$mottles[i]
  if (isFALSE(mot)) return(.ie_tv(FALSE))
  if (ch <= 2) {
    if (dist) return(.ie_tv(TRUE))
    if (is.na(mot)) return(.ie_tv(NA, c("redoximorphic_features_pct", "mottle_contrast")))
    return(.ie_tv(FALSE))
  }
  pale <- !is.na(va) && ((va == 5 && ch == 3) || (va >= 6 && ch <= 4))
  hn <- .nzsc_hue_num(toupper(gsub("[[:space:]]", "", x$hue[i])))
  red <- !is.na(hn) && hn <= 15
  if (!pale && !red) {
    if (is.na(va) && ch <= 4) return(.ie_tv(NA, "munsell_value_moist"))
    return(.ie_tv(FALSE))
  }
  if (is.na(mot)) return(.ie_tv(NA, c("redoximorphic_features_pct", "mottle_contrast")))
  .ie_tv(common && ((pale && prom) || (red && dist)))
}

.ie_gley_hue <- function(x, i) {
  hue <- toupper(gsub("[[:space:]]", "", x$hue[i]))
  if (is.na(hue) || !nzchar(hue)) return(.ie_tv(NA, "munsell_hue_moist"))
  if (grepl("^N", hue)) return(.ie_tv(TRUE))
  hn <- .nzsc_hue_num(hue)
  if (is.na(hn)) return(.ie_tv(NA, "munsell_hue_moist"))
  if (hn >= 30 && hn < 70) return(.ie_tv(TRUE))
  if (hn >= 70) return(.ie_tv(FALSE))
  if (hn < 17.5) {
    if (!(x$d$known[i] && (.ie_has(x$d$suffix[i], "g") || x$d$cg[i]))) return(.ie_tv(FALSE))
    if (isTRUE(x$mottles[i])) return(.ie_tv(TRUE))
    if (isFALSE(x$mottles[i])) return(.ie_tv(FALSE))
    return(.ie_tv(NA, c("redoximorphic_features_pct", "mottle_colors")))
  }
  ch <- x$chr[i]
  if (is.na(ch)) return(.ie_tv(NA, "munsell_chroma_moist"))
  .ie_tv(if (hn < 20) ch <= 1 else ch <= 2)
}

# v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 8, 9, 22): Rows that may be a gleyed subsurface horizon: not litter,
# peat, rock, A or terric; an E only with a g (Eg, Eag: the Ea is pale from
# eluviation, p. 22); a row with no designation only below the first row.
.ie_gley_candidates <- function(x) {
  d <- x$d
  ok <- rep(FALSE, x$n)
  for (i in seq_len(x$n)) {
    if (isTRUE(x$peat[i]) || x$rock[i]) next
    if (d$known[i]) {
      m <- d$master[i]
      if (m %in% c("O", "H", "L", "F", "A", "T", "R")) next
      if (m == "E" && !.ie_has(d$suffix[i], "g")) next
      ok[i] <- TRUE
    } else {
      ok[i] <- i > 1L
    }
  }
  which(ok)
}

# Gleyed rows (colour, >= 5 cm) whose top lies within [top_lo, top_hi] and
# whose bottom lies below bot_min. Profile result.
.ie_gleyed <- function(x, top_max, bot_min = -Inf) {
  cand <- .ie_gley_candidates(x)
  rows <- list()
  for (i in cand) {
    if (is.na(x$top[i]) || x$top[i] > top_max) next
    b <- x$bot[i]
    if (!is.na(b) && b <= bot_min) next
    col <- .ie_gley_colour(x, i)
    thick_ok <- is.na(x$thick[i]) || x$thick[i] >= 5
    if (isTRUE(col$value) && !thick_ok) col <- .ie_tv(FALSE)
    if (isFALSE(col$value) && grepl("^pos", x$childs[i]))
      col$notes <- c(col$notes, "item 9: a positive dipyridyl test is support only; the colours decide")
    rows[[length(rows) + 1L]] <- col
  }
  r <- .ie_any(rows)
  # not described deep enough: undecided unless rock ends the profile above
  covered <- x$gap(0, top_max) == 0 || any(x$rock & x$top <= top_max)
  if (isFALSE(r$value) && !covered) r <- .ie_tv(NA, c("bottom_cm", "munsell_hue_moist"))
  r
}


# ---- the criteria ---------------------------------------------------------------------------

# Every criterion of the key for one pedon (memoised in a classification).
.ie_analyse <- function(pedon) .memo(pedon, "ie_analyse", list(), .ie_analyse_compute(pedon))

.ie_analyse_compute <- function(pedon) {
  x <- .ie_rows(pedon)
  n <- x$n
  d <- x$d
  site <- if (is.list(pedon$site)) pedon$site else list()
  f <- list()
  M_OC <- c("oc_pct", "loi_pct")
  if (n == 0L) {
    na <- .ie_tv(NA, "horizons")
    for (k in c("organic", "ombrotrophic", "shallow", "calcareous_rendzina", "water", "alluvium",
                "groundwater", "slowly_permeable", "slow_evidence", "fe_al", "albic_e",
                "clay_increase", "gley40", "histic", "gleyic", "stagnic", "stagnic_gw",
                "ironpan_podzol", "calcareous", "humic", "humic_podzol", "drained_alluvial",
                "drained_peat", "cut_peat", "industrial_peat", "anthropic", "brown_earth_bw"))
      f[[k]] <- na
    return(f)
  }

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 4): 1. organic profile (pp. 11, 34): peat (OC > 20 %) summed
  # over the upper 80 cm, 40 cm or more
  ov80 <- x$ov(0, 80)
  lo <- sum(ov80[x$peat %in% TRUE])
  und <- sum(ov80[is.na(x$peat)])
  deepest_rock <- any(x$rock & x$top < 80)
  hi <- lo + und + (if (deepest_rock) 0 else x$gap(0, 80))
  caps <- if (any(x$peat_cap & ov80 > 0)) "item 4: an O horizon with no organic carbon or LOI recorded read as peat"
  f$organic <- if (lo >= 40) .ie_tv(TRUE, caps = caps)
    else if (hi < 40) .ie_tv(FALSE)
    else .ie_tv(NA, M_OC, caps = caps)
  if (any(x$oc_from_loi & ov80 > 0))
    f$organic$notes <- "item 3: organic carbon from LOI decided only where the factors 0.5 and 0.58 agree"

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 5): 2. ombrotrophic (p. 34): pH < 4.0 in CaCl2 (< 4.5 in water)
  # throughout the Reference Section of peat soils (p. 10: 40-80 cm, or the
  # 40 cm above a shallower mineral substratum); 4.0 exactly is minerotrophic
  first_peat <- which(x$peat %in% TRUE)[1L]
  m <- 80
  if (!is.na(first_peat)) {
    below <- which(seq_len(n) > first_peat & (x$peat %in% FALSE | x$rock))
    if (length(below)) m <- min(80, x$top[below[1L]])
  }
  sec <- c(max(0, m - 40), m)
  rs <- which(x$ov(sec[1L], sec[2L]) > 0)
  ph_rows <- lapply(rs, function(i) {
    if (!is.na(x$ph_ca[i])) return(.ie_tv(x$ph_ca[i] < 4.0))
    if (!is.na(x$ph_w[i])) return(.ie_tv(x$ph_w[i] < 4.5))
    .ie_tv(NA, c("ph_cacl2", "ph_h2o"))
  })
  f$ombrotrophic <- if (!length(ph_rows)) .ie_tv(NA, c("ph_cacl2", "ph_h2o")) else do.call(.ie_and, ph_rows)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 6): 3. shallow (pp. 35-36): R or Cr, or a layer of 80 % or more
  # coarse fragments, starting at or above 30 cm.
  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 6, revised): 30 cm exactly is
  # shallow: the contact lies "at or above 30 cm" (p. 35) and the deeper
  # soils over lithoskeletal material have a depth "> 30 cm" (p. 13)
  contact <- which(x$rock | (!is.na(x$cf) & x$cf >= 80))
  ctop <- if (length(contact)) x$top[contact[1L]] else Inf
  x$contact_top <- ctop
  if (is.finite(ctop) && ctop <= 30) {
    f$shallow <- .ie_tv(TRUE)
  } else {
    up <- which(x$top < 30)
    open <- up[!d$known[up] & is.na(x$cf[up])]
    note <- if (any(d$known[up] & is.na(x$cf[up])))
      "item 6: coarse fragments not recorded in a horizon designated other than R or Cr, read as less than 80 %"
    covered <- x$gap(0, 30) == 0 || ctop <= 30
    f$shallow <- if (length(open) || !covered) .ie_tv(NA, c("designation", "coarse_fragments_pct", "bottom_cm"))
      else .ie_tv(FALSE, notes = note)
  }

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 7, 21): calcareous material in a row (pp. 30, 35, 82): CaCO3
  # measured 2.0 % or more; else visible effervescence (moderate or
  # stronger, FAO 2006; a slight reaction is audible only, below 2 %)
  calc_row <- function(i) {
    if (!is.na(x$caco3[i])) return(.ie_tv(x$caco3[i] >= 2.0))
    e <- x$eff[i]
    # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 21, revised): no CaCO3 and
    # no reaction recorded is no effervescence (Hugo's standing rule: a field
    # observation not recorded is absent), with a note
    if (is.na(e) || !nzchar(e))
      return(.ie_tv(FALSE, notes = "item 21: no CaCO3 and no reaction to HCl recorded in a horizon, read as not calcareous"))
    if (grepl("slight|^no|none|non-?calc|^n$", e)) return(.ie_tv(FALSE))
    if (grepl("moderat|strong|high|very|extrem|violent|visible", e)) return(.ie_tv(TRUE))
    .ie_tv(NA, c("caco3_pct", "effervescence_class"))
  }

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 7): 3b. calcareous, for the Rendzina: a mineral horizon above
  # the contact; pH above 7 alone does not decide
  above <- which(x$mineral & x$top < ctop)
  f$calcareous_rendzina <- if (!length(above))
    .ie_tv(FALSE, notes = "item 7: no mineral horizon above the contact, so not calcareous")
    else do.call(.ie_or, lapply(above, calc_row))

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 8, 9, 10): 4. influenced by water: a gleyed horizon starting
  # within 40 cm, or alluvium recorded as parent material
  f$gley40 <- .ie_gleyed(x, 40)
  pm <- .ie_txt(site[["parent_material"]])
  pm_clean <- gsub("[a-z]*glaci[a-z]*", " ", pm)
  allu_re <- "alluvi|fluvi|estuar|marine|lacustr|lake|marl|river|riverine"
  below30 <- which(is.na(x$bot) | x$bot > 30)
  ori <- x$origin[below30]
  ori_rec <- x$origin_rec[below30]
  ori_hit <- grepl("fluvi|marine|lacustr|estuar", gsub("[a-z]*glaci[a-z]*", " ", ori))
  if (nzchar(pm) && grepl(allu_re, pm_clean)) {
    f$alluvium <- .ie_tv(TRUE)
  } else if (any(ori_hit)) {
    f$alluvium <- .ie_tv(TRUE)
  } else if (nzchar(pm) || (length(ori_rec) && all(ori_rec))) {
    f$alluvium <- .ie_tv(FALSE)
  } else {
    lf <- .ie_txt(site[["landform"]])
    f$alluvium <- if (grepl("flood ?plain|alluvial|river ?plain|estuar", lf))
      .ie_tv(TRUE, caps = "item 10: alluvium read from the landform (floodplain), parent material not recorded")
      else .ie_tv(NA, c("parent_material", "layer_origin"))
  }
  f$water <- .ie_or(f$gley40, f$alluvium)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 11): 5. groundwater: a water table recorded and not perched
  gk <- .ie_txt(site[["groundwater_kind"]])
  gd <- suppressWarnings(as.numeric(unlist(site[["groundwater_depth_cm"]])[1L]))
  gw <- if (grepl("perched|none", gk)) FALSE
        else if (grepl("observed|apparent", gk)) TRUE
        else !nzchar(gk) && length(gd) == 1L && is.finite(gd)
  f$groundwater <- .ie_tv(gw, notes = if (!isFALSE(f$water$value) && !gw && !nzchar(gk) && !(length(gd) == 1L && is.finite(gd)))
    "item 11: no water table recorded, read as no groundwater observed")

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 11): slowly permeable layer (p. 39): Btg, an x horizon, a
  # fragipan, high packing density or air capacity below 5 %; evidence or
  # none (never refuted)
  sp <- which(x$top < 80 & (
    (d$known & d$master == "B" & .ie_has(d$suffix, "t") & .ie_has(d$suffix, "g")) |
    (d$known & d$master %in% c("B", "C") & .ie_has(d$suffix, "x")) |
    grepl("fragipan", x$pan) |
    grepl("^high|very high|extremely high", x$packing) |
    (!is.na(x$aircap) & x$aircap < 5)))
  ev_note <- if (any(!is.na(x$aircap[sp]) & x$aircap[sp] < 5))
    "item 11: air capacity read in % by volume (the text gives % w/w)"
  f$slow_evidence <- .ie_tv(length(sp) > 0L, notes = ev_note)
  f$slowly_permeable <- if (length(sp)) .ie_tv(TRUE, notes = ev_note)
    else .ie_tv(NA, c("packing_degree", "air_capacity_pct", "pan_type"),
                notes = "item 11: no evidence of a slowly permeable layer recorded")

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 12): 6. Fe and Al increase with depth (Bs p. 24, feature 4
  # p. 30): pyrophosphate Fe + Al > 0.3 % and >= 5 % of the clay with moist
  # value or chroma 4 or more; else the WRB 2022 oxalate test (Al + 1/2 Fe
  # >= 0.5 % and twice the overlying mineral horizon), provisional; else
  # the designation (Bs, Bh, Bf), provisional
  cap_ox <- "item 12: oxalate Al + 1/2 Fe read in place of pyrophosphate"
  cap_des <- "item 12: Fe and Al accumulation read from the designation (Bs, Bh, Bf)"
  ironpan_row <- grepl("thin iron|placic|iron ?pan", x$pan) |
    (x$declared & d$known & d$master == "B" & .ie_has(d$suffix, "f"))
  feal_row <- function(i) {
    fe <- x$fe_py[i]; al <- x$al_py[i]
    if (!is.na(fe) || !is.na(al)) {
      s <- sum(c(fe, al), na.rm = TRUE)
      one <- is.na(fe) || is.na(al)
      cl <- x$clay[i]
      colv <- if (!is.na(x$val[i]) && x$val[i] >= 4 || !is.na(x$chr[i]) && x$chr[i] >= 4) TRUE
              else if (!is.na(x$val[i]) && !is.na(x$chr[i])) FALSE else NA
      c1 <- if (s > 0.3) TRUE else if (one) NA else FALSE
      c2 <- if (is.na(cl)) NA else if (s >= 0.05 * cl) TRUE else if (one) NA else FALSE
      r <- .ie_and(.ie_tv(c1, c("fe_pyro_pct", "al_pyro_pct")), .ie_tv(c2, c("clay_pct", "fe_pyro_pct", "al_pyro_pct")),
                   .ie_tv(colv, c("munsell_value_moist", "munsell_chroma_moist")))
      if (!is.na(r$value)) return(r)
    }
    if (!is.na(x$al_ox[i]) && !is.na(x$fe_ox[i])) {
      v <- x$al_ox[i] + x$fe_ox[i] / 2
      ab <- which(seq_len(n) < i & x$mineral)
      if (v < 0.5) return(.ie_tv(FALSE, caps = cap_ox))
      if (!length(ab)) return(.ie_tv(TRUE, caps = cap_ox))
      j <- ab[length(ab)]
      if (is.na(x$al_ox[j]) || is.na(x$fe_ox[j])) return(.ie_tv(NA, c("al_ox_pct", "fe_ox_pct"), caps = cap_ox))
      return(.ie_tv(v >= 2 * (x$al_ox[j] + x$fe_ox[j] / 2), caps = cap_ox))
    }
    if (ironpan_row[i]) return(.ie_tv(TRUE, caps = if (!grepl("thin iron|placic|iron ?pan", x$pan[i])) cap_des))
    if (d$known[i]) {
      s <- d$suffix[i]
      hit <- .ie_has(s, "s") || .ie_has(s, "h") || (x$declared && .ie_has(s, "f"))
      return(.ie_tv(hit, caps = cap_des))
    }
    .ie_tv(NA, c("fe_pyro_pct", "al_pyro_pct", "al_ox_pct", "fe_ox_pct", "designation"))
  }
  cand <- which(x$top < 120 & x$top > 0 & !(x$peat %in% TRUE) & !x$rock &
                ((d$known & d$master == "B") | !d$known | ironpan_row))
  f$fe_al <- if (length(cand)) do.call(.ie_or, lapply(cand, feal_row))
    # v0.9.512 (Hugo, 2026-12-11, item 10): no B horizon in a designated
    # profile leaves nothing to measure; the absence of a B is not a
    # stand-in for pyrophosphate, so the grade cap of item 12 applies only
    # where there are B layers (a transitional AB or A/B counts as one)
    else if (x$des_any) {
      b_like <- any(!is.na(x$raw_des) & grepl("B", x$raw_des, fixed = TRUE) & x$top < 120 & !x$rock)
      if (b_like) .ie_tv(FALSE, caps = cap_des) else .ie_tv(FALSE)
    }
    else .ie_tv(NA, c("designation", "fe_pyro_pct", "al_pyro_pct"))

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 13): 7. albic E (pp. 22, 40): an E with moist value above 4
  es <- which(d$known & d$master == "E" & !d$trans)
  f$albic_e <- if (length(es)) {
    do.call(.ie_or, lapply(es, function(i)
      if (is.na(x$val[i])) .ie_tv(NA, "munsell_value_moist") else .ie_tv(x$val[i] > 4)))
  } else if (x$des_any) .ie_tv(FALSE) else .ie_tv(NA, "designation")

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 14): 8. clay increase (Bt pp. 24-25): from an overlying A or E
  # to a B within 30 cm, +3 % (absolute) below 15 % clay, ratio 1.2 from
  # 15 %; across a lithological discontinuity, clay coatings or bridges
  bt_pairs <- list()
  bs_low <- character(0)
  lower <- which(x$mineral & x$top > 0 & ((d$known & d$master == "B") | !d$known))
  for (j in lower) {
    ups <- which(seq_len(n) < j & x$mineral & ((d$known & d$master %in% c("A", "E") & !d$trans) | !d$known))
    if (!length(ups)) next
    for (i in ups) {
      if (!is.na(x$bot[i]) && x$top[j] - x$bot[i] > 30) next
      disc <- d$known[i] && d$known[j] && !is.na(d$disc[i]) && !is.na(d$disc[j]) && d$disc[i] != d$disc[j]
      if (disc) {
        cf <- x$clay_films[j]
        r <- if (isTRUE(x$clay_bridges[j]) || (!is.na(cf) && nzchar(cf) && !grepl("^no|none|absent", cf))) .ie_tv(TRUE)
             else if (!is.na(cf) && grepl("^no|none|absent", cf)) .ie_tv(FALSE)
             else .ie_tv(NA, c("clay_films_amount", "clay_bridges"))
      } else {
        ci <- x$clay[i]; cj <- x$clay[j]
        r <- if (is.na(ci) || is.na(cj)) .ie_tv(NA, "clay_pct")
             else if (ci < 15) .ie_tv(cj - ci >= 3)
             else .ie_tv(cj / ci >= 1.2)
      }
      if (isTRUE(r$value) && !is.na(x$bs[j]) && x$bs[j] <= 35)
        bs_low <- c(bs_low, sprintf("item 14: base saturation %s %% in the clay-enriched horizon (35 %% or less; the Luvisols have more than 35 %%, p. 41): noted, the class is kept", format(x$bs[j])))
      bt_pairs[[length(bt_pairs) + 1L]] <- r
    }
  }
  f$clay_increase <- if (length(bt_pairs)) do.call(.ie_or, bt_pairs)
    else if (x$des_any && !length(lower)) .ie_tv(FALSE)
    else if (x$des_any) .ie_tv(NA, "clay_pct")
    else .ie_tv(NA, c("designation", "clay_pct"))
  if (isTRUE(f$clay_increase$value)) f$clay_increase$notes <- c(f$clay_increase$notes, bs_low)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 15): Brown Earth: the residual of the key; a note when no Bw
  f$brown_earth_bw <- .ie_tv(any(d$known & d$master == "B" & .ie_has(d$suffix, "w")))

  # ---- subgroup features (pp. 29-31) -----------------------------------------

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 19): 1 histic (p. 29): peat (OC > 20 %) at the surface (below L and
  # F), 7.5 cm to less than 40 cm thick
  run_len <- function(ok) {
    t <- 0
    for (i in seq_len(n)) { if (isTRUE(ok[i])) t <- t + max(0, x$thick[i], na.rm = TRUE) else break }
    t
  }
  t_lo <- run_len(x$peat %in% TRUE)
  t_hi <- run_len(!(x$peat %in% FALSE))
  hcap <- if (any(x$peat_cap[seq_len(max(1L, which(!(x$peat %in% TRUE))[1L] - 1L, na.rm = TRUE))]))
    "item 4: an O horizon with no organic carbon or LOI recorded read as peat"
  f$histic <- if (t_lo >= 7.5 && t_hi < 40) .ie_tv(TRUE, caps = hcap)
    else if (t_hi < 7.5 || t_lo >= 40) .ie_tv(FALSE)
    else .ie_tv(NA, M_OC)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 22): 2 gleyic (p. 29): a gleyed horizon >= 5 cm, extending below
  # 30 cm and starting within 80 cm; only where the stagnic feature failed
  gley_deep <- .ie_gleyed(x, 80, bot_min = 30)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 22): 3 stagnic (pp. 29-30): the stagnic colour pattern (WRB 2006:
  # ped surfaces lighter and paler, interiors redder and brighter) in a
  # subsurface horizon 15 cm or more thick within 80 cm; the slowly
  # permeable layer is not asked for
  stag_row <- function(i) {
    if (isTRUE(x$bleached[i])) return(.ie_tv(TRUE))
    loc <- x$redox_loc[i]
    if (!is.na(loc) && nzchar(loc)) {
      if (grepl("within|interior|inside|matrix", loc) && !isFALSE(x$mottles[i])) return(.ie_tv(TRUE))
      if (grepl("face|surface|void|pore|root|channel|skeletan|coat", loc)) return(.ie_tv(FALSE))
    }
    if (isFALSE(x$mottles[i])) return(.ie_tv(FALSE))
    .ie_tv(NA, c("redox_segregations_location", "bleached_ped_coatings", "redoximorphic_features_pct"))
  }
  sc <- .ie_gley_candidates(x)
  sc <- sc[x$top[sc] < 80]
  srows <- lapply(sc, function(i) {
    # v0.9.512 (Hugo, 2026-12-11, item 9): a horizon thinner than 15 cm
    # within 80 cm (p. 30) is not stagnic whatever its pattern; the
    # thickness alone decides, also when the pattern is undecided
    # (a row with no lower depth keeps the reading of 0.9.510)
    th <- x$ov(0, 80)[i]
    if (!is.na(x$bot[i]) && th < 15) return(.ie_tv(FALSE))
    r <- stag_row(i)
    if (isTRUE(r$value) && th < 15) r <- .ie_tv(FALSE)
    r
  })
  f$stagnic <- .ie_any(srows)
  f$gleyic <- .ie_and(gley_deep, .ie_not(f$stagnic))
  # in the Groundwater Gleys, a slowly permeable layer is stagnic too (item 11)
  f$stagnic_gw <- .ie_or(f$stagnic, f$slow_evidence)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 25): 4 Fe accumulation in the Podzols (08.4.3, p. 40): a thin iron
  # pan (Bf, or pan_type thin ironpan) under a gleyed E (Eg, Eag, or an E
  # with gley colours)
  pans <- which(ironpan_row)
  if (length(pans)) {
    pr <- lapply(pans, function(i) {
      ab <- which(seq_len(n) < i)
      if (!length(ab)) return(.ie_tv(FALSE))
      j <- ab[length(ab)]
      if (!(d$known[j] && d$master[j] == "E")) return(.ie_tv(FALSE))
      if (.ie_has(d$suffix[j], "g")) return(.ie_tv(TRUE))
      .ie_gley_colour(x, j)
    })
    f$ironpan_podzol <- do.call(.ie_or, pr)
  } else {
    f$ironpan_podzol <- if (x$des_any || any(!is.na(x$pan))) .ie_tv(FALSE) else .ie_tv(NA, c("pan_type", "designation"))
  }

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 21): 5 calcareous (p. 30): a subsurface horizon (not the A, not
  # organic) starting within 40 cm, CaCO3 2.0 % or more or, not measured,
  # visible effervescence
  subs <- which(x$mineral & x$top <= 40 & x$top > 0 &
                !(d$known & d$master %in% c("A", "T")) & !(!d$known & seq_len(n) == 1L))
  f$calcareous <- .ie_any(lapply(subs, calc_row))
  if (!length(subs) && x$gap(0, 40) > 0) f$calcareous <- .ie_tv(NA, c("bottom_cm", "caco3_pct"))

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 20): 6 humic (p. 30; Annex III p. 84): from the surface, a sequence
  # of H/Oh and Ah horizons more than 15 cm thick (10 cm or more directly
  # over R or Cr), humose (OC >= 3.5 + 0.05 x clay, 6.0 % from 50 % clay)
  # or partly organic (organic part < 7.5 cm), moist rubbed value and
  # chroma 3 or less (the moist matrix colour where no rubbed colour is
  # recorded, with a note)
  col_note <- character(0)
  hum_row <- function(i) {
    if (d$known[i] && !(d$master[i] %in% c("O", "H", "A"))) return(.ie_tv(FALSE))
    cl <- x$clay[i]
    lim_lo <- if (is.na(cl)) 3.5 else 3.5 + 0.05 * min(cl, 50)
    lim_hi <- if (is.na(cl)) 6.0 else lim_lo
    oc <- if (isTRUE(x$peat[i])) .ie_tv(TRUE)
          else if (is.na(x$oc_lo[i])) .ie_tv(NA, M_OC)
          else .ie_tv(if (x$oc_lo[i] >= lim_hi) TRUE else if (x$oc_hi[i] < lim_lo) FALSE else NA,
                      c("clay_pct", M_OC))
    vv <- x$val_r[i]; cc <- x$chr_r[i]
    if (is.na(vv) || is.na(cc)) {
      if (!is.na(x$val[i]) && !is.na(x$chr[i])) col_note <<- "item 20: moist matrix colour read where no rubbed colour is recorded"
      vv <- if (is.na(vv)) x$val[i] else vv
      cc <- if (is.na(cc)) x$chr[i] else cc
    }
    col <- if (is.na(vv) || is.na(cc)) .ie_tv(NA, c("munsell_value_rubbed", "munsell_chroma_rubbed"))
           else .ie_tv(vv <= 3 && cc <= 3)
    .ie_and(oc, col)
  }
  hr <- lapply(seq_len(n), hum_row)
  hv <- vapply(hr, function(e) e$value, NA)
  org_top <- run_len(x$peat %in% TRUE)
  seq_thick <- function(ok) {
    t <- 0; org <- 0; last <- 0L
    for (i in seq_len(n)) {
      if (!isTRUE(ok[i])) break
      th <- max(0, x$thick[i], na.rm = TRUE)
      if (isTRUE(x$peat[i])) org <- org + th else t <- t + th
      last <- i
    }
    if (org < 7.5) t <- t + org
    list(t = t, last = last)
  }
  s_lo <- seq_thick(hv %in% TRUE)
  s_hi <- seq_thick(!(hv %in% FALSE))
  over_rock <- function(last) last >= 1L && last < n && x$rock[last + 1L]
  thr_ok <- function(s) if (over_rock(s$last)) s$t >= 10 else s$t > 15
  hcaps <- unique(unlist(lapply(hr[seq_len(max(0L, s_lo$last))], `[[`, "caps")))
  f$humic <- if (thr_ok(s_lo)) .ie_tv(TRUE, caps = hcaps, notes = col_note)
    else if (!thr_ok(s_hi)) .ie_tv(FALSE)
    else .ie_tv(NA, unique(unlist(lapply(hr, `[[`, "missing"))), notes = col_note)
  if (org_top >= 7.5 && isTRUE(f$humic$value))
    f$humic$notes <- c(f$humic$notes, "item 20: the peaty surface layer is 7.5 cm or more (histic); only the humose mineral part was counted")

  # 6 in the Podzols (p. 40): a Bh, 0.6 % OC or more, more than 2.5 cm
  bh <- which(d$known & d$master == "B" & .ie_has(d$suffix, "h"))
  f$humic_podzol <- if (length(bh)) {
    do.call(.ie_or, lapply(bh, function(i) {
      th <- x$thick[i]
      .ie_and(.ie_tv(.ie_ge(x$oc_lo[i], x$oc_hi[i], 0.6), M_OC),
              .ie_tv(if (is.na(th)) NA else th > 2.5, "bottom_cm"))
    }))
  } else if (x$des_any) .ie_tv(FALSE) else .ie_tv(NA, "designation")

  # 7 drained, in the Alluvial soils (item 8, p. 36): the Drained Alluvial
  # soils are those with no gleying within 40 cm (05.0 to 05.6 all have it)
  f$drained_alluvial <- .ie_not(f$gley40)

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 24): 7, 8, 9 in the peat soils (p. 31): management history, from
  # the site; undecided when not recorded
  pe <- .ie_txt(site[["peat_extraction"]])
  lu <- .ie_txt(site[["land_use"]])
  lu_cut <- grepl("cut-?over|hand[- ]?cut|turf[- ]?cut", lu)
  lu_ind <- grepl("milled|milling|cut-?away|industrial|machine|sod peat", lu)
  f$cut_peat <- if (grepl("hand", pe)) .ie_tv(TRUE)
    else if (grepl("industrial|none|^no", pe)) .ie_tv(FALSE)
    else if (lu_cut) .ie_tv(TRUE, notes = "item 24: hand cutting read from land_use")
    else .ie_tv(NA, c("peat_extraction", "land_use"))
  f$industrial_peat <- if (grepl("industrial", pe)) .ie_tv(TRUE)
    else if (grepl("hand|none|^no", pe)) .ie_tv(FALSE)
    else if (lu_ind) .ie_tv(TRUE, notes = "item 24: industrial extraction read from land_use")
    else .ie_tv(NA, c("peat_extraction", "land_use"))
  ad <- suppressWarnings(as.logical(unlist(site[["artificially_drained"]])[1L]))
  if (length(ad) != 1L) ad <- NA
  earthy <- function() {
    ok <- rep(FALSE, n)
    for (i in seq_len(n)) {
      if (!(d$known[i] && d$master[i] == "O" && (.ie_has(d$suffix[i], "p") || .ie_has(d$suffix[i], "h")))) break
      ok[i] <- TRUE
    }
    rows <- which(ok)
    if (!length(rows)) return(.ie_tv(FALSE))
    fb <- x$fibre[rows]
    if (anyNA(fb)) return(.ie_tv(NA, "fiber_content_rubbed_pct"))
    keep <- rows[fb < 15]
    .ie_tv(sum(pmax(0, x$thick[keep]), na.rm = TRUE) >= 20 && length(keep) == length(rows))
  }
  f$drained_peat <- if (isFALSE(ad)) .ie_tv(FALSE)
    else if (isTRUE(ad)) earthy()
    else .ie_tv(NA, "artificially_drained")

  # v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 24): 9 anthropic, mineral soils (pp. 28, 31): a terric T horizon 40
  # cm or more thick (fewer than 20 % artefacts, base saturation 50 % or
  # more where recorded), or anthropic material recorded, or soil inverted
  t_rows <- which(d$known & d$master == "T")
  t_ok <- t_rows[!( (!is.na(x$artefacts[t_rows]) & x$artefacts[t_rows] >= 20) |
                    (!is.na(x$bs[t_rows]) & x$bs[t_rows] < 50))]
  am <- x$anthropic[!is.na(x$anthropic) & nzchar(x$anthropic) & !grepl("^none|^no", x$anthropic)]
  inv <- .ie_txt(site[["mechanical_mixing_purpose"]])
  f$anthropic <- if (sum(pmax(0, x$thick[t_ok]), na.rm = TRUE) >= 40 || length(am)) .ie_tv(TRUE)
    else if (nzchar(inv)) .ie_tv(TRUE, notes = "item 24: soil inversion or mixing recorded (mechanical_mixing_purpose)")
    else if (x$des_any || any(!is.na(x$anthropic)))
      .ie_tv(FALSE, notes = "item 24: no terric T horizon of 40 cm and no anthropic material recorded, read as not anthropic")
    else .ie_tv(NA, c("designation", "anthropic_material"))

  f
}


#' A criterion of the Irish Soil Classification
#'
#' The predicate the rule files of \code{ie_sis2014} call: one question of
#' the key to the Great Soil Groups (Simo et al. 2014, Figure 5) or one
#' diagnostic feature of the subgroups (pp. 29-31), as soilKey reads it
#' (\code{system.file("rules", "ie_sis2014", "readings.yaml", package =
#' "soilKey")}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param name The criterion (e.g. \code{"organic"}, \code{"shallow"},
#'   \code{"fe_al"}, \code{"humic"}).
#' @param negate Whether the class needs the criterion not met.
#' @return A \code{\link{DiagnosticResult}}; its evidence lists the
#'   provisional readings the result rests on (\code{iesis_caps}).
#' @keywords internal
#' @noRd
criterion_iesis <- function(pedon, name, negate = FALSE) {
  a <- .ie_analyse(pedon)
  r <- a[[name]]
  if (is.null(r)) {
    return(DiagnosticResult$new(name = name, passed = NA, missing = paste0("diagnostic_", name),
                                notes = sprintf("Unknown Irish criterion '%s'", name)))
  }
  v <- r$value
  if (isTRUE(negate)) v <- !v
  DiagnosticResult$new(
    name = if (isTRUE(negate)) paste0("not ", name) else name,
    passed = v,
    evidence = list(iesis_caps = r$caps, iesis_notes = r$notes),
    missing = if (is.na(v)) r$missing else character(0),
    reference = "Simo et al. (2014), Irish SIS Final Technical Report 10, pp. 17, 20-31",
    notes = if (length(c(r$caps, r$notes))) paste(c(r$caps, r$notes), collapse = "; ") else NA_character_)
}
