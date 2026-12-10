# =============================================================================
# v0.9.509 -- the Romanian soil taxonomy (Sistemul Roman de Taxonomie a
# Solurilor, SRTS 2012, pre-editorial version): the profile as the key reads
# it and the diagnostic horizons and properties of chapter 3 (pp. 25-46).
# The key is in R/key-srts.R, the subtype qualifiers in R/srts-subtypes.R,
# the notation in R/designation-srts.R.
#
# The SRTS takes its diagnostics from FAO 1988, WRB 1998-2006 and the Keys
# to Soil Taxonomy 2006 with Romanian numbers (V 53 %, organic matter rather
# than organic carbon, 0.35 % OM in fluvic material). They are written here
# with soilKey's layer readers (Munsell hue units, the USDA andic layer
# status) and the Romanian thresholds as parameters.
#
# Three-valued throughout: TRUE, FALSE, NA (undecided). A reading that takes
# something not recorded as met leaves a flag (.srts_flag()), which
# classify_ro_srts2012() reports. Every reading is listed in
# inst/rules/ro_srts2012/readings.yaml. Package code is ASCII: Romanian
# letters are written \uXXXX.
#
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 5, pp. 25-26, 30, 34): every
# threshold of the text is in organic matter (humus); OM = organic carbon x
# 1.724, the factor of the Romanian methodology of 1987.
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 27, pp. 56-57, 66, 78-79):
# depths are counted from the mineral surface (an O above lies at negative
# depths); the Histisoluri are measured from the top of the T.
# =============================================================================

.SRTS_REF <- "Florea N., Munteanu I. (coord.) (2012). SRTS 2012 (pre-editorial version)."
.SRTS_OM_FACTOR <- 1.724

# A DiagnosticResult of an SRTS test; `missing` names what is not recorded
# and would decide an undecided test.
.srts_result <- function(name, passed, x = NULL, missing = character(0), where = "",
                         layers = integer(0), evidence = list()) {
  passed <- as.logical(passed)[1L]
  missing <- if (!is.na(passed)) character(0) else .srts_unrecorded(x, missing)
  DiagnosticResult$new(name = name, passed = passed, layers = as.integer(layers),
                       evidence = evidence, missing = unique(missing),
                       reference = trimws(paste(.SRTS_REF, where)), notes = NA_character_)
}

# Of the attributes `attrs`, those some soil row (or the site) does not
# record; "bottom_cm" when all are (the part below the description decides).
.srts_unrecorded <- function(x, attrs) {
  attrs <- unique(as.character(attrs))
  if (is.null(x) || !length(attrs)) return(attrs)
  out <- attrs[vapply(attrs, function(a) {
    if (startsWith(a, "site$")) {
      v <- x$site[[sub("^site\\$", "", a)]]
      return(is.null(v) || all(is.na(v)))
    }
    v <- x$h[[a]]
    if (is.null(v)) return(TRUE)
    v <- v[!x$rock]
    length(v) > 0L && any(is.na(v) | (is.character(v) & !nzchar(trimws(ifelse(is.na(v), "", v)))))
  }, NA)]
  if (!length(out)) "bottom_cm" else out
}

# Record a reading that took something not recorded as met.
.srts_flag <- function(x, msg) {
  if (!is.null(x$flags)) assign(msg, TRUE, envir = x$flags)
  invisible(NULL)
}

# Record a decision that rests on a number the text does not give (a
# soilKey reading): the classifier caps the evidence grade at C (Hugo's
# rules, 2026-12-09).
.srts_cap <- function(x, msg) {
  if (!is.null(x$caps)) assign(msg, TRUE, envir = x$caps)
  invisible(NULL)
}

# A value computed once per profile view.
.srts_cache <- function(x, key, expr) {
  if (!is.null(x$cache[[key]])) return(x$cache[[key]])
  v <- expr
  assign(key, v, envir = x$cache)
  v
}

# Three-valued helpers.
.srts_and <- function(a, b) ifelse(a %in% FALSE | b %in% FALSE, FALSE, ifelse(a %in% TRUE & b %in% TRUE, TRUE, NA))
.srts_or <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(a %in% FALSE & b %in% FALSE, FALSE, NA))
.srts_not <- function(a) ifelse(is.na(a), NA, !a)
.srts_any <- function(v) if (any(v %in% TRUE)) TRUE else if (any(is.na(v))) NA else FALSE
.srts_all <- function(v) if (any(v %in% FALSE)) FALSE else if (any(is.na(v))) NA else TRUE
.srts_num <- function(v, n) { v <- suppressWarnings(as.numeric(v %||% rep(NA_real_, n))); if (length(v) != n) rep(NA_real_, n) else v }
.srts_chr <- function(v, n) {
  v <- v %||% rep(NA_character_, n)
  if (length(v) != n) v <- rep(NA_character_, n)
  out <- tolower(trimws(as.character(v)))
  out[!is.na(out) & !nzchar(out)] <- NA_character_
  out
}
# A threshold test on a numeric vector: TRUE / FALSE / NA.
.srts_ge <- function(v, t) ifelse(is.na(v), NA, v >= t)
.srts_gt <- function(v, t) ifelse(is.na(v), NA, v > t)
.srts_lt <- function(v, t) ifelse(is.na(v), NA, v < t)
.srts_le <- function(v, t) ifelse(is.na(v), NA, v <= t)
.srts_site1 <- function(x, k) { v <- x$site[[k]]; if (is.null(v) || !length(v)) NA else unlist(v)[1L] }
.srts_site_num <- function(x, k) suppressWarnings(as.numeric(.srts_site1(x, k)))
.srts_site_chr <- function(x, k) { v <- .srts_site1(x, k); if (is.na(v)) NA_character_ else tolower(trimws(as.character(v))) }

# Carbonate rock or material words (limestone, dolomite, marl ...).
.SRTS_CALC_RE <- "limest|calcar|calcair|dolom|marl|marn|chalk|creta|travert|tufa|gyps|gips|magnesit"


# ---- the profile as the SRTS reads it -----------------------------------------

#' The profile read for the Romanian key (memoised within a classification).
#' @noRd
.srts_x <- function(pedon) .memo(pedon, ".srts_x", list(), .srts_x_uncached(pedon))

.srts_x_uncached <- function(pedon) {
  h <- as.data.frame(pedon$horizons, stringsAsFactors = FALSE)
  n <- nrow(h)
  site <- pedon$site %||% list()
  top <- .srts_num(h$top_cm, n); bot <- .srts_num(h$bottom_cm, n)
  ord <- order(top, na.last = NA)
  pp <- .srts_parse_desig(h$designation %||% rep(NA_character_, n))
  nt <- .srts_notation(pedon)
  x <- list(h = h, n = n, site = site, top = top, bot = bot, ord = ord, pp = pp,
            srts = isTRUE(nt$srts), notation = nt, flags = new.env(parent = emptyenv()), caps = new.env(parent = emptyenv()),
            cache = new.env(parent = emptyenv()))
  x$master <- vapply(pp, function(p) p$master, "")
  x$masters <- vapply(pp, function(p) p$masters, "")
  # buried: the b prefix (SRTS) or a b suffix (FAO)
  x$buried <- vapply(pp, function(p) p$buried || (!x$srts && "b" %in% p$tok), NA)
  oc <- .srts_num(h$oc_pct, n)
  x$oc <- oc
  x$om <- oc * .SRTS_OM_FACTOR
  x$clay <- .srts_num(h$clay_pct, n)
  bedrock <- .srts_num(h$bedrock_pct, n)
  x$rock <- (!is.na(x$master) & x$master == "R") | (!is.na(bedrock) & bedrock >= 95)
  # organic material (p. 25): 35 % OM when not saturated; when saturated,
  # 20 % OM with no clay to 35 % at 60 % clay, linear between
  wsd <- .srts_num(h$water_saturation_days, n)
  sat <- ifelse(is.na(wsd), NA, wsd > 30)
  lim_sat <- pmin(35, 20 + 0.25 * ifelse(is.na(x$clay), 60, x$clay))
  org_des <- !is.na(x$master) & (x$master == "O" | (x$master == "T" & x$srts) | x$master == "H")
  organic <- ifelse(!is.na(x$om),
                    ifelse(x$om >= 35, TRUE, ifelse(x$om < 20, FALSE, ifelse(sat %in% TRUE, x$om >= lim_sat, ifelse(is.na(sat), NA, FALSE)))),
                    ifelse(org_des, TRUE, ifelse(!is.na(x$master), FALSE, NA)))
  organic[x$rock] <- FALSE
  x$organic <- organic
  # peat (T, p. 30): organic material saturated more than a month in most
  # years (unless drained); an O is saturated less. Read from the saturation
  # days, else from the master (T in the SRTS notation, H in the FAO one, O
  # for the folic); undecided otherwise.
  peat_des <- !is.na(x$master) & ((x$master == "T" & x$srts) | x$master == "H")
  # an O is the unsaturated litter (folic) in the SRTS and FAO notations; in
  # another notation (the USDA Oi, Oe, Oa) it may be peat: undecided
  # without the saturation (ro_srts2012 reading R13)
  o_des <- !is.na(x$master) & x$master == "O"
  o_usda <- o_des & !x$srts & grepl("^O[aei]", as.character(h$designation %||% rep(NA_character_, n)))
  o_des <- o_des & !o_usda
  x$peat <- ifelse(organic %in% FALSE, FALSE,
             ifelse(!is.na(sat), sat & !(organic %in% FALSE),
             ifelse(peat_des, TRUE, ifelse(o_des, FALSE, NA))))
  x$folic <- ifelse(organic %in% FALSE, FALSE,
              ifelse(!is.na(sat), !sat & !(organic %in% FALSE),
              ifelse(o_des, TRUE, ifelse(peat_des, FALSE, NA))))
  # the soil surface and the mineral surface (item 27): the top of the first
  # row that is not an O
  x$surface <- if (length(ord)) top[ord[1L]] else 0
  first_soil <- ord[!(x$folic[ord] %in% TRUE) & !(x$organic[ord] %in% TRUE & !(x$peat[ord] %in% TRUE))][1L]
  x$ms <- if (length(first_soil) && !is.na(first_soil)) top[first_soil] else x$surface
  if (is.na(x$ms)) x$ms <- 0
  x$d <- top - x$ms            # depth of the top of each row (cm from the mineral surface)
  x$db <- bot - x$ms
  x$last <- if (length(ord)) ord[length(ord)] else NA_integer_
  x$deepest <- suppressWarnings(max(c(bot, top), na.rm = TRUE)) - x$ms
  if (!is.finite(x$deepest)) x$deepest <- NA_real_
  x$ends_on_rock <- !is.na(x$last) && x$rock[x$last]
  x$mineral <- !(organic %in% TRUE) & !x$rock
  x
}

# A suffix token of row i (in the first segment, or any segment).
.srts_has <- function(x, i, tok, any_seg = FALSE) {
  p <- x$pp[[i]]
  tok %in% (if (any_seg) p$all_tok else p$tok)
}
.srts_has_v <- function(x, tok, any_seg = FALSE) vapply(seq_len(x$n), function(i) any(.srts_has(x, i, tok, any_seg)), NA)

# The row directly above or below row i (touching depths).
.srts_above <- function(x, i) {
  j <- which(!is.na(x$bot) & abs(x$bot - x$top[i]) < 1 & seq_len(x$n) != i)
  if (length(j)) j[1L] else NA_integer_
}
.srts_below <- function(x, i) {
  j <- which(!is.na(x$top) & abs(x$top - x$bot[i]) < 1 & seq_len(x$n) != i)
  if (length(j)) j[1L] else NA_integer_
}

# Runs of adjoining rows (in depth order) holding `ok`: TRUE when a run of
# surely TRUE rows is `min_th` cm thick or more and starts at or above
# `top_max` cm (and at or below `top_min`) from the mineral surface (or the
# soil surface, ref = "surface"); NA when only a run of TRUE or NA rows
# would, or (open) when one could begin below a description that ends above
# top_max; FALSE otherwise. With passed, top, bottom and the layers.
.srts_runs <- function(x, ok, min_th = 0, top_max = Inf, ref = c("ms", "surface"),
                       open = TRUE, top_min = -Inf) {
  ref <- match.arg(ref)
  r0 <- if (ref == "ms") x$ms else x$surface
  find <- function(sel) {
    idx <- x$ord[sel[x$ord] & !is.na(x$top[x$ord]) & !is.na(x$bot[x$ord])]
    if (!length(idx)) return(NULL)
    runs <- list(); cur <- idx[1L]; end <- x$bot[idx[1L]]
    for (i in idx[-1L]) {
      if (x$top[i] <= end + 0.5) { cur <- c(cur, i); end <- max(end, x$bot[i]) }
      else { runs[[length(runs) + 1L]] <- cur; cur <- i; end <- x$bot[i] }
    }
    runs[[length(runs) + 1L]] <- cur
    for (rr in runs) {
      t <- min(x$top[rr]) - r0; b <- max(x$bot[rr]) - r0
      if (b - t >= min_th - 1e-9 && t <= top_max + 1e-9 && t >= top_min - 1e-9)
        return(list(layers = rr, top = t, bottom = b))
    }
    NULL
  }
  sure <- find(ok %in% TRUE)
  if (!is.null(sure)) return(c(list(passed = TRUE), sure))
  maybe <- find(!(ok %in% FALSE))
  if (!is.null(maybe)) return(c(list(passed = NA), maybe))
  if (open && !x$ends_on_rock && is.finite(top_max) &&
      (is.na(x$deepest) || x$deepest + x$ms - r0 < top_max - 1e-9))
    return(list(passed = NA, layers = integer(0), top = NA_real_, bottom = NA_real_))
  list(passed = FALSE, layers = integer(0), top = NA_real_, bottom = NA_real_)
}

# Total thickness (cm) of the rows holding `ok` between `from` and `to` cm
# below the mineral surface: c(sure, possible).
.srts_sum_th <- function(x, ok, from, to, ref = c("ms", "surface")) {
  ref <- match.arg(ref)
  r0 <- if (ref == "ms") x$ms else x$surface
  t <- pmax(x$top - r0, from); b <- pmin(x$bot - r0, to)
  th <- ifelse(is.na(t) | is.na(b), 0, pmax(0, b - t))
  gap <- if (x$ends_on_rock) 0 else max(0, (to - from) - sum(th))
  c(sure = sum(th[ok %in% TRUE]), possible = sum(th[!(ok %in% FALSE)]) + gap)
}

# Depth (cm from the mineral surface) of the top of the first row surely
# holding `ok`, Inf when none can, NA when only an undecided row could be
# first.
.srts_first <- function(x, ok) {
  s <- x$ord[ok[x$ord] %in% TRUE]
  m <- x$ord[is.na(ok[x$ord])]
  ds <- if (length(s)) x$d[s[1L]] else Inf
  dm <- if (length(m)) x$d[m[1L]] else Inf
  if (dm < ds) NA_real_ else ds
}

# Rock: the depth of the first hard rock row, Inf when the description does
# not reach one.
.srts_rock_depth <- function(x) {
  r <- x$ord[x$rock[x$ord]]
  if (length(r)) x$d[r[1L]] else Inf
}

# Base saturation V % (item 6, p. 41): ammonium acetate at pH 8.3, from the
# sum of bases and the CEC at pH 8.2 when both are recorded, else bs_pct
# (pH 7) with a flag; NA when neither.
.srts_v <- function(x) .srts_cache(x, "v", {
  sb <- .srts_num(x$h$sum_bases_cmol, x$n)
  if (all(is.na(sb))) {
    ca <- .srts_num(x$h$ca_cmol, x$n); mg <- .srts_num(x$h$mg_cmol, x$n)
    k <- .srts_num(x$h$k_cmol, x$n); na <- .srts_num(x$h$na_cmol, x$n)
    sb <- ca + mg + k + na
  }
  c82 <- .srts_num(x$h$cec_ph82_cmol, x$n)
  v82 <- ifelse(!is.na(sb) & !is.na(c82) & c82 > 0, pmin(100, 100 * sb / c82), NA_real_)
  bs <- .srts_num(x$h$bs_pct, x$n)
  if (any(is.na(v82) & !is.na(bs)))
    .srts_flag(x, "V % read from bs_pct (pH 7) for the ammonium acetate value at pH 8.3 (item 6)")
  ifelse(!is.na(v82), v82, bs)
})

# Eutric and dystric properties per row (item 30, p. 39): carbonate-free;
# V > 53 %, except 53-60 % with extractable Al > 2 me/100 g, which is
# dystric. Returns "eu", "di", "ca" (carbonates present) or NA.
.srts_eudi <- function(x) .srts_cache(x, "eudi", {
  v <- .srts_v(x)
  al <- .srts_num(x$h$al_kcl_cmol, x$n)
  al <- ifelse(is.na(al), .srts_num(x$h$al_cmol, x$n), al)
  carb <- .srts_carb_fine(x)
  out <- ifelse(is.na(v), NA_character_,
         ifelse(v <= 53, "di",
         ifelse(v > 60, "eu",
         ifelse(is.na(al), NA_character_, ifelse(al > 2, "di", "eu")))))
  out[carb %in% TRUE] <- "ca"
  out[is.na(out) & carb %in% TRUE] <- "ca"
  out
})

# Carbonates in the fine earth per row (effervescence with 1:3 HCl): CaCO3
# above 0, or effervescence recorded; NA when neither.
.srts_carb_fine <- function(x) .srts_cache(x, "carb", {
  ca <- .srts_num(x$h$caco3_pct, x$n)
  ef <- .srts_chr(x$h$effervescence_class, x$n)
  ifelse(!is.na(ca), ca > 0.5, ifelse(!is.na(ef), !grepl("^(none|no|non|nil)", ef), NA))
})

# Coarse texture (item 29): clay 12 % or less.
.srts_coarse <- function(x) .srts_le(x$clay, 12)


# ---- the surface horizon: Am, Au, Ao, Amf (p. 26, 34) ----------------------

# The rows of the surface A: from the first mineral row, the adjoining rows
# whose master is a single A. Without designations, the first mineral row
# (flagged).
.srts_a_rows <- function(x) .srts_cache(x, "a_rows", {
  rows <- x$ord[x$mineral[x$ord] & !(x$peat[x$ord] %in% TRUE) & !x$buried[x$ord]]
  if (!length(rows)) return(integer(0))
  if (all(is.na(x$master[rows]))) {
    .srts_flag(x, "surface A read as the first mineral row (no designations)")
    return(rows[1L])
  }
  out <- integer(0)
  for (i in rows) {
    if (!is.na(x$masters[i]) && x$masters[i] == "A" && !x$pp[[i]]$mixed) out <- c(out, i) else break
  }
  out
})

# Moist colour as SRTS reads it: value and chroma of the matrix.
.srts_val <- function(x) .srts_num(x$h$munsell_value_moist, x$n)
.srts_chroma <- function(x) .srts_num(x$h$munsell_chroma_moist, x$n)

# Am (kind "m") or Au (kind "u") on the surface A (p. 26): value and chroma
# below 3.5 moist, value below 5.5 dry (no dry limit and moist value below 5
# with 40 % fine lime); OM 1 % or more (0.8 % in sandy soils); not massive
# and hard when dry; V above 53 % (Am) or at most 53 % (Au); 25 cm thick, or
# 20 cm with rock within 75 cm or over an Ame, AC or B with mollic colours
# on top, or 10 cm directly over hard rock. Under the SRTS notation the
# suffix decides where the data leave it undecided (flagged).
.srts_dark_a <- function(x, kind = c("m", "u")) {
  kind <- match.arg(kind)
  .srts_cache(x, paste0("dark_a_", kind), {
    a <- .srts_a_rows(x)
    if (!length(a)) return(list(passed = FALSE, rows = a))
    vm <- .srts_val(x)[a]; cm <- .srts_chroma(x)[a]
    vd <- .srts_num(x$h$munsell_value_dry, x$n)[a]
    ca <- .srts_num(x$h$caco3_pct, x$n)[a]
    lime40 <- !is.na(ca) & ca >= 40
    col <- ifelse(is.na(vm) | is.na(cm), NA, cm < 3.5 & ifelse(lime40, vm < 5, vm < 3.5))
    dry <- ifelse(lime40, TRUE, ifelse(is.na(vd), NA, vd < 5.5))
    if (any(is.na(dry) & !(col %in% FALSE))) {
      .srts_flag(x, "Am/Au: dry colour not recorded, read as met (p. 26)")
      dry[is.na(dry)] <- TRUE
    }
    om <- x$om[a]
    sandy <- .srts_coarse(x)[a]
    om_ok <- ifelse(is.na(om), NA, om >= ifelse(sandy %in% TRUE, 0.8, 1))
    v <- .srts_v(x)[a]
    v_ok <- if (kind == "m") .srts_gt(v, 53) else .srts_le(v, 53)
    st <- .srts_chr(x$h$structure_type, x$n)[a]
    sd <- .srts_chr(x$h$strength_dry, x$n)[a]
    massive_hard <- !is.na(st) & grepl("massive", st) & !is.na(sd) & grepl("hard", sd) & !grepl("slightly", sd)
    # the dark horizon is the run of A rows from the top that meet the row
    # criteria; the thickness rules apply to it
    r_ok <- vapply(seq_along(a), function(k) .srts_all(c(col[k], dry[k], om_ok[k], v_ok[k], !massive_hard[k])), NA)
    lead <- function(ok) { n <- 0L; for (k in seq_along(ok)) if (isTRUE(ok[k])) n <- k else break; n }
    n_sure <- lead(r_ok); n_poss <- lead(!(r_ok %in% FALSE))
    th_of <- function(k) if (k == 0L) 0 else sum(pmax(0, x$bot[a[seq_len(k)]] - x$top[a[seq_len(k)]]), na.rm = TRUE)
    rk <- .srts_rock_depth(x)
    th_rule <- function(k) {
      if (k == 0L) return(FALSE)
      th <- th_of(k)
      nxt <- .srts_below(x, a[k])
      on_rock <- !is.na(nxt) && x$rock[nxt]
      if (th >= 25) TRUE else if (th >= 10 && on_rock) TRUE
      else if (th >= 20) { if (rk <= 75) TRUE else if (!is.na(nxt)) .srts_intermediate_dark(x, nxt) else FALSE }
      else FALSE
    }
    t_sure <- th_rule(n_sure); t_poss <- th_rule(n_poss)
    rows_ok <- if (isTRUE(t_sure)) TRUE else if (!(t_poss %in% FALSE)) NA else FALSE
    th_ok <- TRUE
    th <- th_of(n_poss)
    a <- a[seq_len(max(n_poss, 1L))]
    v <- .srts_and(rows_ok, th_ok)
    # the SRTS designation where the data leave it undecided
    if (is.na(v) && x$srts) {
      tk <- x$pp[[a[1L]]]$tok
      des <- if (kind == "m") any(c("m", "mf", "me") %in% tk) else "u" %in% tk
      oth <- if (kind == "m") any(c("u", "o") %in% tk) else any(c("m", "mf", "me", "o") %in% tk)
      if (des) { v <- TRUE; .srts_flag(x, sprintf("A%s read from the designation (data incomplete)", kind)) }
      else if (oth) v <- FALSE
    }
    list(passed = v, rows = a, thickness = th)
  })
}

# Am forestalic (item 10, pp. 34, 54, 82): an Am with medium to large
# subangular structure in its middle or lower part (structure recorded, or
# the Amf designation of the SRTS notation).
.srts_amf <- function(x) .srts_cache(x, "amf", {
  am <- .srts_dark_a(x, "m")
  if (am$passed %in% FALSE || !length(am$rows)) return(FALSE)
  if (x$srts && any(vapply(am$rows, function(i) "mf" %in% x$pp[[i]]$tok, NA))) return(TRUE)
  low <- am$rows[length(am$rows)]
  st <- .srts_chr(x$h$structure_type, x$n)[low]
  sz <- .srts_chr(x$h$structure_size, x$n)[low]
  s <- if (is.na(st)) NA else if (!grepl("subangular", st)) FALSE
       else if (is.na(sz)) NA else grepl("medium|coarse|large|very coarse", sz)
  .srts_and(am$passed, s)
})

# The kind of the surface A: "m", "u", "o" or NA.
.srts_a_kind <- function(x) {
  m <- .srts_dark_a(x, "m")$passed; u <- .srts_dark_a(x, "u")$passed
  if (isTRUE(m)) "m" else if (isTRUE(u)) "u" else if (isFALSE(m) && isFALSE(u)) "o" else NA_character_
}

# Is row i an intermediate horizon (AC, AR, AB, a B) for the class tests?
.srts_is_intermediate <- function(x, i) {
  ms <- x$masters[i]
  if (is.na(ms)) return(NA)
  # an A below the dark run is read as the horizon under it (its colours
  # decide)
  ms %in% c("A", "AC", "AR", "AB", "BA") || substr(ms, 1L, 1L) == "B"
}

# Dark (mollic or umbric) colours in the upper 10 cm of row i, at least on
# the ped faces (items 7-8, pp. 54, 79): value and chroma below 3.5 moist on
# the faces (coatings_*) when recorded, else in the matrix; NA when no
# colour is recorded.
.srts_intermediate_dark <- function(x, i) {
  fv <- .srts_num(x$h$coatings_value_moist, x$n)[i]
  fc <- .srts_num(x$h$coatings_chroma_moist, x$n)[i]
  if (!is.na(fv) && !is.na(fc) && fv < 3.5 && fc < 3.5) return(TRUE)
  v <- .srts_val(x)[i]; c <- .srts_chroma(x)[i]
  if (is.na(v) || is.na(c)) return(NA)
  v < 3.5 && c < 3.5
}

# The class colour test of the Cernisoluri and Umbrisoluri: the surface A of
# the kind, then an AC, AR, Bv or Bt with dark colours on top.
.srts_dark_sequence <- function(x, kind = c("m", "u")) {
  kind <- match.arg(kind)
  a <- .srts_dark_a(x, kind)
  if (a$passed %in% FALSE || !length(a$rows)) return(FALSE)
  nxt <- .srts_below(x, a$rows[length(a$rows)])
  if (is.na(nxt)) return(if (x$ends_on_rock) FALSE else NA)
  if (x$rock[nxt]) {
    # v0.9.509 (Hugo, 2026-12-09, ro_srts2012 reading R1): an A directly on
    # hard rock (10 cm or more) has no intermediate horizon to test; the
    # class is given on the A alone, flagged.
    .srts_flag(x, "dark A directly on hard rock: class colour test read as met (reading R1)")
    return(a$passed)
  }
  im <- .srts_is_intermediate(x, nxt)
  if (is.na(im)) .srts_flag(x, "horizon under the A read as intermediate (no designation)")
  dk <- .srts_intermediate_dark(x, nxt)
  .srts_and(a$passed, .srts_and(if (is.na(im)) TRUE else im, dk))
}


# ---- E horizons (pp. 26-27) ----------------------------------------------------

# E rows: master E (any notation), or the E of E+B.
.srts_e_rows <- function(x) which(!is.na(x$master) & x$master == "E" & x$mineral & !x$buried)

# The kind of each E row: "a" (albic: dry value above 6.5 and chroma below
# 3), "lv" (luvic), NA when the dry colour is not recorded and the SRTS
# suffix does not say.
.srts_e_kind <- function(x) {
  e <- .srts_e_rows(x)
  vd <- .srts_num(x$h$munsell_value_dry, x$n); cd <- .srts_num(x$h$munsell_chroma_dry, x$n)
  out <- rep(NA_character_, x$n)
  for (i in e) {
    if (!is.na(vd[i]) && !is.na(cd[i])) out[i] <- if (vd[i] > 6.5 && cd[i] < 3) "a" else "lv"
    else if (x$srts && "a" %in% x$pp[[i]]$tok) out[i] <- "a"
    else if (x$srts && any(c("lv", "l") %in% x$pp[[i]]$tok)) out[i] <- "lv"
  }
  out
}

# An E present (any kind): TRUE / FALSE / NA (no designations).
.srts_e_present <- function(x) {
  if (length(.srts_e_rows(x))) return(TRUE)
  if (all(is.na(x$master[x$mineral]))) NA else FALSE
}

# An albic E (Ea) 10 cm thick or more (albic qualifier, p. 69).
.srts_albic <- function(x, min_th = 10) {
  k <- .srts_e_kind(x)
  ok <- ifelse(seq_len(x$n) %in% .srts_e_rows(x), ifelse(is.na(k), NA, k == "a"), FALSE)
  .srts_runs(x, ok, min_th = min_th, open = FALSE)$passed
}


# ---- B horizons: Bt, Btna, Bv, Bs, Bhs, Bcp, Bpp (pp. 27-31) --------------

# The clay of the eluvial horizon above the first B: the last A or E row
# above it.
.srts_eluvial_clay <- function(x, i) {
  above <- x$ord[x$top[x$ord] < x$top[i] & x$mineral[x$ord] & !is.na(x$master[x$ord]) & x$master[x$ord] %in% c("A", "E")]
  if (!length(above)) return(list(clay = NA_real_, row = NA_integer_))
  r <- above[length(above)]
  list(clay = x$clay[r], row = r)
}

# Argic per row (p. 28): a B with the clay increase over the eluvial
# horizon (under 15 % clay, 3 points more; 15-40 %, 1.2 times; over 40 %, 8
# points; a smectitic Bt directly under the A, 1.1 times); without clay data,
# the t of the designation (any notation).
.srts_argic_rows <- function(x) .srts_cache(x, "argic_rows", {
  out <- rep(FALSE, x$n)
  smec <- .srts_num(x$h$smectite_pct, x$n)
  for (i in seq_len(x$n)) {
    m <- x$master[i]
    if (!x$mineral[i] || x$buried[i]) next
    if (!is.na(m) && m != "B") next
    tok <- x$pp[[i]]$tok
    el <- .srts_eluvial_clay(x, i)
    inc <- NA
    if (!is.na(x$clay[i]) && !is.na(el$clay)) {
      e <- el$clay
      ratio <- if (!is.na(smec[i]) && smec[i] >= 50 && !is.na(el$row) && x$master[el$row] == "A") 1.1 else 1.2
      inc <- if (e < 15) x$clay[i] >= e + 3 else if (e <= 40) x$clay[i] >= ratio * e else x$clay[i] >= e + 8
    }
    des <- if (is.na(m)) NA else if (any(c("t", "tna") %in% tok)) TRUE
           else if (any(c("v", "s", "hs", "cp", "pp") %in% tok) || (!x$srts && "w" %in% tok)) FALSE else NA
    out[i] <- if (!is.na(inc)) inc else des
    if (is.na(m) && is.na(inc)) out[i] <- NA
  }
  out
})

# The argic horizon (Bt, including Btna): a run of argic rows with the
# thickness of p. 29 (25 cm where the solum is under 75 cm, 35 cm where it
# is 75-100 cm, over 45 cm where deeper); lamellae of 1 cm or more summing
# 15 cm (lamellae_cumulative_cm) make a Bt lamelar, less a Bv lamelar.
.srts_argic <- function(x) .srts_cache(x, "argic", {
  ok <- .srts_argic_rows(x)
  lam <- .srts_num(x$h$lamellae_cumulative_cm, x$n)
  ok[!is.na(lam) & lam < 15 & ok %in% TRUE] <- FALSE
  sol <- x$ord[!is.na(x$master[x$ord]) & x$master[x$ord] %in% c("A", "E", "B") & x$mineral[x$ord]]
  solum <- if (length(sol)) max(x$db[sol], na.rm = TRUE) else NA_real_
  need <- if (is.na(solum)) 25 else if (solum < 75) 25 else if (solum <= 100) 35 else 45.01
  r <- .srts_runs(x, ok, min_th = 0.1, open = FALSE)
  if (!(r$passed %in% FALSE) && length(r$layers)) {
    th <- r$bottom - r$top
    lamt <- lam[r$layers]
    if (any(!is.na(lamt) & lamt >= 15)) return(r)
    if (th < need) {
      r$passed <- FALSE
      .srts_flag(x, sprintf("argic too thin for its solum (%g of %g cm): read as cambic (p. 29)", th, ceiling(need)))
      r$thin <- TRUE
    }
  }
  r
})

# Exchangeable Na % of the CEC per row (esp_pct, or Na / CEC).
.srts_esp <- function(x) {
  esp <- .srts_num(x$h$esp_pct, x$n)
  na <- .srts_num(x$h$na_cmol, x$n); cec <- .srts_num(x$h$cec_cmol, x$n)
  ifelse(!is.na(esp), esp, ifelse(!is.na(na) & !is.na(cec) & cec > 0, 100 * na / cec, NA_real_))
}

# Btna (item 14, p. 31): an argic with Na above 15 % of the CEC on 15 cm in
# a subhorizon of its upper 20 cm; or, where the C has Na above 15 % within
# 200 cm, more Mg + Na than Ca + H in its upper 20 cm (H not measured leaves
# that path undecided). The SRTS tna (or the FAO Btn) where the data are
# silent.
.srts_btna <- function(x) .srts_cache(x, "btna", {
  bt <- .srts_argic(x)
  if (bt$passed %in% FALSE && !isTRUE(bt$thin)) {
    if (!length(bt$layers)) return(list(passed = FALSE, layers = integer(0)))
  }
  rows <- bt$layers
  if (!length(rows)) return(list(passed = if (is.na(bt$passed)) NA else FALSE, layers = integer(0)))
  esp <- .srts_esp(x)
  t0 <- bt$top
  upper <- rows[x$d[rows] < t0 + 20]
  a1 <- .srts_runs(x, ifelse(seq_len(x$n) %in% upper, .srts_gt(esp, 15), FALSE), min_th = 15, open = FALSE)$passed
  # the second path
  cs <- which(!is.na(x$master) & x$master == "C" & x$d < 200)
  c_sod <- .srts_any(.srts_gt(esp[cs], 15))
  mg <- .srts_num(x$h$mg_cmol, x$n); na <- .srts_num(x$h$na_cmol, x$n)
  ca <- .srts_num(x$h$ca_cmol, x$n); hh <- .srts_num(x$h$exch_acidity_kcl_cmol, x$n)
  hh[.srts_carb_fine(x) %in% TRUE] <- 0
  mgna <- ifelse(is.na(mg) | is.na(na) | is.na(ca) | is.na(hh), NA, (mg + na) > (ca + hh))
  a2 <- .srts_and(c_sod, .srts_any(mgna[upper]))
  bt_ok <- if (isTRUE(bt$thin)) TRUE else bt$passed
  v <- .srts_and(bt_ok, .srts_or(a1, a2))
  if (is.na(v)) {
    des <- vapply(rows, function(i) "tna" %in% x$pp[[i]]$tok || (!x$srts && "t" %in% x$pp[[i]]$tok && "n" %in% x$pp[[i]]$tok), NA)
    if (any(des)) { v <- TRUE; .srts_flag(x, "Btna read from the designation (exchange data incomplete)") }
  }
  list(passed = v, layers = rows)
})

# Spodic per row (p. 29): (Al + 1/2 Fe)ox above 0.5 % and twice that of the
# E or A above (when recorded); moist hue 5YR or redder, or 7.5YR with value
# 5 or less and chroma 4 or less; top below 10 cm of the mineral surface.
# Without oxalate data, a B with s or hs (any notation).
.srts_spodic_rows <- function(x) .srts_cache(x, "spodic_rows", {
  al <- .srts_num(x$h$al_ox_pct, x$n); fe <- .srts_num(x$h$fe_ox_pct, x$n)
  alfe <- al + fe / 2
  hu <- .munsell_hue_units(x$h$munsell_hue_moist %||% rep(NA_character_, x$n))
  v <- .srts_val(x); c <- .srts_chroma(x)
  out <- rep(FALSE, x$n)
  for (i in seq_len(x$n)) {
    m <- x$master[i]
    if (!x$mineral[i] || (!is.na(m) && m != "B") || x$buried[i]) next
    if (!is.na(x$d[i]) && x$d[i] < 10) next
    tok <- x$pp[[i]]$tok
    des <- if (is.na(m)) NA else any(c("s", "hs") %in% tok) && !("t" %in% tok)
    if (is.na(alfe[i])) { out[i] <- if (isTRUE(des)) TRUE else if (isFALSE(des)) FALSE else NA; next }
    up <- x$ord[x$top[x$ord] < x$top[i] & !is.na(x$master[x$ord]) & x$master[x$ord] %in% c("A", "E")]
    ratio_ok <- if (length(up) && !is.na(alfe[up[length(up)]])) alfe[i] > 2 * alfe[up[length(up)]] else TRUE
    col <- if (is.na(hu[i]) || is.na(v[i]) || is.na(c[i])) NA
           else hu[i] <= 12.5 || (hu[i] <= 15 && v[i] <= 5 && c[i] <= 4)
    out[i] <- .srts_and(alfe[i] > 0.5 && ratio_ok, col)
  }
  out
})
.srts_spodic <- function(x) .srts_runs(x, .srts_spodic_rows(x), min_th = 2.5, open = FALSE)

# Bcp (p. 29-30): the SRTS cp; or oxalate Al + 1/2 Fe above 0.5 %, hue 10YR,
# value 3 or less and chroma 2 or less, OM above 10 %.
.srts_bcp <- function(x) {
  al <- .srts_num(x$h$al_ox_pct, x$n); fe <- .srts_num(x$h$fe_ox_pct, x$n)
  hu <- .munsell_hue_units(x$h$munsell_hue_moist %||% rep(NA_character_, x$n))
  ok <- vapply(seq_len(x$n), function(i) {
    m <- x$master[i]
    if (!x$mineral[i] || (!is.na(m) && m != "B")) return(FALSE)
    if (x$srts && "cp" %in% x$pp[[i]]$tok) return(TRUE)
    a <- al[i] + fe[i] / 2
    if (is.na(a) || is.na(hu[i]) || is.na(x$om[i])) return(if (is.na(m)) NA else FALSE)
    a > 0.5 && hu[i] >= 17.5 && .srts_val(x)[i] <= 3 && .srts_chroma(x)[i] <= 2 && x$om[i] > 10
  }, NA)
  .srts_runs(x, ok, min_th = 2.5, open = FALSE)
}

# Bv per row (pp. 27-28): a B that is not a Bt, Btna, Bs, Bhs or Bcp, with
# evidence of alteration: the SRTS v (or the FAO w), or a pedogenic
# structure recorded; a B with no suffix and no structure is undecided.
.srts_cambic_rows <- function(x) .srts_cache(x, "cambic_rows", {
  bt <- .srts_argic(x); sp <- .srts_spodic_rows(x)
  st <- .srts_chr(x$h$structure_type, x$n)
  rs <- .srts_num(x$h$rock_structure_pct, x$n)
  vapply(seq_len(x$n), function(i) {
    m <- x$master[i]
    if (!x$mineral[i] || x$buried[i]) return(FALSE)
    if (is.na(m)) return(NA)
    if (m != "B") return(FALSE)
    if (i %in% bt$layers && isTRUE(bt$passed)) return(FALSE)
    if (sp[i] %in% TRUE) return(FALSE)
    tok <- x$pp[[i]]$tok
    if (any(c("t", "tna", "s", "hs", "cp") %in% tok)) {
      # a thin Bt (p. 29) or a Bt the clay data refute counts as Bv
      if ("t" %in% tok && !(.srts_argic_rows(x)[i] %in% TRUE && isTRUE(bt$passed))) return(TRUE)
      return(FALSE)
    }
    if (!is.na(rs[i]) && rs[i] >= 50) return(FALSE)
    if ((x$srts && any(c("v", "pp") %in% tok)) || (!x$srts && "w" %in% tok)) return(TRUE)
    if (!is.na(st[i])) return(!grepl("massive|single", st[i]))
    NA
  }, NA)
})
# The cambic horizon: 15 cm thick, its base 25 cm deep or more.
.srts_cambic <- function(x) .srts_cache(x, "cambic", {
  r <- .srts_runs(x, .srts_cambic_rows(x), min_th = 15, open = FALSE)
  if (!(r$passed %in% FALSE) && !is.na(r$bottom) && r$bottom < 25) r$passed <- FALSE
  r
})


# ---- C horizons: Cca, secondary carbonates (p. 30, 41) ---------------------

# Cca per row (item 15): carbonates above 12 % with 5 % more than the C
# below, or 5 % by volume of soft powdery or other secondary carbonate; the
# SRTS ca on a C (or the Cca) where the data are silent.
.srts_cca_rows <- function(x) .srts_cache(x, "cca_rows", {
  ca <- .srts_num(x$h$caco3_pct, x$n)
  soft <- .srts_num(x$h$carbonate_soft_pct, x$n); sec <- .srts_num(x$h$secondary_carbonates_pct, x$n)
  vapply(seq_len(x$n), function(i) {
    if (!x$mineral[i] || x$buried[i]) return(FALSE)
    des <- x$srts && "ca" %in% x$pp[[i]]$tok
    if (is.na(ca[i])) return(if (des) TRUE else if (!is.na(x$master[i]) && !(x$master[i] %in% c("B", "C", "A"))) FALSE else NA)
    if (ca[i] <= 12) return(FALSE)
    b <- x$ord[x$top[x$ord] > x$top[i] & !is.na(x$master[x$ord]) & x$master[x$ord] == "C"]
    b <- b[!(b %in% i)]
    enr <- if (length(b) && !is.na(ca[b[length(b)]])) ca[i] >= ca[b[length(b)]] + 5 else NA
    s2 <- .srts_or(.srts_ge(soft[i], 5), .srts_ge(sec[i], 5))
    v <- .srts_or(enr, s2)
    if (is.na(v) && des) TRUE else v
  }, NA)
})
.srts_cca <- function(x, top_max = Inf) .srts_runs(x, .srts_cca_rows(x), min_th = 20, top_max = top_max)

# Secondary carbonate concentrations per row (KZ, CZ; item 15): 5 % or more
# of soft powdery or other secondary carbonates; the SRTS km or the FAO k.
.srts_secondary_rows <- function(x) .srts_cache(x, "sec_rows", {
  soft <- .srts_num(x$h$carbonate_soft_pct, x$n); sec <- .srts_num(x$h$secondary_carbonates_pct, x$n)
  v <- .srts_or(.srts_ge(soft, 5), .srts_ge(sec, 5))
  des <- vapply(seq_len(x$n), function(i) {
    tk <- x$pp[[i]]$tok
    if (x$srts) any(c("km", "ca") %in% tk) else "k" %in% tk
  }, NA)
  v[is.na(v) & des] <- TRUE
  v[is.na(v) & !is.na(x$master) & x$mineral & .srts_carb_fine(x) %in% FALSE] <- FALSE
  v[x$rock] <- FALSE
  v
})


# ---- redox: Gr, Gox, W, w (pp. 22-23, 33, 35-37) -----------------------------

# Reduction colours of a matrix (p. 22): N with chroma below 1; bluer than
# 10Y (GY, G, BG, B, PB); 2.5Y to 10Y with chroma 1.5 or less.
.srts_reduction_colour <- function(hue, chroma) {
  hue <- toupper(gsub("\\s", "", as.character(hue)))
  ifelse(is.na(hue), NA,
    ifelse(grepl("^N", hue), TRUE,
    ifelse(grepl("(GY|BG|PB|G|B)$", hue) & !grepl("YR$", hue), TRUE,
    ifelse(grepl("[0-9.]Y$", hue), ifelse(is.na(chroma), NA, chroma <= 1.5), FALSE))))
}

# The redox reading per row (items 11, 12): strength "strong" (more than
# 50 % reduction colours: Gr or W), "mod" (16-50 %: Gox or w), "weak" (6-15
# %: g), "none", NA; and the water source "ground", "perched" or NA.
.srts_redox <- function(x) .srts_cache(x, "redox", {
  rc <- .srts_num(x$h$reduction_colours_pct, x$n)
  rf <- .srts_num(x$h$redoximorphic_features_pct, x$n)
  mat <- .srts_reduction_colour(x$h$munsell_hue_moist %||% rep(NA, x$n), .srts_chroma(x))
  strength <- ifelse(!is.na(rc), ifelse(rc > 50, "strong", ifelse(rc > 15, "mod", ifelse(rc > 5, "weak", "none"))),
              ifelse(mat %in% TRUE, "strong", ifelse(!is.na(rf) & rf <= 5 & mat %in% FALSE, "none", NA_character_)))
  # designations
  des_s <- rep(NA_character_, x$n); des_src <- rep(NA_character_, x$n)
  for (i in seq_len(x$n)) {
    p <- x$pp[[i]]
    if (is.na(p$master)) next
    segs <- c(if (p$master %in% c("G", "W")) p$segs[1L], p$assoc)
    if (x$srts) {
      if (any(grepl("^Gr", segs))) { des_s[i] <- "strong"; des_src[i] <- "ground" }
      else if (any(grepl("^Gox", segs))) { des_s[i] <- "mod"; des_src[i] <- "ground" }
      else if (any(segs == "G")) { des_src[i] <- "ground" }
      else if (any(grepl("^W", segs))) { des_s[i] <- "strong"; des_src[i] <- "perched" }
      else if ("w" %in% p$all_tok) { des_s[i] <- "mod"; des_src[i] <- "perched" }
      else if ("g" %in% p$all_tok) des_s[i] <- "weak"
    } else {
      if ("r" %in% p$tok || p$master == "G") des_s[i] <- "strong"
    }
  }
  if (any(is.na(strength) & !is.na(des_s)))
    .srts_flag(x, "share of reduction colours read from the designation (items 11, 26)")
  strength <- ifelse(is.na(strength), des_s, strength)
  # the source (item 12): the water table, the place of the features, the
  # letter G or W of the SRTS designation
  gk <- .srts_site_chr(x, "groundwater_kind"); gd <- .srts_site_num(x, "groundwater_depth_cm")
  site_src <- if (!is.na(gk) && grepl("perched", gk)) "perched"
              else if (!is.na(gd) && (is.na(gk) || !grepl("none", gk))) "ground"
              else if (!is.na(gk) && grepl("none", gk)) "perched" else NA_character_
  loc <- .srts_chr(x$h$redox_segregations_location, x$n)
  loc_src <- ifelse(is.na(loc), NA_character_, ifelse(grepl("face|skeletan", loc), "perched",
             ifelse(grepl("within|matrix|interior", loc), "ground", NA_character_)))
  src <- if (!is.na(site_src)) rep(site_src, x$n) else ifelse(!is.na(loc_src), loc_src, des_src)
  list(strength = strength, source = src)
})

# Rows of a redox kind: Gr (strong, ground), Gox (mod, ground), W (strong,
# perched), w (mod, perched); "strong" any source; three-valued.
.srts_redox_rows <- function(x, kind = c("Gr", "Gox", "W", "w", "strong", "G")) {
  kind <- match.arg(kind)
  rd <- .srts_redox(x)
  s <- rd$strength; src <- rd$source
  want_s <- switch(kind, Gr = "strong", W = "strong", strong = "strong", Gox = "mod", w = "mod", G = c("strong", "mod"))
  want_src <- switch(kind, Gr = "ground", Gox = "ground", G = "ground", W = "perched", w = "perched", strong = NA)
  s_ok <- ifelse(is.na(s), NA, s %in% want_s)
  if (is.na(want_src)) return(ifelse(x$mineral, s_ok, FALSE))
  src_ok <- ifelse(is.na(src), NA, src == want_src)
  out <- .srts_and(s_ok, src_ok)
  out[!x$mineral & !(x$peat %in% TRUE)] <- FALSE
  out
}

# A kind starting within `top_max` cm (and at or below `top_min`), `min_th`
# thick.
.srts_redox_within <- function(x, kind, top_max, min_th = 0.1, top_min = -Inf) {
  .srts_runs(x, .srts_redox_rows(x, kind), min_th = min_th, top_max = top_max, top_min = top_min)
}


# ---- salts and sodium: sa, sc, na, ac (pp. 31-32) --------------------------

# Salt per row (item 13): "sa" (salic), "sc" (hiposalic), "none" or NA. The
# % of salts of the 1:5 extract by kind (chloride 1 %, sulphate 1.5 %, with
# soda 0.7 %; 20 % less in coarse texture, 15 % more in fine; one tenth for
# sc) when measured; else the EC of the saturated paste: salic above 24 dS/m
# at pH up to 8.8, above 12 above it; sc from 4 dS/m.
.srts_salt_rows <- function(x) .srts_cache(x, "salt", {
  s <- .srts_num(x$h$soluble_salts_pct, x$n)
  cl <- .srts_num(x$h$soluble_salts_chloride_pct, x$n)
  so4 <- .srts_num(x$h$soluble_salts_sulfate_pct, x$n)
  co3 <- .srts_num(x$h$soluble_salts_carbonate_pct, x$n)
  ec <- .srts_num(x$h$ec_dS_m, x$n); ph <- .srts_num(x$h$ph_h2o, x$n)
  tf <- ifelse(is.na(x$clay), 1, ifelse(x$clay <= 12, 0.8, ifelse(x$clay > 45, 1.15, 1)))
  out <- rep(NA_character_, x$n)
  for (i in seq_len(x$n)) {
    if (!x$mineral[i] && !(x$peat[i] %in% TRUE)) { out[i] <- "none"; next }
    if (!is.na(s[i])) {
      lim <- if (!is.na(co3[i]) && co3[i] >= 20) 0.7
             else if (!is.na(cl[i]) && !is.na(so4[i])) (if (cl[i] >= so4[i]) 1 else 1.5) else NA
      lo <- 0.7 * tf[i]; hi <- 1.5 * tf[i]
      if (!is.na(lim)) {
        L <- lim * tf[i]
        out[i] <- if (s[i] >= L) "sa" else if (s[i] >= L / 10) "sc" else "none"
      } else {
        out[i] <- if (s[i] >= hi) "sa" else if (s[i] < lo / 10) "none" else if (s[i] < lo && s[i] >= 0.15 * tf[i]) "sc" else NA
      }
      next
    }
    if (!is.na(ec[i])) {
      lim <- if (is.na(ph[i])) NA else if (ph[i] > 8.8) 12 else 24
      out[i] <- if (!is.na(lim)) (if (ec[i] > lim) "sa" else if (ec[i] >= 4) "sc" else "none")
                else if (ec[i] > 24) "sa" else if (ec[i] < 4) "none" else if (ec[i] <= 12) "sc" else NA
      next
    }
    tk <- x$pp[[i]]$all_tok
    if (x$srts && "sa" %in% tk) out[i] <- "sa" else if (x$srts && "sc" %in% tk) out[i] <- "sc"
  }
  out
})

# Sodium per row: "na" (Na above 15 % of the CEC), "ac" (5-15 %), "none",
# NA; the SRTS na or ac where no data.
.srts_sod_rows <- function(x) .srts_cache(x, "sod", {
  esp <- .srts_esp(x)
  out <- ifelse(is.na(esp), NA_character_, ifelse(esp > 15, "na", ifelse(esp >= 5, "ac", "none")))
  for (i in which(is.na(out))) {
    tk <- x$pp[[i]]$all_tok
    if (x$srts && "na" %in% tk) out[i] <- "na" else if (x$srts && "ac" %in% tk) out[i] <- "ac"
  }
  out[!x$mineral] <- "none"
  out
})

# A salt or sodium horizon of `kind` (10 cm, 5 cm for sa in sandy rows)
# starting within top_max (and at or below top_min).
.srts_salsodic_within <- function(x, kind = c("sa", "sc", "na", "ac", "sa_or_sc", "na_or_ac"), top_max = Inf, top_min = -Inf) {
  kind <- match.arg(kind)
  v <- switch(kind, sa = , sc = , sa_or_sc = .srts_salt_rows(x), .srts_sod_rows(x))
  want <- switch(kind, sa_or_sc = c("sa", "sc"), na_or_ac = c("na", "ac"), kind)
  ok <- ifelse(is.na(v), NA, v %in% want)
  min_th <- if (kind %in% c("sa", "sa_or_sc") && all(.srts_coarse(x)[x$mineral] %in% TRUE)) 5 else 10
  .srts_runs(x, ok, min_th = min_th, top_max = top_max, top_min = top_min)$passed
}


# ---- shrink-swell z and vertic Bzy (item 17, pp. 32-33) --------------------

# z per row: clay above 45 % (33 % in an A) with cracks of 1 cm or more, or
# slickensides, recorded; nothing recorded about cracks or slickensides is
# undecided. The SRTS z or y where the data are silent.
.srts_z_rows <- function(x) .srts_cache(x, "z", {
  cr <- .srts_num(x$h$cracks_width_cm, x$n)
  sl <- .srts_chr(x$h$slickensides, x$n)
  lim <- ifelse(!is.na(x$master) & x$master == "A", 33, 45)
  clay_ok <- .srts_gt(x$clay, lim)
  sl_yes <- ifelse(is.na(sl), NA, !grepl("^(none|absent|no|0)", sl))
  feat <- .srts_or(.srts_ge(cr, 1), sl_yes)
  v <- .srts_and(clay_ok, feat)
  des <- vapply(seq_len(x$n), function(i) x$srts && any(c("z", "y") %in% x$pp[[i]]$all_tok), NA)
  v[is.na(v) & des & !(clay_ok %in% FALSE)] <- TRUE
  v[!x$mineral] <- FALSE
  v
})

# Bzy per row: z with slickensides (common or more) and clay above 45 %, or
# the SRTS y.
.srts_bzy_rows <- function(x) .srts_cache(x, "bzy", {
  sl <- .srts_chr(x$h$slickensides, x$n)
  slk <- ifelse(is.na(sl), NA, grepl("common|many|continuous|abundant|frequent", sl))
  v <- .srts_and(.srts_z_rows(x), .srts_and(.srts_gt(x$clay, 45), slk))
  des <- vapply(seq_len(x$n), function(i) (x$srts && "y" %in% x$pp[[i]]$all_tok) || (!x$srts && "ss" %in% x$pp[[i]]$designation), NA)
  v[is.na(v) & des] <- TRUE
  v
})


# ---- other materials and properties ---------------------------------------------

# Andic properties per row (p. 38, copied from the Keys of 2006): soilKey's
# USDA andic layer status.
.srts_andic_rows <- function(x) .srts_cache(x, "andic", {
  st <- tryCatch(.andic_layer_status_usda(data.table::as.data.table(x$h))$status, error = function(e) rep(NA, x$n))
  if (length(st) != x$n) st <- rep(NA, x$n)
  st[!x$mineral] <- FALSE
  if (x$srts) st[is.na(st) & .srts_has_v(x, "an", TRUE)] <- TRUE
  st
})

# Skeleton per row: coarse fragments above 51 % (qq, item 9), 26-50 % (sq).
.srts_qq_rows <- function(x) {
  cf <- .srts_num(x$h$coarse_fragments_pct, x$n)
  v <- .srts_gt(cf, 51)
  if (x$srts) v[is.na(v) & .srts_has_v(x, "qq", TRUE)] <- TRUE
  v[x$rock] <- FALSE
  v
}

# Calcareous skeletal material (MK, p. 42): skeletal (above 26 %) with more
# than 40 % CaCO3 equivalent.
.srts_mk_rows <- function(x) {
  cf <- .srts_num(x$h$coarse_fragments_pct, x$n); ca <- .srts_num(x$h$caco3_pct, x$n)
  v <- .srts_and(.srts_gt(cf, 26), .srts_gt(ca, 40))
  v[x$rock] <- FALSE
  v
}

# The lithology of the rock (or the parent material): TRUE calcareous, FALSE
# another, NA not recorded.
.srts_calc_rock <- function(x, i = NA_integer_) {
  ro <- if (!is.na(i)) .srts_chr(x$h$rock_origin, x$n)[i] else NA_character_
  pm <- .srts_site_chr(x, "parent_material")
  txt <- if (!is.na(ro)) ro else pm
  if (is.na(txt)) {
    if (!is.na(i)) { ca <- .srts_num(x$h$caco3_pct, x$n)[i]; if (!is.na(ca)) return(ca > 40) }
    return(NA)
  }
  grepl(.SRTS_CALC_RE, txt)
}

# Material origin (item 29): TRUE when the layer_origin of a row or the
# site's parent_material names `re`, FALSE when it names something else,
# NA when neither records anything.
.srts_origin <- function(x, re, rows = x$ord[x$mineral[x$ord]]) {
  lo <- .srts_chr(x$h$layer_origin, x$n)[rows]
  pm <- .srts_site_chr(x, "parent_material")
  if (any(!is.na(lo) & grepl(re, lo))) return(TRUE)
  if (!is.na(pm) && grepl(re, pm)) return(TRUE)
  if (any(!is.na(lo)) || !is.na(pm)) return(FALSE)
  NA
}
.SRTS_FLUVIC_RE <- "fluv|alluv|aluvi|fluvi|riverine|floodplain|colluv|coluv|lacustr|marine|proluv"
.SRTS_AEOLIAN_RE <- "aeol|eol|dune|wind|blown"

# Recent fluvic material (MF, p. 42, item 29): an alluvial origin recorded,
# or a recorded stratification; FALSE when the origin is recorded as
# something else; NA otherwise.
.srts_fluvic <- function(x) {
  o <- .srts_origin(x, .SRTS_FLUVIC_RE)
  sp <- .srts_chr(x$h$stratification_pattern, x$n)
  strat <- any(!is.na(sp) & !grepl("^(none|no|absent)", sp))
  if (isTRUE(o) || strat) return(TRUE)
  o
}

# Anthropogenic material per row (Tehnosol, p. 41): artefacts 20 % or more,
# or anthropic material recorded, or a technogenic layer origin.
.srts_anthro_rows <- function(x) {
  # v0.9.509 (ro_srts2012 reading R2): anthropogenic material needs a
  # record (artefacts 20 % or more, anthropic material 50 % or more, or the
  # words of layer_origin); nothing recorded is natural material.
  # v0.9.509 (Hugo's rules, 2026-12-09, reading R4): the text (p. 41)
  # defines the material without a number; a decision that rests on the
  # 20 % and 50 % limits caps the grade at C
  ar <- .srts_num(x$h$artefacts_pct, x$n)
  am <- .srts_num(x$h$anthropic_material_pct, x$n)
  lo <- .srts_chr(x$h$layer_origin, x$n)
  words <- !is.na(lo) & grepl("fill|spoil|waste|garbage|refuse|rubble|urban|techn|dump|anthrop", lo)
  by_number <- !words & ((!is.na(ar) & ar > 0 & ar < 100) | (!is.na(am) & am > 0 & am < 100))
  if (any(by_number))
    .srts_cap(x, "anthropogenic material read from the artefact limits of 20 % and 50 % (reading R4)")
  (ar >= 20) %in% TRUE | (am >= 50) %in% TRUE | words
}
