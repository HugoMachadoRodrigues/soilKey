# =============================================================================
# v0.9.502 -- the Polish soil classification (Systematyka gleb Polski, 6th
# ed., 2019; SGP6): the profile as the key reads it, texture classes,
# materials and properties (chapter 3, pp. 34-54). The diagnostic horizons
# are in R/diagnostics-sgp6-horizons.R, the key in R/key-sgp6.R, the subtypes
# and varieties in R/sgp6-subtypes.R.
#
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 1): SGP6 takes its diagnostics
# from WRB 2015 and changes several, so it has functions of its own; they
# reuse soilKey's WRB layer readers (the redox reading of
# .wrb_redox_layers(), the vertic layer status, Munsell hue units, the
# texture triangle) but not the WRB 2022 diagnostics as they are.
#
# Three-valued throughout: TRUE, FALSE, NA (undecided). Readings that take
# something not recorded as met leave a flag (.sgp6_flag()), which
# classify_sgp6() reports. The readings are listed in
# inst/rules/sgp6/readings.yaml. Package code is ASCII: Polish letters are
# written \uXXXX.
# =============================================================================

# v0.9.512 (Hugo, 2026-12-11, item 5): the book, not Soil Science Annual
# 70(3); the English article is Soil Science Annual 70(2): 71-97.
.SGP6_REF <- "Systematyka gleb Polski, wyd. 6 (PTG and Wydawnictwo UP Wroc\u0142aw, Wroc\u0142aw - Warszawa 2019, ISBN 978-83-7717-321-3)."

# A DiagnosticResult of a SGP6 test; `missing` names what is not recorded
# and would decide an undecided test.
.sgp6_result <- function(name, passed, layers = integer(0), evidence = list(),
                         missing = character(0), where = "", x = NULL) {
  passed <- as.logical(passed)[1L]
  missing <- if (!is.na(passed)) character(0) else .sgp6_unrecorded(x, missing)
  DiagnosticResult$new(name = name, passed = passed, layers = as.integer(layers),
                       evidence = evidence, missing = unique(missing),
                       reference = trimws(paste(.SGP6_REF, where)), notes = NA_character_)
}

# Of the attributes `attrs`, those some soil row (or the site) does not
# record; "bottom_cm" when all are recorded (the part below the description
# decides).
.sgp6_unrecorded <- function(x, attrs) {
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

# Record a reading that took something not recorded as met (shown in the
# result's warnings).
.sgp6_flag <- function(x, msg) {
  if (!is.null(x$flags)) assign(msg, TRUE, envir = x$flags)
  invisible(NULL)
}

# Three-valued helpers.
.sgp6_and <- function(a, b) ifelse(a %in% FALSE | b %in% FALSE, FALSE, ifelse(a %in% TRUE & b %in% TRUE, TRUE, NA))
.sgp6_or <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(a %in% FALSE & b %in% FALSE, FALSE, NA))
.sgp6_not <- function(a) ifelse(is.na(a), NA, !a)
.sgp6_any <- function(v) if (any(v %in% TRUE)) TRUE else if (any(is.na(v))) NA else FALSE
.sgp6_all <- function(v) if (any(v %in% FALSE)) FALSE else if (any(is.na(v))) NA else TRUE
.sgp6_num <- function(v, n) { v <- suppressWarnings(as.numeric(v %||% rep(NA_real_, n))); if (length(v) != n) rep(NA_real_, n) else v }
.sgp6_chr <- function(v, n) {
  v <- v %||% rep(NA_character_, n)
  if (length(v) != n) v <- rep(NA_character_, n)
  out <- tolower(trimws(as.character(v)))
  out[!is.na(out) & !nzchar(out)] <- NA_character_
  out
}
# Fold the Polish letters and other accents to ASCII, lower case.
.sgp6_fold <- function(v) {
  v <- tolower(as.character(v))
  chartr("\u0105\u0107\u0119\u0142\u0144\u00f3\u015b\u017a\u017c\u00e1\u00e9\u00ed\u00fa\u00fc\u00f6\u00e4",
         "acelnoszzaeiuuoa", v)
}


# ---- texture classes (PTG 2008) ---------------------------------------------

# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 22): the texture classes of the
# Polish Society of Soil Science (PTG 2008), read from the triangle of the
# field guide (p. A24 = 260): the fractions of USDA (2-0.05-0.002 mm) and its
# lines, with three splits: sand is pl (silt + 2 clay < 10) or ps; USDA
# sandy loam is gl where clay is 7-20 % and sand 52-65 %, gp elsewhere;
# silt loam is pyg below 12 % clay, pyi above; clay and silty clay are ic
# from 60 % clay. The 16 classes, coarse to fine as the key compares them.
.SGP6_PTG <- c("pl", "ps", "pg", "gp", "gl", "gpi", "gz", "gi", "gpyi", "pyg", "pyz", "pyi",
               "ip", "ipy", "iz", "ic")

# A PTG class from clay, silt and sand (%).
.sgp6_ptg_from_pct <- function(cl, si, sa) {
  u <- texture_class_from_pct(cl, si, sa)
  out <- rep(NA_character_, length(u))
  for (i in seq_along(u)) {
    if (is.na(u[i])) next
    out[i] <- switch(u[i],
      S = if (si[i] + 2 * cl[i] < 10) "pl" else "ps",
      LS = "pg",
      SL = if (cl[i] >= 7 && sa[i] >= 52 && sa[i] < 65) "gl" else "gp",
      L = "gz", SIL = if (cl[i] < 12) "pyg" else "pyi", SI = "pyz", SCL = "gpi",
      CL = "gi", SICL = "gpyi", SC = "ip", SIC = if (cl[i] >= 60) "ic" else "ipy",
      C = if (cl[i] >= 60) "ic" else "iz", NA_character_)
  }
  out
}

# The PTG classes each row may have: the field symbol (pl, ps, pg, gp ...,
# with a sand-grade suffix gr, sr, dr, bdr, rz), a Polish class name, the
# laboratory fractions, or the classes of a USDA (or other) texture name.
# A list of character vectors (empty when nothing is known).
.sgp6_ptg_sets <- function(h) {
  n <- nrow(h)
  ft <- .sgp6_fold(.sgp6_chr(h$field_texture, n))
  sym <- rep(NA_character_, n)
  re <- "^(gpyi|gpi|pyg|pyz|pyi|ipy|pl|ps|pg|gp|gl|gz|gi|ip|iz|ic)(gr|sr|bdr|dr|rz)?([^a-z]|$)"
  ok <- !is.na(ft) & grepl(re, ft)
  sym[ok] <- sub(re, "\\1", ft[ok])
  names_pl <- c("piasek luzny" = "pl", "piasek slabogliniasty" = "ps", "piasek gliniasty" = "pg",
                "glina piaszczysto-ilasta" = "gpi", "glina pylasto-ilasta" = "gpyi",
                "glina piaszczysta" = "gp", "glina lekka" = "gl", "glina zwykla" = "gz",
                "glina ilasta" = "gi", "pyl gliniasty" = "pyg", "pyl zwykly" = "pyz", "pyl ilasty" = "pyi",
                "il piaszczysty" = "ip", "il pylasty" = "ipy", "il zwykly" = "iz", "il ciezki" = "ic")
  for (k in names(names_pl)) sym[is.na(sym) & !is.na(ft) & startsWith(ft, k)] <- names_pl[[k]]
  lab <- .sgp6_ptg_from_pct(.sgp6_num(h$clay_pct, n), .sgp6_num(h$silt_pct, n), .sgp6_num(h$sand_pct, n))
  usda <- tryCatch(.hscs_texture_class(h), error = function(e) rep(NA_character_, n))
  from_usda <- list("sand" = c("pl", "ps"), "loamy sand" = "pg", "sandy loam" = c("gp", "gl"),
                    "loam" = "gz", "silt loam" = c("pyg", "pyi"), "silt" = "pyz",
                    "sandy clay loam" = "gpi", "clay loam" = "gi", "silty clay loam" = "gpyi",
                    "sandy clay" = "ip", "silty clay" = c("ipy", "ic"), "clay" = c("iz", "ic"))
  lapply(seq_len(n), function(i) {
    if (!is.na(sym[i])) return(sym[i])
    if (!is.na(lab[i])) return(lab[i])
    u <- usda[i]
    if (!is.na(u) && !is.null(from_usda[[u]])) return(from_usda[[u]])
    character(0)
  })
}

# Is the texture of each row one of `codes`? TRUE when every class it may
# have is, FALSE when none is, NA otherwise or when nothing is known.
.sgp6_tex_in <- function(x, codes) {
  vapply(x$tex, function(s) if (!length(s)) NA else if (all(s %in% codes)) TRUE
         else if (!any(s %in% codes)) FALSE else NA, NA)
}
.SGP6_SANDS <- c("pl", "ps", "pg")                     # "piaski" (sands)
.SGP6_GP_OR_COARSER <- c("pl", "ps", "pg", "gp")

# Fine or very fine sand (dr, bdr) of a sand: the field sand-grade suffix or
# the sand_grade column; NA when neither is recorded.
.sgp6_fine_sand <- function(x) {
  n <- x$n
  ft <- .sgp6_fold(.sgp6_chr(x$h$field_texture, n))
  sg <- .sgp6_chr(x$h$sand_grade, n)
  out <- rep(NA, n)
  sfx <- !is.na(ft) & grepl("^(pl|ps|pg|gp)(gr|sr|bdr|dr|rz)([^a-z]|$)", ft)
  out[sfx] <- grepl("^(pl|ps|pg|gp)(bdr|dr)", ft[sfx])
  g <- is.na(out) & !is.na(sg)
  out[g] <- grepl("fine", sg[g]) & !grepl("coarse", sg[g])
  out
}


# ---- the profile as SGP6 reads it ------------------------------------------

#' The profile read for the Polish key (memoised within a classification).
#' @noRd
.sgp6_x <- function(pedon) .memo(pedon, ".sgp6_x", list(), .sgp6_x_uncached(pedon))

.sgp6_x_uncached <- function(pedon) {
  h <- as.data.frame(pedon$horizons, stringsAsFactors = FALSE)
  n <- nrow(h)
  site <- pedon$site %||% list()
  top <- .sgp6_num(h$top_cm, n); bot <- .sgp6_num(h$bottom_cm, n)
  ord <- order(top, na.last = NA)
  thick <- ifelse(is.na(top) | is.na(bot), NA_real_, pmax(0, bot - top))
  p <- .sgp6_parse_desig(h$designation %||% rep(NA_character_, n))
  nt <- .sgp6_notation(pedon)
  pl <- nt$pl
  flags <- new.env(parent = emptyenv())
  x <- list(h = h, n = n, site = site, top = top, bot = bot, ord = ord, thick = thick,
            p = p, pl = pl, notation = nt, master = p$master, flags = flags)
  oc <- .sgp6_num(h$oc_pct, n)
  m <- p$master; ms_ <- p$masters
  # continuous rock (lita skala): an R master that is not technogenic (Ra,
  # R#), or bedrock recorded
  tech_r <- !is.na(m) & m == "R" & (.sgp6_pl_only(p$a, pl) %in% TRUE | p$hash)
  bedrock <- .sgp6_num(h$bedrock_pct, n)
  rock <- (!is.na(m) & m == "R" & !tech_r) | (!is.na(bedrock) & bedrock >= 95)
  # technic hard layer (lita warstwa technogeniczna, p. 46-47): continuous
  # human-made hard material, < 5 % root-accessible voids
  thm <- .sgp6_num(h$technic_hardmaterial_pct, n)
  tech <- tech_r | (!is.na(thm) & thm >= 95)
  if (isTRUE(pl)) tech <- tech | (!is.na(m) & m == "C" & p$hash)
  x$rock <- rock; x$tech <- tech
  x$tex <- .sgp6_ptg_sets(h)
  # v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 10, p. 34): organic material is
  # 12 % Corg when saturated with water 30 days or more a year, 20 %
  # otherwise. A measured water_saturation_days decides; else, as the text
  # suggests, peat, gyttja, muck and mursz (Oi, Oe, Oa, H, M, Lc, Ll) count
  # as saturated, forest and meadow litter (Ol, Of, Ofh, Oh) as not.
  wsd <- .sgp6_num(h$water_saturation_days, n)
  peat_des <- (!is.na(m) & m == "O" & (p$i | p$e | p$a) & !p$fh & !p$f) | (!is.na(ms_) & grepl("^H", ms_))
  litter_des <- !is.na(m) & m == "O" & (p$l | p$f | p$fh | (p$h & !p$a & !p$e & !p$i))
  muck_des <- .sgp6_pl_only(!is.na(m) & m == "M", pl)
  limnic_des <- !is.na(m) & m == "L"
  gyttja_des <- .sgp6_pl_only(limnic_des & p$c, pl)
  mul_des <- .sgp6_pl_only(limnic_des & p$l, pl)
  marl_des <- .sgp6_pl_only(limnic_des & p$m, pl)
  sat <- ifelse(!is.na(wsd), wsd >= 30,
         ifelse(peat_des | muck_des %in% TRUE | gyttja_des %in% TRUE | mul_des %in% TRUE, TRUE,
         ifelse(litter_des, FALSE, NA)))
  sat_by_des <- is.na(wsd) & !is.na(sat)
  # organic material per row
  min_ev <- vapply(x$tex, length, 0L) > 0L
  org_des <- (!is.na(m) & m %in% c("O", "H")) | muck_des %in% TRUE |
             (limnic_des & !(marl_des %in% TRUE) & !(!is.na(oc) & oc < 12))
  organic <- ifelse(!is.na(oc),
                    ifelse(oc >= 20, TRUE, ifelse(oc < 12, FALSE, sat)),
                    ifelse(org_des, TRUE, ifelse(min_ev | !is.na(m), FALSE, NA)))
  organic[rock | tech] <- FALSE
  if (any(sat_by_des & !is.na(oc) & oc >= 12 & oc < 20 & !rock))
    .sgp6_flag(x, "organic material (12-20 % Corg): water saturation read from the designation (item 10)")
  if (any(is.na(oc) & org_des & !rock))
    .sgp6_flag(x, "organic material without Corg read from an O, M or L designation")
  x$oc <- oc; x$sat <- sat; x$organic <- organic
  x$peat_des <- peat_des; x$litter_des <- litter_des; x$muck_des <- muck_des
  x$gyttja_des <- gyttja_des; x$mul_des <- mul_des; x$marl_des <- marl_des; x$limnic_des <- limnic_des
  # surfaces (item 8): the soil surface, and the mineral soil surface (the
  # top of the first row that is not organic material, counted only through
  # rows surely organic)
  x$surface <- if (length(ord)) top[ord[1L]] else NA_real_
  first_min <- ord[!(organic[ord] %in% TRUE)][1L]
  x$ms <- if (length(first_min) && !is.na(first_min)) top[first_min] else NA_real_
  first_org <- ord[organic[ord] %in% TRUE][1L]
  x$os <- if (length(first_org) && !is.na(first_org)) top[first_org] else NA_real_
  x$last <- if (length(ord)) ord[length(ord)] else NA_integer_
  x$deepest <- suppressWarnings(max(c(bot, top), na.rm = TRUE))
  if (!is.finite(x$deepest)) x$deepest <- NA_real_
  x$ends_on_rock <- !is.na(x$last) && (rock[x$last] || tech[x$last])
  x$mineral <- !(organic %in% TRUE) & !rock & !tech
  # cultivated (item 27): a land use naming arable land, or an Ap
  land <- tolower(paste(as.character(unlist(site$land_use %||% "")), collapse = " "))
  x$ap <- !is.na(m) & m == "A" & p$p & !p$b
  x$cultivated <- grepl("crop|arable|plough|plow|tilled|cultivat|orn|uprawa|field", land) || any(x$ap)
  x
}

# The reference depth (item 8): the mineral soil surface (mineral soils and
# soils with histik or murszik), the soil surface (order 1 test), or the
# surface of the organic soil (organic soils, below a mineral cover).
.sgp6_ref <- function(x, ref = c("ms", "surface", "os")) {
  ref <- match.arg(ref)
  r <- switch(ref, ms = x$ms, surface = x$surface, os = x$os)
  if (is.na(r)) r <- x$surface
  if (is.na(r)) 0 else r
}

# Runs of adjoining rows (in depth order) that hold `ok`: TRUE when a run of
# surely TRUE rows is `min_th` cm thick or more and starts at or above
# `top_max` (cm below the reference); NA when only a run of TRUE or NA rows
# would, or (open = TRUE, a description not ending on rock) when one could
# begin below a description that ends above top_max, or continue below it
# from a run that reaches its end; FALSE otherwise. Returns
# passed, top and bottom (relative to the reference) and the layers.
.sgp6_runs <- function(x, ok, min_th = 0, top_max = Inf, ref = "ms", open = TRUE, top_min = -Inf) {
  r0 <- .sgp6_ref(x, ref)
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
      # the part of the run below top_min counts
      th <- b - max(t, top_min)
      if (th >= min_th - 1e-9 && t <= top_max + 1e-9 && b > top_min)
        return(list(layers = rr, top = t, bottom = b))
    }
    NULL
  }
  sure <- find(ok %in% TRUE)
  if (!is.null(sure)) return(c(list(passed = TRUE), sure))
  maybe <- find(!(ok %in% FALSE))
  if (!is.null(maybe)) return(c(list(passed = NA), maybe))
  if (open && !x$ends_on_rock && is.finite(top_max)) {
    # a horizon may begin below a description that ends above top_max, or
    # continue below it from a run of rows (TRUE or NA) that reaches its end
    if (is.na(x$deepest) || x$deepest - r0 < top_max - 1e-9)
      return(list(passed = NA, layers = integer(0), top = NA_real_, bottom = NA_real_))
    lst <- x$last
    if (!is.na(lst) && !(ok[lst] %in% FALSE)) {
      i <- lst
      repeat { a <- .sgp6_above(x, i); if (is.na(a) || ok[a] %in% FALSE) break; i <- a }
      if (x$top[i] - r0 <= top_max + 1e-9)
        return(list(passed = NA, layers = integer(0), top = NA_real_, bottom = NA_real_))
    }
  }
  list(passed = FALSE, layers = integer(0), top = NA_real_, bottom = NA_real_)
}

# Total thickness (cm) of the rows holding `ok` between `from` and `to` cm
# below the reference: c(sure, possible).
.sgp6_sum_th <- function(x, ok, from, to, ref = "ms") {
  r0 <- .sgp6_ref(x, ref)
  t <- pmax(x$top - r0, from); b <- pmin(x$bot - r0, to)
  th <- ifelse(is.na(t) | is.na(b), 0, pmax(0, b - t))
  covered <- sum(th)
  gap <- max(0, (to - from) - covered)
  if (!x$ends_on_rock || is.na(x$deepest) || x$deepest - r0 >= to) {
    # a gap in the description or the part below it may hold anything
  } else gap <- 0
  if (x$ends_on_rock) gap <- max(0, min(to, x$deepest - r0) - from - covered)
  c(sure = sum(th[ok %in% TRUE]), possible = sum(th[!(ok %in% FALSE)]) + gap)
}

# Thickness-weighted mean of `v` between `from` and `to` cm below the
# reference, over the rows of soil material there; NA when a row there has
# no value or the window is not described (`rows`: restrict to these rows).
.sgp6_wmean <- function(x, v, from, to, ref = "ms", rows = NULL) {
  r0 <- .sgp6_ref(x, ref)
  sel <- if (is.null(rows)) seq_len(x$n) else rows
  t <- pmax(x$top[sel] - r0, from); b <- pmin(x$bot[sel] - r0, to)
  th <- ifelse(is.na(t) | is.na(b), 0, pmax(0, b - t))
  use <- th > 0 & !x$rock[sel] & !x$tech[sel]
  if (!any(use)) return(NA_real_)
  vv <- v[sel][use]
  if (anyNA(vv)) return(NA_real_)
  sum(vv * th[use]) / sum(th[use])
}

# The rows directly above and below each row (adjoining within 1 cm).
.sgp6_above <- function(x, i) {
  j <- which(!is.na(x$bot) & abs(x$bot - x$top[i]) < 1 & seq_len(x$n) != i)
  if (length(j)) j[1L] else NA_integer_
}
.sgp6_below <- function(x, i) {
  j <- which(!is.na(x$top) & abs(x$top - x$bot[i]) < 1 & seq_len(x$n) != i)
  if (length(j)) j[1L] else NA_integer_
}

# The parent material of a row for colour comparisons (item 24): the
# nearest C (or BC) row below it with the same discontinuity number; NA
# when none is described.
.sgp6_parent_row <- function(x, i) {
  cand <- x$ord[x$top[x$ord] >= x$bot[i] - 0.5 & !is.na(x$master[x$ord]) &
                  (x$master[x$ord] == "C" | x$p$masters[x$ord] %in% c("BC", "CB")) &
                  x$p$prefix[x$ord] == x$p$prefix[i]]
  cand <- cand[!is.na(cand)]
  if (length(cand)) cand[1L] else NA_integer_
}


# ---- organic materials (pp. 34-39) -------------------------------------------

# Peat class of each row: "fibric", "hemic", "sapric" or NA (item 11: data
# first, the unrubbed fibre on a 0.15 mm sieve, then von Post, then the
# designation Oi, Oe, Oa).
.sgp6_peat_class <- function(x) {
  n <- x$n; h <- x$h
  fib <- .sgp6_num(h$fiber_content_unrubbed_pct, n)
  vp <- .sgp6_num(h$von_post_index, n)
  out <- ifelse(!is.na(fib), ifelse(fib > 66, "fibric", ifelse(fib > 16, "hemic", "sapric")),
         ifelse(!is.na(vp), ifelse(vp <= 3, "fibric", ifelse(vp <= 6, "hemic", "sapric")),
         ifelse(!is.na(x$master) & x$master == "O" & x$p$i, "fibric",
         ifelse(!is.na(x$master) & x$master == "O" & x$p$e, "hemic",
         ifelse(!is.na(x$master) & x$master == "O" & x$p$a & !x$p$fh, "sapric", NA_character_)))))
  out
}

# The kind of organic material of each row: "peat", "mursz", "gyttja",
# "mul", "litter", or NA (organic, kind unknown); "" for rows that are not
# organic material.
.sgp6_organic_kind <- function(x) {
  .memo_value(x, "organic_kind", {
    n <- x$n; h <- x$h
    orig <- .sgp6_fold(paste(.sgp6_chr(h$layer_origin, n), .sgp6_chr(h$rock_origin, n)))
    orig[orig == "na na"] <- NA_character_
    pc <- .sgp6_peat_class(x)
    botan <- .sgp6_chr(h$peat_botanical_composition, n)
    mursz <- .sgp6_murszik_rows(x)
    kind <- rep(NA_character_, n)
    kind[!(x$organic %in% TRUE) & !is.na(x$organic)] <- ""
    org <- x$organic %in% TRUE | is.na(x$organic)
    kind[org & mursz %in% TRUE] <- "mursz"
    kind[org & is.na(kind) & (x$gyttja_des %in% TRUE | grepl("gyttj|gytia", orig))] <- "gyttja"
    kind[org & is.na(kind) & (x$mul_des %in% TRUE | grepl("\\bmul\\b|\\bmud\\b|telmat|limnetic mud", orig))] <- "mul"
    kind[org & is.na(kind) & (x$peat_des | !is.na(pc) | !is.na(botan) | grepl("peat|torf", orig))] <- "peat"
    kind[org & is.na(kind) & x$litter_des] <- "litter"
    kind
  })
}

# A value cached on the profile reading (its flags environment holds it).
.memo_value <- function(x, key, expr) {
  if (is.null(x$flags)) return(expr)
  k <- paste0("\001", key)
  if (exists(k, envir = x$flags, inherits = FALSE)) return(get(k, envir = x$flags))
  v <- expr
  assign(k, v, envir = x$flags)
  v
}

# Aggregate (pedogenic) structure recorded: TRUE for granular, crumb,
# blocky, prismatic, platy, columnar or wedge; FALSE for massive, single
# grain or structureless; NA when not recorded.
.sgp6_aggregated <- function(x) {
  n <- x$n
  st <- .sgp6_chr(x$h$structure_type, n)
  gr <- .sgp6_chr(x$h$structure_grade, n)
  ifelse(!is.na(gr) & grepl("^(structureless|none|absent)", gr), FALSE,
  ifelse(!is.na(st) & grepl("massive|single|structureless|loose|none", st), FALSE,
  ifelse(!is.na(st) & grepl("granul|crumb|block|prism|platy|plate|column|wedge|angular|nut|lentic|cuneif", st), TRUE, NA)))
}

# Rows of murszik material (p. 23): organic material of 12 % Corg or more
# that is sapric peat (or muck) with aggregate structure in 50 % or more.
# Item 11: data first (fibre or von Post, structure); without them, an M
# designation (Polish notation) with 12 % Corg or more (or none measured).
.sgp6_murszik_rows <- function(x) {
  pc <- .sgp6_peat_class(x)
  agg <- .sgp6_aggregated(x)
  oc12 <- ifelse(is.na(x$oc), NA, x$oc >= 12)
  m_des <- x$muck_des
  data_ok <- ifelse(!is.na(pc) & pc != "sapric", FALSE, ifelse(agg %in% FALSE, FALSE,
             ifelse(!is.na(pc) & agg %in% TRUE, TRUE, NA)))
  out <- ifelse(oc12 %in% FALSE, FALSE,
         ifelse(data_ok %in% FALSE, FALSE,
         ifelse(data_ok %in% TRUE & !(oc12 %in% FALSE), oc12 | is.na(oc12),
         ifelse(m_des %in% TRUE, TRUE, ifelse(is.na(m_des) & !(x$organic %in% FALSE), NA, FALSE)))))
  out[!(x$organic %in% TRUE) & !is.na(x$organic)] <- FALSE
  if (any(m_des %in% TRUE & is.na(data_ok)))
    .sgp6_flag(x, "murszik read from an M designation (item 11)")
  as.logical(out)
}

# Murszik horizon (p. 23): murszik rows from the surface (of the organic
# soil, or of the profile), 10 cm or more. Returns the run (relative to the
# soil surface).
.sgp6_murszik <- function(x, min_th = 10) {
  ok <- .sgp6_murszik_rows(x)
  r <- .sgp6_runs(x, ok, min_th = min_th, top_max = 0.5, ref = "surface", open = FALSE)
  r
}

# Histik horizon (p. 23): a surface horizon of organic material saturated 30
# days or more (unless drained), not murszik (primary organic material), 10
# cm or more; litter rows above it do not stop it.
.sgp6_histik <- function(x, min_th = 10) {
  kind <- .sgp6_organic_kind(x)
  ok <- ifelse(x$organic %in% FALSE, FALSE,
        ifelse(kind %in% c("mursz", "litter"), FALSE,
        ifelse(kind %in% c("peat", "gyttja", "mul"), x$organic, .sgp6_and(x$organic, x$sat))))
  # the surface: the top of the profile below litter rows
  lit <- x$ord[kind[x$ord] %in% "litter"]
  start <- x$surface
  for (i in x$ord) { if (kind[i] %in% "litter") start <- x$bot[i] else break }
  r0 <- .sgp6_ref(x, "surface")
  r <- .sgp6_runs(x, ok, min_th = min_th, top_max = (start - r0) + 0.5, ref = "surface", open = FALSE)
  r
}

# Folik horizon (p. 22): litter organic material (20 % Corg or more),
# saturated less than 30 days, not drained, 10 cm or more, at the surface.
.sgp6_folik <- function(x) {
  kind <- .sgp6_organic_kind(x)
  oc20 <- ifelse(is.na(x$oc), ifelse(x$litter_des, TRUE, NA), x$oc >= 20)
  ok <- .sgp6_and(oc20, ifelse(kind %in% "litter", TRUE, ifelse(is.na(kind), .sgp6_not(x$sat), FALSE)))
  .sgp6_runs(x, ok, min_th = 10, top_max = 0.5, ref = "surface", open = FALSE)
}

# Limnic material of each row (pp. 35-38): an L master (FAO or Polish), or
# an origin naming it; three-valued.
.sgp6_limnic_rows <- function(x) {
  n <- x$n
  orig <- .sgp6_fold(paste(.sgp6_chr(x$h$layer_origin, n), .sgp6_chr(x$h$rock_origin, n)))
  ev <- x$limnic_des | grepl("limnic|lacustr|gyttj|gytia|lake marl|kreda jeziorna|lake chalk|limni|marl", orig)
  ev & !x$rock
}

# Limnic material holding 40 % CaCO3 or more (the rendzina types), or 20 %
# or more (variety lw): limnic rows with CaCO3 measured, or Lm (lake marl,
# 20 % or more by definition) where the threshold is 20.
.sgp6_limnic_carbonate <- function(x, min_caco3) {
  ca <- .sgp6_num(x$h$caco3_pct, x$n)
  lim <- .sgp6_limnic_rows(x)
  ifelse(!lim, FALSE, ifelse(!is.na(ca), ca >= min_caco3,
         ifelse(x$marl_des %in% TRUE & min_caco3 <= 20, TRUE, NA)))
}


# ---- mineral materials (pp. 39-41) -------------------------------------------

# Coarse material (material gruboszkieletowy, p. 40-41): more than 60 % by
# volume skeletal parts and more than 35 % stones or coarser. The stones
# share is read from cobbles, stones and boulders (by weight where only
# that is recorded) or a q suffix (Polish notation); coarse fragments not
# recorded read as none.
.sgp6_coarse_material <- function(x) {
  n <- x$n; h <- x$h
  cf <- .sgp6_num(h$coarse_fragments_pct, n)
  big <- rowSums(cbind(.sgp6_num(h$cobbles_wt_pct, n), .sgp6_num(h$stones_wt_pct, n),
                       .sgp6_num(h$boulders_wt_pct, n)), na.rm = TRUE)
  big_rec <- !is.na(h$cobbles_wt_pct %||% NA) | !is.na(h$stones_wt_pct %||% NA) | !is.na(h$boulders_wt_pct %||% NA)
  q <- .sgp6_pl_only(x$p$q, x$pl)
  ok <- ifelse(is.na(cf), ifelse(q %in% TRUE, TRUE, FALSE),
        ifelse(cf <= 60, FALSE, ifelse(big_rec, big > 35, ifelse(q %in% TRUE, TRUE, NA))))
  ok[x$rock | x$tech] <- FALSE
  ok
}

# Fluvial material (material fluwialny, p. 40): river, sea or lake origin
# (rock_origin or layer_origin, or the site's landform), with stratification
# in 25 % or more, or Corg of 0.2 % or more and 0.2 more than the layer
# above (not in a spodik).
.sgp6_fluvial_rows <- function(x) {
  n <- x$n; h <- x$h
  orig <- .sgp6_fold(paste(.sgp6_chr(h$layer_origin, n), .sgp6_chr(h$rock_origin, n)))
  fl_origin <- grepl("fluv|alluv|river|marine|lacustr|lake|deltaic|estuar|tidal|aluw|rzeczn", orig)
  strat <- .sgp6_chr(h$stratification_pattern, n)
  st_ok <- !is.na(strat) & !grepl("^(none|no|absent)", strat)
  oc <- x$oc
  oc_rise <- vapply(seq_len(n), function(i) {
    a <- .sgp6_above(x, i)
    if (is.na(a) || is.na(oc[i]) || is.na(oc[a])) return(NA)
    oc[i] >= 0.2 && oc[i] - oc[a] >= 0.2
  }, NA)
  feat <- .sgp6_or(st_ok, oc_rise)
  ifelse(fl_origin, feat, FALSE) & x$mineral
}

# The site lies on a Holocene river terrace, a polder or a flat sea or lake
# coast (item 36: a landform or landform_genesis recorded as floodplain, low
# terrace, polder, delta, coastal or lake plain; poldered; NA when nothing is
# recorded).
.sgp6_holocene_setting <- function(x) {
  s <- x$site
  txt <- .sgp6_fold(paste(unlist(c(s$landform, s$landform_element, s$landform_genesis, s$valley_position)), collapse = " "))
  if (isTRUE(s$poldered)) return(TRUE)
  if (!nzchar(gsub("na| ", "", txt))) return(NA)
  if (grepl("flood ?plain|floodplain|alluvial plain|low terrace|lower terrace|river terrace|valley floor|polder|delta|coastal plain|beach|lake plain|lacustrine plain|tidal|marsh|dolina|terasa zalew", txt)) return(TRUE)
  FALSE
}

# Deluvial material (material deluwialny, p. 39-40), item 37: the origin
# recorded as colluvial (layer_origin, rock_origin); or Corg that changes
# irregularly (a rise of 100 % relative, 0.2 % or more) or a uniform Corg
# (0.2 % or more) over a buried A, with a footslope or valley position or a
# buried A below; undecided otherwise where a position could be footslope.
.sgp6_deluvial_rows <- function(x) {
  n <- x$n; h <- x$h
  orig <- .sgp6_fold(paste(.sgp6_chr(h$layer_origin, n), .sgp6_chr(h$rock_origin, n)))
  col <- grepl("colluv|deluv|slope wash|slopewash|hillwash", orig)
  s <- x$site
  pos <- .sgp6_fold(paste(unlist(c(s$landform_element, s$landform, s$valley_position)), collapse = " "))
  foot <- if (grepl("foot|toe|valley|depression|hollow|bottom", pos)) TRUE
          else if (!nzchar(gsub("na| ", "", pos))) NA else FALSE
  buried_a <- !is.na(x$master) & x$master == "A" & x$p$b
  oc <- x$oc
  irregular <- vapply(seq_len(n), function(i) {
    b <- .sgp6_below(x, i)
    if (is.na(b) || is.na(oc[i]) || is.na(oc[b])) return(NA)
    hi <- max(oc[i], oc[b]); lo <- min(oc[i], oc[b])
    hi >= 0.2 && (oc[b] > oc[i]) && hi >= 2 * lo
  }, NA)
  over_buried <- vapply(seq_len(n), function(i) {
    below <- x$ord[x$top[x$ord] >= x$bot[i] - 0.5]
    any(buried_a[below])
  }, NA)
  dat <- .sgp6_and(.sgp6_or(irregular, .sgp6_and(!is.na(oc) & oc >= 0.2, over_buried)),
                   .sgp6_or(foot, over_buried))
  out <- ifelse(col, TRUE, ifelse(dat %in% TRUE, TRUE, ifelse(is.na(dat) & !(foot %in% FALSE), NA, FALSE)))
  out & x$mineral & !buried_a
}


# ---- anthropogenic materials and properties (pp. 42-47) ----------------------

# Artefacts (% by volume) per row; not recorded reads as none (a feature
# recorded when met). Reactive artefacts (item 39): industrial, coal
# combustion and synthetic gypsum artefacts, and the organic household
# waste or bones flagged by artefacts_organic (whose share is not recorded:
# between none and all the artefacts of the row).
.sgp6_artefacts <- function(x) {
  n <- x$n; h <- x$h
  art <- .sgp6_num(h$artefacts_pct, n)
  re <- rowSums(cbind(.sgp6_num(h$artefacts_industrial_pct, n), .sgp6_num(h$artefacts_coal_combustion_pct, n),
                      .sgp6_num(h$artefacts_synthetic_gypsum_pct, n)), na.rm = TRUE)
  aorg <- (h$artefacts_organic %||% rep(NA, n)) %in% TRUE
  art_all <- ifelse(is.na(art), re, pmax(art, re))
  list(all = art_all, reactive_lo = re, reactive_hi = ifelse(aorg, pmax(art_all, re), re))
}

# Weighted means of the artefacts to 100 cm or to shallower continuous rock
# or technic hard layer: c(all, reactive_lo, reactive_hi).
.sgp6_artefact_means <- function(x) {
  a <- .sgp6_artefacts(x)
  r0 <- .sgp6_ref(x, "surface")
  stop_at <- x$ord[(x$rock | x$tech)[x$ord]][1L]
  zb <- if (!is.na(stop_at)) min(100, x$top[stop_at] - r0) else 100
  if (zb <= 0) return(c(all = 0, reactive_lo = 0, reactive_hi = 0))
  w <- function(v) {
    t <- pmax(x$top - r0, 0); b <- pmin(x$bot - r0, zb)
    th <- ifelse(is.na(t) | is.na(b), 0, pmax(0, b - t))
    th[x$rock | x$tech] <- 0
    if (sum(th) <= 0) return(0)
    sum(v * th) / zb
  }
  c(all = w(a$all), reactive_lo = w(a$reactive_lo), reactive_hi = w(a$reactive_hi))
}

# Fill rows (deep fill material, p. 42-43): a layer_origin or anthropic
# material naming fill, made ground, spoil or transported material.
.sgp6_fill_rows <- function(x) {
  n <- x$n; h <- x$h
  orig <- .sgp6_fold(paste(.sgp6_chr(h$layer_origin, n), .sgp6_chr(h$anthropic_material, n)))
  grepl("fill|made ground|spoil|dump|nasyp|terric|transport|embank|dredg|anthropogenic deposit|anthropic deposit", orig) & !x$rock & !x$tech
}

# Deep fill material (gleboki material nasypany, p. 43): fill 50 cm or
# more thick from the surface, with less than 20 % artefacts (10 %
# reactive), on a sharp or clear contact or on material with artefacts (a
# mound of 150 cm is not recorded and does not count, item 39).
.sgp6_deep_fill <- function(x) {
  fill <- .sgp6_fill_rows(x)
  a <- .sgp6_artefacts(x)
  ok <- fill & a$all < 20 & a$reactive_hi < 10
  r <- .sgp6_runs(x, ok, min_th = 50, top_max = 0.5, ref = "surface", open = FALSE)
  th <- .sgp6_sum_th(x, fill, 0, 1000, ref = "surface")[["sure"]]
  if (!isTRUE(r$passed)) return(list(passed = FALSE, fill_cm = th))
  last <- r$layers[length(r$layers)]
  bd <- .sgp6_chr(x$h$boundary_distinctness, x$n)[last]
  b <- .sgp6_below(x, last)
  on_art <- !is.na(b) && a$all[b] > 0
  contact <- if (!is.na(bd)) grepl("abrupt|sharp|clear|ostr|wyra", bd) else NA
  list(passed = if (isTRUE(contact) || on_art) TRUE else if (is.na(contact)) NA else FALSE, fill_cm = th)
}

# Deep mixing (glebokie wymieszanie, p. 44-45): mixing to 50 cm or more,
# from the site (mechanical_mixing_depth_cm), or a run of ploughed (p) rows
# from the surface 50 cm or more thick with a sharp or clear lower boundary
# (undecided when the boundary is not recorded). `agri`: also the cause
# (agriculture, horticulture or forestry) for the kulturoziemne.
.sgp6_deep_mixing <- function(x, agri = FALSE) {
  s <- x$site
  mix <- suppressWarnings(as.numeric(s$mechanical_mixing_depth_cm %||% NA))[1L]
  purpose <- .sgp6_fold(paste(unlist(c(s$mechanical_mixing_purpose, s$deep_cultivation_kind)), collapse = " "))
  r <- .sgp6_runs(x, x$ap, min_th = 50, top_max = 0.5, ref = "surface", open = FALSE)
  plough <- if (isTRUE(r$passed)) {
    bd <- .sgp6_chr(x$h$boundary_distinctness, x$n)[r$layers[length(r$layers)]]
    if (is.na(bd)) NA else grepl("abrupt|sharp|clear|ostr|wyra", bd)
  } else FALSE
  site_mix <- !is.na(mix) && mix >= 50
  v <- if (site_mix || isTRUE(plough)) TRUE else if (is.na(plough)) NA else FALSE
  if (!agri) return(list(passed = v, depth = mix))
  cause <- if (isTRUE(plough) && !site_mix) TRUE
           else if (grepl("agri|crop|horti|garden|orchard|vine|forest|silvi|rigol|trench|deep plough|deep tillage|cultiv", purpose)) TRUE
           else if (grepl("construct|build|pipe|cable|cemetery|road|engineer|mining|urban", purpose)) FALSE
           else NA
  list(passed = .sgp6_and(v, cause), depth = mix)
}

# Geomembrane or technic hard layer at or above `zmax` cm (from the soil
# surface): rows, the site geomembrane (above zmax, or of unknown depth).
# Returns the shallowest depth (NA when none) and the result.
.sgp6_barrier <- function(x, zmax = 100) {
  r0 <- .sgp6_ref(x, "surface")
  gm <- (x$h$geomembrane_present %||% rep(NA, x$n)) %in% TRUE
  rows <- which((gm | x$tech) & !is.na(x$top) & x$top - r0 <= zmax)
  d <- if (length(rows)) min(x$top[rows] - r0) else NA_real_
  s <- x$site
  sgm <- tolower(as.character(s$geomembrane %||% NA)[1L]) %in% c("yes", "true")
  sgd <- suppressWarnings(as.numeric(s$geomembrane_depth_cm %||% NA))[1L]
  if (sgm && (is.na(sgd) || sgd <= zmax)) d <- min(d, if (is.na(sgd)) Inf else sgd, na.rm = TRUE)
  if (is.infinite(d)) d <- NA_real_
  list(passed = length(rows) > 0 || (sgm && (is.na(sgd) || sgd <= zmax)), depth = d,
       building = tolower(as.character(s$technic_layer_building %||% NA)[1L]) %in% c("yes", "true"))
}


# ---- properties (pp. 43-54) --------------------------------------------------

# Gley properties per row (pp. 49-51), items 31-32: the WRB 2022 redox
# reading soilKey already uses (.wrb_redox_layers(): gleyic and stagnic
# layers, with the groundwater of the site, a claric layer above, the
# reduced matrix), its area of features for the 25 % and 50 % thresholds;
# under the Polish notation a gg suffix is groundwater gley and a g suffix
# stagnic gley.
.sgp6_redox <- function(x, pedon) {
  .memo_value(x, "redox", {
    z <- tryCatch(.wrb_redox_layers(pedon), error = function(e) NULL)
    n <- x$n
    gley <- if (is.null(z)) rep(NA, n) else z$gleyic
    stag <- if (is.null(z)) rep(NA, n) else z$stagnic
    area <- if (is.null(z)) rep(100, n) else z$area
    area_hi <- if (is.null(z)) rep(100, n) else z$area_high
    if (isTRUE(x$pl)) {
      gley[x$p$gg & is.na(gley)] <- TRUE
      stag[x$p$g & !x$p$gg & is.na(stag)] <- TRUE
    }
    gley[x$rock | x$tech] <- FALSE; stag[x$rock | x$tech] <- FALSE
    list(gley = as.logical(gley), stag = as.logical(stag), area = area, area_hi = area_hi,
         reducing = if (is.null(z)) rep(NA, n) else z$reducing)
  })
}

# Mottles of either water regime that do not meet the gley criteria (varieties
# slg, slo): redoximorphic features recorded above 0.
.sgp6_mottled <- function(x) {
  rx <- .sgp6_num(x$h$redoximorphic_features_pct, x$n)
  mp <- (x$h$mottles_present %||% rep(NA, x$n))
  ifelse(!is.na(rx), rx > 0, ifelse(mp %in% TRUE, TRUE, FALSE))
}

# Reducing conditions per row (item 33a): the WRB reading (redox features,
# a reduced matrix, sulfides), a positive dipyridyl test, or (Polish
# notation) a g or gg suffix.
.sgp6_reducing <- function(x, pedon) {
  rd <- .sgp6_redox(x, pedon)
  ct <- .sgp6_chr(x$h$childs_test, x$n)
  pos <- !is.na(ct) & grepl("pos|\\+|yes|true", ct)
  neg <- !is.na(ct) & grepl("neg|-|no|false", ct)
  des <- .sgp6_pl_only(x$p$g | x$p$gg, x$pl)
  ifelse(pos, TRUE, ifelse(rd$reducing %in% TRUE | des %in% TRUE | rd$gley %in% TRUE, TRUE,
         ifelse(neg, FALSE, rd$reducing)))
}

# A slowly permeable layer (item 33a): an argik, fragipan or cemented layer,
# a bulk density of 1.5 or more, continuous rock, or a d, x or m suffix.
.sgp6_slow_permeable <- function(x, argik_rows) {
  n <- x$n
  bd <- .sgp6_num(x$h$bulk_density_g_cm3, n)
  cem <- .sgp6_chr(x$h$cementation_class, n)
  cemented <- !is.na(cem) & grepl("moderately|strongly|indurat|cemented", cem) & !grepl("^(non|weak|not)", cem)
  ev <- argik_rows %in% TRUE | cemented | (!is.na(bd) & bd >= 1.5) | x$rock | x$tech |
        (x$p$d & !(x$master %in% c("A", "M"))) | x$p$x | (x$p$m & !(x$master %in% "L"))
  ifelse(ev, TRUE, ifelse(!is.na(bd) & bd < 1.5 & !(argik_rows %in% NA), FALSE, NA))
}

# Salinity properties (pp. 51-52), item 40: in a layer 15 cm or more, ECe
# 4 dS/m or more with pHe below 8.5 (zasolenie) and SARe below 13 or ESP
# below 15 (or both above: z sodyfikacja); or ECe below 4, pHe 8.5 or more
# and SARe 13 or ESP 15 or more (sodyfikacja). pHe and SARe are the new
# attributes ph_saturation_extract and sar; ESP stands in for SAR.
.sgp6_salinity_rows <- function(x, kind = c("saline", "saline_sodic", "sodic")) {
  kind <- match.arg(kind)
  n <- x$n; h <- x$h
  ec <- .sgp6_num(h$ec_dS_m, n); phe <- .sgp6_num(h$ph_saturation_extract, n)
  sar <- .sgp6_num(h$sar, n); esp <- .sgp6_num(h$esp_pct, n)
  # v0.9.502 (Hugo, 2026-12-09, pl_sgp6 follow-up 8): salinity is a
  # measurement, so a property not measured is undecided, not absent: a row
  # without ECe (or without pHe and SARe/ESP where the criterion needs them)
  # is NA unless a measured value already decides it (ECe below 4 is not
  # saline; ECe of 4 or more is not the sodicity of p. 52).
  sod <- ifelse(!is.na(sar), sar >= 13, ifelse(!is.na(esp), esp >= 15, NA))
  if (kind == "saline") .sgp6_and(.sgp6_and(ec >= 4, phe < 8.5), .sgp6_not(sod))
  else if (kind == "saline_sodic") .sgp6_and(.sgp6_and(ec >= 4, phe < 8.5), sod)
  else .sgp6_and(.sgp6_and(ec < 4, phe >= 8.5), sod)
}

# Sulfidic material (p. 41) per row: the WRB hypersulfidic reading
# (incubation pH) with a C:S ratio of 20 or less where both are measured.
.sgp6_sulfidic_rows <- function(x, pedon) {
  n <- x$n; h <- x$h
  inc <- .sgp6_num(h$incubation_ph, n); ph <- .sgp6_num(h$ph_h2o_1to1, n)
  ph[is.na(ph)] <- .sgp6_num(h$ph_h2o, n)[is.na(ph)]
  s <- .sgp6_num(h$s_total_pct, n)
  cs <- ifelse(!is.na(x$oc) & !is.na(s) & s > 0, x$oc / s <= 20, NA)
  inc_ok <- ifelse(!is.na(inc) & !is.na(ph), ph >= 4 & inc <= 4 & ph - inc >= 0.5, NA)
  odour <- (h$sulfide_odour %||% rep(NA, n)) %in% TRUE
  ok <- .sgp6_and(inc_ok, ifelse(is.na(cs), TRUE, cs))
  ifelse(ok %in% TRUE, TRUE, ifelse(is.na(ok) & odour, NA, ifelse(is.na(inc), FALSE, ok)))
}

# Sulfate acidification (p. 53-54) per row: pH below 4 with jarosite or
# schwertmannite, or 0.05 % water-soluble sulfate, or over sulfidic material.
.sgp6_thionic_rows <- function(x, pedon) {
  n <- x$n; h <- x$h
  ph <- .sgp6_num(h$ph_h2o_1to1, n); ph[is.na(ph)] <- .sgp6_num(h$ph_h2o, n)[is.na(ph)]
  jar <- (h$jarosite_present %||% rep(NA, n)) %in% TRUE | (h$schwertmannite_present %||% rep(NA, n)) %in% TRUE
  sulf <- .sgp6_num(h$soluble_salts_sulfate_pct, n)
  sr <- .sgp6_sulfidic_rows(x, pedon)
  over <- vapply(seq_len(n), function(i) { b <- .sgp6_below(x, i); !is.na(b) && sr[b] %in% TRUE }, NA)
  .sgp6_and(ifelse(is.na(ph), NA, ph < 4), jar | (!is.na(sulf) & sulf >= 0.05) | over)
}
