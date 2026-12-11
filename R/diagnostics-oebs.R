# =============================================================================
# v0.9.503 (Hugo, 2026-12-09, at_oebs items 1-24) -- the predicates of the
# Austrian soil classification (OeBS 2000, revised 2011; Heft 79), keyed in
# the order of the couplets of the key of 2002 (Heft 67, pp. 23-43) rewired
# to the classes, types and thresholds of 2011 (inst/rules/oebs2011/).
#
# Every predicate reads the horizon frame of .oebs_view(): one row per layer,
# its OeBS horizon (or the candidates the data leave open), its depths with
# zero at the top of the mineral soil (79 p. 11; for a peat soil the top of
# the first T: item 19) and its organic matter (Corg x 1.72). The horizons
# come from the OeBS notation where the site declares it (item 14), else from
# the KA5 recogniser mapped to the OeBS horizons, its numbers standing in
# where the OeBS gives none (items 12, 20): such verdicts are provisional.
# Three-valued throughout: a field observation not recorded is absent, a
# measurement not recorded leaves the test undecided, a measured value beats
# a designation letter. Depth windows ("within 80 cm") are top < 80; a
# minimum written "at least" is inclusive, a limit written "more than" is
# not (item 17).
# =============================================================================

.oebs_state <- new.env(parent = emptyenv())

# A predicate's answer (the shape of .ka5_p()).
# provisional: the verdict rests on a stand-in (the KA5 recogniser, a
# lithology, a land use): the evidence grade is C at most. assumed: a value
# not recorded was read as none; the note is reported, the grade kept.
.oebs_p <- function(passed, layers = integer(0), missing = character(0), notes = character(0),
                    provisional = FALSE, assumed = FALSE) {
  list(passed = if (length(passed) == 1L) as.logical(passed) else NA, layers = as.integer(layers),
       missing = unique(as.character(missing)),
       notes = unique(as.character(notes[!is.na(notes) & nzchar(notes)])),
       provisional = isTRUE(provisional), assumed = isTRUE(assumed), evidence = list())
}

# OM: organic matter = Corg x 1.72 (79 p. 14).
.OEBS_OM_FACTOR <- 1.72

.oebs_col <- function(h, i, col) {
  if (!col %in% names(h)) return(NA)
  v <- h[[col]][i]
  if (length(v) != 1L) NA else v
}
.oebs_num <- function(h, i, col) suppressWarnings(as.numeric(.oebs_col(h, i, col)))
.oebs_chr <- function(h, i, col) {
  v <- .oebs_col(h, i, col)
  if (length(v) != 1L || is.na(v)) return(NA_character_)
  v <- trimws(tolower(.ka5_fold_umlauts(as.character(v))))
  if (!nzchar(v)) NA_character_ else v
}
.oebs_site <- function(site, nm) {
  v <- tryCatch(site[[nm]], error = function(e) NULL)
  if (is.null(v) || length(v) == 0L) return(NA)
  v <- unlist(v)[1L]
  if (is.character(v)) {
    v <- trimws(tolower(.ka5_fold_umlauts(v)))
    if (!nzchar(v)) return(NA)
  }
  v
}

# The thresholds (inst/rules/oebs2011/thresholds.yaml).
.oebs_thr <- function(name) {
  if (is.null(.oebs_vocab_cache$thr)) {
    f <- system.file("rules", "oebs2011", "thresholds.yaml", package = "soilKey")
    .oebs_vocab_cache$thr <- if (nzchar(f)) yaml::read_yaml(f)$thresholds else list()
  }
  v <- .oebs_vocab_cache$thr[[name]]$value
  if (is.null(v)) rlang::abort(sprintf("OeBS threshold '%s' is not in thresholds.yaml", name))
  unlist(v)
}

# --- the horizon frame -----------------------------------------------------------------

# The view the predicates read: that of the classification in progress, else
# built.
.oebs_view <- function(pedon) {
  if (!is.null(.oebs_state$view) && identical(.oebs_state$pedon, pedon)) return(.oebs_state$view)
  .oebs_make_view(pedon)
}

.oebs_make_view <- function(pedon) {
  h <- pedon$horizons
  site <- pedon$site %||% list()
  n <- if (is.null(h)) 0L else nrow(h)
  declared <- .oebs_declared(site)
  codes <- vector("list", n); flags <- vector("list", n); notes <- character(0)
  route <- rep(if (declared) "oebs" else "ka5", n)
  top <- suppressWarnings(as.numeric(h$top_cm)); bot <- suppressWarnings(as.numeric(h$bottom_cm))
  # the KA5 recogniser: the route of an undeclared profile, and of the rows
  # of a declared one its notation leaves unread
  kfr <- tryCatch(.ka5_identify(pedon), error = function(e) NULL)
  kidx <- if (!is.null(kfr)) match(seq_len(n), kfr$horizon_idx) else rep(NA_integer_, n)
  ka5_row <- function(i) {
    j <- kidx[i]
    if (is.na(j)) return(list(codes = character(0), flags = character(0)))
    if (!is.na(kfr$code[j])) {
      m <- .oebs_from_ka5(kfr$code[j])
      k <- list(codes = if (is.na(m$code)) character(0) else m$code, flags = m$flags)
    } else {
      cc <- unique(unlist(kfr$candidates[[j]]))
      ms <- lapply(cc[!is.na(cc)], .oebs_from_ka5)
      k <- list(codes = unique(stats::na.omit(vapply(ms, function(z) z$code, ""))),
                flags = Reduce(intersect, lapply(ms, function(z) z$flags)) %||% character(0))
    }
    kk <- if (!is.na(kfr$code[j])) kfr$code[j] else unique(unlist(kfr$candidates[[j]]))
    pelosol <- any(vapply(kk[!is.na(kk)], function(z) "pelosol" %in% .oebs_from_ka5(z)$flags, NA))
    .oebs_ka5_letters(k, if (is.null(h$designation)) NA_character_ else h$designation[i], pelosol)
  }
  for (i in seq_len(n)) {
    if (declared) {
      r <- .oebs_parse_one(h$designation[i])
      if (isTRUE(r$ok)) {
        codes[[i]] <- r$code
        fl <- character(0)
        if ("beg" %in% r$suffixes) fl <- c(fl, "buried")
        if ("rel" %in% r$suffixes) fl <- c(fl, "relict")
        if ("tec" %in% r$suffixes) fl <- c(fl, "technogenic")
        if (r$caps == "Y" && !"tec" %in% r$suffixes) fl <- c(fl, "placed")
        if ("rig" %in% r$suffixes) fl <- c(fl, "trenched")
        flags[[i]] <- fl
        notes <- c(notes, r$note)
        next
      }
      notes <- c(notes, r$note)
      route[i] <- "ka5"
    }
    k <- ka5_row(i)
    codes[[i]] <- k$codes; flags[[i]] <- k$flags
    # a layer neither notation reads (no designation, no KA5 evidence)
    if (!length(k$codes)) route[i] <- "none"
    # v0.9.512 (Hugo, 2026-12-11, item 17 b)
    if ("p_pelosol_or_pseudogley" %in% k$flags)
      notes <- c(notes, sprintf(paste("'%s' in a notation not declared: the KA5 Pelosol horizon or the OeBS",
                                      "perched-water P, undecided (79 p. 16; item 17)"), h$designation[i]))
  }
  om <- vapply(seq_len(n), function(i) {
    oc <- .oebs_num(h, i, "oc_pct")
    if (!is.na(oc)) return(oc * .OEBS_OM_FACTOR)
    .oebs_num(h, i, "loi_pct")
  }, 0)
  # measured values beat the letters (Hugo's rule)
  for (i in seq_len(n)) {
    cc <- codes[[i]]
    if (!length(cc)) next
    # the A of the initial stage: organic matter 0.6 % or less (light
    # material) or 1.2 % or less (heavy); between the two the Schwereklasse,
    # not printed, decides: undecided (79 p. 17; item 11)
    a_like <- cc %in% c("A", "Ap", "Ai", "Ahb", "Ahi")
    if (any(a_like) && !is.na(om[i])) {
      lim <- .oebs_thr("ai_om_max_pct")
      cc <- if (om[i] <= lim[1L]) ifelse(a_like, "Ai", cc)
            else if (om[i] > lim[2L]) ifelse(cc == "Ai", "A", cc)
            else unique(c(cc, ifelse(a_like, "Ai", cc)))
    }
    # the G: Go over 10 % rust mottles, Gr under 5 %; 5 to 10 % has no name
    # (item 5): the kind of G is undecided; Go,r is rust over 10 % with
    # reduction colours 50 % or more (the Gor of the KA5)
    if (any(.oc_caps(cc) == "G")) {
      rust <- .oebs_num(h, i, "redoximorphic_features_pct")
      red <- .oebs_num(h, i, "reduction_colours_pct")
      if (!is.na(rust)) {
        g <- .oebs_thr("g_rust_pct")
        rr <- .oebs_thr("gor_reduction_min_pct")
        new <- if (rust < g[1L]) "Gr" else if (rust <= g[2L]) c(cc[.oc_caps(cc) == "G"], "G")
               else if (is.na(red)) c("Go", "Go,r") else if (red >= rr) "Go,r" else "Go"
        cc <- unique(c(cc[.oc_caps(cc) != "G"], new))
      }
    }
    codes[[i]] <- cc
  }
  # zero at the top of the mineral soil: the organic layers L, F, H, M above
  # it are shifted up; a peat soil counts from the top of its first T (79
  # p. 11; item 19)
  ord <- order(ifelse(is.na(top), Inf, top), seq_len(n))
  org <- vapply(codes, function(cc) length(cc) > 0L && all(.oc_caps(cc) %in% c("L", "F", "H", "M")), NA)
  first_min <- ord[!org[ord]][1L]
  zero <- if (is.na(first_min) || is.na(top[first_min])) 0 else top[first_min]
  fr <- data.frame(idx = seq_len(n), top = top - zero, bottom = bot - zero,
                   designation = as.character(h$designation %||% rep(NA_character_, n)),
                   route = route, om = om, stringsAsFactors = FALSE)
  fr$codes <- codes
  fr$flags <- flags
  fr$buried <- vapply(flags, function(f) "buried" %in% f, NA)
  list(frame = fr, ord = ord, h = h, site = site, declared = declared, zero = zero,
       notes = unique(notes), pedon = pedon)
}

# --- matching rows ----------------------------------------------------------------------

# Per row: TRUE (every candidate code of the row matches `fun`), FALSE (none
# does), NA (some do, or the row has no code). A buried row does not decide
# the present soil.
.oebs_rows <- function(v, fun, buried = FALSE) {
  fr <- v$frame
  vapply(seq_len(nrow(fr)), function(i) {
    if (!buried && isTRUE(fr$buried[i])) return(FALSE)
    cc <- fr$codes[[i]]
    if (!length(cc)) return(NA)
    m <- vapply(cc, function(x) as.logical(fun(x, i))[1L], NA)
    if (all(m %in% TRUE)) TRUE else if (all(m %in% FALSE)) FALSE else NA
  }, NA)
}

# Code tests.
.oc_A <- function(x, ...) startsWith(.oc_caps(x), "A")
.oc_org <- function(x, ...) .oc_caps(x) %in% c("L", "F", "H", "M")
.oc_has_master <- function(x, m) grepl(m, .oc_caps(x), fixed = TRUE)
.oc_bleached <- function(x, ...) .oc_caps(x) == "E" || (.oc_caps(x) == "A" && any(c("e", "he", "eg") %in% .oc_sfx(x)))
.oc_other_than_ac <- function(x, ...) .oc_other_caps(.oc_caps(x), .oc_sfx(x))
.oc_other_caps <- function(cp, s) {
  grepl("[EGPS]", cp) || (grepl("B", cp) && any(c("t", "s", "h") %in% s)) ||
    (cp == "A" && any(c("e", "he", "eg", "l", "gd") %in% s))
}

# v0.9.512 (Hugo, 2026-12-11, item 1): the terrestrial tests (couplets 4, 10
# and 30) no longer refuse a P, S or G that does not make the soil
# hydromorphic. A P (and the S under it) beginning at 50 cm or deeper of the
# mineral soil leaves the soil terrestrial with the qualifier pseudovergleyt
# (79 pp. 69-70, 72; D13-D14); a G is set aside when no Gr or Go,r begins
# within 80 cm (79 p. 80; D12), and the soil keeps the qualifier vergleyt.
# Per row: other-than-A-C as .oc_other_than_ac(), with those letters struck
# out of the capitals where the row is set aside; NA where the depth or the
# groundwater gate is undecided and the answer depends on it. attr "notes":
# what was set aside. `also`: a code test OR-ed in per code (ai_only_oebs()).
.oebs_terrestrial_other <- function(pedon, v, also = NULL) {
  fr <- v$frame
  pl <- .oebs_thr("p_within_cm")
  gate <- groundwater_g_oebs(pedon)$passed
  ign_g <- if (isTRUE(gate)) FALSE else if (isFALSE(gate)) TRUE else NA
  set_ps <- FALSE; set_g <- FALSE
  out <- vapply(seq_len(nrow(fr)), function(i) {
    if (isTRUE(fr$buried[i])) return(FALSE)
    cc <- fr$codes[[i]]
    if (!length(cc)) return(NA)
    ign_ps <- if (is.na(fr$top[i])) NA else fr$top[i] >= pl
    m <- vapply(cc, function(x) {
      if (!is.null(also) && isTRUE(also(x))) return(TRUE)
      cp <- .oc_caps(x); s <- .oc_sfx(x)
      full <- .oc_other_caps(cp, s)
      if (!full) return(FALSE)
      has_ps <- grepl("[PS]", cp); has_g <- grepl("G", cp)
      if (!has_ps && !has_g) return(TRUE)
      strike <- function(ps, g) {
        k <- cp
        if (ps) k <- gsub("[PS]", "", k)
        if (g) k <- gsub("G", "", k)
        if (!nzchar(k)) FALSE else .oc_other_caps(k, s)
      }
      opts <- unique(c(outer(if (is.na(ign_ps)) c(FALSE, TRUE) else ign_ps,
                             if (is.na(ign_g)) c(FALSE, TRUE) else ign_g,
                             Vectorize(function(a, b) strike(a && has_ps, b && has_g)))))
      if (length(opts) > 1L) return(NA)
      if (!opts && has_ps && isTRUE(ign_ps)) set_ps <<- TRUE
      if (!opts && has_g && isTRUE(ign_g)) set_g <<- TRUE
      opts
    }, NA)
    if (all(m %in% TRUE)) TRUE else if (all(m %in% FALSE)) FALSE else NA
  }, NA)
  attr(out, "notes") <- c(
    if (set_ps) "a P (or S) beginning at 50 cm or deeper of the mineral soil leaves the soil terrestrial, qualifier pseudovergleyt (79 pp. 69-70, 72; D13-D14, item 1)",
    if (set_g) "a G with no Gr or Go,r beginning within 80 cm leaves the soil terrestrial, qualifier vergleyt (79 p. 80; D12, item 1)")
  out
}
.oc_B_brown <- function(x, ...) grepl("B", .oc_caps(x)) && !grepl("[EGPS]", .oc_caps(x)) &&
  !any(c("t", "s", "h") %in% .oc_sfx(x))
.oc_C <- function(x, ...) .oc_caps(x) %in% c("C", "Y")

# Thickness of the rows matching (min: the TRUE rows; max: TRUE or NA),
# clipped to [from, to).
.oebs_th <- function(v, m, from = -Inf, to = Inf) {
  fr <- v$frame
  th <- pmax(0, pmin(fr$bottom, to) - pmax(fr$top, from))
  th[is.na(th)] <- 0
  list(min = sum(th[m %in% TRUE]), max = sum(th[m %in% TRUE | is.na(m)]))
}

# Three-valued comparisons of a quantity known between lo and hi.
.oebs_ge <- function(r, thr) if (r$min >= thr) TRUE else if (r$max < thr) FALSE else NA
.oebs_gt <- function(r, thr) if (r$min > thr) TRUE else if (r$max <= thr) FALSE else NA

# The rows of the present soil in depth order, from the mineral top down.
.oebs_mineral_rows <- function(v) {
  fr <- v$frame
  v$ord[!(fr$bottom[v$ord] <= 0) %in% TRUE & !fr$buried[v$ord]]
}

# The run of rows from the mineral top that match `fun` (min: through the
# TRUE rows; max: through TRUE or NA rows).
.oebs_top_run <- function(v, fun) {
  fr <- v$frame
  m <- .oebs_rows(v, fun)
  lo <- 0; hi <- 0; open <- TRUE; rows <- integer(0)
  for (i in .oebs_mineral_rows(v)) {
    if (isFALSE(m[i])) break
    th <- max(0, fr$bottom[i] - max(0, fr$top[i]), na.rm = TRUE)
    if (open && isTRUE(m[i])) { lo <- lo + th; rows <- c(rows, i) } else open <- FALSE
    hi <- hi + th
  }
  list(min = lo, max = hi, rows = rows)
}

# Is there a row matching `fun` whose top is above `max_cm` (top < max_cm)?
.oebs_within <- function(v, fun, max_cm = Inf, min_cm = -Inf) {
  fr <- v$frame
  m <- .oebs_rows(v, fun)
  d <- ifelse(is.na(fr$top), NA, fr$top < max_cm & fr$bottom > min_cm)
  r <- mapply(function(a, b) .kidpr_and(a, b), m, d)
  list(passed = if (!length(r)) FALSE else .kidpr_or(r), rows = which(r %in% TRUE))
}

# The solum: from the mineral top to the top of the first C (item 22).
.oebs_solum <- function(v) {
  fr <- v$frame
  m <- .oebs_rows(v, .oc_C)
  rows <- .oebs_mineral_rows(v)
  c1 <- rows[m[rows] %in% TRUE][1L]
  if (!is.na(c1)) return(max(0, fr$top[c1]))
  max(0, suppressWarnings(max(fr$bottom[rows], na.rm = TRUE)), na.rm = TRUE)
}

# Carbonate of a row: TRUE (0.5 % CaCO3 or more, or a positive HCl test),
# FALSE (under 0.5 %, or no reaction), NA (79 p. 12).
.oebs_carbonate_row <- function(v, i) {
  h <- v$h
  cc <- .oebs_num(h, i, "caco3_pct")
  if (!is.na(cc)) return(cc >= .oebs_thr("carbonate_free_max_pct"))
  ef <- .oebs_chr(h, i, "effervescence_class")
  if (!is.na(ef)) return(!ef %in% c("none", "non", "no", "0"))
  NA
}

# The OeBS display of a candidate list ("Bv/C").
.oebs_codes_label <- function(cc) if (!length(cc)) "?" else paste(cc, collapse = "/")

# --- the gates of the key ------------------------------------------------------------

# Couplet 1: under water (site subaqueous). Not recorded: not under water.
subaqueous_oebs <- function(pedon, ...) {
  s <- .oebs_site(pedon$site, "subaqueous")
  .oebs_p(isTRUE(as.logical(s)))
}

# Couplets 60-61: the sediment of an under-water soil, as a layer origin or
# parent material names it (Dy, Gyttja, Sapropel). Not named: undecided (item
# 15); a smell of sulfide only supports the Sapropel.
sediment_oebs <- function(pedon, kind, ...) {
  v <- .oebs_view(pedon)
  txt <- c(vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "layer_origin"), ""),
           .oebs_site(pedon$site, "parent_material"))
  txt <- paste(stats::na.omit(as.character(txt)), collapse = " ")
  pats <- c(dy = "\\bdy\\b|braunschlamm", gyttja = "gyttja|grauschlamm", sapropel = "sapropel|faulschlamm")
  hit <- vapply(pats, function(p) grepl(p, txt), NA)
  notes <- character(0)
  if (any(vapply(seq_len(nrow(v$frame)), function(i) isTRUE(as.logical(.oebs_col(v$h, i, "sulfide_odour"))), NA)))
    notes <- "a smell of sulfide supports the Sapropel; it does not decide it (item 15)"
  if (!any(hit)) return(.oebs_p(NA, missing = "layer_origin", notes = c(notes,
    "the kind of under-water sediment is not recorded: Dy, Gyttja and Sapropel stay undecided (item 15)")))
  .oebs_p(isTRUE(hit[[kind]]), notes = notes)
}

# Peat (T): sum 30 cm or more (79 p. 87; D10). Only hydromorphic peat counts:
# a humified forest H over rock goes on to the Rendzina (item 22).
peat_soil_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_peat_rows(v)
  th <- .oebs_th(v, m, from = 0)
  ok <- .oebs_ge(th, .oebs_thr("peat_min_cm"))
  by_om <- attr(m, "by_om")
  .oebs_p(ok, layers = which(m %in% TRUE),
          missing = if (is.na(ok)) "designation" else character(0),
          notes = if (!isFALSE(ok) && any(by_om & m %in% TRUE)) sprintf(
            "layer(s) %s written as mineral horizons read as peat by the organic matter measured (35 %% or more; 79 pp. 15-16, 87; item 2)",
            paste(which(by_om & m %in% TRUE), collapse = ", ")))
}
# v0.9.512 (Hugo, 2026-12-11, item 2): the peat rows: a T, or a layer whose
# measured organic matter is 35 % or more (the organic limit, 79 pp. 15-16;
# D7), whatever its letter: the measured value beats the letter (an Ag of 40
# cm with 36 % OM over a Gr is a Niedermoor, not a Brauner Gley). A forest
# layer (L, F, H, M) is not peat (item 22): a row read only as a forest layer
# stays out, a row whose reading leaves a forest layer open stays undecided.
# attr "by_om": the rows taken by the measured organic matter alone.
.oebs_peat_rows <- function(v) {
  fr <- v$frame
  lett <- .oebs_rows(v, function(x, i) .oc_caps(x) == "T")
  lim <- .oebs_thr("organic_min_om_pct")
  by_om <- logical(nrow(fr))
  out <- vapply(seq_len(nrow(fr)), function(i) {
    if (isTRUE(lett[i]) || isTRUE(fr$buried[i])) return(lett[i])
    om <- fr$om[i]
    if (is.na(om) || om < lim) return(lett[i])
    cc <- fr$codes[[i]]
    forest <- .oc_caps(cc) %in% c("L", "F", "H", "M")
    if (length(cc) && all(forest)) return(FALSE)
    if (any(forest)) return(NA)
    by_om[i] <<- TRUE
    TRUE
  }, NA)
  attr(out, "by_om") <- by_om
  out
}

# The anmoor horizon: humous mineral horizons with 10 % OM or more (and under
# 35 %) more than 30 cm thick (couplet 2; 79 p. 89; D8, item 21).
# Anmoor humus is hydromorphic (couplet 2: "deutlich hydromorph"; 79 p. 24):
# a row with a g, gg or gd suffix or a G part, or a profile with a G, P or S
# horizon; a humous horizon of 10 % OM or more without such a sign is not
# anmoor (a field observation not recorded is absent).
.oebs_anmoor_rows <- function(v) {
  fr <- v$frame
  lim <- .oebs_thr("anmoor_om_pct")
  a_rows <- .oebs_rows(v, .oc_A)
  hyd_row <- .oebs_rows(v, function(x, i) any(c("g", "gg", "gd") %in% .oc_sfx(x)) || grepl("[GP]", .oc_caps(x)))
  hyd_prof <- any(.oebs_rows(v, function(x, i) grepl("[GPS]", .oc_caps(x)))[.oebs_mineral_rows(v)] %in% TRUE)
  vapply(seq_len(nrow(fr)), function(i) {
    if (isTRUE(fr$buried[i])) return(FALSE)
    a <- a_rows[i]
    if (isFALSE(a)) return(FALSE)
    hyd <- if (hyd_prof || isTRUE(hyd_row[i])) TRUE else if (is.na(hyd_row[i])) NA else FALSE
    om <- fr$om[i]
    if (!is.na(om)) return(.kidpr_and(a, hyd, om >= lim[1L] && om < lim[2L]))
    # Ag (the KA5 Aa) by the letter, where the OM is not measured
    if (all(fr$codes[[i]] == "Ag")) return(TRUE)
    if (isFALSE(hyd)) FALSE else NA
  }, NA)
}
anmoor_horizon_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_anmoor_rows(v)
  th <- .oebs_th(v, m, from = 0)
  ok <- .oebs_gt(th, .oebs_thr("anmoor_min_cm"))
  .oebs_p(ok, layers = which(m %in% TRUE), missing = if (is.na(ok)) "oc_pct" else character(0))
}

# Couplet 2: the Moore and Anmoore (peat 30 cm or more, or an anmoor horizon
# over 30 cm).
moor_gate_oebs <- function(pedon, ...) {
  a <- peat_soil_oebs(pedon); b <- anmoor_horizon_oebs(pedon)
  .oebs_p(.kidpr_or(a$passed, b$passed), c(a$layers, b$layers), c(a$missing, b$missing))
}

# Couplet 56: Hochmoor (rain water only, Sphagnum peat) against Niedermoor.
# Read from the water supply or the kind of peat recorded (and the KA5
# prefixes h, n, u); a share of Sphagnum fibres only supports (item 15).
raised_bog_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  ws <- .oebs_site(pedon$site, "mire_water_supply")
  if (!is.na(ws)) return(.oebs_p(grepl("rain", ws)))
  pm <- stats::na.omit(vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "peat_moor_type"), ""))
  if (length(pm)) return(.oebs_p(any(grepl("high", pm)) && !any(grepl("low|trans", pm))))
  fl <- unlist(v$frame$flags)
  if (any(c("peat_h", "peat_n", "peat_u") %in% fl)) return(.oebs_p("peat_h" %in% fl && !any(c("peat_n", "peat_u") %in% fl)))
  sph <- stats::na.omit(vapply(seq_len(nrow(v$frame)), function(i) .oebs_num(v$h, i, "sphagnum_fibres_pct"), 0))
  .oebs_p(NA, missing = c("mire_water_supply", "peat_moor_type"),
          notes = c("the botany of the peat and the water supply are not recorded: Hochmoor and Niedermoor stay undecided (item 15)",
                    if (length(sph)) "the Sphagnum fibres recorded support a Hochmoor only, they do not decide it"))
}

# The Uebergangsmoor subtype of the Niedermoor (79 p. 88): a transitional
# peat recorded.
transitional_moor_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  pm <- stats::na.omit(vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "peat_moor_type"), ""))
  if (length(pm)) return(.oebs_p(any(grepl("trans", pm))))
  fl <- unlist(v$frame$flags)
  if (any(c("peat_h", "peat_n", "peat_u") %in% fl)) return(.oebs_p("peat_u" %in% fl))
  .oebs_p(NA, missing = "peat_moor_type")
}

# Couplet 58: Anmoor: the whole humous mineral horizon is anmoor (10 to
# under 35 % OM) and more than 30 cm thick.
anmoor_type_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  run <- .oebs_top_run(v, .oc_A)
  m <- .oebs_anmoor_rows(v)
  if (!length(run$rows)) return(.oebs_p(FALSE))
  all_an <- .kidpr_and(m[run$rows])
  thick <- .oebs_gt(list(min = run$min, max = run$max), .oebs_thr("anmoor_min_cm"))
  .oebs_p(.kidpr_and(all_an, thick), layers = run$rows,
          missing = if (anyNA(m[run$rows])) "oc_pct" else character(0))
}

# Couplet 59: Feuchtschwarzerde: the upper 25 cm of the humous mineral soil
# mull (OM 10 % or less, not hydromorphic), under it a humous horizon of
# anmoor character (an Ag, or OM 10 % or more; item 22, D34); the A 30 cm or
# more (79 p. 90).
feuchtschwarzerde_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  run <- .oebs_top_run(v, .oc_A)
  if (!length(run$rows)) return(.oebs_p(FALSE))
  upper <- .oebs_thr("fse_mull_cm")
  up <- run$rows[fr$top[run$rows] < upper]
  low <- run$rows[fr$bottom[run$rows] > upper]
  om_max <- .oebs_thr("fse_mull_om_max_pct")
  mull <- .kidpr_and(vapply(up, function(i) {
    if (any(grepl("g", .oc_sfx(fr$codes[[i]][1L])))) return(FALSE)
    if (is.na(fr$om[i])) NA else fr$om[i] <= om_max
  }, NA))
  anm <- .kidpr_or(vapply(low, function(i) {
    if (all(fr$codes[[i]] %in% c("Ag", "AG", "AGo", "AGr"))) return(TRUE)
    if (is.na(fr$om[i])) NA else fr$om[i] >= .oebs_thr("anmoor_om_pct")[1L]
  }, NA))
  if (!length(low)) anm <- FALSE
  thick <- .oebs_ge(list(min = run$min, max = run$max), .oebs_thr("a_deep_cm"))
  .oebs_p(.kidpr_and(mull, anm, thick), layers = run$rows,
          missing = if (anyNA(fr$om[run$rows])) "oc_pct" else character(0))
}

# Couplet 27*: the humus shows anmoor character at least in its lower part (an
# Ag, or OM 10 % or more under the upper 25 cm).
anmoor_lower_a_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  run <- .oebs_top_run(v, .oc_A)
  low <- run$rows[fr$bottom[run$rows] > .oebs_thr("fse_mull_cm")]
  if (!length(low)) return(.oebs_p(FALSE))
  r <- vapply(low, function(i) {
    if (any(vapply(fr$codes[[i]], function(x) "g" %in% .oc_sfx(x) || .oc_caps(x) %in% c("AG"), NA))) return(TRUE)
    if (is.na(fr$om[i])) NA else fr$om[i] >= .oebs_thr("anmoor_om_pct")[1L]
  }, NA)
  .oebs_p(.kidpr_or(r), layers = low, missing = if (anyNA(r)) "oc_pct" else character(0))
}

# Salt (couplets 42, 53-54, 57; 79 pp. 84-86). Saline: soluble salts over
# 0.3 % or an EC of the saturation extract over 4 dS/m (4000 uS/cm). Only
# the saturation extract counts (ec_dS_m); a 1:5 or 1:1 extract leaves it
# undecided (item 23).
saline_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  h <- v$h
  rows <- .oebs_mineral_rows(v)
  # v0.9.512 (Hugo, 2026-12-11, item 16): the salt content and the EC of the
  # saturation extract measure the same property: one of them measured at
  # or under its limit, with the other not measured, decides that the layer
  # is not saline (79 pp. 84-86); the result notes it
  one_sided <- logical(length(rows))
  r <- vapply(seq_along(rows), function(k) {
    i <- rows[k]
    s <- .oebs_num(h, i, "soluble_salts_pct"); e <- .oebs_num(h, i, "ec_dS_m")
    a <- if (is.na(s)) NA else s > .oebs_thr("salt_min_pct")
    b <- if (is.na(e)) NA else e > .oebs_thr("ec_sat_min_dS_m")
    if (isTRUE(a) || isTRUE(b)) return(TRUE)
    if (is.na(a) && is.na(b)) return(NA)
    if (is.na(a) || is.na(b)) one_sided[k] <<- TRUE
    FALSE
  }, NA)
  other <- any(vapply(rows, function(i) !is.na(.oebs_num(h, i, "ec_1to5_dS_m")) || !is.na(.oebs_num(h, i, "ec_1to1_dS_m")), NA))
  ok <- if (length(r)) .kidpr_or(r) else NA
  .oebs_p(ok, layers = rows[r %in% TRUE],
          missing = if (!any(r %in% TRUE) && anyNA(r)) c("soluble_salts_pct", "ec_dS_m") else character(0),
          assumed = isFALSE(ok) && any(one_sided),
          notes = c(if (other && !any(r %in% TRUE)) "an EC of a 1:5 or 1:1 extract does not stand for the saturation extract (item 23)",
                    if (isFALSE(ok) && any(one_sided))
                      "not saline: the salt content or the EC of the saturation extract measured under its limit, the other not measured (item 16)"))
}

# Sodic: Na saturation over 15 % or Mg saturation over 30 %, with a pH over
# 8.5.
sodic_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  h <- v$h
  rows <- .oebs_mineral_rows(v)
  r <- vapply(rows, function(i) {
    cec <- .oebs_num(h, i, "cec_cmol")
    na <- .oebs_num(h, i, "esp_pct")
    if (is.na(na) && !is.na(cec) && cec > 0) na <- 100 * .oebs_num(h, i, "na_cmol") / cec
    mg <- if (!is.na(cec) && cec > 0) 100 * .oebs_num(h, i, "mg_cmol") / cec else NA
    ph <- .oebs_num(h, i, "ph_h2o")
    sat <- .kidpr_or(if (is.na(na)) NA else na > .oebs_thr("na_sat_min_pct"),
                     if (is.na(mg)) NA else mg > .oebs_thr("mg_sat_min_pct"))
    .kidpr_and(sat, if (is.na(ph)) NA else ph > .oebs_thr("sodic_ph_min"))
  }, NA)
  .oebs_p(if (length(r)) .kidpr_or(r) else NA, layers = rows[r %in% TRUE],
          missing = if (!any(r %in% TRUE) && anyNA(r)) c("esp_pct", "ph_h2o") else character(0))
}

# Couplet 54: the Solonetz has a B with columnar structure.
columnar_b_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  mb <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)))
  rows <- which(!(mb %in% FALSE))
  if (!length(rows)) return(.oebs_p(FALSE))
  r <- vapply(rows, function(i) {
    s <- .oebs_chr(v$h, i, "structure_type")
    .kidpr_and(mb[i], if (is.na(s)) NA else grepl("column|saeul", s))
  }, NA)
  .oebs_p(.kidpr_or(r), layers = rows[r %in% TRUE],
          missing = if (anyNA(r)) "structure_type" else character(0))
}

# Couplet 3: Deponieboden: a layer of technogenic material 20 cm or more
# thick within the upper 70 cm (79 p. 67; D33). Technogenic: a tec suffix
# (or the KA5 prefix y), an anthropic material recorded as technological, or
# artefacts 50 % or more of the volume (between 0 and 50 % undecided).
# v0.9.503 (Hugo, 2026-12-09, at_oebs follow-up 1): artefacts of 50 % or more
# make a layer technogenic: soilKey's line, not the text's; a verdict that
# rests on it is provisional (grade C at most). Returns TRUE, FALSE or NA per
# row, with attr "by_artefacts" for the rows decided by that line.
.oebs_techno_rows <- function(v) {
  fr <- v$frame
  by_a <- logical(nrow(fr))
  out <- vapply(seq_len(nrow(fr)), function(i) {
    if ("technogenic" %in% fr$flags[[i]]) return(TRUE)
    am <- .oebs_chr(v$h, i, "anthropic_material")
    if (!is.na(am) && grepl("techno", am)) return(TRUE)
    a <- .oebs_num(v$h, i, "artefacts_pct")
    if (is.na(a) || a <= 0) return(FALSE)
    if (a >= .oebs_thr("technogenic_artefacts_pct")) { by_a[i] <<- TRUE; TRUE } else NA
  }, NA)
  attr(out, "by_artefacts") <- by_a
  out
}
deponie_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_techno_rows(v)
  by_a <- attr(m, "by_artefacts")
  th <- .oebs_th(v, m, from = 0, to = .oebs_thr("deponie_within_cm"))
  ok <- .oebs_ge(th, .oebs_thr("deponie_min_cm"))
  # did the verdict need the rows read by the 50 % line?
  m2 <- m; m2[by_a] <- FALSE
  ok2 <- .oebs_ge(.oebs_th(v, m2, from = 0, to = .oebs_thr("deponie_within_cm")), .oebs_thr("deponie_min_cm"))
  rests <- isTRUE(ok) && !isTRUE(ok2)
  .oebs_p(ok, layers = which(m %in% TRUE), missing = if (is.na(ok)) "artefacts_pct" else character(0),
          provisional = rests,
          notes = c(if (is.na(ok)) "artefacts under 50 % of the volume: a technogenic layer or not, undecided",
                    if (rests) "technogenic layer read from artefacts of 50 % or more, soilKey's line, not the text's"))
}

# Frostmusterboden (79 p. 61; item 7): a frost pattern of the surface
# recorded (site patterned_ground). Not recorded: none.
frost_pattern_oebs <- function(pedon, ...) {
  pg <- .oebs_site(pedon$site, "patterned_ground")
  .oebs_p(!is.na(pg) && !grepl("^(none|no|absent|nein|keine?)$", pg))
}
# Its five subtypes, by the form of the pattern; a form not written leaves
# the subtype undecided.
frost_form_oebs <- function(pedon, form, ...) {
  pg <- .oebs_site(pedon$site, "patterned_ground")
  pats <- c(ring = "ring|circle|kreis", polygon = "polygon", net = "net",
            garland = "garland|girland|lobe", stripe = "stripe|streif")
  hit <- vapply(pats, function(p) !is.na(pg) && grepl(p, pg), NA)
  if (!any(hit)) return(.oebs_p(NA, missing = "patterned_ground"))
  # a net of polygons and rings is the Steinnetzboden
  if (hit[["net"]]) hit[c("ring", "polygon")] <- FALSE
  .oebs_p(isTRUE(hit[[form]]))
}

# Couplet 4: the profile is limited to an initial A (Ai): no developed A, no
# B, E, G, P or S, and the forest floor (F and H) 2 cm or less (67 p. 24;
# 79 p. 17).
ai_only_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  # v0.9.512 (Hugo, 2026-12-11, item 1): the E, G, P and S as in the other
  # terrestrial tests: a deep P or S, or a G without the groundwater gate,
  # does not make a developed profile (D12-D14)
  dev <- .oebs_terrestrial_other(pedon, v, also = function(x) (.oc_A(x) && .oc_caps(x) == "A" && !"i" %in% .oc_sfx(x)) ||
                                   .oc_caps(x) != "A" && grepl("[AB]", .oc_caps(x)))
  ffh <- .oebs_rows(v, function(x, i) .oc_caps(x) %in% c("F", "H", "M", "T"))
  th <- .oebs_th(v, ffh)
  floor_ok <- if (th$min > .oebs_thr("ai_floor_max_cm")) FALSE else if (th$max <= .oebs_thr("ai_floor_max_cm")) TRUE else NA
  rows <- .oebs_mineral_rows(v)
  none_dev <- if (any(dev[rows] %in% TRUE)) FALSE else if (any(is.na(dev[rows]))) NA else TRUE
  .oebs_p(.kidpr_and(none_dev, floor_ok), missing = if (anyNA(dev[rows])) "oc_pct" else character(0))
}

# Couplet 48: the humus is no more than an Ai.
ai_humus_only_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_rows(v, function(x, i) .oc_caps(x) == "A" && !"i" %in% .oc_sfx(x))
  rows <- .oebs_mineral_rows(v)
  .oebs_p(if (any(m[rows] %in% TRUE)) FALSE else if (anyNA(m[rows])) NA else TRUE)
}

# Couplets 5 and 11 (79 p. 59): Substratboeden, by the substrate recorded
# (item 12: only from the notation or the lithology). Colour: Werfen beds,
# Groeden sandstone, red, violet or green shales, graphite phyllite, dark
# marl. Texture: lake clay, till loam, clay sediments, tegel.
.oebs_lithology <- function(pedon) {
  v <- .oebs_view(pedon)
  txt <- c(.oebs_site(pedon$site, "parent_material"),
           vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "parent_rock_ka5"), ""))
  paste(stats::na.omit(as.character(txt)), collapse = " ")
}
substrate_oebs <- function(pedon, kind, ...) {
  txt <- .oebs_lithology(pedon)
  pats <- c(colour = "werfen|groedener|grodener|graphit|rote[rn]? (ton)?schiefer|violett|red shale|purple shale|green shale|dunkle[rn]? mergel",
            texture = "seeton|lake clay|geschiebelehm|till loam|boulder clay|tonsediment|tegel")
  .oebs_p(nzchar(txt) && grepl(pats[[kind]], txt))
}

# Couplets 6 and 38: Schuettungsboden: artificially placed natural material
# 40 cm or more within the upper 70 cm (79 p. 66; D33).
.oebs_placed_rows <- function(v) {
  fr <- v$frame
  vapply(seq_len(nrow(fr)), function(i) {
    if ("placed" %in% fr$flags[[i]] && !"technogenic" %in% fr$flags[[i]]) return(TRUE)
    lo <- .oebs_chr(v$h, i, "layer_origin")
    am <- .oebs_chr(v$h, i, "anthropic_material")
    (!is.na(lo) && grepl("fill|dump|placed|schuett|aufgeb|spoil|halde", lo)) ||
      (!is.na(am) && grepl("earthy|transported", am))
  }, NA)
}
placed_natural_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_placed_rows(v)
  th <- .oebs_th(v, m, from = 0, to = .oebs_thr("deponie_within_cm"))
  .oebs_p(.oebs_ge(th, .oebs_thr("placed_min_cm")), layers = which(m %in% TRUE))
}
# Planieboden (near-surface material) or Haldenboden (material from depth).
fill_origin_oebs <- function(pedon, origin, ...) {
  v <- .oebs_view(pedon)
  txt <- paste(stats::na.omit(vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "layer_origin"), "")), collapse = " ")
  hal <- grepl("halde|spoil|mining|bergbau", txt); pla <- grepl("planie|level|graded", txt)
  if (!hal && !pla) return(.oebs_p(NA, missing = "layer_origin"))
  .oebs_p(if (origin == "halde") hal else pla && !hal)
}

# Couplets 9, 39: Gartenboden: long garden use with strong humus enrichment
# (79 p. 64). The enrichment has no number: the garden land use recorded (or
# the KA5 Ex) is read, and the verdict is provisional.
garden_soil_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  lu <- .oebs_site(pedon$site, "land_use")
  ex <- any(vapply(v$frame$flags, function(f) "garden" %in% f, NA))
  ok <- ex || (!is.na(lu) && grepl("garden|garten|hortic", lu))
  .oebs_p(ok, provisional = ok,
          notes = if (ok) "Gartenboden: the humus enrichment has no number in the text (79 p. 64); the garden use recorded is read")
}

# Couplet 39*: Rigolboden: trenching deeper than 40 cm (an Arig, the KA5 R,
# or a trenched layer recorded; 79 p. 65).
trenched_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  m <- vapply(seq_len(nrow(fr)), function(i) {
    lo <- .oebs_chr(v$h, i, "layer_origin")
    "trenched" %in% fr$flags[[i]] || any(vapply(fr$codes[[i]], function(x) "rig" %in% .oc_sfx(x), NA)) ||
      (!is.na(lo) && grepl("rigol|trench", lo))
  }, NA)
  if (!any(m)) return(.oebs_p(FALSE))
  deep <- max(fr$bottom[m], na.rm = TRUE)
  .oebs_p(deep > .oebs_thr("trenched_min_cm"), layers = which(m))
}

# Couplet 13: Kolluvisol: colluvial material 40 cm or more (79 p. 62: a
# cover under 40 cm keeps the soil type). Colluvial: the KA5 M, or a layer
# origin recorded as colluvial.
colluvial_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  m <- vapply(seq_len(nrow(fr)), function(i) {
    lo <- .oebs_chr(v$h, i, "layer_origin")
    "colluvial" %in% fr$flags[[i]] || (!is.na(lo) && grepl("colluv|kolluv", lo))
  }, NA)
  th <- .oebs_th(v, m, from = 0)
  .oebs_p(th$min >= .oebs_thr("colluvial_min_cm"), layers = which(m))
}

# Couplets 7, 14, 31, 40: the influence of a river: flooded at least
# episodically (a flooding frequency or days recorded, a floodplain
# landform, the KA5 prefix a). A landform recorded as something else: no; a
# fluvial layer origin with no landform recorded: undecided (a terrace?).
fluvial_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  s <- pedon$site
  ff <- .oebs_site(s, "flood_frequency"); fd <- suppressWarnings(as.numeric(.oebs_site(s, "flooding_days_growing_period")))
  lf <- .oebs_site(s, "landform")
  if (!is.na(ff) && ff != "none") return(.oebs_p(TRUE))
  if (!is.na(fd) && fd > 0) return(.oebs_p(TRUE))
  if (any(vapply(v$frame$flags, function(f) "floodplain" %in% f, NA))) return(.oebs_p(TRUE))
  if (!is.na(lf)) return(.oebs_p(grepl("floodplain|flood plain|\\bau\\b|aue|levee|alluvial plain|riverbank", lf)))
  lo <- vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "layer_origin"), "")
  if (any(grepl("fluv|alluv", lo))) return(.oebs_p(NA, missing = c("landform", "flood_frequency"),
    notes = "fluvial layers but no landform or flooding recorded: under a river's influence or not, undecided"))
  .oebs_p(FALSE)
}

# Couplet 47: Schwemmboden: poorly sorted, poorly rounded material (79
# p. 77). Read from the shape of the coarse fragments (angular: poorly
# rounded); not recorded: undecided (item 15).
poorly_sorted_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  sh <- stats::na.omit(vapply(seq_len(nrow(v$frame)), function(i) .oebs_chr(v$h, i, "coarse_fragments_shape"), ""))
  if (!length(sh)) return(.oebs_p(NA, missing = "coarse_fragments_shape",
    notes = "sorting and rounding are not recorded: Schwemmboden against Auboden or Rohauboden, undecided (item 15)"))
  .oebs_p(any(grepl("angular", sh) & !grepl("subround|round", sh)), provisional = TRUE)
}

# Couplet 49* (79 pp. 76-77; D19): Augley: a G within 100 cm (the depth is
# read from 67; flagged).
g_within_100_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  w <- .oebs_within(v, function(x, i) .oc_has_master(x, "G"), max_cm = .oebs_thr("augley_g_within_cm"))
  .oebs_p(w$passed, w$rows, notes = if (isTRUE(w$passed)) "the G of the Augley within 100 cm is read from 67 (D19)")
}

# Couplet 10: an A-C profile: only humous horizons over the C; a brown zone
# (B, AB, BC) under 10 cm and under 15 % of the solum (67 p. 26; 79 p. 49).
ac_profile_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  # v0.9.512 (Hugo, 2026-12-11, item 1): a deep P or S, or a G without the
  # groundwater gate, does not refuse the A-C profile (D12-D14)
  other <- .oebs_terrestrial_other(pedon, v)
  rows <- .oebs_mineral_rows(v)
  oth <- if (any(other[rows] %in% TRUE)) FALSE else if (anyNA(other[rows])) NA else TRUE
  b <- .oebs_rows(v, .oc_B_brown)
  th <- .oebs_th(v, b, from = 0)
  sol <- .oebs_solum(v)
  lim <- .oebs_thr("b_min_cm"); sh <- .oebs_thr("b_min_solum_share") / 100
  thin_lo <- th$min < lim && th$min < sh * sol
  thin_hi <- th$max < lim && th$max < sh * sol
  thin <- if (thin_hi) TRUE else if (!thin_lo) FALSE else NA
  ok <- .kidpr_and(oth, thin)
  .oebs_p(ok, layers = which(b %in% TRUE),
          missing = if (anyNA(b[rows]) || anyNA(other[rows])) c("designation", "munsell_hue_moist") else character(0),
          notes = if (!isFALSE(ok)) attr(other, "notes"))
}

# Couplet 12: Kultur-Rohboden: a humus horizon of 30 cm or less, ploughed (Ap)
# or eroded, OM over 0.6 (1.2) % and under 1.5 % (1.7 % in heavy material),
# on fine material (79 p. 63; D32). Between the limits the Schwereklasse
# decides and is not printed: undecided (item 11).
kultur_rohboden_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  run <- .oebs_top_run(v, .oc_A)
  if (!length(run$rows)) return(.oebs_p(FALSE))
  thin <- if (run$max <= .oebs_thr("a_deep_cm")) TRUE else if (run$min > .oebs_thr("a_deep_cm")) FALSE else NA
  om <- fr$om[run$rows]
  lim <- .oebs_thr("kultur_om_max_pct")
  low <- if (anyNA(om)) NA else if (all(om < lim[1L])) TRUE else if (any(om >= lim[2L])) FALSE else NA
  signs <- rumpf_signs_oebs(pedon)$passed
  fine <- fine_material_oebs(pedon)$passed
  .oebs_p(.kidpr_and(thin, low, signs, fine), layers = run$rows,
          missing = if (anyNA(om)) "oc_pct" else character(0),
          notes = if (is.na(low) && !anyNA(om)) "OM between 1.5 and 1.7 %: the Schwereklasse decides and is not printed (item 11)")
}

# Couplet 21 (79 pp. 12, 36; D30, item 10): the rock is pure carbonate rock:
# over 75 % carbonate plus sulphate. Measured on the rock or the C (the whole
# material, else the CaCO3 plus CaSO4 of a Cn); a KA5 prefix c written; the
# lithology only at the extremes (dolomite or gypsum rock: pure; granite or
# gneiss: no), provisional. Limestone and marl stay undecided.
.oebs_c_rows <- function(v) {
  m <- .oebs_rows(v, .oc_C)
  which(m %in% TRUE)
}
# v0.9.503 (Hugo, 2026-12-09, at_oebs follow-up 2 b): gypsum is read as a
# field observation. A sign of gypsum anywhere in the profile: visible
# gypsum or synthetic gypsum recorded, gypsum measured above zero, a gypsum
# suffix written (cs in the declared OeBS notation, 79 Tab. 2 pp. 18-19; y
# after a master in a row not written in it; the KA5 field code Sgb), or an
# evaporite named in the lithology (gypsum, anhydrite, Haselgebirge). Returns
# TRUE or FALSE, with the signs found.
.oebs_gypsum_signs <- function(pedon) {
  v <- .oebs_view(pedon)
  h <- v$h; fr <- v$frame
  found <- character(0)
  for (i in seq_len(nrow(fr))) {
    for (col in c("gypsum_visible_pct", "artefacts_synthetic_gypsum_pct", "gypsum_lt20mm_pct", "caso4_pct")) {
      x <- .oebs_num(h, i, col)
      if (!is.na(x) && x > 0) found <- c(found, sprintf("%s in layer %d", col, i))
    }
    d <- fr$designation[i]
    if (fr$route[i] == "oebs") {
      if (any(vapply(fr$codes[[i]], function(x) "cs" %in% .oc_sfx(x), NA))) found <- c(found, sprintf("suffix cs in %s", d))
    } else if (!is.na(d) && (grepl("^(I{1,3}|IV|VI{0,3}|V|[0-9]+)?[A-Z]{1,2}[a-z]*y[a-z]*[0-9]*$", d) || grepl("Sgb", d, fixed = TRUE))) {
      found <- c(found, sprintf("a gypsum mark in %s", d))
    }
  }
  lith <- .oebs_lithology(pedon)
  if (grepl("gyps|anhydrit|evaporit|haselgebirge", lith)) found <- c(found, "an evaporite named in the lithology")
  list(any = length(found) > 0L, signs = unique(found))
}

# The carbonate (and sulphate) of the rock or the substrate: measured on a C,
# solid (the rock) or loose (the substrate of 79 p. 12; follow-up 3):
# carbonate_whole_soil_pct, else caco3_pct; plus CaSO4 (caso4_pct, else
# gypsum_lt20mm_pct). CaSO4 not measured: absent when no sign of gypsum is
# recorded (noted), undecided otherwise (follow-up 2 b).
.oebs_rock_carbonate <- function(pedon) {
  v <- .oebs_view(pedon)
  h <- v$h
  rows <- .oebs_c_rows(v)
  carb <- vapply(rows, function(i) {
    w <- .oebs_num(h, i, "carbonate_whole_soil_pct")
    if (!is.na(w)) w else .oebs_num(h, i, "caco3_pct")
  }, 0)
  so4 <- vapply(rows, function(i) {
    x <- .oebs_num(h, i, "caso4_pct")
    if (!is.na(x)) x else .oebs_num(h, i, "gypsum_lt20mm_pct")
  }, 0)
  gy <- .oebs_gypsum_signs(pedon)
  so4_missing <- !is.na(carb) & is.na(so4)
  assumed <- any(so4_missing) && !gy$any
  so4_use <- ifelse(is.na(so4), if (gy$any) NA_real_ else 0, so4)
  tot <- carb + so4_use
  fl <- unlist(v$frame$flags[rows])
  list(carbonate = if (any(!is.na(carb))) max(carb, na.rm = TRUE) else NA_real_,
       value = if (any(!is.na(tot))) max(tot, na.rm = TRUE) else NA_real_,
       undecided_so4 = any(so4_missing) && gy$any, assumed = assumed, gypsum = gy,
       ka5 = intersect(c("rock_c", "rock_e", "rock_i"), fl), lith = .oebs_lithology(pedon), rows = rows)
}
rock_pure_carbonate_oebs <- function(pedon, ...) {
  rc <- .oebs_rock_carbonate(pedon)
  lim <- .oebs_thr("pure_carbonate_rock_min_pct")
  if (!is.na(rc$value) && rc$value > lim) return(.oebs_p(TRUE, layers = rc$rows))
  if (grepl("dolomit|gyps", rc$lith)) return(.oebs_p(TRUE, provisional = TRUE,
    notes = "pure carbonate rock read from the lithology (dolomite or gypsum rock; item 10)"))
  if (!is.na(rc$value) && !rc$undecided_so4) {
    return(.oebs_p(FALSE, layers = rc$rows, assumed = rc$assumed,
      notes = if (rc$assumed) "CaSO4 not measured and no gypsum recorded (no visible gypsum, gypsum suffix or evaporite): read as absent; not pure carbonate rock (item 10)"))
  }
  if (length(rc$ka5)) return(.oebs_p("rock_c" %in% rc$ka5 && !any(c("rock_e", "rock_i") %in% rc$ka5), provisional = TRUE,
    notes = "the purity of the rock is read from the KA5 prefix written (c: 75 % carbonate or more)"))
  if (grepl("granit|gneis", rc$lith)) return(.oebs_p(FALSE, provisional = TRUE,
    notes = "not pure carbonate rock: read from the lithology (granite or gneiss; item 10)"))
  if (rc$undecided_so4) return(.oebs_p(NA, layers = rc$rows, missing = "caso4_pct",
    notes = sprintf("gypsum recorded (%s) but CaSO4 not measured: pure carbonate (or sulphate) rock or not, undecided (item 10)",
                    paste(rc$gypsum$signs, collapse = "; "))))
  .oebs_p(NA, missing = "carbonate_whole_soil_pct",
          notes = "the carbonate of the rock is not measured: over 75 % or not, undecided (item 10)")
}

# Couplet 26 (79 pp. 12, 43): the rock (or the substrate) is free of
# carbonate: under 0.5 %, or no reaction with HCl in the C. The lithology
# only at the extremes (granite or gneiss: free), provisional.
rock_carbonate_free_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  rc <- .oebs_rock_carbonate(pedon)
  lim <- .oebs_thr("carbonate_free_max_pct")
  if (!is.na(rc$carbonate)) return(.oebs_p(rc$carbonate < lim, layers = rc$rows))
  cr <- vapply(rc$rows, function(i) .oebs_carbonate_row(v, i), NA)
  if (any(cr %in% TRUE)) return(.oebs_p(FALSE, layers = rc$rows))
  if (length(cr) && all(cr %in% FALSE)) return(.oebs_p(TRUE, layers = rc$rows))
  if (any(c("rock_c", "rock_e") %in% rc$ka5)) return(.oebs_p(FALSE, provisional = TRUE))
  if (grepl("granit|gneis", rc$lith)) return(.oebs_p(TRUE, provisional = TRUE,
    notes = "carbonate-free rock read from the lithology (granite or gneiss; item 10)"))
  if (grepl("dolomit|gyps|kalk|limestone|marl|mergel", rc$lith)) return(.oebs_p(FALSE, provisional = TRUE))
  .oebs_p(NA, missing = c("caco3_pct", "effervescence_class"))
}

# Couplet 22*: Kalklehm-Rendzina: under the dark A a non-humous B (Bv,rel,
# the KA5 Terra) or a brown transitional horizon (AB) over 10 cm or over 15 %
# of the soil; a browner but humous lower fringe within those limits is a
# Rendzina (67 p. 30; 79 p. 40).
kalklehm_b_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  b <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)) && .oc_caps(x) != "AB")
  ab <- .oebs_rows(v, function(x, i) .oc_caps(x) == "AB")
  rows <- .oebs_mineral_rows(v)
  hasb <- if (any(b[rows] %in% TRUE)) TRUE else if (anyNA(b[rows])) NA else FALSE
  th <- .oebs_th(v, ab, from = 0); sol <- .oebs_solum(v)
  lim <- .oebs_thr("b_min_cm"); sh <- .oebs_thr("b_min_solum_share") / 100
  abk <- if (th$min > lim || th$min > sh * sol) TRUE else if (th$max <= lim && th$max <= sh * sol) FALSE else NA
  .oebs_p(.kidpr_or(hasb, abk), layers = which(b %in% TRUE | ab %in% TRUE))
}

# Couplet 32 (67 p. 32): the B of the Kalklehme is 10 cm or more; a thinner
# one over pure carbonate rock is a Kalklehm-Rendzina.
b_ge10_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  b <- .oebs_rows(v, .oc_B_brown)
  .oebs_p(.oebs_ge(.oebs_th(v, b, from = 0), .oebs_thr("b_min_cm")), layers = which(b %in% TRUE))
}

# Couplet 23: the substrate (or a cover over 30 cm) is fine loose material,
# with 40 % coarse material or less (67 p. 30; 79 p. 33).
fine_material_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame; h <- v$h
  rows <- .oebs_mineral_rows(v)
  if (!length(rows)) return(.oebs_p(NA))
  lim <- .oebs_thr("coarse_min_pct")
  cf <- vapply(rows, function(i) {
    x <- .oebs_num(h, i, "coarse_fragments_pct")
    if (!is.na(x)) return(x <= lim)
    if (any(c("rock_m", "rock_x") %in% fr$flags[[i]])) return(FALSE)
    NA
  }, NA)
  # a fine cover from the mineral top over 30 cm decides; else the lowest
  # layer described
  cover <- 0; und <- FALSE
  for (k in seq_along(rows)) {
    if (isFALSE(cf[k])) break
    if (is.na(cf[k])) { und <- TRUE; break }
    cover <- cover + max(0, fr$bottom[rows[k]] - max(0, fr$top[rows[k]]), na.rm = TRUE)
  }
  if (cover > .oebs_thr("fine_cover_cm")) return(.oebs_p(TRUE, layers = rows))
  last <- cf[length(cf)]
  ok <- if (und && !isFALSE(last)) NA else last
  .oebs_p(ok, layers = rows, missing = if (is.na(ok)) "coarse_fragments_pct" else character(0))
}

# The thickness of the humous horizon (A, with AC and other transitions)
# from the mineral top: more than 30 cm (couplets 24/24*; item 8).
a_deep_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  run <- .oebs_top_run(v, .oc_A)
  .oebs_p(.oebs_gt(list(min = run$min, max = run$max), .oebs_thr("a_deep_cm")), layers = run$rows,
          missing = if (run$max > run$min) "designation" else character(0))
}

# Couplet 25 (item 6): ploughed (Ap) or eroded (erosion recorded). Not
# recorded: absent.
rumpf_signs_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  ap <- .oebs_rows(v, function(x, i) .oc_caps(x) %in% c("A", "AC") && "p" %in% .oc_sfx(x))
  er <- .oebs_site(pedon$site, "erosion_degree")
  eroded <- !is.na(er) && !er %in% c("eg0", "none", "0", "no", "false")
  .oebs_p(.kidpr_or(any(ap %in% TRUE) || eroded, if (anyNA(ap)) NA else FALSE), layers = which(ap %in% TRUE))
}

# The Rumpf-Tschernosem (79 pp. 46-47; item 6): a humous horizon of 30 cm
# or less, ploughed or eroded. Its association with Tschernosem is not
# tested and is noted.
rumpf_tschernosem_oebs <- function(pedon, ...) {
  a <- a_deep_oebs(pedon); s <- rumpf_signs_oebs(pedon)
  ok <- .kidpr_and(.kidpr_not(a$passed), s$passed)
  .oebs_p(ok, notes = if (isTRUE(ok)) "Rumpf-Tschernosem: its association with Tschernosem is not verified (item 6)")
}

# Couplet 30: between the humus and the C only a brown B of weathering (Bv,
# AB, BC; no Bt, Bs, Bh, E, Ae, Ahe, Al, P, S, G); an Ahi is allowed (D22).
bv_only_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  # v0.9.512 (Hugo, 2026-12-11, item 1): a deep P or S, or a G without the
  # groundwater gate, does not refuse the Braunerde path (D12-D14)
  other <- .oebs_terrestrial_other(pedon, v)
  b <- .oebs_rows(v, .oc_B_brown)
  rows <- .oebs_mineral_rows(v)
  oth <- if (any(other[rows] %in% TRUE)) FALSE else if (anyNA(other[rows])) NA else TRUE
  hasb <- if (any(b[rows] %in% TRUE)) TRUE else if (anyNA(b[rows])) NA else FALSE
  ok <- .kidpr_and(oth, hasb)
  .oebs_p(ok, layers = which(b %in% TRUE), notes = if (!isFALSE(ok)) attr(other, "notes"))
}

# Munsell hue as a number (R 0-10, YR 10-20, Y 20-30): smaller is redder.
.oebs_hue_num <- function(x) {
  if (is.na(x)) return(NA_real_)
  m <- regmatches(toupper(x), regexec("^([0-9.]+)\\s*(RP|YR|R|Y|GY)$", toupper(gsub(" ", "", x))))[[1L]]
  if (length(m) != 3L) return(NA_real_)
  base <- c(RP = -10, R = 0, YR = 10, Y = 20, GY = 30)[[m[3L]]]
  base + as.numeric(m[2L])
}
# The hue of the B rows against a limit: `redder_than` (strictly redder) or
# `at_least` (as red or redder).
b_hue_oebs <- function(pedon, hue = "7.5YR", strict = TRUE, ...) {
  v <- .oebs_view(pedon)
  b <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)) && .oc_caps(x) != "AB")
  rows <- which(!(b %in% FALSE))
  if (!length(rows)) return(.oebs_p(FALSE))
  lim <- .oebs_hue_num(hue)
  r <- vapply(rows, function(i) {
    hn <- .oebs_hue_num(.oebs_chr(v$h, i, "munsell_hue_moist"))
    .kidpr_and(b[i], if (is.na(hn)) NA else if (isTRUE(strict)) hn < lim else hn <= lim)
  }, NA)
  .oebs_p(.kidpr_or(r), layers = rows[r %in% TRUE],
          missing = if (anyNA(r)) "munsell_hue_moist" else character(0))
}

# Couplet 33 (79 p. 51; D21): Parabraunerde: a Bt with over 25 % clay and
# 15 % (relative) more clay than the topsoil, and no podzolisation (Bs, Bh).
# Measured clays decide; a Bt written with the clays not measured stands
# (provisional); clays alone, without a Bt or clay films, are undecided
# (a sediment layer, 67 p. 33).
parabraunerde_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame; h <- v$h
  spod <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)) && any(c("s", "h") %in% .oc_sfx(x)))
  if (any(spod %in% TRUE)) return(.oebs_p(FALSE))
  bt <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)) && "t" %in% .oc_sfx(x))
  rows <- .oebs_mineral_rows(v)
  top_clay <- .oebs_num(h, rows[1L], "clay_pct")
  cand <- rows[-1L]
  num <- vapply(cand, function(i) {
    cl <- .oebs_num(h, i, "clay_pct")
    if (is.na(cl) || is.na(top_clay)) return(NA)
    cl > .oebs_thr("bt_clay_min_pct") && cl >= top_clay * (1 + .oebs_thr("bt_clay_increase_pct") / 100)
  }, NA)
  films <- vapply(cand, function(i) { f <- .oebs_chr(h, i, "clay_films_amount"); !is.na(f) && !grepl("^(none|no|0)$", f) }, NA)
  btw <- bt[cand]
  if (any(!is.na(num))) {
    ok_rows <- num %in% TRUE & (btw %in% TRUE | films)
    if (any(ok_rows)) return(.oebs_p(TRUE, layers = cand[ok_rows]))
    if (any(num %in% TRUE)) return(.oebs_p(NA, layers = cand[num %in% TRUE],
      notes = "the clay increase of a Parabraunerde without a Bt or clay films written: a layered sediment or not, undecided (67 p. 33)"))
    if (all(!is.na(num))) return(.oebs_p(FALSE))
  }
  if (any(btw %in% TRUE)) return(.oebs_p(TRUE, layers = cand[btw %in% TRUE], provisional = TRUE,
    missing = "clay_pct", notes = "the Bt is read from the designation; the clays are not measured"))
  .oebs_p(if (anyNA(btw)) NA else FALSE, missing = "clay_pct")
}

# Couplets 33*-35 (79 pp. 53-54; D22, D23): the bleached horizon and the B
# of the Podsole.
spodic_b_oebs <- function(pedon, kind = "any", ...) {
  v <- .oebs_view(pedon)
  bs <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)) && "s" %in% .oc_sfx(x))
  bh <- .oebs_rows(v, function(x, i) grepl("B", .oc_caps(x)) && "h" %in% .oc_sfx(x))
  s <- .kidpr_or(bs); hh <- .kidpr_or(bh)
  if (!length(bs)) return(.oebs_p(FALSE))
  ok <- switch(kind, any = .kidpr_or(s, hh), bhs = .kidpr_and(s, hh),
               bs = .kidpr_and(s, .kidpr_not(hh)), bh = .kidpr_and(hh, .kidpr_not(s)))
  .oebs_p(ok, layers = which(bs %in% TRUE | bh %in% TRUE))
}
# Podsol: an E, or an Ae 3 cm or more; Semipodsol: an Ahe or an Ae under 3 cm
# without an E (D22).
podsol_bleach_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  e <- .oebs_rows(v, function(x, i) .oc_caps(x) == "E")
  ae <- .oebs_rows(v, function(x, i) .oc_caps(x) == "A" && any(c("e", "eg") %in% .oc_sfx(x)))
  th <- .oebs_th(v, ae)
  ok <- .kidpr_or(.kidpr_or(e), .oebs_ge(th, .oebs_thr("ae_podsol_min_cm")))
  .oebs_p(ok, layers = which(e %in% TRUE | ae %in% TRUE))
}
semipodsol_bleach_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  b <- .oebs_rows(v, .oc_bleached)
  .oebs_p(.kidpr_or(b), layers = which(b %in% TRUE))
}
# Staupodsol: an Aeg, Eg, Aegd or Egd (D23).
staupodsol_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_rows(v, function(x, i) .oc_bleached(x) && any(c("g", "gd", "eg") %in% .oc_sfx(x)))
  .oebs_p(.kidpr_or(m), layers = which(m %in% TRUE))
}

# Couplet 15 (79 pp. 69-70, 72, 80; D12-D14, items 4, 5): hydromorphic.
# Perched water: a P 10 cm or more, or a humous horizon with stagnic features
# plus P (Agd + P) 20 cm or more, the P beginning within the upper 50 cm of
# the mineral soil. Groundwater: a Gr or Go,r beginning within 80 cm.
.oc_P <- function(x, ...) grepl("P", .oc_caps(x))
.oc_Agd <- function(x, ...) .oc_caps(x) == "A" && "gd" %in% .oc_sfx(x)
stagnic_gate_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  p <- .oebs_rows(v, .oc_P)
  ap <- .oebs_rows(v, function(x, i) .oc_P(x) || .oc_Agd(x))
  start <- .oebs_within(v, .oc_P, max_cm = .oebs_thr("p_within_cm"))
  thp <- .oebs_ge(.oebs_th(v, p, from = 0), .oebs_thr("p_min_cm"))
  thap <- .oebs_ge(.oebs_th(v, ap, from = 0), .oebs_thr("agd_p_min_cm"))
  .oebs_p(.kidpr_and(start$passed, .kidpr_or(thp, thap)), layers = which(ap %in% TRUE))
}
.oc_Gred <- function(x, ...) .oc_caps(x) == "G" && "r" %in% .oc_sfx(x)
groundwater_g_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  w <- .oebs_within(v, .oc_Gred, max_cm = .oebs_thr("g_within_cm"))
  .oebs_p(w$passed, w$rows, missing = if (is.na(w$passed)) "redoximorphic_features_pct" else character(0))
}
hydromorphic_oebs <- function(pedon, ...) {
  a <- stagnic_gate_oebs(pedon); b <- groundwater_g_oebs(pedon)
  .oebs_p(.kidpr_or(a$passed, b$passed), c(a$layers, b$layers), c(a$missing, b$missing))
}

# Slope of 5 degrees or more: 8.75 % (79 pp. 71, 82; item 20).
.oebs_slope5 <- function(pedon) {
  s <- suppressWarnings(as.numeric(.oebs_site(pedon$site, "slope_pct")))
  if (is.na(s)) NA else s >= .oebs_thr("slope_min_pct")
}

# Couplet 51 (79 p. 82): Hanggley: the water-bearing horizon (G) not deeper
# than 40 cm, on a slope of 5 degrees or more.
hanggley_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  w <- .oebs_within(v, function(x, i) .oc_has_master(x, "G"), max_cm = .oebs_thr("slope_water_within_cm"))
  sl <- .oebs_slope5(pedon)
  .oebs_p(.kidpr_and(w$passed, sl), w$rows, missing = if (is.na(sl)) "slope_pct" else character(0))
}
# Couplet 52*: Nassgley: the mineral soil begins with an AG (or a G).
ag_at_top_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  rows <- .oebs_mineral_rows(v)
  if (!length(rows)) return(.oebs_p(NA))
  m <- .oebs_rows(v, function(x, i) .oc_has_master(x, "G"))
  .oebs_p(m[rows[1L]], layers = rows[1L])
}

# Couplets 43-46 (79 pp. 69-73).
s_horizon_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_rows(v, function(x, i) grepl("S", .oc_caps(x)))
  .oebs_p(.kidpr_or(m[.oebs_mineral_rows(v)]), layers = which(m %in% TRUE))
}
# Hangpseudogley: the S begins within 40 cm and the slope is 5 degrees or more.
hangpseudogley_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  w <- .oebs_within(v, function(x, i) grepl("S", .oc_caps(x)), max_cm = .oebs_thr("slope_water_within_cm"))
  sl <- .oebs_slope5(pedon)
  .oebs_p(.kidpr_and(w$passed, sl), w$rows, missing = if (is.na(sl)) "slope_pct" else character(0))
}
# Stagnogley: the stagnic features reach the mineral top (AP, Agd, P first).
stagnic_at_top_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  rows <- .oebs_mineral_rows(v)
  if (!length(rows)) return(.oebs_p(NA))
  m <- .oebs_rows(v, function(x, i) .oc_P(x) || .oc_Agd(x) || .oc_caps(x) == "A" && "g" %in% .oc_sfx(x))
  .oebs_p(m[rows[1L]], layers = rows[1L])
}
# Reliktpseudogley: the present water regime at most "maessig wechselfeucht"
# (79 p. 73), from the water regime of the OeBS scale recorded (site
# water_regime_oebs; item 18). Not recorded: undecided against the Typischer
# Pseudogley; large concretions only support (D15).
relict_regime_oebs <- function(pedon, ...) {
  w <- .oebs_site(pedon$site, "water_regime_oebs")
  if (is.na(w)) {
    v <- .oebs_view(pedon)
    big <- any(vapply(seq_len(nrow(v$frame)), function(i) isTRUE(.oebs_num(v$h, i, "nodule_size_max_cm") > 1), NA))
    return(.oebs_p(NA, missing = "water_regime_oebs",
      notes = c("the OeBS water regime is not recorded: Typischer Pseudogley or Reliktpseudogley, undecided (item 18)",
                if (big) "concretions over 1 cm support a Reliktpseudogley; they do not decide it (D15)")))
  }
  w <- gsub("[^a-z]", "", w)
  wet <- grepl(paste0("^(starkwechselfeucht|wechselfeucht|feucht|maessigfeucht|nass|sehrnass|",
                      "stronglyalternating|alternating|moist|moderatelymoist|wet|verywet)$"), w)
  dry <- grepl(paste0("^(maessigwechselfeucht|trocken|sehrtrocken|maessigtrocken|maessigfrisch|frisch|",
                      "sehrfrisch|gutversorgt|moderatelyalternating|dry|verydry|moderatelydry|wellsupplied)$"), w)
  if (!wet && !dry) return(.oebs_p(NA, missing = "water_regime_oebs",
                                   notes = sprintf("water regime '%s' is not a step of the OeBS scale soilKey reads", w)))
  .oebs_p(dry)
}
# Haftnaesse-Pseudogley: no S (couplet 43*; 79 p. 72).

# --- subtype predicates ---------------------------------------------------------------

# Carbonate-free in the upper 100 cm (under 0.5 % or no HCl reaction
# throughout; 79 p. 12; D20). FALSE: carbonate in some part of the upper
# 100 cm.
carbonate_free_100_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  rows <- .oebs_mineral_rows(v)
  rows <- rows[!is.na(fr$top[rows]) & fr$top[rows] < .oebs_thr("carbonate_depth_cm")]
  cr <- vapply(rows, function(i) .oebs_carbonate_row(v, i), NA)
  ok <- if (any(cr %in% TRUE)) FALSE else if (length(cr) && all(cr %in% FALSE)) TRUE else NA
  .oebs_p(ok, layers = rows[cr %in% TRUE], missing = if (is.na(ok)) c("caco3_pct", "effervescence_class") else character(0))
}
# Carbonate in the solum (the Carbonathaltige Braunerde; 79 p. 50).
carbonate_solum_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  rows <- .oebs_mineral_rows(v)
  rows <- rows[!is.na(fr$top[rows]) & fr$top[rows] < .oebs_solum(v)]
  cr <- vapply(rows, function(i) .oebs_carbonate_row(v, i), NA)
  .oebs_p(if (!length(cr)) NA else .kidpr_or(cr), layers = rows[cr %in% TRUE],
          missing = if (anyNA(cr)) "caco3_pct" else character(0))
}

# The forest floor of the Rendzina, Pararendzina and Ranker subtypes, from
# the thicknesses of the layers L, F and H (item 24): Moder L+F 2 to 15 cm,
# Tangel L+F over 15 cm, Pech H over L+F with no A; the Fels-Auflagehumus-
# boden L and F (L+F at least H) on the rock with no A (79 pp. 37-39, 44;
# item 9). Layers not described: absent.
# v0.9.512 (Hugo, 2026-12-11, item 3): each layer's thickness is known
# between a least (the rows read as that layer) and a most (with the rows
# whose reading leaves that layer open, such as an undeclared "T/F"); a row
# with no reading at all is not counted as a forest layer.
.oebs_floor <- function(v) {
  fr <- v$frame
  th <- function(cp) {
    m <- .oebs_rows(v, function(x, i) .oc_caps(x) == cp)
    open <- vapply(fr$codes, function(cc) any(.oc_caps(cc) == cp), NA)
    m[is.na(m) & !open] <- FALSE
    r <- .oebs_th(v, m)
    c(min = r$min, max = r$max)
  }
  a <- .oebs_rows(v, function(x, i) .oc_A(x) && !grepl("[BEGPS]", .oc_caps(x)))
  list(L = th("L"), F = th("F"), H = th("H"), A = .oebs_th(v, a, from = 0))
}
# v0.9.512 (Hugo, 2026-12-11, item 3): three-valued: a layer left undecided
# (an F read as "T/F") keeps the humus form undecided instead of counting as
# absent (79 pp. 22, 37-39, 44; item 24).
humus_layers_oebs <- function(pedon, form, ...) {
  v <- .oebs_view(pedon)
  f <- .oebs_floor(v)
  lf <- f$L + f$F
  hh <- f$H
  m <- .oebs_thr("moder_lf_cm")
  fl <- .oebs_thr("ai_floor_max_cm")
  no_a <- if (f$A$max < .oebs_thr("fah_a_max_cm")) TRUE else if (f$A$min >= .oebs_thr("fah_a_max_cm")) FALSE else NA
  gt <- function(lo, hi, thr) if (lo > thr) TRUE else if (hi <= thr) FALSE else NA
  # x >= y, x > y for two ranges
  ge2 <- function(x, y) if (x[["min"]] >= y[["max"]]) TRUE else if (x[["max"]] < y[["min"]]) FALSE else NA
  gt2 <- function(x, y) if (x[["min"]] > y[["max"]]) TRUE else if (x[["max"]] <= y[["min"]]) FALSE else NA
  moder <- if (lf[["min"]] >= m[1L] && lf[["max"]] <= m[2L]) TRUE
           else if (lf[["max"]] < m[1L] || lf[["min"]] > m[2L]) FALSE else NA
  ok <- switch(form,
    fels = .kidpr_and(no_a, gt(lf[["min"]], lf[["max"]], fl), ge2(lf, hh)),
    pech = .kidpr_and(no_a, gt2(hh, lf)),
    tangel = gt(lf[["min"]], lf[["max"]], m[2L]),
    moder = moder,
    NA)
  open <- lf[["max"]] > lf[["min"]] || hh[["max"]] > hh[["min"]]
  .oebs_p(ok, missing = if (is.na(ok) && open) "designation" else character(0),
          notes = if (is.na(ok) && open) "a forest-floor layer is read as undecided (L, F or H against another layer): the humus form stays undecided (item 3)")
}
# The Proto- subtypes: an A under 5 cm (79 p. 37).
proto_a_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  f <- .oebs_floor(v)
  lim <- .oebs_thr("proto_a_max_cm")
  .oebs_p(if (f$A$max < lim && f$A$max > 0) TRUE else if (f$A$min >= lim || f$A$max == 0) FALSE else NA)
}
# Mull and Mullartig, which the thicknesses do not tell (item 24): the humus
# form recorded.
humus_form_oebs <- function(pedon, form, ...) {
  hf <- .oebs_site(pedon$site, "humus_form")
  if (is.na(hf)) return(.oebs_p(NA, missing = "humus_form"))
  hf <- gsub("[^a-z]", "", hf)
  ok <- switch(form, mull = hf %in% c("mull", "kalkmull", "eumull", "mesomull", "oligomull", "feuchtmull", "hydromull"),
               mullartig = grepl("^mullartig", hf) || hf %in% c("mullmoder", "dysmull"), FALSE)
  .oebs_p(ok)
}

# The Brauner Tschernosem: the A browner than 10YR 3/3 (chroma over 3;
# D29, read in the A).
brown_a_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  run <- .oebs_top_run(v, .oc_A)
  if (!length(run$rows)) return(.oebs_p(NA))
  ch <- vapply(run$rows, function(i) .oebs_num(v$h, i, "munsell_chroma_moist"), 0)
  .oebs_p(if (all(is.na(ch))) NA else any(ch > .oebs_thr("brown_a_chroma_max"), na.rm = TRUE),
          missing = if (all(is.na(ch))) "munsell_chroma_moist" else character(0))
}
# The Podsolige Braunerde: an Ahi (79 p. 50).
podzolic_braunerde_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_rows(v, function(x, i) .oc_caps(x) == "A" && "hi" %in% .oc_sfx(x))
  .oebs_p(.kidpr_or(m), layers = which(m %in% TRUE))
}

# The Gley subtypes (79 p. 81; item 3): A + BG 40 cm or more (the top of the
# first G that is not a BG) is a Brauner Gley.
brown_gley_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  g <- .oebs_rows(v, function(x, i) .oc_caps(x) == "G")
  rows <- .oebs_mineral_rows(v)
  first <- rows[!(g[rows] %in% FALSE)][1L]
  if (is.na(first)) return(.oebs_p(NA))
  d <- fr$top[first]
  ok <- if (is.na(g[first])) NA else d >= .oebs_thr("brown_gley_min_cm")
  .oebs_p(ok, layers = first)
}
# The Torf- and Anmoorige subtypes of the Nassgley and Hanggley (79 pp. 82-83;
# D18, item 22): peat (T, or OM over 35 %) at the top, 30 cm or less; an AG or
# A with 10 to 35 % OM at the top, 30 cm or less (30 exactly is anmoorig).
peat_top_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  t <- .oebs_rows(v, function(x, i) .oc_caps(x) == "T" || (!is.na(fr$om[i]) && fr$om[i] > .oebs_thr("anmoor_om_pct")[2L]))
  th <- .oebs_th(v, t)
  .oebs_p(if (th$min > 0) TRUE else if (th$max == 0) FALSE else NA)
}
anmoor_top_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  m <- .oebs_anmoor_rows(v)
  rows <- .oebs_mineral_rows(v)
  .oebs_p(if (!length(rows)) NA else m[rows[1L]], layers = rows[1L],
          missing = if (length(rows) && is.na(m[rows[1L]])) "oc_pct" else character(0))
}
# The Anmooriger Stagnogley: an AgP (A with stagnic features) of 10 to 35 cm
# with 10 to 35 % OM (79 p. 71; D16: the 35 cm are the text's).
anmoor_agp_oebs <- function(pedon, ...) {
  v <- .oebs_view(pedon)
  fr <- v$frame
  m <- .oebs_rows(v, function(x, i) (.oc_A(x) && (.oc_P(x) || any(c("g", "gd") %in% .oc_sfx(x)))))
  rows <- .oebs_mineral_rows(v)
  sel <- rows[!(m[rows] %in% FALSE)]
  if (!length(sel)) return(.oebs_p(FALSE))
  om <- fr$om[sel]
  lim <- .oebs_thr("anmoor_om_pct")
  hum <- if (anyNA(om)) NA else all(om >= lim[1L] & om < lim[2L])
  th <- .oebs_th(v, m, from = 0)
  tl <- .oebs_thr("anmoor_agp_cm")
  thick <- if (th$min >= tl[1L] && th$max <= tl[2L]) TRUE else if (th$max < tl[1L] || th$min > tl[2L]) FALSE else NA
  .oebs_p(.kidpr_and(hum, thick), layers = sel, missing = if (anyNA(om)) "oc_pct" else character(0))
}
