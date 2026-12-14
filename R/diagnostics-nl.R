# =============================================================================
# v0.9.504 (Hugo, 2026-12-09, nl_bodem) -- the differentiating criteria of the
# Dutch soil classification (De Bakker and Schelling 1989, 2nd ed., chapter 4,
# pp. 57-94, keyed in chapter 6; with the changes of the 2024 field handbook,
# WOt-technical report 273, pp. 14-32, accepted or rejected item by item as
# inst/rules/nlsc1989/readings.yaml records).
#
# Every criterion is computed once per pedon (.nl_analyse(), memoised in a
# classification scope) as a three-valued result: TRUE, FALSE or NA with the
# attributes that would decide it. A result that rests on a horizon letter
# read as colour, ripening or humus-form evidence carries a note in
# `letters`; classify_nlsc1989() caps the evidence grade at C when any such
# note is in the trace (sheet items 15, 18, 19). The key reads them through
# one predicate, criterion_nlsc().
# =============================================================================


# ---- tables of the classes -----------------------------------------------------

# Organic-matter classes (89 pp. 58-59, fig. 16; 24 pp. 15-16, fig. 2.1): the
# lower limit of each class at 0 % and at 100 % lutum on the mineral part.
# v0.9.504 (Hugo, 2026-12-09, nl_bodem item 14): the limits are straight lines
# in the triangle of fig. 2.1; .nl_om_line() gives them against lutum on the
# mineral part, which reproduces the formula of the moerig limit on 24 p. 15
# (15 + 0.1797 L - 0.0003 L^2) to within 0.03 %.
.NL_OM_LINES <- matrix(c(0.75, 1.5,    # zeer humusarm
                         1.5,  3,      # matig humusarm
                         2.5,  5,      # matig humeus
                         5,    10,     # zeer humeus
                         8,    16,     # humusrijk
                         15,   30),    # moerig
                       ncol = 2L, byrow = TRUE)

# The organic-matter classes as ranks: 1 uiterst humusarm ... 6 humusrijk, 7
# moerig; the summary words humusarm and humeus span their classes.
.NL_OM_CLASSES <- list(
  "uiterst humusarm" = c(1, 1), "zeer humusarm" = c(2, 2), "matig humusarm" = c(3, 3),
  "matig humeus" = c(4, 4), "zeer humeus" = c(5, 5), "humusrijk" = c(6, 6),
  "humusarm" = c(1, 3), "humeus" = c(4, 5),
  "moerig" = c(7, 7), "veen" = c(7, 7), "zandig veen" = c(7, 7), "kleiig veen" = c(7, 7),
  "venig zand" = c(7, 7), "venige klei" = c(7, 7))

# Texture classes (89 pp. 51-56, figs 14-15; 24 pp. 16-18, figs 2.3-2.4):
# group, lutum and leem (< 50 um) ranges, upper limits exclusive.
.NL_TEXTURE <- data.frame(
  class = c("zand", "leemarm zand", "zwak lemig zand", "lemig zand", "sterk lemig zand",
            "zeer sterk lemig zand", "kleiarm zand", "kleiig zand",
            "zavel", "lichte zavel", "zeer lichte zavel", "matig lichte zavel", "zware zavel",
            "klei", "lichte klei", "zware klei", "matig zware klei", "zeer zware klei",
            "leem", "zandige leem", "siltige leem"),
  group = c(rep("zand", 8), rep("zavel", 5), rep("klei", 5), rep("leem", 3)),
  lut_lo = c(0, 0, 0, 0, 0, 0, 0, 5, 8, 8, 8, 12, 17.5, 25, 25, 35, 35, 50, 0, 0, 0),
  lut_hi = c(8, 8, 8, 8, 8, 8, 5, 8, 25, 17.5, 12, 17.5, 25, 100, 35, 100, 50, 100, 100, 100, 100),
  leem_lo = c(0, 0, 10, 10, 17.5, 32.5, 0, 0, 8, 8, 8, 12, 17.5, 25, 25, 35, 35, 50, 50, 50, 85),
  leem_hi = c(50, 10, 17.5, 50, 32.5, 50, 50, 50, 100, 100, 100, 100, 100, 100, 100, 100, 100, 100, 100, 85, 100),
  stringsAsFactors = FALSE)

# Ripening classes (89 p. 81, table 7; 24 p. 30, table 2.9) as ranks.
.NL_RIPENING <- list("geheel ongerijpt" = c(1, 1), "bijna ongerijpt" = c(2, 2),
                     "ongerijpt" = c(1, 2), "half gerijpt" = c(3, 3),
                     "bijna gerijpt" = c(4, 4), "gerijpt" = c(5, 5), "geheel gerijpt" = c(5, 5))

# The lower limit of organic-matter class k (1 to 6; 0 and 7 are the ends of
# the scale) at lutum L % of the mineral part.
.nl_om_line <- function(k, L) {
  if (k <= 0) return(rep(0, length(L)))
  if (k >= 7) return(rep(100, length(L)))
  a <- .NL_OM_LINES[k, 1L]
  b <- .NL_OM_LINES[k, 2L]
  f <- L / 100
  t <- f * (100 - a) / ((100 - b) + f * (b - a))
  a + t * (b - a)
}

# A Munsell hue as a number on the circle (5YR = 15, 10YR = 20, 2.5Y = 22.5);
# NA when it cannot be read; neutral (N) is NA.
.nl_hue_num <- function(hue) {
  fam <- c(R = 0, YR = 10, Y = 20, GY = 30, G = 40, BG = 50, B = 60, PB = 70, P = 80, RP = 90)
  hue <- toupper(gsub("[[:space:]]", "", as.character(hue)))
  num <- suppressWarnings(as.numeric(sub("^([0-9.]+).*$", "\\1", hue)))
  f <- sub("^[0-9.]+", "", hue)
  out <- num + unname(fam[f])
  out[!f %in% names(fam)] <- NA_real_
  out
}


# ---- three-valued results ----------------------------------------------------------

# One criterion: value, the attributes that would decide it, the letter
# readings it rests on (capping the grade) and other notes.
.nl_tv <- function(value, missing = character(0), letters = character(0), notes = character(0)) {
  list(value = as.logical(value)[1L], missing = unique(missing),
       letters = unique(letters), notes = unique(notes))
}

# Combine criteria. A decided result keeps only the letter readings of the
# parts that decided it (none if one of them needed no letter); an undecided
# one keeps everything.
.nl_pick <- function(parts) {
  if (!length(parts)) return(character(0))
  lets <- lapply(parts, `[[`, "letters")
  if (any(lengths(lets) == 0L)) character(0) else unique(unlist(lets))
}
.nl_and <- function(...) {
  p <- Filter(Negate(is.null), list(...))
  v <- vapply(p, function(e) e$value, NA)
  notes <- unique(unlist(lapply(p, `[[`, "notes")))
  if (any(v %in% FALSE)) {
    d <- p[v %in% FALSE]
    return(.nl_tv(FALSE, character(0), .nl_pick(d), notes))
  }
  miss <- unique(unlist(lapply(p, `[[`, "missing")))
  if (any(is.na(v))) return(.nl_tv(NA, miss, unique(unlist(lapply(p, `[[`, "letters"))), notes))
  .nl_tv(TRUE, character(0), unique(unlist(lapply(p, `[[`, "letters"))), notes)
}
.nl_or <- function(...) {
  p <- Filter(Negate(is.null), list(...))
  v <- vapply(p, function(e) e$value, NA)
  notes <- unique(unlist(lapply(p, `[[`, "notes")))
  if (any(v %in% TRUE)) {
    d <- p[v %in% TRUE]
    return(.nl_tv(TRUE, character(0), .nl_pick(d), notes))
  }
  miss <- unique(unlist(lapply(p, `[[`, "missing")))
  if (any(is.na(v))) return(.nl_tv(NA, miss, unique(unlist(lapply(p, `[[`, "letters"))), notes))
  .nl_tv(FALSE, character(0), unique(unlist(lapply(p, `[[`, "letters"))), notes)
}
.nl_not <- function(x) { x$value <- !x$value; x }

# Three-valued comparison of an interval [lo, hi] with a limit.
.nl_ge <- function(lo, hi, lim) if (!is.na(lo) && lo >= lim) TRUE else if (!is.na(hi) && hi < lim) FALSE else NA
.nl_gt <- function(lo, hi, lim) if (!is.na(lo) && lo > lim) TRUE else if (!is.na(hi) && hi <= lim) FALSE else NA


# ---- the horizons --------------------------------------------------------------------

# The rows read by the Dutch key, from the soil surface (rows wholly above it,
# litter, are dropped), with their designation read and each property as a
# value or an interval.
.nl_rows <- function(pedon) {
  h <- as.data.frame(pedon$horizons)
  h <- h[order(h$top_cm), , drop = FALSE]
  h <- h[!(is.finite(h$bottom_cm) & h$bottom_cm <= 0), , drop = FALSE]
  n <- nrow(h)
  g <- function(nm) if (nm %in% names(h)) h[[nm]] else rep(NA, n)
  d <- .nl_parse_designation(g("designation"))
  x <- list(n = n, d = d,
            top = pmax(as.numeric(g("top_cm")), 0), bot = as.numeric(g("bottom_cm")),
            hue = as.character(g("munsell_hue_moist")),
            val = as.numeric(g("munsell_value_moist")), chroma = as.numeric(g("munsell_chroma_moist")))
  x$thick <- x$bot - x$top
  x$masterA <- d$known & d$master == "A" & !d$trans & !d$slash
  x$masterB <- d$known & d$master == "B" & !d$slash
  x$masterC <- d$known & d$master == "C" & !d$trans & !d$slash
  x$masterE <- d$known & d$master == "E" & !d$slash

  # texture: lab values first, then the recorded class
  clay <- as.numeric(g("clay_pct")); silt <- as.numeric(g("silt_pct")); sand <- as.numeric(g("sand_pct"))
  tcl <- tolower(trimws(as.character(g("texture_class_nl"))))
  ti <- match(tcl, .NL_TEXTURE$class)
  x$lut_lo <- ifelse(!is.na(clay), clay, .NL_TEXTURE$lut_lo[ti])
  x$lut_hi <- ifelse(!is.na(clay), clay, .NL_TEXTURE$lut_hi[ti])
  leem <- ifelse(!is.na(clay) & !is.na(silt), clay + silt, ifelse(!is.na(sand), 100 - sand, NA_real_))
  x$leem_lo <- ifelse(!is.na(leem), leem, ifelse(!is.na(ti), .NL_TEXTURE$leem_lo[ti], x$lut_lo))
  x$leem_hi <- ifelse(!is.na(leem), leem, ifelse(!is.na(ti), .NL_TEXTURE$leem_hi[ti], NA_real_))
  # zand: < 8 % lutum and < 50 % leem (24 pp. 16-17, 28)
  x$zand <- ifelse(!is.na(x$lut_lo) & x$lut_lo >= 8 | !is.na(x$leem_lo) & x$leem_lo >= 50, FALSE,
                   ifelse(!is.na(x$lut_hi) & x$lut_hi <= 8 & !is.na(x$leem_hi) & x$leem_hi <= 50, TRUE, NA))
  # a closed upper limit (clay exactly 8 %) is not zand
  x$zand[!is.na(clay) & clay >= 8] <- FALSE

  # organic matter: the recorded class prevails, then loss on ignition, then
  # organic carbon x 1.724 (item 14)
  om <- as.numeric(g("loi_pct"))
  oc <- as.numeric(g("oc_pct"))
  om[is.na(om)] <- oc[is.na(om)] * 1.724
  ocl <- tolower(trimws(as.character(g("organic_matter_class_nl"))))
  Llo <- ifelse(is.na(x$lut_lo), 0, x$lut_lo)
  Lhi <- ifelse(is.na(x$lut_hi), 100, x$lut_hi)
  x$rank_lo <- x$rank_hi <- rep(NA_real_, n)
  x$om_lo <- x$om_hi <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    if (!is.na(ocl[i]) && ocl[i] %in% names(.NL_OM_CLASSES)) {
      r <- .NL_OM_CLASSES[[ocl[i]]]
    } else if (!is.na(om[i])) {
      r <- c(1 + sum(vapply(1:6, function(k) om[i] >= .nl_om_line(k, Lhi[i]), NA)),
             1 + sum(vapply(1:6, function(k) om[i] >= .nl_om_line(k, Llo[i]), NA)))
    } else if (tcl[i] %in% .NL_TEXTURE$class || (d$known[i] && d$master[i] == "R")) {
      # a mineral texture class recorded with no organic-matter class, or a
      # rock: mineral material (a Dutch description names moerig material
      # by its organic-matter class)
      r <- c(1, 6)
    } else {
      r <- c(1, 7)
    }
    x$rank_lo[i] <- r[1L]; x$rank_hi[i] <- r[2L]
    if (!is.na(om[i])) {
      x$om_lo[i] <- x$om_hi[i] <- om[i]
    } else if (!(r[1L] == 1 && r[2L] == 7)) {
      x$om_lo[i] <- .nl_om_line(r[1L] - 1, Llo[i])
      x$om_hi[i] <- .nl_om_line(r[2L], Lhi[i])
    }
  }
  x$om_known <- !(x$rank_lo == 1 & x$rank_hi == 7)
  x$moerig <- ifelse(x$rank_lo >= 7, TRUE, ifelse(x$rank_hi < 7, FALSE, NA))
  # lutum on the whole soil, for the kleiig peaty earthy layer (item 7)
  x$lut_soil <- clay * (100 - om) / 100
  x$kleiig_class <- ifelse(ocl %in% c("kleiig veen", "venige klei"), TRUE,
                           ifelse(ocl %in% c("zandig veen", "venig zand"), FALSE, NA))

  # ripening (item 15): the recorded class; sand is ripe; otherwise the
  # letters: A and B horizons ripe, a C with i half ripened or less, a
  # designated mineral C without i bijna gerijpt or gerijpt
  rcl <- tolower(trimws(as.character(g("ripening_class_nl"))))
  x$ripe_lo <- x$ripe_hi <- rep(NA_real_, n)
  x$ripe_let <- rep(FALSE, n)
  x$ripe_ab <- rep(FALSE, n)
  for (i in seq_len(n)) {
    if (!is.na(rcl[i]) && rcl[i] %in% names(.NL_RIPENING)) {
      r <- .NL_RIPENING[[rcl[i]]]
    } else if ((isTRUE(x$zand[i]) && isFALSE(x$moerig[i])) || (d$known[i] && d$master[i] == "R")) {
      # sand is ripe (89 p. 81); so is rock
      r <- c(5, 5)
    } else if (d$known[i] && ((!isTRUE(x$moerig[i]) && d$master[i] == "B") || d$master[i] == "A")) {
      # v0.9.504 (Hugo, 2026-12-09, nl_bodem item 15): an A or B is ripe
      # (the i marks unripe material on C horizons only, 89 pp. 60-64, 24
      # p. 23), an A of moerig material too (an earthified layer); a reading
      # noted in the result, not capping the grade
      r <- c(5, 5); x$ripe_ab[i] <- TRUE
    } else if (d$known[i] && !isTRUE(x$moerig[i]) && d$master[i] == "C") {
      r <- if (.nl_has(d$suffix[i], "i")) c(1, 3) else c(4, 5)
      x$ripe_let[i] <- TRUE
    } else {
      r <- c(1, 5)
    }
    x$ripe_lo[i] <- r[1L]; x$ripe_hi[i] <- r[2L]
  }

  # rust mottles: a recorded amount, else mottles recorded as present or
  # absent (the mottles of a Dutch description are rust and reduction
  # mottles, which the g of the notation marks), else the letter g (item 18)
  redox <- as.numeric(g("redoximorphic_features_pct"))
  mp <- as.logical(g("mottles_present"))
  x$rust <- ifelse(!is.na(redox), redox > 0, ifelse(is.na(mp), NA, mp))
  x$rust_let <- rep(FALSE, n)
  fill <- is.na(x$rust) & d$known
  x$rust[fill] <- .nl_has(d$suffix[fill], "g")
  x$rust_let[fill] <- TRUE
  # manganese concretions: recorded when met, absent otherwise (item 10)
  mn <- as.numeric(g("manganiferous_nodules_pct"))
  x$mn <- !is.na(mn) & mn > 0
  x$mn_recorded <- !is.na(mn)
  # iron coatings on the sand grains (item 17): the column, else y (present)
  # or e (absent); u or no letter leaves them open
  ic <- as.logical(g("iron_coatings_nl"))
  x$iron <- ic
  x$iron_let <- rep(FALSE, n)
  fill <- is.na(ic) & d$known
  x$iron[fill & .nl_has(d$suffix, "y")] <- TRUE
  x$iron[fill & .nl_has(d$suffix, "e") & !.nl_has(d$suffix, "y")] <- FALSE
  x$iron_let[fill & !is.na(x$iron)] <- TRUE
  # disturbed (vergraven) layers, item 20: not recorded = not disturbed
  x$disturbed <- as.logical(g("disturbed_layer"))
  x$plant <- as.numeric(g("plant_residues_pct"))
  x$humus_form <- tolower(trimws(as.character(g("podzol_b_humus_nl"))))
  x$caco3 <- as.numeric(g("caco3_pct"))
  x$bedrock <- as.numeric(g("bedrock_pct"))
  x$clay_films <- tolower(trimws(as.character(g("clay_films_amount"))))
  x$structure <- tolower(trimws(as.character(g("structure_type"))))
  x$lamellae <- pmax(as.numeric(g("lamellae_cumulative_cm")), as.numeric(g("bands_area_pct")), na.rm = TRUE)
  x$origin <- tolower(paste(as.character(g("layer_origin")), as.character(g("rock_origin"))))
  # overlap of each row with a depth interval, and the part of the interval
  # no row covers (below the description or in a gap)
  x$ov <- function(from, to) {
    b <- ifelse(is.na(x$bot), x$top, x$bot)
    pmax(0, pmin(b, to) - pmax(x$top, from))
  }
  x$gap <- function(from, to) max(0, (to - from) - sum(x$ov(from, to)))
  x
}


# ---- the criteria ---------------------------------------------------------------------

# Every criterion of the key for one pedon (memoised in a classification).
.nl_analyse <- function(pedon) .memo(pedon, "nl_analyse", list(), .nl_analyse_compute(pedon))

.nl_analyse_compute <- function(pedon) {
  x <- .nl_rows(pedon)
  n <- x$n
  d <- x$d
  f <- list()
  M_OM  <- c("organic_matter_class_nl", "loi_pct", "oc_pct")
  M_TEX <- c("clay_pct", "silt_pct", "texture_class_nl")
  M_COL <- c("munsell_value_moist", "munsell_chroma_moist", "munsell_hue_moist")
  M_DES <- "designation"
  L18 <- function(what) sprintf("item 18: %s read from the horizon letters, colour not recorded", what)
  if (n == 0L) {
    na <- .nl_tv(NA, "horizons")
    return(list(veen = na))
  }

  # ---- moerig material ------------------------------------------------------
  ov80 <- x$ov(0, 80)
  t_true <- sum(ov80[x$moerig %in% TRUE])
  t_pos  <- t_true + sum(ov80[is.na(x$moerig)]) + x$gap(0, 80)
  f$veen <- .nl_tv(if (t_true > 40) TRUE else if (t_pos <= 40) FALSE else NA, M_OM)

  # the surface run of moerig rows and what lies under it
  first <- which(x$top <= 0)[1L]
  surf_moerig <- if (is.na(first)) NA else x$moerig[first]
  run_end <- function(i0, ok) { i <- i0; while (i < n && isTRUE(ok[i + 1L])) i <- i + 1L; i }
  if (isTRUE(surf_moerig)) {
    j <- run_end(first, x$moerig)
    B <- x$bot[j]
    below <- if (j < n) x$moerig[j + 1L] else NA
    if (j == n) {
      mb <- .nl_tv(FALSE)
    } else if (is.na(below)) {
      # the run may go on through the undecided rows
      k <- j; while (k < n && is.na(x$moerig[k + 1L])) k <- k + 1L
      Bmax <- if (k == n) Inf else x$bot[k]
      mb <- if (!is.na(B) && B >= 20 && !is.na(Bmax) && Bmax <= 40) .nl_tv(TRUE)
            else if (!is.na(B) && B > 40) .nl_tv(FALSE) else .nl_tv(NA, M_OM)
    } else if (is.na(B) || B > 40) {
      mb <- .nl_tv(if (is.na(B)) NA else FALSE, "bottom_cm")
    } else if (B >= 20) {
      mb <- .nl_tv(TRUE)
    } else {
      # the plough rule: moerig after mixing to 20 cm (24 p. 29)
      w <- x$ov(0, 20)
      om_lo <- sum(w * x$om_lo) / 20; om_hi <- sum(w * x$om_hi) / 20
      L_lo <- sum(w * ifelse(is.na(x$lut_lo), 0, x$lut_lo)) / 20
      L_hi <- sum(w * ifelse(is.na(x$lut_hi), 100, x$lut_hi)) / 20
      v <- if (!is.na(om_lo) && om_lo >= .nl_om_line(6, L_hi)) TRUE
           else if (!is.na(om_hi) && om_hi < .nl_om_line(6, L_lo)) FALSE else NA
      mb <- .nl_tv(v, c(M_OM, M_TEX), notes = "moerige bovengrond thinner than 20 cm: read after mixing to 20 cm")
    }
  } else if (is.na(surf_moerig)) {
    mb <- .nl_tv(NA, M_OM)
  } else {
    mb <- .nl_tv(FALSE)
  }
  f$moerige_bovengrond <- mb

  # ---- the cover (dek) over peat or over a buried podzol ----------------------
  # rows from the surface down to the first moerig row, discontinuity or
  # buried horizon (89 pp. 71-72; 24 p. 28, item 9)
  bnd <- NA_integer_
  # a moerig surface layer thinner than 20 cm that is mineral after mixing
  # to 20 cm (no moerige bovengrond) belongs to the cover (the zode of
  # venige klei of a weideveengrond, 89 p. 114)
  thin_top <- integer(0)
  if (isTRUE(surf_moerig) && isFALSE(mb$value)) {
    jt <- run_end(first, x$moerig)
    if (!is.na(x$bot[jt]) && x$bot[jt] < 20) thin_top <- first:jt
  }
  scan0 <- if (length(thin_top)) max(thin_top) + 1L else first + 1L
  if (!is.na(first) && n >= scan0) {
    for (i in scan0:n) {
      if (isTRUE(x$moerig[i]) || isTRUE(d$buried[i]) ||
          (!is.na(d$disc[i]) && !is.na(d$disc[first]) && d$disc[i] > d$disc[first])) { bnd <- i; break }
    }
  }
  cover_rows <- if (is.na(bnd)) integer(0) else first:(bnd - 1L)
  dek <- list(kind = NA_character_, tv = .nl_tv(FALSE), on_moerig = FALSE, moerig_thick = NA_real_)
  if (!is.na(first) && isTRUE(surf_moerig) && !length(thin_top)) {
    dek$tv <- .nl_tv(FALSE)
  } else if (!is.na(first) && is.na(surf_moerig)) {
    dek$tv <- .nl_tv(NA, M_OM)
  } else if (length(cover_rows)) {
    ctop <- x$top[bnd]
    crm <- setdiff(cover_rows, thin_top)
    cmo <- x$moerig[crm]
    # the first row that may end the cover (a moerig row or one that may be)
    pe <- which(seq_len(n) >= scan0 & !(x$moerig %in% FALSE))[1L]
    if (ctop > 40 && (is.na(pe) || x$top[pe] > 40)) {
      dek$tv <- .nl_tv(FALSE)
    } else if (any(is.na(cmo))) {
      dek$tv <- .nl_tv(NA, M_OM)
    } else if (ctop < 15 || ctop > 40) {
      dek$tv <- .nl_tv(FALSE)
    } else {
      w <- x$thick[crm]
      zr <- x$zand[crm]
      lo0 <- function(v) ifelse(is.na(v), 0, v); hi100 <- function(v) ifelse(is.na(v), 100, v)
      lut_lo <- sum(w * lo0(x$lut_lo[crm])) / sum(w); lut_hi <- sum(w * hi100(x$lut_hi[crm])) / sum(w)
      leem_lo <- sum(w * lo0(x$leem_lo[crm])) / sum(w); leem_hi <- sum(w * hi100(x$leem_hi[crm])) / sum(w)
      klei <- if ((!is.na(lut_lo) && lut_lo >= 8) || (!is.na(leem_lo) && leem_lo >= 50)) TRUE
              else if (!is.na(lut_hi) && lut_hi < 8 && !is.na(leem_hi) && leem_hi < 50) FALSE
              else if (all(zr %in% TRUE)) FALSE else if (all(zr %in% FALSE)) TRUE else NA
      notes <- character(0)
      is_ap <- all(x$masterA[cover_rows] & .nl_has(d$suffix[cover_rows], "p"))
      if (ctop < 20 && !(isFALSE(klei) && is_ap)) {
        # the plough rule (also after mixing to 20 cm); not computed here when
        # the material below differs, so the cover is undecided
        if (!isTRUE(x$moerig[bnd]) && !identical(x$zand[bnd], !klei)) {
          klei <- NA
          notes <- "cover thinner than 20 cm over other mineral material: the mixing rule is not computed"
        }
      }
      dek$kind <- if (is.na(klei)) NA_character_ else if (klei) "klei" else "zand"
      dek$tv <- .nl_tv(if (is.na(klei)) NA else TRUE, M_TEX, notes = notes)
      dek$on_moerig <- isTRUE(x$moerig[bnd])
      if (dek$on_moerig) {
        j <- run_end(bnd, x$moerig)
        dek$moerig_thick <- x$bot[j] - x$top[bnd]
      }
    }
  }
  kleidek <- if (is.na(dek$tv$value)) dek$tv else .nl_tv(isTRUE(dek$tv$value) && identical(dek$kind, "klei"), notes = dek$tv$notes)
  zanddek <- if (is.na(dek$tv$value)) dek$tv else .nl_tv(isTRUE(dek$tv$value) && identical(dek$kind, "zand"), notes = dek$tv$notes)
  if (is.na(dek$tv$value) && !is.na(dek$kind)) {
    kleidek <- .nl_tv(dek$kind == "klei"); zanddek <- .nl_tv(dek$kind == "zand")
  }
  f$kleidek <- kleidek
  f$zanddek <- zanddek
  # moerige tussenlaag: 5 cm (item 8) to under 40 cm of moerig material under
  # a zavel or klei cover or a sand cover
  f$moerige_tussenlaag <- if (isTRUE(dek$tv$value) && dek$on_moerig) {
    mt <- dek$moerig_thick
    .nl_tv(if (is.na(mt)) NA else mt >= 5 && mt < 40, "bottom_cm")
  } else if (is.na(dek$tv$value)) .nl_tv(NA, dek$tv$missing) else .nl_tv(FALSE)
  f$moerige_gronden <- .nl_or(f$moerige_bovengrond, f$moerige_tussenlaag)

  # ---- the A horizon ------------------------------------------------------------
  # the run of A horizons from the surface (transitional and mixed horizons
  # are not counted; a buried A directly under it is: 89 p. 67, the 50 cm of
  # the thick A is 40 cm of raising and 10 cm of the old A)
  a_min <- 0; a_max <- 0; a_rows <- integer(0); a_open <- TRUE
  if (!is.na(first)) {
    for (i in first:n) {
      if (x$masterA[i] && a_open) { a_min <- x$bot[i]; a_max <- x$bot[i]; a_rows <- c(a_rows, i) }
      else if (!d$known[i]) { a_open <- FALSE; a_max <- x$bot[i] }
      else break
      if (is.na(x$bot[i])) break
    }
  }
  # vergraven: a disturbed layer starting within 40 cm, continuing below 40 cm
  # and thicker than 20 cm (89 p. 79; 24 p. 30)
  dist <- x$disturbed %in% TRUE
  verg <- FALSE
  if (any(dist)) {
    i <- which(dist)[1L]
    j <- run_end(i, dist)
    verg <- x$top[i] < 40 && x$bot[j] > 40 && (x$bot[j] - x$top[i]) > 20
  }
  verg_note <- if (all(is.na(x$disturbed))) "vergraven layers not recorded (disturbed_layer): read as not vergraven (item 20)" else character(0)
  f$vergraven <- .nl_tv(verg, notes = verg_note)
  a_class <- function(lo_ok, hi_ok) {
    if (verg) return(.nl_tv(FALSE, notes = "vergraven: the A counts as thin (dun)"))
    .nl_tv(if (lo_ok(a_min, a_max)) TRUE else if (hi_ok(a_min, a_max)) FALSE else NA, M_DES, notes = verg_note)
  }
  f$dikke_a <- a_class(function(lo, hi) !is.na(lo) && lo > 50, function(lo, hi) !is.na(hi) && hi <= 50)
  f$matig_dikke_a <- a_class(function(lo, hi) !is.na(lo) && !is.na(hi) && lo >= 30 && hi <= 50,
                             function(lo, hi) (!is.na(hi) && hi < 30) || (!is.na(lo) && lo > 50))
  f$dunne_a <- if (verg) .nl_tv(TRUE, notes = "vergraven: the A counts as thin (dun)") else
    .nl_tv(if (!is.na(a_max) && a_max < 30) TRUE else if (!is.na(a_min) && a_min >= 30) FALSE else NA, M_DES, notes = verg_note)

  # ---- the C horizon (value of the first C) ---------------------------------
  ci <- which(x$masterC)[1L]
  c_val <- if (is.na(ci)) NA_real_ else x$val[ci]

  # ---- minerale eerdlaag (89 pp. 65-67; 24 p. 28) ---------------------------
  ar <- a_rows
  # v0.9.512 (Hugo, 2026-12-11, item 11): the eerdlaag is sought in the A
  # horizons, found from the letters (89 pp. 65-67); rows without a
  # designation that may belong to the A leave it undecided for want of the
  # designation too, and the missing data say so
  a_des <- if (!is.na(a_max) && a_max > a_min) M_DES else character(0)
  t1 <- sum(x$thick[ar][x$rank_lo[ar] >= 6], na.rm = TRUE)
  t1p <- sum(x$thick[ar][x$rank_hi[ar] >= 6], na.rm = TRUE) + (a_max - a_min)
  r1 <- .nl_tv(if (t1 >= 15) TRUE else if (t1p < 15) FALSE else NA, c(M_OM, a_des))
  ok2 <- x$rank_lo[ar] >= 3 & !is.na(x$val[ar]) & x$val[ar] < 3.5 & !is.na(c_val) & x$val[ar] <= c_val - 1
  pos2 <- x$rank_hi[ar] >= 3 & (is.na(x$val[ar]) | x$val[ar] < 3.5) & (is.na(c_val) | is.na(x$val[ar]) | x$val[ar] <= c_val - 1)
  t2 <- sum(x$thick[ar][ok2], na.rm = TRUE)
  t2p <- sum(x$thick[ar][pos2], na.rm = TRUE) + (a_max - a_min)
  r2 <- .nl_tv(if (t2 >= 15) TRUE else if (t2p < 15) FALSE else NA, c(M_OM, M_COL, a_des))
  a_nonmoerig <- if (!length(ar)) .nl_tv(FALSE) else if (any(x$moerig[ar] %in% TRUE)) .nl_tv(FALSE)
                 else if (all(x$moerig[ar] %in% FALSE)) .nl_tv(TRUE) else .nl_tv(NA, M_OM)
  r3 <- .nl_and(f$dikke_a, a_nonmoerig)
  f$minerale_eerdlaag <- .nl_or(r1, r2, r3)

  # bruine minerale eerdlaag: a layer of 10 cm or more of the eerdlaag
  # starting within 25 cm with hue 10YR or 7.5YR, value + chroma > 4.5 and
  # chroma > 1; hue 5YR, > 4 and > 1 (89 p. 68; 24 p. 28 table 2.6). Hues
  # yellower than 10YR are read as 10YR, redder than 5YR as 5YR. No letter
  # stands for it.
  hn <- .nl_hue_num(x$hue)
  bru <- ifelse(is.na(x$val) | is.na(x$chroma), NA,
                ifelse(!is.na(hn) & hn < 16.25, x$val + x$chroma > 4 & x$chroma > 1,
                       ifelse(is.na(hn) & !grepl("^N", toupper(x$hue)), NA,
                              x$val + x$chroma > 4.5 & x$chroma > 1)))
  brown <- FALSE; brown_pos <- FALSE
  for (k in seq_along(ar)) {
    i <- ar[k]
    if (x$top[i] > 25) break
    j <- k; th <- 0; thp <- 0; okc <- TRUE
    while (j <= length(ar)) {
      ii <- ar[j]
      if (isTRUE(bru[ii]) && okc) th <- th + x$thick[ii] else okc <- FALSE
      if (!isFALSE(bru[ii])) thp <- thp + x$thick[ii] else break
      j <- j + 1L
    }
    if (th >= 10) brown <- TRUE
    if (thp >= 10) brown_pos <- TRUE
  }
  f$bruine_eerdlaag_kleur <- .nl_tv(if (brown) TRUE else if (!brown_pos) FALSE else NA, M_COL)
  f$bruine_eerdlaag <- .nl_and(f$minerale_eerdlaag, f$bruine_eerdlaag_kleur)
  f$zwarte_eerdlaag <- .nl_and(f$minerale_eerdlaag, .nl_not(f$bruine_eerdlaag_kleur))

  # ---- moerige eerdlaag (89 p. 65; 24 p. 27) ----------------------------------
  # a moerig Ah over 15 cm, or a moerig Ap of any thickness, with at most 10 to
  # 15 % plant remains; plant_residues_pct decides (10-15 % undecided, item
  # 11), else the A letter itself (an earthified layer is an A)
  me_rows <- ar[x$moerig[ar] %in% TRUE]
  if (!length(ar) || isFALSE(surf_moerig)) {
    f$moerige_eerdlaag <- .nl_tv(FALSE)
  } else if (!length(me_rows)) {
    f$moerige_eerdlaag <- if (any(is.na(x$moerig[ar]))) .nl_tv(NA, M_OM) else .nl_tv(FALSE)
  } else {
    pl <- x$plant[me_rows]
    plant <- if (all(!is.na(pl))) {
      if (all(pl <= 10)) .nl_tv(TRUE) else if (any(pl > 15)) .nl_tv(FALSE) else .nl_tv(NA, "plant_residues_pct", notes = "plant residues between 10 and 15 %: undecided (item 11)")
    } else .nl_tv(TRUE, notes = "plant residues not recorded: the A letter of the moerig layer is read as an earthified layer")
    ap <- any(.nl_has(d$suffix[me_rows], "p"))
    thick_me <- sum(x$thick[me_rows])
    f$moerige_eerdlaag <- .nl_and(.nl_tv(ap || thick_me > 15), plant)
  }
  # kleiig: 10 % lutum or more on the whole soil (item 7)
  if (length(me_rows)) {
    ls <- x$lut_soil[me_rows]
    if (all(!is.na(ls))) {
      w <- x$thick[me_rows]
      f$kleiige_eerdlaag <- .nl_tv(sum(w * ls) / sum(w) >= 10)
    } else if (all(x$kleiig_class[me_rows] %in% TRUE)) {
      f$kleiige_eerdlaag <- .nl_tv(TRUE, notes = "kleiig from the organic-matter class (kleiig veen, venige klei): lutum present (89 p. 66)")
    } else if (all(x$kleiig_class[me_rows] %in% FALSE)) {
      f$kleiige_eerdlaag <- .nl_tv(FALSE)
    } else {
      f$kleiige_eerdlaag <- .nl_tv(NA, c("clay_pct", "organic_matter_class_nl"))
    }
  } else {
    f$kleiige_eerdlaag <- .nl_tv(NA, M_OM)
  }

  # ---- ripening (89 pp. 80-81; 24 p. 30) --------------------------------------
  rl <- "item 15: ripening of a C read from its letters (with i: half ripened or less; without i: bijna gerijpt or gerijpt)"
  let_of <- function(rows) if (any(x$ripe_let[rows])) rl else character(0)
  ab_of <- function(rows) if (any(x$ripe_ab[rows])) "item 15: A and B horizons read as ripe (the i marks unripe C horizons only, 89 pp. 60-64, 24 p. 23)" else character(0)
  M_RIP <- c("ripening_class_nl", M_DES)
  # initial: wholly unripe, or a ripe (gerijpt) topsoil of 20 cm at most
  top20 <- which(x$ov(0, 20.5) > 0)
  if (!length(top20)) {
    f$initieel <- .nl_tv(NA, M_RIP)
  } else if (any(x$ripe_hi[top20] <= 4)) {
    r <- top20[x$ripe_hi[top20] <= 4]
    f$initieel <- .nl_tv(TRUE, letters = let_of(r), notes = ab_of(r))
  } else if (all(x$ripe_lo[top20] >= 5) && x$gap(0, 20.5) == 0) {
    f$initieel <- .nl_tv(FALSE, letters = let_of(top20), notes = ab_of(top20))
  } else {
    f$initieel <- .nl_tv(NA, M_RIP, letters = let_of(top20), notes = ab_of(top20))
  }
  # slik: nearly or wholly unripe material within 20 cm (step 57)
  top20s <- which(x$top < 20)
  f$slik <- if (!length(top20s)) .nl_tv(NA, M_RIP)
    else if (any(x$ripe_hi[top20s] <= 2)) .nl_tv(TRUE, letters = let_of(top20s[x$ripe_hi[top20s] <= 2]), notes = ab_of(top20s[x$ripe_hi[top20s] <= 2]))
    else if (all(x$ripe_lo[top20s] >= 3)) .nl_tv(FALSE, letters = let_of(top20s), notes = ab_of(top20s))
    else .nl_tv(NA, M_RIP, letters = let_of(top20s), notes = ab_of(top20s))
  # niet-gerijpte ondergrond: a bijna gerijpt layer within 50 cm or a half
  # ripened (or less) layer within 80 cm, in mineral material below 20 cm
  minr <- which(!(x$moerig %in% TRUE) & ifelse(is.na(x$bot), x$top, x$bot) > 20)
  a50 <- minr[x$top[minr] < 50]; a80 <- minr[x$top[minr] < 80]
  # a row that may be moerig counts only when it is ripe enough anyway
  yes <- c(a50[x$ripe_hi[a50] <= 4], a80[x$ripe_hi[a80] <= 3])
  yes <- yes[x$moerig[yes] %in% FALSE]
  no50 <- all(x$ripe_lo[a50] >= 5); no80 <- all(x$ripe_lo[a80] >= 4)
  f$niet_gerijpte_ondergrond <- if (length(yes)) .nl_tv(TRUE, letters = let_of(yes), notes = ab_of(yes))
    else if (no50 && no80 && x$gap(0, 80) == 0)
      .nl_tv(FALSE, letters = let_of(unique(c(a50, a80))), notes = ab_of(unique(c(a50, a80))))
    else .nl_tv(NA, M_RIP, letters = let_of(unique(c(a50, a80))), notes = ab_of(unique(c(a50, a80))))

  # ---- zandgronden (89 p. 83; 24 p. 30; item 13) -------------------------------
  # consolidated rock is not soil material and is left out
  rk <- d$known & d$master == "R"
  nm <- !(x$moerig %in% TRUE) & !rk
  S <- sum(ov80[nm & x$zand %in% TRUE]); N <- sum(ov80[nm & x$zand %in% FALSE])
  U <- sum(ov80[!rk & (is.na(x$moerig) | (nm & is.na(x$zand)))]) + x$gap(0, 80)
  zmin <- if (S + N + U > 0) S / (S + N + U) else NA
  zmax <- if (S + N + U > 0) (S + U) / (S + N + U) else NA
  zv <- if (!is.na(zmin) && zmin > 0.5) TRUE else if (!is.na(zmax) && zmax <= 0.5) FALSE else NA
  zt <- .nl_tv(zv, M_TEX)
  # a thick A must be sand on average
  if (isTRUE(f$dikke_a$value) && length(ar)) {
    za <- x$zand[ar]
    w <- x$thick[ar]
    la <- sum(w * x$lut_lo[ar]) / sum(w); lh <- sum(w * x$lut_hi[ar]) / sum(w)
    ea <- sum(w * x$leem_lo[ar]) / sum(w); eh <- sum(w * x$leem_hi[ar]) / sum(w)
    av <- if (all(za %in% TRUE)) TRUE else if ((!is.na(la) && la >= 8) || (!is.na(ea) && ea >= 50)) FALSE
          else if (!is.na(lh) && lh < 8 && !is.na(eh) && eh < 50) TRUE else NA
    zt <- .nl_and(zt, .nl_tv(av, M_TEX))
  }
  f$zandgrond <- zt

  # ---- krijt: consolidated rock of 40 % CaCO3 or more within 40 cm (item 22) --
  rock <- which(x$top < 40 & ((x$d$known & x$d$master == "R") | (!is.na(x$bedrock) & x$bedrock > 0)))
  f$krijt40 <- if (!length(rock)) {
    if (x$gap(0, 40) > 0) .nl_tv(NA, c("bottom_cm", "bedrock_pct")) else .nl_tv(FALSE)
  } else {
    cc <- x$caco3[rock]
    if (any(cc >= 40, na.rm = TRUE)) .nl_tv(TRUE) else if (all(!is.na(cc))) .nl_tv(FALSE)
    else .nl_tv(NA, "caco3_pct", notes = "rock within 40 cm with its CaCO3 not recorded")
  }

  # ---- podzol B (89 pp. 72-76; 24 p. 29) --------------------------------------
  # a B with illuvial humus or sesquioxides (h or s); the parts below 20 cm
  pb <- which(x$masterB & !d$trans & (.nl_has(d$suffix, "h") | .nl_has(d$suffix, "s")) & !.nl_has(d$suffix, "t"))
  pb_unknown <- which(!d$known & ifelse(is.na(x$bot), x$top, x$bot) > 20)
  pb20 <- pb[ifelse(is.na(x$bot[pb]), x$top[pb] + 1, x$bot[pb]) > 20]
  # a podzol buried under more than 40 cm of other mineral material (blown
  # sand, young deposits) is not counted (89 p. 99, step 2a)
  if (length(pb20)) {
    p_top <- pb20[1L]
    while (p_top > 1L && (x$masterE[p_top - 1L] || (d$known[p_top - 1L] && d$master[p_top - 1L] == "E"))) p_top <- p_top - 1L
    above <- seq_len(p_top - 1L)
    cover <- sum(x$thick[above][!(x$moerig[above] %in% TRUE) & !x$masterA[above]], na.rm = TRUE)
    if ((any(d$buried[pb20]) || any(d$disc[pb20] > d$disc[first], na.rm = TRUE)) && cover > 40) pb20 <- integer(0)
  }
  thick20 <- function(i) pmax(0, ifelse(is.na(x$bot[i]), x$top[i], x$bot[i]) - pmax(x$top[i], 20))
  if (!length(pb20)) {
    f$podzol_b <- if (length(pb_unknown)) .nl_tv(NA, M_DES) else .nl_tv(FALSE)
  } else {
    # the C of the podzol: the first C below its B (a C of a cover above it
    # is another material)
    cb <- which(x$masterC & seq_len(n) > pb20[1L])[1L]
    c_val <- if (is.na(cb)) NA_real_ else x$val[cb]
    colours <- all(!is.na(x$val[pb20])) && !is.na(c_val)
    if (colours) {
      # 1: a humusrijk or moerig Bh of 3 cm or more with value <= 2, chroma <= 1.5
      bh <- pb20[.nl_has(d$suffix[pb20], "h") & x$rank_lo[pb20] >= 6 & x$val[pb20] <= 2 &
                   !is.na(x$chroma[pb20]) & x$chroma[pb20] <= 1.5]
      c1 <- sum(thick20(bh)) >= 3
      # 2: B thickness and value difference with the C (item 6: >= 2 for 5-20 cm)
      th <- function(dv) sum(thick20(pb20[c_val - x$val[pb20] >= dv]))
      c2 <- th(3) > 0 || th(2) >= 5 || th(1.5) >= 20 || th(1) >= 30
      # 3: B and BC continuing below 120 cm with value < 5.5 at the top
      bbc <- which(x$masterB & !.nl_has(d$suffix, "t") & seq_len(n) >= pb20[1L])
      run <- pb20[1L]; while (run < n && (run + 1L) %in% bbc) run <- run + 1L
      c3 <- !is.na(x$bot[run]) && x$bot[run] > 120 && x$val[pb20[1L]] < 5.5
      v <- c1 || c2 || c3
      notes <- character(0)
      if (!v && verg) { v <- NA; notes <- "vergraven: the fragments of the B (criterion 4) are not recorded" }
      f$podzol_b <- .nl_tv(v, if (is.na(v)) "munsell_value_moist", notes = notes)
    } else {
      f$podzol_b <- .nl_tv(TRUE, letters = L18("a distinct podzol B (Bh or Bs below 20 cm)"))
    }
  }
  # the podzol must not have a thick A (step 2a): read as not dikke A
  # humus or moder podzol B (89 pp. 74-75; 24 p. 29; item 19)
  if (length(pb20)) {
    hf <- x$humus_form[pb20]
    bhr <- pb20[.nl_has(d$suffix[pb20], "h")]
    if (any(x$rank_lo[bhr] >= 6)) {
      f$moderpodzol_b <- .nl_tv(FALSE)
    } else if (any(hf %in% "amorphous")) {
      f$moderpodzol_b <- .nl_tv(FALSE)
    } else if (all(hf %in% "moder")) {
      f$moderpodzol_b <- .nl_tv(TRUE)
    } else if (!length(bhr)) {
      f$moderpodzol_b <- .nl_tv(TRUE, letters = "item 19: moder podzol B read from the letters (a B with s, y or w and no h)")
    } else if (any(x$rank_hi[bhr] >= 6)) {
      f$moderpodzol_b <- .nl_tv(NA, c("podzol_b_humus_nl", M_OM))
    } else {
      f$moderpodzol_b <- .nl_tv(NA, "podzol_b_humus_nl", notes = "a Bh that is not humusrijk: its humus form is not read from the letters (item 19)")
    }
  } else {
    f$moderpodzol_b <- .nl_tv(NA, M_DES)
  }

  # hydromorphic podzol (89 p. 79; 24 p. 30): a moerige bovengrond or
  # tussenlaag, or no iron coatings directly under the Bh (the row under the
  # lowest Bh; its letters; else the e, s or y of the lowest Bh itself)
  bh_all <- which(x$masterB & .nl_has(d$suffix, "h"))
  if (!length(bh_all)) bh_all <- pb20
  iron_under <- .nl_tv(NA, c("iron_coatings_nl", M_DES))
  if (length(bh_all)) {
    lo <- bh_all[1L]; while (lo < n && (lo + 1L) %in% bh_all) lo <- lo + 1L
    if (lo < n && !is.na(x$iron[lo + 1L])) {
      iron_under <- .nl_tv(!x$iron[lo + 1L], letters = if (x$iron_let[lo + 1L]) "item 17: iron coatings read from the letters y and e" else character(0))
    } else if (.nl_has(d$suffix[lo], "e")) {
      iron_under <- .nl_tv(TRUE, letters = "item 17: no iron coatings, read from the e of the lowest Bh")
    } else if (.nl_has(d$suffix[lo], "s") || .nl_has(d$suffix[lo], "y")) {
      iron_under <- .nl_tv(FALSE, letters = "item 17: iron coatings, read from the s or y of the lowest Bh")
    }
  }
  f$hydro_podzol <- .nl_or(f$moerige_bovengrond, f$moerige_tussenlaag, iron_under)

  # ---- briklaag (89 pp. 76-78; 24 pp. 29-30; item 23) -------------------------
  bt <- which(x$masterB & .nl_has(d$suffix, "t") & !d$trans)
  brik_at <- function(maxtop) {
    cand <- bt[x$top[bt] < maxtop]
    unk <- which(!d$known & x$top < maxtop)
    if (!length(cand)) return(if (length(unk)) .nl_tv(NA, M_DES) else .nl_tv(FALSE))
    # the run of textural B rows from the first
    run <- cand[1L]; j <- run
    while (j < n && (j + 1L) %in% bt) { j <- j + 1L; run <- c(run, j) }
    th <- .nl_tv(sum(x$thick[run]) >= 15, "bottom_cm")
    lut <- .nl_tv(.nl_ge(max(x$lut_lo[run], na.rm = TRUE), max(x$lut_hi[run], na.rm = TRUE), 10), M_TEX)
    if (all(is.na(x$lut_lo[run]))) lut <- .nl_tv(NA, M_TEX)
    cf <- x$clay_films[run]
    films <- if (any(!is.na(cf) & !cf %in% c("none", "no", "0"))) .nl_tv(TRUE)
             else if (all(!is.na(cf))) .nl_tv(FALSE) else .nl_tv(NA, "clay_films_amount")
    st <- x$structure[run]
    blocky <- grepl("block|prism|polyhed|angular", st)
    struct <- if (any(blocky)) .nl_tv(TRUE) else if (all(!is.na(st) & st != "na")) .nl_tv(FALSE) else .nl_tv(NA, "structure_type")
    .nl_and(th, lut, films, struct)
  }
  f$briklaag80 <- brik_at(80)
  f$briklaag_ondergrond <- brik_at(120)
  # brick layer at the surface or directly under the plough layer (step 43)
  f$briklaag_ondiep <- if (!length(bt)) .nl_tv(FALSE) else {
    ap_bot <- if (length(ar)) max(x$bot[ar]) else 0
    .nl_tv(x$top[bt[1L]] <= ap_bot && all(!x$masterE[seq_len(bt[1L] - 1L)]))
  }

  # ---- banden-B (89 p. 76; 24 p. 29) ----------------------------------------------
  bands <- which((d$slash & grepl("C", d$masters) & grepl("B", d$masters) & .nl_has(d$suffix, "t")) |
                   (!is.na(x$lamellae) & x$lamellae > 0))
  bands <- bands[x$top[bands] < 120]
  f$banden_b <- if (length(bands)) .nl_tv(TRUE)
    else if (any(!d$known & x$top < 120)) .nl_tv(NA, c(M_DES, "lamellae_cumulative_cm"))
    else .nl_tv(FALSE)
  f$banden_of_brik <- .nl_or(f$banden_b, f$briklaag_ondergrond)

  # ---- hydromorphic brick soils (89 pp. 79-80, item 10: rust and Mn) -----------
  ee <- which(x$masterE & !d$trans)
  grey <- ifelse(!is.na(x$chroma), x$chroma <= 2, NA)
  grey_let <- is.na(grey) & d$known & .nl_has(d$suffix, "g")
  grey[grey_let] <- TRUE
  E_hydro <- if (!length(ee)) .nl_tv(FALSE) else {
    v <- grey[ee] & x$rust[ee] & x$mn[ee]
    lets <- if (any(grey_let[ee] | x$rust_let[ee])) L18("a grey E with rust (Eg)") else character(0)
    .nl_tv(if (any(v %in% TRUE)) TRUE else if (all(v %in% FALSE)) FALSE else NA, c(M_COL, "redoximorphic_features_pct"), letters = lets)
  }
  bt_all <- which(x$masterB & .nl_has(d$suffix, "t"))
  Bt_hydro <- if (!length(bt_all)) .nl_tv(FALSE) else {
    v <- x$rust[bt_all] & x$mn[bt_all]
    lets <- if (any(x$rust_let[bt_all])) L18("rust mottles in the Bt (g)") else character(0)
    .nl_tv(if (any(v %in% TRUE)) TRUE else if (all(v %in% FALSE)) FALSE else NA, "redoximorphic_features_pct", letters = lets)
  }
  mn_note <- if (!any(x$mn_recorded)) "manganese concretions not recorded (manganiferous_nodules_pct): read as absent (item 10)" else character(0)
  f$hydro_brik <- .nl_and(E_hydro, Bt_hydro)
  f$hydro_brik$notes <- c(f$hydro_brik$notes, mn_note)
  # rust in the E or Bt (steps 44-46; the daalbrik needs rust only, item 10)
  rust_of <- function(rows) {
    if (!length(rows)) return(.nl_tv(FALSE))
    v <- x$rust[rows]
    lets <- if (any(x$rust_let[rows])) L18("rust mottles (g)") else character(0)
    .nl_tv(if (any(v %in% TRUE)) TRUE else if (all(v %in% FALSE)) FALSE else NA, "redoximorphic_features_pct", letters = lets)
  }
  above_bt <- if (length(bt_all)) seq_len(bt_all[1L] - 1L) else integer(0)
  f$hydro_vanaf_bt <- .nl_and(.nl_not(rust_of(above_bt)), rust_of(bt_all))
  f$geen_hydro_e_bt <- .nl_not(rust_of(c(ee, bt_all)))
  # zandbovengrond: sand to deeper than 20 cm (brick soils only; 24 p. 28)
  zr <- 0; zopen <- TRUE
  for (i in seq_len(n)) { if (isTRUE(x$zand[i]) && zopen) zr <- x$bot[i] else { zopen <- FALSE; break } }
  zr_pos <- zr; for (i in seq_len(n)) if (x$top[i] >= zr) { if (!isFALSE(x$zand[i])) zr_pos <- x$bot[i] else break }
  f$zandbovengrond <- .nl_tv(if (!is.na(zr) && zr > 20) TRUE else if (!is.na(zr_pos) && zr_pos <= 20) FALSE else NA, M_TEX)

  # ---- hydromorphic earth and vague soils (89 p. 80; 24 p. 30) ------------------
  ha <- which(x$masterC & .nl_has(d$suffix, "r") & x$top < 80)
  h_a <- .nl_tv(length(ha) > 0, notes = if (length(ha)) "Cr horizon read from the notation")
  if (!length(ha) && any(!d$known & x$top < 80)) h_a <- .nl_tv(NA, M_DES)
  mo80 <- x$moerig[x$top < 80]
  h_d <- .nl_tv(if (any(mo80 %in% TRUE)) TRUE else if (all(mo80 %in% FALSE) && x$gap(0, 80) == 0) FALSE else NA, M_OM)
  # (e) sand, A thinner than 50 cm: no iron coatings under the A
  und <- setdiff(which(x$top >= a_min & !(d$known & d$trans & d$master == "A")), ar)
  rec <- und[!is.na(x$iron[und])]
  h_e <- if (length(rec)) .nl_tv(!x$iron[rec[1L]], letters = if (x$iron_let[rec[1L]]) "item 17: iron coatings read from the letters y and e" else character(0))
         else .nl_tv(NA, c("iron_coatings_nl", M_DES))
  # (f) zavel or klei, A thinner than 50 cm: rust starting within 50 cm in a
  # matrix of chroma 2 or less (or the letter g, item 18)
  r50 <- which(x$top < 50 & !(d$known & d$master == "R"))
  fv <- rep(NA, length(r50)); flet <- rep(FALSE, length(r50))
  for (k in seq_along(r50)) {
    i <- r50[k]
    if (!is.na(x$chroma[i]) && x$chroma[i] > 2) {
      fv[k] <- FALSE
    } else if (isFALSE(x$rust[i])) {
      fv[k] <- FALSE; flet[k] <- x$rust_let[i]
    } else if (isTRUE(x$rust[i])) {
      if (!is.na(x$chroma[i])) { fv[k] <- TRUE; flet[k] <- x$rust_let[i] }
      else if (x$rust_let[i]) { fv[k] <- TRUE; flet[k] <- TRUE }
    }
  }
  h_f <- .nl_tv(if (any(fv %in% TRUE)) TRUE else if (all(fv %in% FALSE) && x$gap(0, 50) == 0) FALSE else NA,
                c(M_COL, "redoximorphic_features_pct"),
                letters = if (any(flet[fv %in% TRUE]) && !any(fv[!flet] %in% TRUE)) L18("rust in a low-chroma matrix within 50 cm (g)")
                          else if (!any(fv %in% TRUE) && any(flet)) L18("no rust in a low-chroma matrix within 50 cm (no g)") else character(0))
  # v0.9.512 (Hugo, 2026-12-11, item 23): "een A dunner dan 50 cm" of
  # criteria (e) and (f) (89 p. 80) is read as "not a dikke A", an A of 50
  # cm or less: the key names the complement of the dikke A (more than 50
  # cm, p. 67) with the same words, "Overige eerdgronden (nl. die met een A
  # dunner dan 50 cm)" (step 9b, p. 106), and so in step 2a (p. 101) and
  # steps 23b and 24b; the reading of 0.9.504, unchanged, now stated
  thinA <- .nl_not(f$dikke_a)
  h_ef <- .nl_or(.nl_and(f$zandgrond, thinA, h_e), .nl_and(.nl_not(f$zandgrond), thinA, h_f))
  f$hydro_eerd_vaag <- .nl_or(h_a, f$niet_gerijpte_ondergrond, f$moerige_bovengrond, h_d, h_ef)

  # ---- moerig material thicker than 40 cm starting between 40 and 80 cm -------
  lm <- which(!(x$moerig %in% FALSE) & x$top >= 40 & x$top <= 80)
  lied <- FALSE; lied_pos <- FALSE
  maybe <- !(x$moerig %in% FALSE)
  for (i in lm) {
    j <- run_end(i, x$moerig %in% TRUE)
    if (isTRUE(x$moerig[i]) && !is.na(x$bot[j]) && x$bot[j] - x$top[i] > 40) lied <- TRUE
    jp <- run_end(i, maybe)
    if (is.na(x$bot[jp]) || x$bot[jp] - x$top[i] > 40 || jp == n) lied_pos <- TRUE
  }
  f$moerig_40_80 <- .nl_tv(if (lied) TRUE else if (!lied_pos) FALSE else NA, c(M_OM, "bottom_cm"))

  # ---- rust starting within 35 cm, interrupted over less than 30 cm ------------
  # (goor / zwarte beek, 89 p. 146; beekvaag / vlakvaag, 24 p. 39, item 4): the
  # rust zone runs from its top to 120 cm or the Cr horizon
  rr <- which(x$rust %in% TRUE)
  cr_top <- if (length(ha <- which(x$masterC & .nl_has(d$suffix, "r")))) x$top[ha[1L]] else 120
  endz <- min(120, cr_top, max(ifelse(is.na(x$bot), x$top, x$bot)))
  beek_lets <- if (any(x$rust_let[x$top < 120])) L18("rust mottles (g)") else character(0)
  if (!length(rr)) {
    f$roest_ondiep <- .nl_tv(if (any(is.na(x$rust[x$top < 35]))) NA else FALSE, "redoximorphic_features_pct", letters = beek_lets)
  } else {
    s0 <- x$top[rr[1L]]
    if (s0 >= 35) {
      f$roest_ondiep <- .nl_tv(if (any(is.na(x$rust[x$top < 35]))) NA else FALSE, "redoximorphic_features_pct", letters = beek_lets)
    } else {
      # the longest stretch without rust between s0 and the end of the zone
      gapmax <- 0; cur <- 0; unknown <- FALSE
      for (i in which(x$top >= s0 & x$top < endz)) {
        if (isTRUE(x$rust[i])) cur <- 0
        else { cur <- cur + (min(ifelse(is.na(x$bot[i]), x$top[i], x$bot[i]), endz) - x$top[i]); if (is.na(x$rust[i])) unknown <- TRUE }
        gapmax <- max(gapmax, cur)
      }
      f$roest_ondiep <- .nl_tv(if (gapmax < 30 && !unknown) TRUE else if (gapmax >= 30) FALSE else NA,
                               "redoximorphic_features_pct", letters = beek_lets)
    }
  }

  # ---- duin and vorst (item 21) --------------------------------------------------
  bw <- which(x$masterB & .nl_has(d$suffix, "w"))
  dune <- grepl("dune|duin|drift|stuif", x$origin)
  # v0.9.512 (Hugo, 2026-12-11, item 11): the Bw is the horizon the text
  # names (89 pp. 38, 159: "de duidelijk bruin gekleurde horizont is een
  # Bw-horizont"); the letter stands in for its brown colour (item 18, grade
  # C) only when no moist colour of the Bw is recorded
  bw_lets <- if (length(bw) && any(is.na(x$val[bw]) | is.na(x$chroma[bw]))) L18("a brown Bw") else character(0)
  bw_note <- if (length(bw) && !length(bw_lets)) "a Bw with its moist colour recorded (89 pp. 38, 159)" else character(0)
  f$vorst <- if (length(bw)) .nl_tv(TRUE, letters = bw_lets, notes = bw_note) else .nl_tv(FALSE)
  f$duin <- if (length(bw)) .nl_tv(FALSE, letters = bw_lets, notes = bw_note)
    else if (any(dune)) .nl_tv(TRUE) else .nl_tv(NA, "layer_origin", notes = "duin or vorst: neither a Bw nor a dune or drift-sand origin is recorded (item 21)")

  f$mineraal <- .nl_and(.nl_not(f$veen), .nl_not(f$moerige_gronden))
  f
}


#' A criterion of the Dutch soil classification
#'
#' The predicate the rule files of \code{nlsc1989} call: one differentiating
#' criterion of De Bakker and Schelling (1989), computed by soilKey's reading
#' of it (\code{system.file("rules", "nlsc1989", "readings.yaml", package =
#' "soilKey")}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param name The criterion (e.g. \code{"veen"}, \code{"podzol_b"},
#'   \code{"minerale_eerdlaag"}).
#' @param negate Whether the class needs the criterion not met.
#' @return A \code{\link{DiagnosticResult}}; its evidence lists the horizon
#'   letters read as colour, ripening or humus-form evidence (\code{letters}).
#' @keywords internal
#' @noRd
criterion_nlsc <- function(pedon, name, negate = FALSE) {
  a <- .nl_analyse(pedon)
  r <- a[[name]]
  if (is.null(r)) {
    return(DiagnosticResult$new(name = name, passed = NA, missing = paste0("diagnostic_", name),
                                notes = sprintf("Unknown Dutch criterion '%s'", name)))
  }
  v <- r$value
  if (isTRUE(negate)) v <- !v
  DiagnosticResult$new(
    name = if (isTRUE(negate)) paste0("not ", name) else name,
    passed = v,
    evidence = list(nl_letters = r$letters, notes = r$notes),
    missing = if (is.na(v)) r$missing else character(0),
    reference = "De Bakker and Schelling (1989), ch. 4 and 6; WOt-technical report 273 (2024), ch. 2",
    notes = if (length(c(r$letters, r$notes))) paste(c(r$letters, r$notes), collapse = "; ") else NA_character_)
}
