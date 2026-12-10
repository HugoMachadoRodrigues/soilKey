# =============================================================================
# v0.9.502 -- the horizon notation of the Polish soil classification
# (Systematyka gleb Polski, 6th ed., 2019; SGP6), pp. 19-22 and the field
# guide of the annex (pp. A17-A21).
#
# The notation is close to the FAO one: masters O, M (muck), L (limnic), A,
# E, B, C, G, R (W is water above the soil); an Arabic prefix for a
# lithogenic discontinuity (2Bt); transitions run together (AB, AE) or
# mixed with a slash (E/B); suffixes after the master. Several suffixes mean
# different things by master (a on O = sapric peat, on C or R = artefacts; l
# on O = litter, in Btl = lamellae, on L = muck; m on L = lake marl, else
# cementation), and some differ from other notations soilKey reads (g is
# stagnic and gg groundwater gley; o is the red of a rubik; u on A is muck;
# v on B is the rusty sand; M and L are not the KA5 colluvium and litter).
#
# v0.9.502 (Hugo, 2026-12-09, pl_sgp6 item 9): the Polish meanings are read
# when site$designation_system declares the notation (pl_sgp6, sgp, sgp6,
# ptg, systematyka gleb polski) or, with nothing declared, when a
# designation carries a sign only the Polish notation writes (the suffix
# gg, Lc, Ll, Lm, Au, Bo, Ofh, a pl suffix, @, ^, #); a profile that also
# carries a sign only another notation writes (a KA5 master, a lower-case
# prefix, an H master, ss or j) is mixed and its Polish-only readings stay
# undecided. Never from the country. The meanings the Polish notation shares
# with the FAO one (A, E, B, C, R, Ap, Bt, Bs, Bh, k, x, Oi, Oe, Oa, b) are
# read under any notation.
# =============================================================================

# Values of site$designation_system (lower-cased, all but letters and digits
# dropped) that declare the Polish notation.
.SGP6_DECLARED_RE <- "^(pl)?(sgp[0-9]*|ptg[0-9]*|systematykaglebpolski[0-9]*|polish|polska)$"

# Values that declare nothing.
.SGP6_UNDECLARED <- c("", "na", "none", "unknown", "nd", "null", "missing", "notrecorded")

# The masters of the Polish notation (H is not one: it is the FAO 1990 peat).
.SGP6_MASTERS <- c("O", "M", "L", "A", "E", "B", "C", "G", "R", "W")

# Parse designations into their parts: the discontinuity number (1 when not
# written), the masters (in order), the suffix letters and symbols, and
# whether the horizon is buried (a b suffix). A designation that cannot be
# read has NA masters.
.sgp6_parse_desig <- function(d) {
  n <- length(d)
  d <- trimws(as.character(d))
  d[!nzchar(d) | d %in% c("NA", "na", "-", "?", "nd")] <- NA_character_
  prefix <- rep(1L, n); masters <- rep(NA_character_, n); suffix <- rep("", n)
  lower_prefix <- rep(FALSE, n)
  for (i in seq_len(n)) {
    s <- d[i]
    if (is.na(s)) next
    m <- regmatches(s, regexec("^([0-9]*)([a-z]*)([A-Z](?:/?[A-Z])*)([a-z@^#']*)[0-9]*['\"]?[0-9]*$", s, perl = TRUE))[[1L]]
    if (!length(m)) next
    if (nzchar(m[2L])) prefix[i] <- as.integer(m[2L])
    lower_prefix[i] <- nzchar(m[3L])
    masters[i] <- gsub("/", "", m[4L], fixed = TRUE)
    suffix[i] <- m[5L]
  }
  first <- substr(masters, 1L, 1L)
  first[is.na(masters)] <- NA_character_
  # suffix tokens of two letters first, so that gg, fh, pl, ca, cs are not
  # read as their letters
  rest <- suffix
  tok <- function(p) {
    hit <- grepl(p, rest, fixed = TRUE)
    rest <<- gsub(p, "", rest, fixed = TRUE)
    hit
  }
  gg <- tok("gg"); fh <- tok("fh"); pl <- tok("pl"); ca <- tok("ca"); cs <- tok("cs")
  has <- function(ch) grepl(ch, rest, fixed = TRUE)
  data.frame(
    designation = d, prefix = prefix, masters = masters, master = first,
    suffix = suffix, lower_prefix = lower_prefix,
    gg = gg, g = has("g"), fh = fh, pl = pl, ca = ca, cs = cs,
    a = has("a"), b = has("b"), c = has("c"), d = has("d"), e = has("e"), f = has("f"),
    h = has("h"), i = has("i"), k = has("k"), l = has("l"), m = has("m"), n = has("n"),
    o = has("o"), p = has("p"), q = has("q"), r = has("r"), s = has("s"), t = has("t"),
    u = has("u"), v = has("v"), w = has("w"), x = has("x"), y = has("y"), z = has("z"),
    hash = has("#"), at = has("@"), caret = has("^"),
    stringsAsFactors = FALSE)
}

# Signs only the Polish notation writes (item 9), per row.
.sgp6_polish_sign <- function(p) {
  m <- p$masters
  p$gg | p$pl | p$hash | p$at | p$caret |
    (!is.na(m) & m == "L" & (p$c | p$l | p$m)) |
    (!is.na(m) & m == "A" & p$u) |
    (!is.na(m) & m == "B" & p$o) |
    (!is.na(m) & m == "O" & p$fh)
}

# Signs only another notation writes, per row: a master the Polish notation
# does not have (H, the KA5 S, P, T, Y and others), a lower-case prefix
# (KA5, RP), the USDA ss or the CSSC j.
.sgp6_foreign_sign <- function(p) {
  m <- p$masters
  bad_master <- !is.na(m) & vapply(strsplit(ifelse(is.na(m), "", m), ""), function(z)
    any(!(z %in% .SGP6_MASTERS)), NA)
  bad_master | p$lower_prefix | grepl("ss", p$suffix, fixed = TRUE) | grepl("j", p$suffix, fixed = TRUE)
}

# The notation of a profile: pl TRUE (the Polish meanings are read), FALSE
# (another notation), NA (mixed: the Polish-only readings stay undecided);
# with the reason.
.sgp6_notation <- function(pedon) {
  site <- pedon$site %||% list()
  h <- pedon$horizons
  ds <- tolower(gsub("[^A-Za-z0-9]", "", as.character(unlist(site$designation_system %||% NA_character_))[1L]))
  if (!is.na(ds) && !(ds %in% .SGP6_UNDECLARED)) {
    if (grepl(.SGP6_DECLARED_RE, ds)) return(list(pl = TRUE, why = "declared in site$designation_system"))
    return(list(pl = FALSE, why = sprintf("site$designation_system declares another notation ('%s')", ds)))
  }
  p <- .sgp6_parse_desig(h$designation %||% rep(NA_character_, nrow(h)))
  pol <- any(.sgp6_polish_sign(p) & !is.na(p$masters))
  forn <- any(.sgp6_foreign_sign(p) & !is.na(p$designation))
  if (pol && forn) return(list(pl = NA, why = "signs of the Polish notation and of another one (mixed)"))
  if (pol) return(list(pl = TRUE, why = "a sign only the Polish notation writes"))
  list(pl = FALSE, why = "no sign of the Polish notation (read as FAO)")
}

# A reading that holds only in the Polish notation: TRUE where `ev` and the
# notation is Polish, undecided where `ev` and the profile is mixed, FALSE
# otherwise.
.sgp6_pl_only <- function(ev, pl) {
  ev <- ev %in% TRUE
  if (isTRUE(pl)) ev else if (is.na(pl)) ifelse(ev, NA, FALSE) else rep(FALSE, length(ev))
}
