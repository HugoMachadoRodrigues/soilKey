# =============================================================================
# v0.9.509 -- the horizon notation of the Romanian soil taxonomy (Sistemul
# Roman de Taxonomie a Solurilor, SRTS 2012), pp. 19-24 and Table 3.1
# (pp. 43-46), as inst/rules/ro_srts2012/notation.yaml lists it.
#
# Masters O, T (peat; the FAO H), A, E, B, C, R; associated horizons written
# after the master, in capitals (G: Gr reduced, Gox oxidised-reduced; W
# stagnogleic: AG, CGr, BtW) or as lower-case suffixes (sa, sc, na, ac, an,
# aq, z, y, w, g ...); transitions AB, AC, BC, CR and E+B; a prefix b for a
# buried horizon (bBt1) and an Arabic numeral for a lithological
# discontinuity (2C); trailing digits and an apostrophe for repeated
# horizons. Many letters mean something else in the FAO and WRB notation
# (w, v, m, z, y, q, n, o, u, j, f, d; T for peat).
#
# v0.9.509 (Hugo, 2026-12-09, ro_srts2012 item 26, pp. 19-24, 43-46): the
# Romanian meanings are read only when site$designation_system declares the
# notation (ro, srts, srts2012, romanian ...) or, with nothing declared, when
# the designations hold two distinct symbols only the SRTS writes (Gox, Elv,
# Bcp, Amf, Ame, Bpp, Btna, Cca, or an sc or ac suffix), as for the RP 2008;
# never from the country. Both spellings of the residues are accepted (Bvl
# and Bvla, Btl and Btla, El and Elv: p. 44, p. 122).
# =============================================================================

# Values of site$designation_system (lower case, letters and digits only)
# that declare the Romanian notation.
.SRTS_DECLARED_RE <- "^(ro|rou|romania|romanian|srts|srts2003|srts2012|rosrts|rosrts2012|srts2012plus|sistemulromandetaxonomieasolurilor)$"

# Values that declare nothing.
.SRTS_UNDECLARED <- c("", "na", "none", "unknown", "nd", "null", "missing", "notrecorded")

# Suffix tokens of Table 3.1 read left to right, longest first.
.SRTS_TOKENS <- c("tna", "sa", "sc", "na", "ac", "an", "aq", "ai", "ca", "cp", "pp", "hs",
                  "lv", "la", "lm", "lv", "mf", "me", "ml", "ho", "os", "ox", "km", "gl",
                  "gs", "qq", "sq", "sf", "su", "pc", "pl", "li", "pa", "tp", "vm", "iz",
                  "nd", "nt",
                  "a", "b", "d", "e", "f", "g", "h", "j", "k", "l", "m", "n", "o", "p",
                  "q", "r", "s", "t", "u", "v", "w", "x", "y", "z")

# Read the suffix string of one segment into its tokens.
.srts_tokens <- function(s) {
  out <- character(0)
  i <- 1L
  n <- nchar(s)
  while (i <= n) {
    hit <- NA_character_
    for (len in 3:1) {
      if (i + len - 1L > n) next
      t <- substr(s, i, i + len - 1L)
      if (t %in% .SRTS_TOKENS) { hit <- t; break }
    }
    if (is.na(hit)) { i <- i + 1L; next }
    out <- c(out, hit)
    i <- i + nchar(hit)
  }
  out
}

# Parse designations: buried prefix b, discontinuity number, the segments
# (a capital and its lower-case suffix), the master (first capital), the
# masters (all capitals that are not associated G or W), the suffix tokens
# of the first segment, the associated horizons and the tokens of every
# segment. One list per row.
.srts_parse_desig <- function(d) {
  d <- trimws(as.character(d))
  lapply(d, function(s) {
    empty <- list(designation = NA_character_, master = NA_character_, masters = NA_character_,
                  tok = character(0), all_tok = character(0), assoc = character(0),
                  buried = FALSE, disc = 1L, mixed = FALSE, aric = FALSE, segs = character(0))
    if (is.na(s) || !nzchar(s) || s %in% c("NA", "-", "?", "nd")) return(empty)
    out <- empty
    out$designation <- s
    # (A+B)d: horizons mixed by deep loosening (aric, p. 70)
    if (grepl("^\\(?[A-Z]\\+[A-Z]\\)?d", s)) out$aric <- TRUE
    if (grepl("+", s, fixed = TRUE)) out$mixed <- TRUE
    s2 <- gsub("[()+/'\"]", "", s)
    m <- regmatches(s2, regexec("^(b?)([0-9]*)(.*)$", s2))[[1L]]
    out$buried <- nzchar(m[2L])
    if (nzchar(m[3L])) out$disc <- as.integer(m[3L])
    core <- gsub("[0-9]+", "", m[4L])
    segs <- regmatches(core, gregexpr("[A-Z][a-z]*", core))[[1L]]
    if (!length(segs)) return(out)
    out$segs <- segs
    caps <- substr(segs, 1L, 1L)
    sfx <- substring(segs, 2L)
    out$master <- caps[1L]
    # associated horizons: G or W after another segment
    assoc_i <- seq_along(segs) > 1L & caps %in% c("G", "W")
    out$assoc <- segs[assoc_i]
    out$masters <- paste(caps[!assoc_i], collapse = "")
    out$tok <- .srts_tokens(sfx[1L])
    out$all_tok <- unique(unlist(lapply(sfx, .srts_tokens)))
    out
  })
}

# Symbols only the SRTS writes (item 26), per row: a vector of the symbols
# found.
.srts_only_symbols <- function(pp) {
  lapply(pp, function(p) {
    if (is.na(p$master)) return(character(0))
    s <- character(0)
    d <- p$designation
    if (any(grepl("^Gox", c(p$assoc, p$segs)))) s <- c(s, "Gox")
    if (p$master == "E" && "lv" %in% p$tok) s <- c(s, "Elv")
    if (p$master == "B" && "cp" %in% p$tok) s <- c(s, "Bcp")
    if (p$master == "B" && "pp" %in% p$tok) s <- c(s, "Bpp")
    if (p$master == "A" && "mf" %in% p$tok) s <- c(s, "Amf")
    if (p$master == "A" && "me" %in% p$tok) s <- c(s, "Ame")
    if (p$master == "B" && "tna" %in% p$tok) s <- c(s, "Btna")
    if (p$master == "C" && "ca" %in% p$tok) s <- c(s, "Cca")
    if ("sc" %in% p$all_tok) s <- c(s, "sc")
    if ("ac" %in% p$all_tok) s <- c(s, "ac")
    s
  })
}

# Whether a key of site$designation_system (.notation_key()) declares the
# SRTS notation; read by .desg_declared_notation_read() as a notation of
# today.
.srts_key_is_srts <- function(k) !is.na(k) && grepl(.SRTS_DECLARED_RE, k)

# The notation of a profile: srts TRUE (the Romanian meanings are read) or
# FALSE, with the reason.
.srts_notation <- function(pedon) {
  site <- pedon$site %||% list()
  ds <- .notation_key(site$designation_system)
  if (!is.na(ds) && !(ds %in% c(.SRTS_UNDECLARED, .DESG_UNDECLARED))) {
    if (grepl(.SRTS_DECLARED_RE, ds)) return(list(srts = TRUE, why = "declared in site$designation_system"))
    return(list(srts = FALSE, why = sprintf("site$designation_system declares another notation ('%s')", ds)))
  }
  h <- pedon$horizons
  pp <- .srts_parse_desig(h$designation %||% rep(NA_character_, nrow(h)))
  sym <- unique(unlist(.srts_only_symbols(pp)))
  if (length(sym) >= 2L)
    return(list(srts = TRUE, why = sprintf("two or more symbols only the SRTS writes (%s)", paste(sym, collapse = ", "))))
  list(srts = FALSE, why = "no declaration and fewer than two symbols only the SRTS writes (read as FAO)")
}
