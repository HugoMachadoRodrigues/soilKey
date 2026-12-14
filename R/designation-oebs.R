# =============================================================================
# v0.9.503 (Hugo, 2026-12-09, at_oebs item 14) -- the horizon notation of the
# Austrian soil classification (OeBS 2000, revised 2011; Heft 79, pp. 15-20).
#
# The OeBS writes P, S, T, H, M, E and Y with other meanings than the German
# KA5 (a P is a perched-water zone, not a Pelosol horizon; a T is peat, not
# Terra; an H is a humified forest layer, not peat), two capitals for a
# transitional horizon (AB, BG), a comma between suffixes (Go,r) and a digit
# before the suffix (A1p). Its notation is therefore read only where
# site$designation_system declares it ("oebs", "OeBS 2011", "AT",
# "Oesterreichische Bodensystematik"...), never by the country or by the shape
# of the symbols. A profile that does not declare it is read by the KA5
# recogniser (.ka5_identify()), and its horizons are mapped to the OeBS ones
# (R/diagnostics-oebs.R).
# =============================================================================

# Declarations of the OeBS notation, as .ka5_declared_key() writes them
# (lower case, umlauts folded, no spaces or punctuation). "bodensystematik"
# alone stays the German one (KA5); "bodensystematik2000" and
# "bodensystematik2011" are the Austrian editions.
.OEBS_DECLARED_RE <- paste0(
  "^((oe|o)bs(2000|2011)?(rev(ision)?2011)?|at|atoebs|austria|austrian[a-z0-9]*|",
  "oesterreich[a-z0-9]*|bodensystematik(2000|2011)[a-z0-9]*|systematischegliederung[a-z0-9]*)$")

# Does a declared key name the OeBS notation?
.oebs_key_is_declared <- function(key) !is.na(key) && grepl(.OEBS_DECLARED_RE, key)

# Does the site declare the OeBS notation?
.oebs_declared <- function(site) .oebs_key_is_declared(.ka5_declared_key(site))

# The vocabulary (inst/rules/oebs2011/horizons.yaml), read once per session.
.oebs_vocab_cache <- new.env(parent = emptyenv())
.oebs_vocabulary <- function() {
  if (!is.null(.oebs_vocab_cache$v)) return(.oebs_vocab_cache$v)
  f <- system.file("rules", "oebs2011", "horizons.yaml", package = "soilKey")
  y <- if (nzchar(f)) yaml::read_yaml(f) else list()
  masters <- vapply(y$masters %||% list(), function(m) as.character(m$code), "")
  bound <- lapply(y$bound_suffixes %||% list(), function(z) as.character(unlist(z)))
  free <- as.character(unlist(y$free_suffixes))
  sfx <- unique(c(free, names(bound)))
  v <- list(masters = masters, bound = bound, free = free,
            suffixes = sfx[order(-nchar(sfx), sfx)])
  .oebs_vocab_cache$v <- v
  v
}

# Split a run of suffix letters into suffixes of the vocabulary, the longest
# first, backtracking where a long one leaves letters no suffix covers
# ("egd" -> e + gd, "hs" -> h + s). NULL when it cannot be split.
.oebs_split_suffixes <- function(s, sfx) {
  if (!nzchar(s)) return(character(0))
  for (k in sfx) {
    if (startsWith(s, k)) {
      rest <- .oebs_split_suffixes(substring(s, nchar(k) + 1L), sfx)
      if (!is.null(rest)) return(c(k, rest))
    }
  }
  NULL
}

# Read one OeBS designation. Returns list(ok, code, caps, suffixes, note):
# `code` is canonical (the capitals, then the suffixes joined by commas:
# "Go,r", "Ae,gd", "Bh,s", "Ytec"); the digits of a subdivision are dropped.
.oebs_parse_one <- function(x) {
  voc <- .oebs_vocabulary()
  out <- list(ok = FALSE, code = NA_character_, caps = NA_character_, suffixes = character(0),
              note = character(0))
  if (length(x) != 1L || is.na(x)) return(out)
  s <- gsub("[[:space:]]", "", as.character(x))
  # a written alternative of two masters (A/B) is the transitional AB
  s <- sub("^([A-Z])/([A-Z])", "\\1\\2", s)
  # a layer numeral before the symbol (II, 2) does not change the horizon
  s <- sub("^(I{1,3}|IV|V|[0-9]+)(?=[A-Z])", "", s, perl = TRUE)
  m <- regmatches(s, regexec("^([A-Z]{1,2})([0-9]*)([a-z,]*)([0-9]*)$", s))[[1L]]
  if (length(m) != 5L) {
    out$note <- sprintf("'%s' is not written in the OeBS notation", x)
    return(out)
  }
  caps <- m[2L]
  if (!all(strsplit(caps, "")[[1L]] %in% voc$masters)) {
    out$note <- sprintf("'%s': %s is not an OeBS master horizon", x, caps)
    return(out)
  }
  parts <- strsplit(m[4L], ",", fixed = TRUE)[[1L]]
  parts <- parts[nzchar(parts)]
  toks <- character(0)
  for (p in parts) {
    sp <- .oebs_split_suffixes(p, voc$suffixes)
    if (is.null(sp)) {
      out$note <- sprintf("'%s': the suffix '%s' is not in the OeBS list (79 p. 19)", x, p)
      return(out)
    }
    toks <- c(toks, sp)
  }
  # a bound suffix on a master it is not permitted on (79 Tab. 3) is noted,
  # not refused: the horizon is still read
  for (k in toks) {
    ok_on <- voc$bound[[k]]
    if (!is.null(ok_on) && !any(strsplit(caps, "")[[1L]] %in% ok_on))
      out$note <- c(out$note, sprintf("'%s': the suffix %s is not permitted on %s (79 Tab. 3)", x, k, caps))
  }
  out$ok <- TRUE
  out$caps <- caps
  out$suffixes <- toks
  out$code <- paste0(caps, paste(toks, collapse = ","))
  out
}

# The capitals and the suffixes of a canonical code.
.oc_caps <- function(x) sub("^([A-Z]+).*$", "\\1", x)
.oc_sfx <- function(x) {
  s <- sub("^[A-Z]+", "", x)
  if (!nzchar(s)) character(0) else strsplit(s, ",", fixed = TRUE)[[1L]]
}

# A KA5 code (as the KA5 recogniser decides it, prefixes and transitions
# included: "ilC", "Ah-Go", "nHr") as an OeBS code, with the facts its
# prefixes carry. v0.9.503 (Hugo, 2026-12-09, at_oebs items 12, 20): the
# KA5 recogniser stands in for the OeBS horizons where the OeBS notation is
# not declared: its Sw is the OeBS P and its Sd the S (79 p. 16), its H the
# peat (T), its O the forest layers F and H, its Pelosol P and Terra T are B
# horizons, its M (colluvium) and E (Esch) humous topsoil, its R a trenched
# (rig) topsoil.
.oebs_from_ka5 <- function(code) {
  flags <- character(0)
  if (length(code) != 1L || is.na(code) || !nzchar(code)) return(list(code = NA_character_, flags = flags))
  parts <- strsplit(code, "-", fixed = TRUE)[[1L]]
  one <- function(p) {
    pre <- sub("^([a-z]*).*$", "\\1", p)
    k <- sub("^[a-z]*", "", p)
    list(pre = strsplit(pre, "")[[1L]], k = k, master = substr(k, 1L, 1L))
  }
  ps <- lapply(parts, one)
  car <- ps[[length(ps)]]
  k <- car$k; rest <- substring(k, 2L)
  pre <- car$pre
  if ("f" %in% pre) flags <- c(flags, "buried")
  if ("r" %in% pre) flags <- c(flags, "relict")
  if ("a" %in% pre) flags <- c(flags, "floodplain")
  if ("s" %in% pre) flags <- c(flags, "slope_water")
  if ("q" %in% pre) flags <- c(flags, "spring_water")
  for (z in c("h", "n", "u")) if (car$master == "H" && z %in% pre) flags <- c(flags, paste0("peat_", z))
  for (z in c("i", "e", "c", "m", "l", "x")) if (car$master == "C" && z %in% pre) flags <- c(flags, paste0("rock_", z))
  oc <- switch(EXPR = car$master,
    "L" = "L",
    "O" = if (grepl("^Oh", k)) "H" else if (grepl("^Ol", k)) "L" else "F",
    "H" = "T",
    "F" = "U",
    "A" = if (grepl("e", rest)) { if (grepl("h", rest)) "Ahe" else "Ae" }
          else if (startsWith(rest, "l")) "Al" else if (startsWith(rest, "p")) "Ap"
          else if (startsWith(rest, "i")) "Ai" else if (startsWith(rest, "a")) "Ag" else "A",
    "B" = if (grepl("t", rest)) "Bt" else if (grepl("h", rest) && grepl("s", rest)) "Bh,s"
          else if (grepl("s", rest)) "Bs" else if (grepl("h", rest)) "Bh" else "Bv",
    "P" = { flags <- c(flags, "pelosol"); "Bv" },
    "T" = { flags <- c(flags, "terra"); "Bv" },
    "S" = if (grepl("d", rest)) "S" else "P",
    "G" = if (grepl("^or", rest)) "Go,r" else if (grepl("^ro", rest)) "Gr,o"
          else if (grepl("o", rest) && grepl("r", rest)) "Go,r" else if (grepl("o", rest)) "Go"
          else if (grepl("r", rest)) "Gr" else "G",
    "C" = if (startsWith(rest, "v")) "Cv" else if (startsWith(rest, "n")) "Cn" else "C",
    "M" = { flags <- c(flags, "colluvial"); "A" },
    "E" = { flags <- c(flags, if (startsWith(rest, "x")) "garden" else "esch"); "A" },
    "R" = "Arig",
    "Y" = "C",
    NA_character_)
  if (is.na(oc)) return(list(code = NA_character_, flags = flags))
  # relocated material (prefix j natural, y artificial): an OeBS Y
  if ("y" %in% pre) { oc <- "Ytec"; flags <- c(flags, "technogenic") }
  else if ("j" %in% pre && car$master %in% c("C", "G", "S", "M")) { oc <- "Ynat"; flags <- c(flags, "placed") }
  else if ("j" %in% pre) flags <- c(flags, "placed")
  # an A part before the carrying symbol (Ah-Go, Ah-Sw): an OeBS
  # transitional horizon (AG, AP, AB)
  if (length(ps) > 1L && any(vapply(ps[-length(ps)], function(z) z$master == "A", NA)) &&
      .oc_caps(oc) %in% c("G", "P", "S", "B")) {
    oc <- paste0("A", oc)
  }
  list(code = oc, flags = unique(flags))
}

# v0.9.512 (Hugo, 2026-12-11, item 17): two letters of a designation that the
# KA5 route loses, read from the designation as written. (a) The plough sign:
# an A written with p (Ap, A1p, 2Ap) stays an Ap, whatever A the recogniser
# read from the data, so the Kultur-Rohboden, Rumpf-Tschernosem and
# Paratschernosem keep their plough sign (79 pp. 46-47, 63; D32, item 6).
# (b) A P written where the notation is not declared is the KA5 Pelosol
# horizon or the OeBS perched-water P (79 p. 16): where the recogniser read
# it as the Pelosol (mapped to Bv), the OeBS P stays a candidate, so the
# horizon is undecided between the two. `k` is ka5_row()'s list(codes,
# flags); `pelosol`: the KA5 reading is (or may be) the Pelosol P.
.oebs_ka5_letters <- function(k, designation, pelosol = FALSE) {
  if (length(designation) != 1L || is.na(designation) || !length(k$codes)) return(k)
  d <- gsub("[[:space:]]", "", as.character(designation))
  d <- sub("^(I{1,3}|IV|V|[0-9]+)(?=[A-Z])", "", d, perl = TRUE)
  if (grepl("^A[0-9]*p", d) && any(k$codes == "A")) {
    k$codes <- unique(ifelse(k$codes == "A", "Ap", k$codes))
    k$flags <- unique(c(k$flags, "plough_written"))
  }
  if (isTRUE(pelosol) && grepl("^P([^A-Z]|$)", d) && !any(grepl("P", .oc_caps(k$codes)))) {
    k$codes <- unique(c(k$codes, "P"))
    k$flags <- unique(c(k$flags, "p_pelosol_or_pseudogley"))
  }
  k
}
