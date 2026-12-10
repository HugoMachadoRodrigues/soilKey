# =============================================================================
# v0.9.510 (Hugo, 2026-12-09, ie_sis2014 item 23): the horizon notation of the
# Irish Soil Information System (Simo et al. 2014, STRIVE Technical Report 10,
# pp. 20-28), read for the Irish key (classify_ie_sis2014()).
#
# Masters L, F, H (litter), O (peat: Of, Omf, Oh, Op), A, E, B, C, R and T
# (terric), with transitional pairs (AB, AC, BC, EC) and CG (intensely gleyed,
# the Avery notation). Lower-case letters are suffixes (g gleyed, s, h, t, w,
# x, f, k, p, r, u, a, b, m). A letter in brackets, as in Bw(g), Bs(g) or
# Eb(g), marks gleying too slight for the suffix (pp. 22-25): it is kept apart
# and never read as the suffix. A leading digit is a lithological
# discontinuity (2C); trailing digits are sub-horizons (A1, B2); a slash
# (Eb/Bw) is read by its first part.
#
# The Irish meanings (T terric, CG, Bf the thin iron pan) are read only when
# the site declares the notation (site$designation_system "ie_sis",
# "ie_sis2014", "irish_sis" or "irish"); otherwise the designations are read
# as in the FAO Guidelines, where T and CG are not masters and the f of Bf is
# not an iron pan. Brackets are dropped either way.
# =============================================================================

.IE_MASTERS <- c("L", "F", "H", "O", "A", "E", "B", "C", "R", "T")

# Whether the site declares the Irish notation.
.ie_declared <- function(site) {
  k <- tryCatch(.notation_key(if (is.list(site)) site[["designation_system"]] else NULL),
                error = function(e) NA_character_)
  !is.na(k) && k %in% c("iesis", "iesis2014", "irishsis", "irish")
}

# Parse designations. One row per designation: the first master (`master`),
# all masters in order (`masters`), the lower-case suffix letters sorted
# (`suffix`), the letters in brackets (`weak`), whether the horizon is
# transitional (`trans`), CG (`cg`), the discontinuity number (`disc`, 1 with
# no prefix) and whether the designation could be read (`known`).
.ie_parse_designation <- function(x, declared = TRUE) {
  x <- as.character(x)
  n <- length(x)
  out <- data.frame(master = rep(NA_character_, n), masters = rep(NA_character_, n),
                    suffix = rep("", n), weak = rep("", n), trans = rep(FALSE, n),
                    cg = rep(FALSE, n), disc = rep(NA_integer_, n), known = rep(FALSE, n),
                    stringsAsFactors = FALSE)
  masters_ok <- if (declared) .IE_MASTERS else setdiff(.IE_MASTERS, "T")
  for (i in seq_len(n)) {
    s <- gsub("[[:space:]]+", "", x[i])
    if (is.na(s) || !nzchar(s)) next
    s <- strsplit(s, "/", fixed = TRUE)[[1L]][1L]
    if (is.na(s) || !nzchar(s)) next
    d <- regmatches(s, regexpr("^[0-9]+", s))
    s <- sub("^[0-9]+", "", s)
    weak <- unlist(regmatches(s, gregexpr("\\(([a-z]+)\\)", s)))
    weak <- gsub("[()]", "", weak)
    s <- gsub("\\([^)]*\\)", "", s)
    caps <- regmatches(s, regexpr("^[A-Z]+", s))
    if (!length(caps)) next
    ups <- strsplit(caps, "")[[1L]]
    cg <- FALSE
    if (length(ups) == 2L && identical(ups, c("C", "G"))) {
      if (!declared) next
      cg <- TRUE
      ups <- "C"
    }
    if (!all(ups %in% masters_ok)) next
    lows <- regmatches(s, gregexpr("[a-z]", s))[[1L]]
    out$master[i]  <- ups[1L]
    out$masters[i] <- paste(unique(ups), collapse = "")
    out$suffix[i]  <- paste(sort(unique(lows)), collapse = "")
    out$weak[i]    <- paste(sort(unique(unlist(strsplit(weak, "")))), collapse = "")
    out$trans[i]   <- length(unique(ups)) > 1L
    out$cg[i]      <- cg
    out$disc[i]    <- if (length(d)) as.integer(d) else 1L
    out$known[i]   <- TRUE
  }
  out
}

# Whether each suffix string holds a letter.
.ie_has <- function(suffix, letter) grepl(letter, suffix, fixed = TRUE)
