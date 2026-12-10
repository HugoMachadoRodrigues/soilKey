# =============================================================================
# v0.9.504 (Hugo, 2026-12-09, nl_bodem item 18): the Dutch horizon notation of
# De Bakker and Schelling (1989, pp. 60-64) as used in the field handbook of
# 2024 (WOt-technical report 273, pp. 23-26), read for the Dutch key
# (classify_nlsc1989()).
#
# Masters O, A, E, B, C, R; lower-case suffixes a (man-made raising), b
# (buried), c (concretions), e (deferrified: no iron coatings), f and l (O
# kinds), g (rust mottles), h (humus: unworked A, illuvial humus in a B), i
# (half ripened or less, zavel or klei C only), j (jarosite), p (ploughed or
# reworked), r (fully reduced), s (sesquioxides), t (clay illuviation), u
# (not specified), w (homogenised B, structured C) and y (iron coatings).
# A leading digit is a lithological discontinuity (1 is the uppermost
# material); two masters make a transitional horizon (AC, EB, BC) and a slash
# a mixed one (A/B/Cp, C/Bt). Trailing digits are subdivisions.
# =============================================================================

.NL_MASTERS <- c("O", "A", "E", "B", "C", "R")

# Parse Dutch designations. One row per designation: the first master
# (`master`), all masters in order (`masters`), the lower-case letters sorted
# (`suffix`), whether the horizon is mixed (`slash`) or transitional
# (`trans`), the discontinuity number (`disc`, 1 with no prefix), buried
# (`buried`) and whether the designation could be read (`known`). A
# designation with a capital letter outside the six masters is not read.
.nl_parse_designation <- function(x) {
  x <- as.character(x)
  n <- length(x)
  out <- data.frame(master = rep(NA_character_, n), masters = rep(NA_character_, n),
                    suffix = rep("", n), slash = rep(FALSE, n), trans = rep(FALSE, n),
                    disc = rep(NA_integer_, n), buried = rep(FALSE, n), known = rep(FALSE, n),
                    stringsAsFactors = FALSE)
  for (i in seq_len(n)) {
    s <- gsub("[[:space:]]+", "", x[i])
    if (is.na(s) || !nzchar(s)) next
    d <- regmatches(s, regexpr("^[0-9]+", s))
    parts <- strsplit(sub("^[0-9]+", "", s), "/", fixed = TRUE)[[1L]]
    parts <- sub("^[0-9]+", "", parts[nzchar(parts)])
    if (!length(parts)) next
    ups <- lapply(parts, function(p) regmatches(p, gregexpr("[A-Z]", p))[[1L]])
    if (!length(ups[[1L]]) || !all(unlist(ups) %in% .NL_MASTERS)) next
    lows <- unique(unlist(lapply(parts, function(p) regmatches(p, gregexpr("[a-z]", p))[[1L]])))
    out$master[i]  <- ups[[1L]][1L]
    out$masters[i] <- paste(unique(unlist(ups)), collapse = "")
    out$suffix[i]  <- paste(sort(lows), collapse = "")
    out$slash[i]   <- length(parts) > 1L
    out$trans[i]   <- length(ups[[1L]]) > 1L
    out$disc[i]    <- if (length(d)) as.integer(d) else 1L
    out$buried[i]  <- "b" %in% lows
    out$known[i]   <- TRUE
  }
  out
}

# Whether each suffix string holds a letter.
.nl_has <- function(suffix, letter) grepl(letter, suffix, fixed = TRUE)
