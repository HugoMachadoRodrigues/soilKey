# =============================================================================
# China, genetic soil classification: reading labels of GB/T 17296-2009
# (v0.9.507)
#
# v0.9.507 (Hugo, 2026-12-09, cn_genetic item 1): GB/T 17296-2009 gives the
# names and codes of the six levels of the genetic classification (order,
# suborder, great group, subgroup, family, soil species) and no criterion at
# any level (pp. 1-2): it is not a key. soilKey reads its labels, as it reads
# the labels of the older WRB editions (translate_wrb_label()): a code or a
# Chinese name gives the lineage at all six levels from the code table of the
# standard (inst/extdata/cn_genetic/, built by data-raw/cn_genetic_build.py).
# There is no classify_ function and no keying-system entry.
# =============================================================================

.CNG_LEVELS <- c("order", "suborder", "great_group", "subgroup", "family", "species")
.CNG_CODE_LEN <- c(order = 1L, suborder = 2L, great_group = 3L, subgroup = 4L,
                   family = 6L, species = 8L)
.CNG_OTHER <- "\u5176\u4ed6"   # "other": the catch-all species ending in 99

.cng_cache <- new.env(parent = emptyenv())

# The tables, read once per session (UTF-8 files).
.cng_tables <- function() {
  if (!is.null(.cng_cache$t)) return(.cng_cache$t)
  dir <- system.file("extdata", "cn_genetic", package = "soilKey")
  if (!nzchar(dir)) dir <- file.path("inst", "extdata", "cn_genetic")
  rd <- function(f) {
    x <- utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE, encoding = "UTF-8",
                         colClasses = "character", na.strings = character(0))
    for (k in intersect(names(x), c("conditional", "not_subdivided", "other_99", "duplicate_code", "homonym",
                                     "glyph_corrected", "misprint", "uncertain")))
      x[[k]] <- x[[k]] == "TRUE"
    for (k in names(x)) if (is.character(x[[k]])) x[[k]] <- enc2utf8(x[[k]])
    x
  }
  t <- list(codes = rd("gbt17296_2009.csv"), annex = rd("gbt17296_2000_to_2009.csv"),
            corr = rd("greatgroup_correspondence.csv"), variants = rd("variants.csv"),
            hints = rd("name_hints.csv"), aliases = rd("second_survey_aliases.csv"))
  t$idx <- split(seq_len(nrow(t$codes)), t$codes$code)
  .cng_cache$t <- t
  t
}

# Full-width ASCII (U+FF01-FF5E) to ASCII, ideographic space and brackets,
# spaces dropped. A normalisation of the writing, not a tolerance.
.cng_norm <- function(x) {
  x <- enc2utf8(as.character(x))
  vapply(x, function(s) {
    if (is.na(s)) return(NA_character_)
    u <- utf8ToInt(s)
    fw <- u >= 0xFF01L & u <= 0xFF5EL
    u[fw] <- u[fw] - 0xFEE0L
    u[u == 0x3000L] <- 0x20L
    s <- intToUtf8(u)
    gsub("[[:space:]]+", "", s)
  }, character(1), USE.NAMES = FALSE)
}

.cng_edition <- function(x) {
  x <- toupper(gsub("[^0-9A-Za-z]", "", as.character(x)))
  x <- sub("^GBT?17296", "", x)
  ifelse(x %in% c("2009", "09"), "2009", ifelse(x %in% c("2000", "00"), "2000",
         ifelse(is.na(x) | x %in% c("", "NA", "UNKNOWN"), "unknown", NA_character_)))
}

# The lineage of one 2009 row: the code and names at every level above it.
.cng_lineage <- function(code, t) {
  out <- list()
  for (lv in .CNG_LEVELS) {
    n <- .CNG_CODE_LEN[[lv]]
    cc <- if (nchar(code) >= n) substr(code, 1L, n) else NA_character_
    r <- if (is.na(cc)) NULL else t$codes[t$idx[[cc]] %||% integer(0), , drop = FALSE]
    out[[paste0(lv, "_code")]] <- cc
    out[[paste0(lv, "_zh")]] <- if (is.null(r) || !nrow(r)) NA_character_ else
      paste(unique(r$name_zh), collapse = " / ")
    if (!lv %in% c("family", "species"))
      out[[paste0(lv, "_en")]] <- if (is.null(r) || !nrow(r) || !nzchar(r$name_en[1]))
        NA_character_ else r$name_en[1]
  }
  out
}

# One candidate row (a data frame of one row per 2009 class read).
.cng_candidate <- function(code, level, t, name_zh = NULL, flags = character(0),
                           notes = character(0)) {
  r <- t$codes[t$idx[[code]] %||% integer(0), , drop = FALSE]
  if (nrow(r)) {
    fl <- c("not_subdivided", "other_99", "duplicate_code", "homonym", "glyph_corrected",
            "misprint", "uncertain")
    flags <- c(flags, unique(unlist(lapply(fl, function(k) if (any(r[[k]])) k))))
    notes <- c(notes, unique(r$note[nzchar(r$note)]))
  }
  lin <- .cng_lineage(code, t)
  # a code read to a shallower level than written (a user extension) keeps
  # only the lineage of that level
  keep <- seq_len(match(level, .CNG_LEVELS))
  for (lv in setdiff(.CNG_LEVELS, .CNG_LEVELS[keep]))
    for (k in grep(paste0("^", lv, "_"), names(lin), value = TRUE)) lin[[k]] <- NA_character_
  nm <- name_zh %||% if (nrow(r)) paste(unique(r$name_zh), collapse = " / ") else NA_character_
  data.frame(code = substr(code, 1L, .CNG_CODE_LEN[[level]]), level = level, name_zh = nm,
             name_en = if (nrow(r) && nzchar(r$name_en[1])) r$name_en[1] else NA_character_,
             page = if (nrow(r)) paste(unique(r$page), collapse = ", ") else NA_character_,
             flags = paste(unique(flags), collapse = ";"),
             notes = paste(unique(notes[nzchar(notes)]), collapse = "; "),
             as.data.frame(lin, stringsAsFactors = FALSE), stringsAsFactors = FALSE)
}

# Read a code of the 2009 table (items 5, 10).
.cng_read_code09 <- function(code, t, flags = character(0), notes = character(0)) {
  n <- nchar(code)
  lv <- names(.CNG_CODE_LEN)[.CNG_CODE_LEN == n]
  if (!length(lv)) return(list(status = "not_read",
    notes = sprintf("'%s' has %d characters; a code has 1, 2, 3, 4, 6 or 8 (GB/T 17296-2009 pp. 1-2)", code, n)))
  if (code %in% t$codes$code) {
    nms <- unique(t$codes$name_zh[t$codes$code == code])
    # the code printed twice (C2131122, p. 30): one candidate per species
    cand <- do.call(rbind, lapply(nms, function(nm) {
      cc <- .cng_candidate(code, lv, t, name_zh = nm, flags = flags, notes = notes)
      if (length(nms) > 1L) cc[[paste0(lv, "_zh")]] <- nm
      cc
    }))
    return(list(status = "read", cand = cand))
  }
  if (lv == "species") {
    fam <- substr(code, 1L, 6L)
    if (fam %in% t$codes$code) {
      fr <- t$codes[t$codes$code == fam, , drop = FALSE]
      if (substr(code, 7L, 8L) == "99") {
        # v0.9.507 (Hugo, 2026-12-09, cn_genetic item 10): species not listed
        # take the family code + 99, "other ..." (3.3.3, p. 2)
        cand <- .cng_candidate(code, "species", t, name_zh = paste0(.CNG_OTHER, fr$name_zh[1]),
                               flags = c(flags, "other_99", "other_99_not_printed"),
                               notes = c(notes, sprintf("the standard prints no 99 species for family %s; read as its catch-all (3.3.3, p. 2)", fam)))
        cand$species_zh <- cand$name_zh
        return(list(status = "read", cand = cand))
      }
      # v0.9.507 (Hugo, 2026-12-09, cn_genetic item 10): a species code
      # after the listed ones is a user extension (p. II, 3.3.3): the family
      cand <- .cng_candidate(code, "family", t, flags = c(flags, "user_extension"),
                             notes = c(notes, sprintf("species %s is not in the standard: a user extension of family %s, read to the family (p. II, 3.3.3)", code, fam)))
      return(list(status = "user_extension", cand = cand))
    }
  }
  list(status = "not_read", notes = c(notes, sprintf("code %s is not in GB/T 17296-2009", code)))
}

# The nearest class of the 2009 table above a code (for deleted codes).
.cng_ancestor <- function(code, t) {
  for (n in rev(.CNG_CODE_LEN[.CNG_CODE_LEN < nchar(code)])) {
    cc <- substr(code, 1L, n)
    if (cc %in% t$codes$code) return(cc)
  }
  NA_character_
}

# A code of the 2000 edition through Annex A (item 7).
.cng_read_code00 <- function(code, t, edition_note = character(0)) {
  a <- t$annex[t$annex$code_2000 == code & t$annex$change != "renamed", , drop = FALSE]
  if (nrow(a)) {
    a <- a[1, ]
    tab <- sprintf("Annex A Table %s, p. %s", a$table, a$page)
    if (grepl("^moved", a$change)) {
      r <- .cng_read_code09(a$code_2009, t, flags = "moved_2000_2009",
                            notes = c(edition_note, sprintf("2000 code %s (%s) is %s in 2009 (%s)", code,
                                                            a$name_2000, a$code_2009, tab)))
      return(r)
    }
    # v0.9.507 (Hugo, 2026-12-09, cn_genetic item 7): a class deleted or a
    # code cancelled in 2009 gets no invented target; only the classes above
    # it, which the code itself names, are given.
    st <- if (a$change == "deleted_in_2009") "deleted_in_2009" else "code_cancelled"
    anc <- .cng_ancestor(code, t)
    nt <- c(edition_note, sprintf("2000 %s %s (%s): %s in 2009 (%s)%s", a$level, code, a$name_2000,
                                  if (st == "deleted_in_2009") "deleted" else "code cancelled, the class subdivided",
                                  tab, if (st == "deleted_in_2009" && nzchar(a$remark)) paste0("; ", a$remark) else ""))
    if (is.na(anc)) return(list(status = st, notes = nt))
    alv <- names(.CNG_CODE_LEN)[.CNG_CODE_LEN == nchar(anc)]
    cand <- .cng_candidate(anc, alv, t, flags = st, notes = nt)
    cand$code <- code; cand$level <- a$level; cand$name_zh <- a$name_2000; cand$name_en <- NA_character_
    cand$page <- a$page
    return(list(status = st, cand = cand))
  }
  new <- t$annex[t$annex$code_2009 == code & t$annex$change == "new_in_2009", , drop = FALSE]
  if (nrow(new)) {
    return(.cng_read_code09(code, t, flags = "new_in_2009",
      notes = c(edition_note, sprintf("code %s is new in 2009 (Annex A Table %s, p. %s): not a 2000 code; read as the 2009 class",
                                      code, new$table[1], new$page[1]))))
  }
  .cng_read_code09(code, t, notes = edition_note)
}

# Name lookup in the 2009 table (and the 2000 names of Annex A).
.cng_name_rows <- function(nm, t, level = NULL) {
  r <- t$codes[t$codes$name_zh == nm, , drop = FALSE]
  if (!is.null(level)) r <- r[r$level == level, , drop = FALSE]
  r
}

# v0.9.507 (Hugo, 2026-12-09, addendum): a Second Survey name that the
# Third Survey norm for calibrating soil-type names maps to the GB/T
# 17296-2009 name (its Tables 1 to 5, pp. 27-30, partial examples). A
# conditional alias gives its candidates without a default; an alias with
# no target (assigned from the profile) is not read.
.cng_read_alias <- function(nm, t, flags = character(0), notes = character(0), level = NULL) {
  al <- t$aliases[t$aliases$alias == nm, , drop = FALSE]
  # a label of a given level reads only the old names of that level
  if (!is.null(level)) al <- al[al$alias_level == level, , drop = FALSE]
  if (!nrow(al)) return(NULL)
  al <- al[1, ]
  src <- sprintf("alias (Third Survey norm, table %s, p. %s)", al$table, al$page)
  cond <- if (nzchar(al$condition)) paste0(": ", al$condition) else ""
  codes <- strsplit(al$target_codes, ";", fixed = TRUE)[[1]]
  if (!length(codes))
    return(list(status = "not_read", notes = c(notes, sprintf("'%s': %s, no fixed target%s", nm, src, cond))))
  nt <- c(notes, sprintf("'%s' read as %s by the %s%s", nm, gsub(";", " or ", al$target_names, fixed = TRUE),
                         src, cond))
  cand <- do.call(rbind, lapply(codes, function(cc)
    .cng_candidate(cc, names(.CNG_CODE_LEN)[.CNG_CODE_LEN == nchar(cc)], t,
                   flags = c(flags, "alias_third_survey"), notes = nt)))
  list(status = if (length(codes) > 1L) "ambiguous" else "read_alias", cand = cand)
}

.cng_read_name <- function(nm, t, edition, level = NULL, flags = character(0),
                           notes = character(0)) {
  r <- .cng_name_rows(nm, t, level)
  if (nrow(r)) {
    # the zero-padded copies of a class not subdivided (3.3.1) are the class
    # itself: the highest one is read, the copies named
    pad <- r[r$not_subdivided, , drop = FALSE]
    real <- r[!r$not_subdivided, , drop = FALSE]
    if (nrow(real) && nrow(pad)) {
      notes <- c(notes, sprintf("also coded %s (not subdivided, 3.3.1)", paste(pad$code, collapse = ", ")))
      r <- real
    } else if (!nrow(real)) {
      r <- pad[order(nchar(pad$code)), , drop = FALSE][1, , drop = FALSE]
    }
    codes <- unique(r$code)
    cands <- do.call(rbind, lapply(codes, function(cc)
      .cng_candidate(cc, r$level[r$code == cc][1], t, name_zh = nm, flags = flags, notes = notes)))
    st <- if (length(codes) > 1L) "ambiguous" else "read"
    return(list(status = st, cand = cands))
  }
  # a 2000 name (Annex A Tables A.11, A.12; deleted classes, A.4, A.5)
  r00 <- NULL
  a <- t$annex[t$annex$name_2000 == nm & t$annex$change %in% c("renamed", "deleted_in_2009"), , drop = FALSE]
  if (nrow(a)) {
    a <- a[1, ]
    tab <- sprintf("Annex A Table %s, p. %s", a$table, a$page)
    r00 <- if (a$change == "renamed")
      .cng_read_code09(a$code_2009, t, flags = c(flags, "name_2000"),
        notes = c(notes, sprintf("'%s' is the 2000 name of %s, renamed %s in 2009 (%s)", nm,
                                 a$code_2009, a$name_2009, tab)))
    else .cng_read_code00(a$code_2000, t, edition_note = notes)
  }
  ral <- .cng_read_alias(nm, t, flags, notes, level)
  if (is.null(ral)) {
    if (!is.null(r00)) return(r00)
  } else {
    if (is.null(r00)) return(ral)
    # v0.9.507 (Hugo, 2026-12-09, addendum): a 2000 name that is also a
    # Second Survey name of the Third Survey norm (heyu tu) gives both
    if (is.null(r00$cand)) return(ral)
    cc <- rbind(r00$cand, ral$cand)
    return(list(status = if (length(unique(cc$code)) > 1L) "ambiguous" else ral$status, cand = cc,
                notes = c(r00$notes, ral$notes)))
  }
  # "other" + a family name whose 99 species is not printed
  if (startsWith(nm, .CNG_OTHER)) {
    fam <- t$codes[t$codes$level == "family" & t$codes$name_zh == substring(nm, 3L), , drop = FALSE]
    if (nrow(fam) == 1L)
      return(.cng_read_code09(paste0(fam$code, "99"), t, flags = flags, notes = notes))
  }
  list(status = "not_read", notes = notes)
}

# v0.9.507 (Hugo, 2026-12-09, cn_genetic item 8): the spelling variants are
# an explicit list (variants.csv), each use flagged; no generic tolerance.
.cng_variants <- function(nm, t) {
  v <- t$variants
  out <- list()
  cur <- nm
  add <- function(y, why) {
    if (!identical(y, cur)) {
      out[[length(out) + 1L]] <<- list(name = y, note = sprintf("'%s' read as '%s' (%s)", nm, y, why))
      cur <<- y
    }
  }
  chars <- function(x, kind) {
    ch <- v[v$kind == kind, , drop = FALSE]
    u <- strsplit(x, "")[[1]]
    hit <- u %in% ch$written
    u[hit] <- ch$read_as[match(u[hit], ch$written)]
    paste(u, collapse = "")
  }
  # the steps are cumulative, in this order: traditional characters, the
  # alternative characters, a suffix dropped, a whole name written otherwise
  add(chars(cur, "char"), "traditional characters")
  for (i in which(v$kind == "char_alt")) {
    y <- gsub(v$written[i], v$read_as[i], cur, fixed = TRUE)
    add(y, v$basis[i])
  }
  for (i in which(v$kind == "suffix")) {
    if (endsWith(cur, v$written[i]) && nchar(cur) > nchar(v$written[i]))
      add(substr(cur, 1L, nchar(cur) - nchar(v$written[i])), v$basis[i])
  }
  for (i in which(v$kind == "name")) {
    if (grepl(v$written[i], cur, fixed = TRUE) && !grepl(v$read_as[i], cur, fixed = TRUE))
      add(sub(v$written[i], v$read_as[i], cur, fixed = TRUE), v$basis[i])
  }
  # each step's note carries the earlier ones
  if (length(out) > 1L)
    for (k in 2:length(out)) out[[k]]$note <- paste(out[[k - 1L]]$note, out[[k]]$note, sep = "; ")
  out
}

.cng_hints <- function(subgroup_zh, t) {
  if (is.na(subgroup_zh)) return(NA_character_)
  h <- t$hints[vapply(t$hints$word, function(w) grepl(w, subgroup_zh, fixed = TRUE), NA), , drop = FALSE]
  if (!nrow(h)) return(NA_character_)
  paste(sprintf("%s%s", h$property, ifelse(nzchar(h$wrb2022_qualifier),
                                             sprintf(" (WRB 2022 %s)", h$wrb2022_qualifier), "")),
        collapse = "; ")
}

.cng_read_one <- function(label, edition, level, t) {
  x <- .cng_norm(label)
  if (is.na(x) || !nzchar(x)) return(list(status = "not_read", notes = "empty label"))
  ednote <- if (edition == "unknown") "edition not given" else character(0)
  fl <- if (edition == "unknown") "edition_not_given" else character(0)
  # a code: a capital letter A-M (no I) and digits (pp. 1-2)
  if (grepl("^[A-HJ-Ma-hj-m][0-9]*$", x)) {
    code <- toupper(x)
    r <- if (edition == "2000") .cng_read_code00(code, t) else .cng_read_code09(code, t, flags = fl, notes = ednote)
    if (edition == "unknown" && identical(r$status, "not_read") &&
        code %in% t$annex$code_2000) {
      r <- .cng_read_code00(code, t, edition_note = "edition not given; read as a 2000 code (Annex A)")
      if (!is.null(r$cand)) r$cand$flags <- paste(c(r$cand$flags[1], "edition_not_given"), collapse = ";")
    }
    a <- t$annex[t$annex$code_2000 == code & t$annex$change != "renamed", , drop = FALSE]
    if (edition == "2009" && nrow(a) && !code %in% t$codes$code) {
      nt <- sprintf("%s is a 2000 code of Annex A (%s, Table %s): give edition = \"2000\"",
                    code, gsub("_", " ", a$change[1]), a$table[1])
      r$notes <- c(r$notes, nt)
      if (!is.null(r$cand)) r$cand$notes <- paste(c(r$cand$notes[nzchar(r$cand$notes)], nt), collapse = "; ")
    }
    return(r)
  }
  if (grepl("[A-Za-z]", x) && !grepl("[^ -~]", x))
    return(list(status = "not_read", notes = sprintf("'%s' is neither a code nor a Chinese name", x)))
  r <- .cng_read_name(x, t, edition, level, flags = fl, notes = ednote)
  if (!identical(r$status, "not_read")) return(r)
  for (v in .cng_variants(x, t)) {
    r2 <- .cng_read_name(v$name, t, edition, level, flags = c(fl, "variant"), notes = c(ednote, v$note))
    if (!identical(r2$status, "not_read")) {
      if (r2$status == "read") r2$status <- "read_variant"
      return(r2)
    }
  }
  if (length(r$notes) && any(grepl("Third Survey norm", r$notes, fixed = TRUE))) return(r)
  list(status = "not_read", notes = c(ednote, sprintf("'%s' is not a name of GB/T 17296-2009, of its 2000 edition (Annex A) or of the Second Survey aliases", x)))
}

# Collapse the candidates of one label into one row: a level whose code all
# candidates share is filled (names under one code joined with " / "); a
# level where they differ is NA, the candidates kept in attr "candidates".
.cng_collapse <- function(cand) {
  cols <- c("code", "level", "name_zh", "name_en", "page",
            unlist(lapply(.CNG_LEVELS, function(lv)
              c(paste0(lv, "_code"), paste0(lv, "_zh"), if (!lv %in% c("family", "species")) paste0(lv, "_en")))))
  out <- list()
  for (k in cols) {
    v <- unique(cand[[k]][!is.na(cand[[k]])])
    out[[k]] <- if (!length(v)) NA_character_ else paste(v, collapse = if (k %in% c("code", "level", "page")) "; " else " / ")
  }
  for (lv in .CNG_LEVELS) {
    cc <- unique(cand[[paste0(lv, "_code")]])
    if (length(cc) > 1L)
      for (k in grep(paste0("^", lv, "_"), cols, value = TRUE)) out[[k]] <- NA_character_
  }
  if (nrow(cand) > 1L && length(unique(cand$code)) > 1L) {
    out$name_en <- NA_character_
  }
  out
}

#' Read a label of the genetic soil classification of China (GB/T 17296)
#'
#' Reads a code or a Chinese name of the genetic soil classification of China
#' as fixed by the national standard GB/T 17296-2009 (\emph{Classification
#' and codes for Chinese soil}) and gives the class at all six levels (order,
#' suborder, great group, subgroup, family, soil species). The standard
#' defines no class (no horizon, property or threshold): it is a code table,
#' not a key, so soilKey has no \code{classify_} function for it. It reads
#' its labels, as \code{\link{translate_wrb_label}} reads those of the older
#' WRB editions.
#'
#' \strong{Codes} (pp. 1-2): a letter A to M (no I) for the order and one
#' digit each for suborder, great group and subgroup, two for family and
#' soil species (\code{"L1111111"}). A code may be cut at any level
#' (\code{"L111"}, read to the subgroup). Digit 0 marks a class not
#' subdivided (\code{"K20"}, flag \code{not_subdivided}); a species code
#' ending in 99 is the "other" catch-all of its family, read even where the
#' standard prints none. A species code after the listed ones is a user
#' extension (p. II, 3.3.3): it is read to its family, status
#' \code{"user_extension"}. A code whose family is not in the standard is not
#' read. Codes of the 2000 edition are read through Annex A
#' (\code{edition = "2000"}): a species moved to another great group,
#' subgroup or family gets its 2009 code; a class deleted in 2009, or a code
#' cancelled because the class was subdivided, gets no target, only the
#' classes above it (status \code{"deleted_in_2009"} or
#' \code{"code_cancelled"}).
#'
#' \strong{Names}: the Chinese name at any level, in simplified characters,
#' as Table 1 prints it; full-width letters, digits and brackets and spaces
#' are normalised. Names of the 2000 edition renamed in 2009 (Annex A
#' Tables A.11, A.12) are read and flagged \code{name_2000}. Spelling
#' variants are read only from an explicit list (\code{variants.csv}:
#' traditional characters, the great group \code{G21} written without its
#' bracket), status \code{"read_variant"}; there is no generic tolerance of
#' misspellings. A name used at two levels (a homonym, such as the subgroup
#' C112 and the soil species C2111411) gives every candidate, status
#' \code{"ambiguous"}, unless \code{level} is given; the lineage columns are
#' then filled only where the candidates agree, the candidates being in the
#' attribute \code{"candidates"}. The code C2131122, printed twice in the
#' standard (p. 30), gives both species, flagged \code{duplicate_code}.
#'
#' \strong{Second Survey names}: an old county-level name that the Third
#' National Soil Survey's norm for calibrating soil-type names maps to a
#' GB/T 17296-2009 name (its Tables 1 to 5, partial examples; e.g. the old
#' alpine meadow soil to the felty soils M11) is read through the table
#' \code{second_survey_aliases.csv}, status \code{"read_alias"}, flagged
#' \code{alias_third_survey}, the note naming the table and page. An alias
#' whose target depends on the profile or the region gives its candidates
#' without a default (status \code{"ambiguous"}); one assigned from the
#' profile alone is not read. With \code{level}, only old names of that
#' level (in the old classification) are read as aliases.
#'
#' \strong{English names} are given for orders, suborders and great groups
#' (working translations, to be replaced by those of a published source) and
#' for the subgroups composed from them (\code{"Typic red earths"}); families
#' and soil species keep their Chinese names, which are local vernacular
#' names.
#'
#' \strong{Correspondence}: the great group has columns for its WRB 2022 and
#' CST 2001 candidates (\code{greatgroup_correspondence.csv}). They are empty
#' until a published source is in hand (Shi et al. 2010 for WRB; a CST
#' cross-reference table): no candidate is guessed. \code{name_hints} names
#' what the subgroup name itself says (salinity, gleying, a bleached
#' horizon ...), inferred from the name. With \code{pedon}, the profile is classified in
#' CST 2001 and WRB 2022 and \code{compatible_cst2001} and
#' \code{compatible_wrb2022} say whether the result is among the candidates;
#' with no candidate, or a result the key leaves undecided, the answer is
#' \code{"not tested"}, never \code{"not compatible"}.
#'
#' Since v0.9.507 (decisions of 2026-12-09).
#'
#' @param label Character vector of codes or Chinese names. If missing and
#'   \code{pedon} is given, the site columns \code{reference_cn_genetic_code}
#'   or \code{reference_cn_genetic} of each pedon are read.
#' @param edition Edition of the labels: \code{"2009"} (default),
#'   \code{"2000"}, or \code{"unknown"} (labels of 1998 or of the survey
#'   volumes: names read as 2009 ones, flagged \code{edition_not_given});
#'   one value or one per label. With \code{pedon} and no \code{edition},
#'   the site column \code{reference_cn_genetic_edition} is used when set.
#' @param level Optional level of the labels (\code{"order"},
#'   \code{"suborder"}, \code{"great_group"}, \code{"subgroup"},
#'   \code{"family"}, \code{"species"}), to resolve a name used at two levels.
#' @param pedon Optional \code{\link{PedonRecord}} (one label) or list of
#'   them, one per label.
#' @return A data frame, one row per label: \code{label}, \code{edition},
#'   \code{status} (\code{"read"}, \code{"read_variant"}, \code{"read_alias"},
#'   \code{"ambiguous"},
#'   \code{"user_extension"}, \code{"deleted_in_2009"},
#'   \code{"code_cancelled"}, \code{"not_read"}), \code{code} (the 2009
#'   code, candidates separated by "; "), \code{level}, \code{name_zh},
#'   \code{name_en}, \code{page} (printed page of the standard),
#'   \code{n_candidates}, \code{ambiguous}, then for each level
#'   \code{<level>_code}, \code{<level>_zh} and, to the subgroup,
#'   \code{<level>_en}; \code{wrb2022_candidates}, \code{wrb2022_default},
#'   \code{cst2001_candidates}, \code{cst2001_default},
#'   \code{correspondence_source} (\code{"none yet"} until filled),
#'   \code{name_hints}, \code{flags} and \code{notes}. With \code{pedon}
#'   also \code{soilkey_cst2001}, \code{soilkey_wrb2022},
#'   \code{compatible_cst2001} and \code{compatible_wrb2022}. The attribute
#'   \code{"candidates"} holds, for each label, the data frame of its
#'   candidates with their full lineage.
#' @seealso \code{\link{translate_wrb_label}}, \code{\link{classify_cst2001}};
#'   the tables and their sources in
#'   \code{system.file("extdata", "cn_genetic", "README.md", package = "soilKey")}.
#' @examples
#' x <- translate_cn_genetic_label(c("L1111111", "L111", "K20", "A11"))
#' x[, c("label", "status", "level", "name_zh", "great_group_en", "subgroup_en")]
#' # a homonym: the subgroup C112 and the soil species C2111411
#' h <- translate_cn_genetic_label("\u8910\u7ea2\u571f")
#' h[, c("status", "code", "n_candidates")]
#' attr(h, "candidates")[[1]][, c("code", "level", "great_group_zh")]
#' # a 2000 code moved to another great group in 2009 (Annex A, Table A.8)
#' translate_cn_genetic_label("H2121519", edition = "2000")[, c("code", "notes")]
#' @export
translate_cn_genetic_label <- function(label, edition = c("2009", "2000", "unknown"),
                                       level = NULL, pedon = NULL) {
  if (!is.null(pedon)) {
    if (inherits(pedon, "PedonRecord")) pedon <- list(pedon)
  }
  if (missing(label)) {
    if (is.null(pedon)) rlang::abort("Give `label`, or `pedon` with a reference_cn_genetic_code or reference_cn_genetic site column.")
    label <- vapply(pedon, function(p) {
      s <- p$site
      as.character(s$reference_cn_genetic_code %||% s$reference_cn_genetic %||% NA_character_)
    }, character(1))
    if (missing(edition)) {
      ed_site <- vapply(pedon, function(p) as.character(p$site$reference_cn_genetic_edition %||% "2009"),
                        character(1))
      edition <- ed_site
    }
  }
  if (missing(edition) && is.null(pedon)) edition <- "2009"
  if (identical(edition, c("2009", "2000", "unknown"))) edition <- "2009"
  label <- as.character(label)
  n <- length(label)
  if (!n) return(data.frame())
  if (!length(edition) %in% c(1L, n)) rlang::abort("`edition` must have one value or one per label.")
  ed <- rep_len(.cng_edition(edition), n)
  if (anyNA(ed))
    rlang::abort(sprintf("Unknown edition(s): %s. Use \"2009\", \"2000\" or \"unknown\".",
                         paste(unique(rep_len(as.character(edition), n)[is.na(ed)]), collapse = ", ")))
  if (!is.null(level)) {
    level <- match.arg(level, .CNG_LEVELS)
  }
  if (!is.null(pedon)) {
    if (length(pedon) == 1L && n > 1L) pedon <- rep(pedon, n)
    if (length(pedon) != n) rlang::abort("`pedon` must have one PedonRecord per label.")
  }
  t <- .cng_tables()
  rows <- vector("list", n)
  cands <- vector("list", n)
  for (i in seq_len(n)) {
    r <- .cng_read_one(label[i], ed[i], level, t)
    cand <- r$cand
    base <- list(label = label[i], edition = ed[i], status = r$status)
    if (is.null(cand) || !nrow(cand)) {
      col <- .cng_collapse(.cng_candidate("A", "order", t))
      col[] <- NA_character_
      rows[[i]] <- c(base, col, list(n_candidates = 0L, ambiguous = FALSE,
                                     flags = "", notes = paste(unique(r$notes), collapse = "; ")))
      cands[[i]] <- NULL
      next
    }
    col <- .cng_collapse(cand)
    ncand <- nrow(cand)
    fl <- unique(unlist(strsplit(cand$flags, ";", fixed = TRUE)))
    nt <- unique(c(unlist(strsplit(cand$notes, "; ", fixed = TRUE)), r$notes))
    nt <- nt[!is.na(nt) & nzchar(nt)]
    amb <- length(unique(cand$code)) > 1L
    if (amb) {
      fl <- c(fl, "ambiguous")
      nt <- c(nt, sprintf("'%s' names %d classes (%s): give `level` to choose", label[i],
                          length(unique(cand$code)), paste(sprintf("%s %s", cand$level, cand$code), collapse = ", ")))
    }
    rows[[i]] <- c(base, col, list(n_candidates = ncand, ambiguous = amb,
                                   flags = paste(fl[nzchar(fl)], collapse = ";"),
                                   notes = paste(nt, collapse = "; ")))
    cands[[i]] <- cand
  }
  df <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  df$n_candidates <- as.integer(df$n_candidates)
  df$ambiguous <- as.logical(df$ambiguous)
  # v0.9.507 (Hugo, 2026-12-09, cn_genetic items 2, 4): the correspondence
  # is kept at the great group; its candidate columns stay empty until a
  # published source is in hand (no guess)
  gg <- t$corr[match(df$great_group_code, t$corr$code), , drop = FALSE]
  blank <- function(x) ifelse(is.na(x) | !nzchar(x), NA_character_, x)
  df$wrb2022_candidates <- blank(gg$wrb2022_candidates)
  df$wrb2022_default <- blank(gg$wrb2022_default)
  df$cst2001_candidates <- blank(gg$cst2001_candidates)
  df$cst2001_default <- blank(gg$cst2001_default)
  df$correspondence_source <- ifelse(is.na(df$great_group_code), NA_character_,
                                     ifelse(is.na(gg$source) | !nzchar(gg$source), "none yet", gg$source))
  # v0.9.507 (Hugo, 2026-12-09, cn_genetic item 2): the subgroup name as a
  # hint, inferred from the name
  df$name_hints <- vapply(df$subgroup_zh, .cng_hints, character(1), t = t, USE.NAMES = FALSE)
  front <- c("label", "edition", "status", "code", "level", "name_zh", "name_en", "page",
             "n_candidates", "ambiguous")
  df <- df[, c(front, setdiff(names(df), c(front, "flags", "notes")), "flags", "notes")]
  if (!is.null(pedon)) {
    # v0.9.507 (Hugo, 2026-12-09, cn_genetic item 3): the label is set
    # against soilKey's own classes; an undecided result or an empty
    # correspondence is "not tested", never "not compatible"
    one <- function(p, f) {
      w <- tryCatch(f(p, on_missing = "silent"), error = function(e) NULL)
      if (is.null(w)) return(list(top = NA_character_, all = character(0)))
      lv <- tryCatch(w$levels$name, error = function(e) NULL)
      list(top = as.character(w$rsg_or_order %||% NA_character_),
           all = unique(c(as.character(w$rsg_or_order %||% character(0)), lv)))
    }
    cs <- lapply(pedon, one, f = classify_cst2001)
    wr <- lapply(pedon, one, f = classify_wrb2022)
    df$soilkey_cst2001 <- vapply(cs, function(x) x$top, character(1))
    df$soilkey_wrb2022 <- vapply(wr, function(x) x$top, character(1))
    comp <- function(res, cand) {
      mapply(function(r, cc) {
        if (is.na(cc) || is.na(r$top)) return("not tested")
        cc <- trimws(strsplit(cc, ";", fixed = TRUE)[[1]])
        if (any(tolower(r$all) %in% tolower(cc))) "compatible" else "not compatible"
      }, res, cand, USE.NAMES = FALSE)
    }
    df$compatible_cst2001 <- comp(cs, df$cst2001_candidates)
    df$compatible_wrb2022 <- comp(wr, df$wrb2022_candidates)
  }
  attr(df, "candidates") <- cands
  df
}
