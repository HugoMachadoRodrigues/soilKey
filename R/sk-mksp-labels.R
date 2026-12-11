# =============================================================================
# Slovakia, Morphogenetic Soil Classification System (MKSP 2014): reading
# labels (v0.9.508)
#
# v0.9.508 (Hugo, 2026-12-09, sk_mksp items 1-3): the criteria of MKSP 2014
# (SPS 2014, 2nd revised edition) are not in hand, so there is no key, no
# classify_ function and no keying-system entry. soilKey reads its labels:
# the names of the 14 groups, 24 types, their subtypes and the mandatory
# variety as listed by Saksa & Fulajtar (2017, Table 1, pp. 65-71), with the
# WRB 2015 names those authors propose (a published but unofficial
# correspondence), converted to WRB 2022 with the edition tables of
# translate_wrb_label() (0.9.501). Labels and codes of the 2000 edition
# (MKSP 2000, sections 5.1-5.2, pp. 31-37) are read and mapped to 2014 where
# the two lists allow. Tables in inst/extdata/sk_mksp/ (built by
# data-raw/sk_mksp_tables.py and data-raw/sk_mksp_wrb2022.R).
# =============================================================================

.SKM_EDITIONS <- c("2014", "2000", "unknown")
.skm_cache <- new.env(parent = emptyenv())

# v0.9.508 (Hugo, 2026-12-09, sk_mksp item 10): names are matched without
# diacritics and without the gender ending of the subtype.
# Slovak (and Czech) letters to ASCII, upper and lower case; the en dash of
# "humusovo-zelezity" to a hyphen. A normalisation of the writing.
.SKM_FROM <- paste0("\u00e1\u00e4\u010d\u010f\u00e9\u00ed\u013a\u013e\u0148\u00f3\u00f4",
                    "\u0155\u0161\u0165\u00fa\u00fd\u017e\u011b\u0159\u016f",
                    "\u00c1\u00c4\u010c\u010e\u00c9\u00cd\u0139\u013d\u0147\u00d3\u00d4",
                    "\u0154\u0160\u0164\u00da\u00dd\u017d\u011a\u0158\u016e")
.SKM_TO <- "aacdeillnoorstuyzeruAACDEILLNOORSTUYZERU"

.skm_ascii <- function(x) chartr(.SKM_FROM, .SKM_TO, gsub("\u2013", "-", enc2utf8(as.character(x)), fixed = TRUE))
.skm_key <- function(x) tolower(.skm_ascii(x))
# a subtype or variety word without its gender ending (modalna / modalny /
# modalne are one subtype written for a feminine, masculine or neuter type)
.skm_stem <- function(x) sub("[aye]$", "", .skm_key(x))

# Labels exported in Windows-1250 and read as Latin-1 show C-caron as E-grave
# and l-caron as 3/4 (as the text layer of MKSP 2000 does): such labels are
# recoded before reading, flagged.
.skm_recode <- function(x) {
  bad <- "[\u00e8\u00c8\u00be\u00bc\u00ef\u00cf\u00f2\u00d2\u00e5\u00c5\u009a\u009e\u008a\u008e\u009d]"
  if (is.na(x) || !grepl(bad, x)) return(list(x = x, recoded = FALSE))
  y <- tryCatch(iconv(iconv(x, "UTF-8", "latin1"), "CP1250", "UTF-8"), error = function(e) NA)
  if (is.na(y)) return(list(x = x, recoded = FALSE))
  list(x = y, recoded = TRUE)
}

.skm_tables <- function() {
  if (!is.null(.skm_cache$t)) return(.skm_cache$t)
  dir <- system.file("extdata", "sk_mksp", package = "soilKey")
  if (!nzchar(dir)) dir <- file.path("inst", "extdata", "sk_mksp")
  rd <- function(f) {
    x <- utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE, encoding = "UTF-8",
                         colClasses = "character", na.strings = character(0))
    for (k in names(x)) x[[k]] <- enc2utf8(x[[k]])
    for (k in intersect(names(x), c("wrb2022_ambiguous", "wrb2022_inferred", "wrb2022_unresolved")))
      x[[k]] <- x[[k]] == "TRUE"
    x
  }
  t <- list(cls = rd("mksp2014.csv"), wrb = rd("mksp2014_wrb.csv"), m00 = rd("mksp2000.csv"))
  cl <- t$cls
  cl$group_key <- .skm_key(cl$group_sk)
  cl$type_key <- .skm_key(cl$type_sk)
  cl$sub_stem <- ifelse(nzchar(cl$subtype_sk), .skm_stem(cl$subtype_sk), "")
  cl$var_stem <- ifelse(nzchar(cl$variety_sk), .skm_stem(cl$variety_sk), "")
  t$cls <- cl
  m <- t$m00
  m$group_key <- .skm_key(m$group_sk)
  m$type_key <- .skm_key(m$type_sk)
  m$sub_stem <- ifelse(nzchar(m$subtype_sk), .skm_stem(m$subtype_sk), "")
  t$m00 <- m
  .skm_cache$t <- t
  t
}

.skm_edition <- function(x) {
  x <- tolower(gsub("[^0-9A-Za-z]", "", as.character(x)))
  x <- sub("^mksp", "", x)
  ifelse(x %in% c("2014", "14"), "2014", ifelse(x %in% c("2000", "00"), "2000",
         ifelse(is.na(x) | x %in% c("", "na", "unknown"), "unknown", NA_character_)))
}

# One reading: the 2014 class (or several), status, flags, notes.
.skm_res <- function(status, ids = character(0), flags = character(0), notes = character(0),
                     variety = NA_character_, code = NA_character_) {
  list(status = status, ids = ids, flags = flags, notes = notes, variety = variety, code = code)
}

# --- names -------------------------------------------------------------------

# Split a name label into words; "humusovo-zelezity" (or with a space) is one.
.skm_words <- function(x) {
  k <- .skm_key(x)
  k <- gsub("humusovo[- ]+zelezit", "humusovo-zelezit", k)
  w <- unlist(strsplit(k, "[[:space:],;()]+"))
  w[nzchar(w)]
}

# Read the words of a 2014 name: group, or type [subtype] [variety].
.skm_read_name14 <- function(w, t) {
  cl <- t$cls
  ti <- which(w %in% unique(cl$type_key[cl$level == "type"]))
  if (!length(ti)) {
    gi <- which(w %in% c(unique(cl$group_key[cl$level == "group"]), "hydromorfnych"))
    if (!length(gi)) return(NULL)
    g <- w[gi[1]]
    nt <- character(0); fl <- character(0)
    # v0.9.508 (Hugo, 2026-12-09, sk_mksp item 8): Table 1 (p. 69) prints
    # "hygromorfnych"; MKSP 2000 (p. 32) and SF 2017 p. 63 "hydromorfnych"
    if (g == "hydromorfnych") {
      g <- "hygromorfnych"
      fl <- "name_variant"
      nt <- "'hydromorfnych' (MKSP 2000; SF 2017 p. 63) read as the group printed 'hygromorfnych' in SF 2017 Table 1"
    }
    id <- cl$class_id[cl$level == "group" & cl$group_key == g]
    rest <- w[-gi[1]]
    rest <- rest[!rest %in% c("skupina", "pod", "pody")]
    if (length(rest)) nt <- c(nt, sprintf("words not read: %s", paste(rest, collapse = " ")))
    return(.skm_res("read", id, fl, nt))
  }
  ty <- w[ti[1]]
  before <- w[seq_len(ti[1] - 1L)]
  after <- w[-seq_len(ti[1])]
  id <- cl$class_id[cl$level == "type" & cl$type_key == ty]
  nt <- character(0); fl <- character(0); var <- NA_character_
  subs <- cl[cl$level == "subtype" & cl$type_key == ty, , drop = FALSE]
  vars <- cl[cl$level == "variety" & cl$type_key == ty, , drop = FALSE]
  # v0.9.508 (Hugo, 2026-12-09, sk_mksp item 10): the subtype and variety
  # follow the type in MKSP; an adjective written before it (as ordinary
  # Slovak does, "hnedozemna cernozem") is read too, flagged word_order
  words <- c(after, before)
  pos <- c(rep("after", length(after)), rep("before", length(before)))
  used <- logical(length(words))
  sub_id <- character(0)
  for (i in seq_along(words)) {
    s <- sub("[aye]$", "", words[i])
    if (!length(sub_id) && s %in% subs$sub_stem) {
      sub_id <- subs$class_id[subs$sub_stem == s][1]; used[i] <- TRUE
    } else if (is.na(var) && s %in% vars$var_stem) {
      var <- vars$class_id[vars$var_stem == s][1]; used[i] <- TRUE
    }
  }
  if (any(used & pos == "before")) {
    fl <- c(fl, "word_order")
    nt <- c(nt, "a subtype or variety written before the type, read as if after it")
  }
  # a subtype word of another type is a 2000 subtype or a typo: not read
  left <- words[!used & pos == "after"]
  if (length(left)) nt <- c(nt, sprintf("words not read: %s", paste(left, collapse = " ")))
  b <- words[!used & pos == "before"]
  b <- b[!b %in% c(unique(cl$group_key), "skupina", "pod", "pody", "hydromorfnych")]
  if (length(b)) nt <- c(nt, sprintf("words before the type not read: %s", paste(b, collapse = " ")))
  .skm_res("read", if (length(sub_id)) sub_id else id, fl, nt, variety = var)
}

# Read a 2000 name: group, or type [subtype], mapped to 2014 (mksp2000.csv).
.skm_read_name00 <- function(w, t) {
  m <- t$m00
  ti <- which(w %in% unique(m$type_key[m$level == "type"]))
  if (!length(ti)) {
    gi <- which(w %in% unique(m$group_key[m$level == "group"]))
    if (!length(gi)) return(NULL)
    r <- m[m$level == "group" & m$group_key == w[gi[1]], , drop = FALSE]
    rest <- w[-gi[1]]
    rest <- rest[!rest %in% c("skupina", "pod", "pody")]
    nt <- if (length(rest)) sprintf("words not read: %s", paste(rest, collapse = " ")) else character(0)
    return(.skm_map00(r, t, nt))
  }
  ty <- w[ti[1]]
  after <- w[-seq_len(ti[1])]
  before <- w[seq_len(ti[1] - 1L)]
  words <- c(after, before)
  pos <- c(rep("after", length(after)), rep("before", length(before)))
  subs <- m[m$level == "subtype" & m$type_key == ty, , drop = FALSE]
  r <- m[m$level == "type" & m$type_key == ty, , drop = FALSE]
  used <- logical(length(words))
  for (i in seq_along(words)) {
    s <- sub("[aye]$", "", words[i])
    if (s %in% subs$sub_stem) { r <- subs[subs$sub_stem == s, , drop = FALSE][1, ]; used[i] <- TRUE; break }
  }
  fl <- if (any(used & pos == "before")) "word_order" else character(0)
  nt <- c(if (length(fl)) "a subtype written before the type, read as if after it",
          if (any(!used & pos == "after")) sprintf("words not read (2000 varieties and forms are not mapped): %s",
                                                   paste(words[!used & pos == "after"], collapse = " ")),
          if (any(!used & pos == "before")) sprintf("words before the type not read: %s",
                                                    paste(words[!used & pos == "before"], collapse = " ")))
  .skm_map00(r, t, nt, fl)
}

# A row of mksp2000.csv to its 2014 reading.
.skm_map00 <- function(r, t, notes = character(0), flags = character(0)) {
  r <- r[1, ]
  pg <- sprintf("MKSP 2000 p. %s", r$page)
  lab <- trimws(paste(r$type_sk, r$subtype_sk))
  if (!nzchar(lab)) lab <- paste("group", r$group_letter, r$group_sk)
  cand <- strsplit(r$candidates_2014, ";", fixed = TRUE)[[1]]
  if (r$change == "subtype_not_in_2014") {
    # v0.9.508 (Hugo, 2026-12-09, sk_mksp item 6): a 2000 subtype
    # absent from the 2014 list gets no invented target; read to its type
    return(.skm_res("subtype_not_in_2014", cand, c(flags, "mksp2000", "subtype_not_in_2014"),
                    c(notes, sprintf("2000 subtype %s (%s, %s) is not in the 2014 list (SF 2017 Table 1); read to the type",
                                     r$code_2000, lab, pg)), code = r$code_2000))
  }
  if (r$change == "split" && length(cand) > 1L)
    return(.skm_res("ambiguous", cand, c(flags, "mksp2000", "group_split"),
                    c(notes, sprintf("2000 group %s (%s): %s", r$group_letter, pg, r$note)), code = r$code_2000))
  nt <- sprintf("MKSP 2000 %s %s (%s, code %s) read as the 2014 class of the same name", r$level, lab, pg, r$code_2000)
  if (nzchar(r$note)) nt <- paste0(nt, "; ", r$note)
  .skm_res("read_2000", cand, c(flags, "mksp2000", if (r$change != "same_name") r$change),
           c(notes, nt), code = r$code_2000)
}

# --- codes -------------------------------------------------------------------

# A code of MKSP 2000 (sections 5.2, 5.3): two letters for the type, one
# letter per subtype (case matters: g pseudoglejova, G glejova), then variety
# and form letters, then "/" or a space and the substrate and texture.
.skm_read_code <- function(x, t) {
  m <- t$m00
  tp <- m[m$level == "type", , drop = FALSE]
  head <- sub("[[:space:]].*$", "", x)
  tail <- trimws(substring(x, nchar(head) + 1L))
  parts <- strsplit(head, "/", fixed = TRUE)[[1]]
  core <- parts[1]
  extra <- c(if (length(parts) > 1L) paste(parts[-1], collapse = "/"), if (nzchar(tail)) tail)
  tc <- toupper(.skm_ascii(substr(core, 1L, 2L)))
  r <- tp[toupper(.skm_ascii(tp$code_2000)) == tc, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  rest <- substring(core, 3L)
  notes <- character(0)
  if (nzchar(rest)) {
    l1 <- substr(rest, 1L, 1L)
    subs <- m[m$level == "subtype" & m$type_sk == r$type_sk, , drop = FALSE]
    let <- substring(subs$code_2000, nchar(r$code_2000) + 1L)
    hit <- subs[let == l1, , drop = FALSE]
    fl <- character(0)
    if (!nrow(hit)) {
      hit <- subs[.skm_ascii(let) == .skm_ascii(l1), , drop = FALSE]
      if (nrow(hit) > 1L) {
        ids <- unique(unlist(lapply(seq_len(nrow(hit)), function(i)
          .skm_map00(hit[i, , drop = FALSE], t)$ids)))
        return(.skm_res("ambiguous", ids, c("mksp2000", "code_ascii"),
                        sprintf("letter '%s' of %s stands for %s (2000 codes %s): give the letter with its diacritic",
                                l1, r$code_2000, paste(hit$subtype_sk, collapse = " or "),
                                paste(hit$code_2000, collapse = ", ")), code = core))
      }
      if (nrow(hit)) fl <- "code_ascii"
    }
    if (!nrow(hit))
      return(.skm_res("not_read", flags = "mksp2000",
                      notes = sprintf("'%s' is not a subtype letter of %s %s in MKSP 2000 (p. %s)",
                                      l1, r$code_2000, r$type_sk, r$page)))
    if (nchar(rest) > 1L)
      notes <- c(notes, sprintf("letters after the subtype not read: '%s' (variety, form or a combined subtype; MKSP 2000 p. 38, notes 1 and 3)",
                                substring(rest, 2L)))
    r <- hit[1, , drop = FALSE]
    if (length(extra)) notes <- c(notes, sprintf("not read: '%s' (substrate, texture or variety)", paste(extra, collapse = " ")))
    return(.skm_map00(r, t, notes, fl))
  }
  if (length(extra)) notes <- c(notes, sprintf("not read: '%s' (substrate, texture or variety)", paste(extra, collapse = " ")))
  .skm_map00(r, t, notes)
}

# --- one label ------------------------------------------------------------------

.skm_read_one <- function(label, edition, t) {
  if (is.na(label) || !nzchar(trimws(label))) return(.skm_res("not_read", notes = "empty label"))
  rc <- .skm_recode(trimws(label))
  x <- gsub("[[:space:]]+", " ", rc$x)
  fl0 <- c(if (rc$recoded) "recoded_cp1250", if (edition == "unknown") "edition_not_given")
  nt0 <- c(if (rc$recoded) sprintf("'%s' read as '%s' (Windows-1250 text read as Latin-1)", label, x),
           if (edition == "unknown") "edition not given")
  add <- function(r) {
    r$flags <- unique(c(fl0, r$flags)); r$notes <- c(nt0, r$notes); r
  }
  # a code: two capital letters of a type code, then subtype letters; a word
  # that is not a code (GLEJ) is read as a name
  code_r <- NULL
  if (grepl("^[A-Z\u010c]{2}[^[:space:]/]{0,6}([/[:space:]].*)?$", x)) {
    r <- .skm_read_code(x, t)
    if (!is.null(r) && r$status == "not_read") {
      code_r <- r
      r <- NULL
    }
    if (!is.null(r)) {
      if (edition %in% c("2014", "unknown")) {
        # v0.9.508 (Hugo, 2026-12-09, sk_mksp item 5): the codes of
        # MKSP 2014 are not in hand (SF 2017 prints none); a code is read
        # with the MKSP 2000 list (pp. 33-37)
        r$flags <- unique(c(r$flags, "code_read_as_2000"))
        r$notes <- c(r$notes, "the MKSP 2014 codes are not in hand; the code is read with the MKSP 2000 list (pp. 33-37)")
      }
      return(add(r))
    }
  }
  w <- .skm_words(x)
  if (edition == "2000") {
    r <- .skm_read_name00(w, t)
    if (!is.null(r)) return(add(r))
    r <- .skm_read_name14(w, t)
    if (!is.null(r)) {
      r$flags <- c(r$flags, "not_a_2000_name")
      r$notes <- c(r$notes, "not a name of MKSP 2000; read as a name of MKSP 2014")
      return(add(r))
    }
  } else {
    r <- .skm_read_name14(w, t)
    # a 2014 type with a subtype word of 2000 only (Kambizem rubifikovana)
    if (!is.null(r) && any(grepl("^words (before the type )?not read", r$notes))) {
      r0 <- .skm_read_name00(w, t)
      if (!is.null(r0) && r0$status == "subtype_not_in_2014") {
        r0$notes <- c(r0$notes, if (edition == "2014") "a name of MKSP 2000, not of MKSP 2014")
        return(add(r0))
      }
    }
    if (!is.null(r)) return(add(r))
    r <- .skm_read_name00(w, t)
    if (!is.null(r)) {
      if (edition == "2014") r$notes <- c(r$notes, "a name of MKSP 2000, not of MKSP 2014")
      return(add(r))
    }
  }
  if (!is.null(code_r)) return(add(code_r))
  add(.skm_res("not_read", notes = sprintf("'%s' is neither a name nor a code of MKSP 2014 or MKSP 2000", x)))
}

# The correspondence rows of a class: its own, or the nearest class above
# with a proposal (variety -> subtype -> type -> group).
.skm_corr <- function(id, variety, t) {
  chain <- c(if (!is.na(variety)) variety, id)
  cl <- t$cls[match(id, t$cls$class_id), ]
  if (cl$level == "subtype") chain <- c(chain, .skm_key(cl$type_sk))
  if (cl$level %in% c("subtype", "type")) chain <- c(chain, sprintf("G%02d", as.integer(cl$group_no)))
  chain <- unique(chain)
  skipped <- character(0)
  for (k in chain) {
    r <- t$wrb[t$wrb$class_id == k & t$wrb$source == "sf2017_table1", , drop = FALSE]
    if (nrow(r) && any(nzchar(r$wrb2015))) {
      r <- r[nzchar(r$wrb2015), , drop = FALSE]
      ty <- if (cl$level %in% c("type", "subtype")) .skm_key(cl$type_sk) else NA
      pr <- t$wrb[t$wrb$class_id %in% ty & t$wrb$source == "sf2017_prose", , drop = FALSE]
      return(list(rows = rbind(r, pr), level = t$cls$level[match(k, t$cls$class_id)], skipped = skipped))
    }
    if (nrow(r)) skipped <- c(skipped, k)
  }
  list(rows = t$wrb[0, ], level = NA_character_, skipped = skipped)
}

#' Read a label of the Slovak soil classification (MKSP 2014 and 2000)
#'
#' Reads a name or a code of the Morphogenetic Soil Classification System of
#' Slovakia (\emph{Morfogeneticky klasifikacny system pod Slovenska}, MKSP)
#' and gives the class (group, type, subtype, mandatory variety) of the
#' edition in force, MKSP 2014 (SPS, 2nd revised edition), with the WRB names
#' proposed for it. The criteria of MKSP 2014 are not in hand, so soilKey has
#' no key and no \code{classify_} function for it: it reads labels, as
#' \code{translate_cn_genetic_label()} and the WRB edition reader do.
#'
#' \strong{Classes}: the 14 groups, 24 types, their subtypes and the
#' "mandatory (one) variety" of MKSP 2014 as listed by Saksa and Fulajtar
#' (2017, Table 1, pp. 65-71). A name is written as in Slovak: the type,
#' then the subtype and the variety (\code{"Kambizem modalna nasytena"}),
#' with or without diacritics; the gender ending of a subtype does not
#' matter; a subtype written before the type, as ordinary Slovak does
#' (\code{"hnedozemna cernozem"}), is read too, flagged \code{word_order}.
#' A group may be named alone (\code{"kambickych"}).
#'
#' \strong{MKSP 2000} (\code{edition = "2000"}): names and codes of the
#' previous edition (Saly et al. 2000, sections 5.1-5.2, pp. 31-37) are read
#' and mapped to the 2014 class of the same name. A 2000 subtype that the
#' 2014 list no longer has (the rubified subtypes, Kambizem podzolova, three
#' Cernozem subtypes, Antrozem modalna and prekryvna) gets no invented target:
#' it is read to its type, status \code{"subtype_not_in_2014"}. The 2000
#' group of anthropic soils, split in 2014, gives both 2014 groups, status
#' \code{"ambiguous"}. Varieties and forms of 2000 are not mapped.
#'
#' \strong{Codes}: two letters for the type (\code{"KM"}; the C-caron of
#' Cernozem and Ciernica may be written C, \code{"CM"}) and one letter for the subtype, case sensitive
#' (\code{"PGg"} is not \code{"PGG"}). Only the MKSP 2000 codes are in hand
#' (SF 2017 prints none): a code is always read with the 2000 list, flagged
#' \code{code_read_as_2000} when the edition is 2014. The three types new in
#' 2014 (Umbrizem, Hortizem, Technozem) and the new subtypes have no code.
#' Letters after the subtype (variety, form or a combined subtype) and the
#' substrate and texture after a space or "/" are not read, with a note.
#'
#' \strong{Correspondence}: the WRB 2015 names of Saksa and Fulajtar (2017),
#' a paper by two authors of the Slovak soil institute, not the official
#' table of MKSP 2014, which the 2014 book itself holds (p. 56); the authors
#' say it gives only the most representative analogies (p. 64). Names
#' printed as alternatives ("Arenosol/Regosol") are kept as alternatives,
#' each with the condition the prose gives (pp. 57-64); two candidates named
#' in the prose only (Fluvizem: Calcisols, Regosols; Pararendzina: Cambisols)
#' are flagged \code{prose}. Each name is converted to WRB 2022 with the
#' edition correspondence of soilKey 0.9.501 (as
#' \code{translate_wrb_label(..., from = "2015")}), stored in the table.
#' The correspondence comes from the deepest level read that has a
#' proposal: the variety, else the subtype, else the type, else the group
#' (a "-" in the table means the authors found no WRB equivalent).
#'
#' With \code{pedon}, the profile is classified in WRB 2022 and
#' \code{compatible_wrb2022} says whether its group is among the candidates;
#' with no candidate or no group from the key the answer is
#' \code{"not tested"}, never \code{"not compatible"}.
#'
#' Since v0.9.508 (decisions of 2026-12-09).
#'
#' @param label Character vector of names or codes. If missing and
#'   \code{pedon} is given, the site column \code{reference_sk_mksp} of each
#'   pedon is read.
#' @param edition Edition of the labels: \code{"2014"} (default),
#'   \code{"2000"} or \code{"unknown"} (read as 2014, then as 2000; flagged
#'   \code{edition_not_given}); one value or one per label. With \code{pedon}
#'   and no \code{edition}, the site column \code{reference_sk_mksp_edition}
#'   is used when set.
#' @param pedon Optional \code{\link{PedonRecord}} (one label) or list of
#'   them, one per label.
#' @return A data frame, one row per label: \code{label}, \code{edition},
#'   \code{status} (\code{"read"}, \code{"read_2000"},
#'   \code{"subtype_not_in_2014"}, \code{"ambiguous"}, \code{"not_read"}),
#'   \code{level} (\code{"group"}, \code{"type"}, \code{"subtype"}),
#'   \code{class_id}, \code{group_sk}, \code{type_sk}, \code{subtype_sk},
#'   \code{variety_sk}, \code{code_2000}, \code{new_in_2014},
#'   \code{page_sf2017}, \code{correspondence_level}, \code{wrb2015} (the
#'   proposals as printed), \code{wrb2022_names} (the WRB 2022 names of the
#'   alternatives, "; "), \code{wrb2022_rsg} (their groups),
#'   \code{wrb2022_rsg_candidates} (every 2022 group the old names can stand
#'   for), \code{n_alternatives}, \code{correspondence_source},
#'   \code{flags} and \code{notes}. With \code{pedon} also
#'   \code{soilkey_wrb2022} and \code{compatible_wrb2022}. The attribute
#'   \code{"correspondence"} holds, for each label, the rows of the
#'   correspondence table used (one per WRB alternative, with its condition,
#'   page and conversion notes).
#' @references Saksa, M., Fulajtar, E. (2017). Porovnanie Morfogenetickeho
#'   klasifikacneho systemu pod Slovenska (2014) a Svetovej referencnej bazy
#'   pre podne zdroje (2015). \emph{Vedecke prace VUPOP} 39: 53-73.
#'
#'   Saly, R. et al. (2000). \emph{Morfogeneticky klasifikacny system pod
#'   Slovenska. Bazalna referencna taxonomia.} VUPOP, Bratislava.
#' @seealso \code{translate_cn_genetic_label()}; the tables and their
#'   sources in
#'   \code{system.file("extdata", "sk_mksp", "README.md", package = "soilKey")}.
#' @examples
#' x <- translate_sk_mksp_label(c("Kambizem modalna", "Pseudoglej", "Umbrizem"))
#' x[, c("label", "status", "level", "type_sk", "wrb2022_rsg")]
#' # an MKSP 2000 code and a 2000 subtype the 2014 list no longer has
#' translate_sk_mksp_label(c("KMg", "KMr"), edition = "2000")[, c("status", "class_id")]
#' # the alternatives and their conditions
#' y <- translate_sk_mksp_label("Regozem modalna")
#' attr(y, "correspondence")[[1]][, c("wrb2015", "wrb2022_name", "condition")]
#' @export
translate_sk_mksp_label <- function(label, edition = c("2014", "2000", "unknown"),
                                    pedon = NULL) {
  if (!is.null(pedon) && inherits(pedon, "PedonRecord")) pedon <- list(pedon)
  ed_missing <- missing(edition)
  if (missing(label)) {
    if (is.null(pedon)) rlang::abort("Give `label`, or `pedon` with a reference_sk_mksp site column.")
    label <- vapply(pedon, function(p) as.character(p$site$reference_sk_mksp %||% NA_character_),
                    character(1))
    if (ed_missing)
      edition <- vapply(pedon, function(p) as.character(p$site$reference_sk_mksp_edition %||% "2014"),
                        character(1))
  }
  if (identical(edition, c("2014", "2000", "unknown"))) edition <- "2014"
  label <- as.character(label)
  n <- length(label)
  if (!n) return(data.frame())
  if (!length(edition) %in% c(1L, n)) rlang::abort("`edition` must have one value or one per label.")
  ed <- rep_len(.skm_edition(edition), n)
  if (anyNA(ed))
    rlang::abort(sprintf("Unknown edition(s): %s. Use \"2014\", \"2000\" or \"unknown\".",
                         paste(unique(rep_len(as.character(edition), n)[is.na(ed)]), collapse = ", ")))
  if (!is.null(pedon)) {
    if (length(pedon) == 1L && n > 1L) pedon <- rep(pedon, n)
    if (length(pedon) != n) rlang::abort("`pedon` must have one PedonRecord per label.")
  }
  t <- .skm_tables()
  rows <- vector("list", n)
  corr <- vector("list", n)
  na <- NA_character_
  for (i in seq_len(n)) {
    r <- .skm_read_one(label[i], ed[i], t)
    ids <- unique(r$ids)
    base <- list(label = label[i], edition = ed[i], status = r$status, level = na, class_id = na,
                 group_sk = na, type_sk = na, subtype_sk = na, variety_sk = na,
                 code_2000 = if (is.na(r$code)) na else r$code, new_in_2014 = NA,
                 page_sf2017 = na, correspondence_level = na, wrb2015 = na, wrb2022_names = na,
                 wrb2022_rsg = na, wrb2022_rsg_candidates = na, n_alternatives = 0L,
                 correspondence_source = na)
    flags <- r$flags; notes <- r$notes
    cr <- NULL
    if (length(ids)) {
      cl <- t$cls[match(ids, t$cls$class_id), , drop = FALSE]
      one <- function(k) { v <- unique(cl[[k]][nzchar(cl[[k]])]); if (length(v)) paste(v, collapse = " / ") else na }
      base$level <- paste(unique(cl$level), collapse = " / ")
      base$class_id <- paste(ids, collapse = "; ")
      base$group_sk <- one("group_sk"); base$type_sk <- one("type_sk")
      base$subtype_sk <- one("subtype_sk")
      if (is.na(base$code_2000)) base$code_2000 <- one("code_2000")
      base$new_in_2014 <- if (nrow(cl) == 1L && nzchar(cl$new_in_2014)) cl$new_in_2014 == "TRUE" else NA
      base$page_sf2017 <- one("page_sf2017")
      if (!is.na(r$variety)) {
        base$variety_sk <- t$cls$variety_sk[match(r$variety, t$cls$class_id)]
        base$class_id <- paste(base$class_id, r$variety, sep = "; ")
      }
      if (length(ids) > 1L && r$status != "ambiguous") r$status <- base$status <- "ambiguous"
      cs <- lapply(ids, .skm_corr, variety = if (length(ids) == 1L) r$variety else NA, t = t)
      cr <- do.call(rbind, lapply(cs, `[[`, "rows"))
      lv <- unique(unlist(lapply(cs, `[[`, "level")))
      sk <- unique(unlist(lapply(cs, `[[`, "skipped")))
      if (length(sk))
        notes <- c(notes, sprintf("no WRB name proposed for %s (printed '-'); the class above is used", paste(sk, collapse = ", ")))
      if (nrow(cr)) {
        # v0.9.508 (Hugo, 2026-12-09, sk_mksp item 4): alternatives
        # stay alternatives; no default among them
        tab <- cr[cr$source == "sf2017_table1", , drop = FALSE]
        base$correspondence_level <- paste(lv[!is.na(lv)], collapse = " / ")
        base$wrb2015 <- paste(unique(tab$wrb2015_printed), collapse = "; ")
        base$wrb2022_names <- paste(unique(cr$wrb2022_name[nzchar(cr$wrb2022_name)]), collapse = "; ")
        base$wrb2022_rsg <- paste(unique(cr$wrb2022_rsg[nzchar(cr$wrb2022_rsg)]), collapse = "; ")
        cand <- unique(trimws(unlist(strsplit(cr$wrb2022_rsg_candidates, ";", fixed = TRUE))))
        base$wrb2022_rsg_candidates <- paste(cand[nzchar(cand)], collapse = "; ")
        base$n_alternatives <- nrow(cr)
        base$correspondence_source <- "Saksa & Fulajtar 2017, Table 1 (unofficial); WRB 2015 -> 2022 by the soilKey 0.9.501 edition tables"
        if (nrow(cr) > 1L) flags <- c(flags, "alternatives")
        if (any(cr$source == "sf2017_prose")) flags <- c(flags, "prose")
        if (any(cr$wrb2022_unresolved)) flags <- c(flags, "wrb2022_unresolved")
        if (any(cr$wrb2022_inferred)) flags <- c(flags, "wrb2022_inferred")
        if (any(nzchar(cr$read_note) & grepl("misprint", cr$read_note))) flags <- c(flags, "misprint_read")
      } else {
        base$correspondence_source <- "none proposed"
      }
    }
    rows[[i]] <- c(base, list(flags = paste(unique(flags[nzchar(flags)]), collapse = ";"),
                              notes = paste(unique(notes[!is.na(notes) & nzchar(notes)]), collapse = "; ")))
    corr[i] <- list(cr)
  }
  df <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  df$n_alternatives <- as.integer(df$n_alternatives)
  df$new_in_2014 <- as.logical(df$new_in_2014)
  if (!is.null(pedon)) {
    w <- lapply(pedon, function(p) tryCatch(classify_wrb2022(p, on_missing = "silent"), error = function(e) NULL))
    df$soilkey_wrb2022 <- vapply(w, function(x) if (is.null(x)) NA_character_ else
      as.character(x$rsg_or_order %||% NA_character_), character(1))
    df$compatible_wrb2022 <- mapply(function(s, cc) {
      if (is.na(s) || is.na(cc) || !nzchar(cc)) return("not tested")
      cc <- trimws(strsplit(cc, ";", fixed = TRUE)[[1]])
      if (tolower(s) %in% tolower(cc)) "compatible" else "not compatible"
    }, df$soilkey_wrb2022, df$wrb2022_rsg_candidates, USE.NAMES = FALSE)
  }
  attr(df, "correspondence") <- corr
  df
}
