# =============================================================================
# WRB edition correspondence: legacy WRB labels -> WRB 2022 (v0.9.501)
#
# v0.9.501 (Hugo, 2026-12-09, corr items 1-9): the tables of
# inst/extdata/wrb_correspondence/ (built by
# data-raw/wrb_correspondence_build.py from the step tables of each pair of
# consecutive editions) translate a name of WRB 1998, 2006, 2007, 2014 or 2015
# into the WRB 2022 names it can stand for. They are not keys.
# =============================================================================

.WRBC_EDITIONS <- c("1998", "2006", "2007", "2014", "2015")
.WRBC_FREE_SPECIFIERS <- c("Amphi", "Ano", "Bathy", "Endo", "Epi", "Kato",
                           "Panto", "Poly", "Supra", "Thapto")
# Order of the WRB 2022 key (Ch 4), used when several readings of the old name
# point to different groups: a soil keys out at the first group it meets.
.WRBC_KEY_ORDER <- c("HS", "AT", "TC", "CR", "LP", "SN", "VR", "SC", "GL", "AN",
                     "PZ", "PT", "PL", "ST", "NT", "FR", "CH", "KS", "PH", "UM",
                     "DU", "GY", "CL", "RT", "AC", "LX", "AL", "LV", "CM", "FL",
                     "AR", "RG")

.wrbc_cache <- new.env(parent = emptyenv())

# The tables, read once per session.
.wrbc_tables <- function() {
  if (!is.null(.wrbc_cache$t)) return(.wrbc_cache$t)
  dir <- system.file("extdata", "wrb_correspondence", package = "soilKey")
  if (!nzchar(dir)) dir <- file.path("inst", "extdata", "wrb_correspondence")
  rd <- function(f) {
    x <- utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE,
                         colClasses = "character", na.strings = character(0))
    for (k in intersect(names(x), c("is_default", "ambiguous", "inferred",
                                     "inferred_from_isis", "unresolved", "unique")))
      x[[k]] <- x[[k]] == "TRUE"
    x
  }
  t <- list(rsg = rd("direct_rsg.csv"), qual = rd("direct_qualifier.csv"),
            resolvers = rd("resolvers.csv"), aliases = rd("aliases.csv"),
            codes = rd("codes.csv"))
  t$rsg$key <- paste(t$rsg$from_edition, tolower(t$rsg$from_name))
  t$qual$key <- paste(t$qual$from_edition, tolower(t$qual$from_name))
  t$qual22 <- unique(t$qual$to_name[nzchar(t$qual$to_name)])
  t$rsg22 <- unique(t$rsg[, c("to_name", "to_code")])
  .wrbc_cache$t <- t
  t
}

# "2006", 2006, "WRB06", "WRB 2006" -> "2006"; anything else -> NA.
.wrbc_edition <- function(x) {
  x <- toupper(gsub("[^0-9A-Za-z]", "", as.character(x)))
  y <- sub("^WRB", "", x)
  y[nchar(y) == 2L & y %in% c("98", "06", "07", "14", "15")] <-
    c("98" = "1998", "06" = "2006", "07" = "2007", "14" = "2014",
      "15" = "2015")[y[nchar(y) == 2L & y %in% c("98", "06", "07", "14", "15")]]
  ifelse(y %in% .WRBC_EDITIONS, y, NA_character_)
}

# Labels of old databases come in UTF-8 or Latin-1, with non-breaking spaces:
# the non-ASCII characters become spaces (names of the WRB are ASCII).
.wrbc_ascii <- function(x) {
  y <- suppressWarnings(iconv(x, "UTF-8", "ASCII", sub = " "))
  bad <- is.na(y) & !is.na(x)
  if (any(bad)) y[bad] <- iconv(x[bad], "latin1", "ASCII", sub = " ")
  y
}

.wrbc_cap <- function(x) paste0(toupper(substring(x, 1, 1)), tolower(substring(x, 2)))

# Reference Soil Group of a word in an edition: the plural name or NA.
.wrbc_rsg_word <- function(w, ed, t) {
  nm <- unique(t$rsg$from_name[t$rsg$from_edition == ed])
  lw <- tolower(w)
  hit <- nm[tolower(nm) == lw | tolower(sub("s$", "", nm)) == lw]
  if (length(hit)) hit[1] else NA_character_
}

# The rows of one old qualifier (exact name in the edition), or NULL.
.wrbc_qual_rows <- function(name, ed, t) {
  r <- t$qual[t$qual$key == paste(ed, tolower(name)), , drop = FALSE]
  if (nrow(r)) r else NULL
}

# One qualifier token of an old name -> its 2022 candidates (a data frame).
.wrbc_read_qualifier <- function(tok, ed, t, edition_given = TRUE, other = TRUE) {
  out <- function(r, read_as, note = character(0), ambiguous = NA) {
    r$written <- tok
    r$read_as <- read_as
    r$note <- paste(note, collapse = "; ")
    if (!is.na(ambiguous)) r$ambiguous <- ambiguous | r$ambiguous
    r
  }
  none <- function(note) {
    data.frame(from_edition = ed, from_name = tok, to_name = "", is_default = TRUE,
               n_candidates = "1", ambiguous = FALSE, inferred = FALSE,
               unresolved = TRUE, flags = "not_read", path = "", conditions = "",
               changed_criteria = "", pages = "", written = tok, read_as = "",
               note = note, stringsAsFactors = FALSE)
  }
  r <- .wrbc_qual_rows(tok, ed, t)
  if (!is.null(r)) return(out(r, r$from_name[1]))
  al <- t$aliases[t$aliases$edition == ed & tolower(t$aliases$alias) == tolower(tok), , drop = FALSE]
  if (nrow(al)) {
    r <- .wrbc_qual_rows(al$name[1], ed, t)
    if (!is.null(r)) return(out(r, al$name[1],
      sprintf("'%s' read as %s (%s)", tok, al$name[1], al$basis[1])))
  }
  # a qualifier code: only with the edition and only when unique in it (item 1)
  if (grepl("^[a-z]{1,4}$", tok)) {
    cd <- t$codes[t$codes$edition == ed & t$codes$level == "qualifier" & t$codes$code == tok, , drop = FALSE]
    if (nrow(cd) && edition_given) {
      nms <- strsplit(cd$names[1], ";", fixed = TRUE)[[1]]
      rr <- do.call(rbind, lapply(nms, function(n) .wrbc_qual_rows(n, ed, t)))
      if (!is.null(rr)) {
        if (length(nms) == 1L) return(out(rr, nms, sprintf("code '%s' read as %s", tok, nms)))
        rr$is_default <- FALSE
        return(out(rr, paste(nms, collapse = "/"),
                   sprintf("code '%s' is not unique in WRB %s: %s", tok, ed,
                           paste(nms, collapse = ", ")), ambiguous = TRUE))
      }
    }
  }
  # combining form of the 1998-2007 names: Calcari-, Eutri-, Gleyi-
  if (grepl("[io]$", tok)) {
    r <- .wrbc_qual_rows(paste0(tok, "c"), ed, t)
    if (!is.null(r)) return(out(r, r$from_name[1]))
  }
  # specifier + qualifier (Endoeutric, Epipetric, Bathyclayic)
  specs <- unique(c(t$qual$from_name[t$qual$from_edition == ed & t$qual$kind == "specifier"],
                    .WRBC_FREE_SPECIFIERS, "Hyper", "Hypo", "Ortho", "Orthi", "Proto", "Bathi"))
  specs <- specs[order(-nchar(specs))]
  for (s in specs) {
    if (!startsWith(tolower(tok), tolower(s)) || nchar(tok) <= nchar(s) + 2L) next
    base <- .wrbc_cap(substring(tok, nchar(s) + 1L))
    b <- .wrbc_qual_rows(base, ed, t)
    if (is.null(b) && grepl("[io]$", base)) b <- .wrbc_qual_rows(paste0(base, "c"), ed, t)
    if (is.null(b)) next
    sr <- .wrbc_qual_rows(s, ed, t)
    s22 <- if (is.null(sr)) s else sr$to_name[sr$is_default][1]
    note <- character(0)
    b$from_name <- paste0(s, tolower(b$from_name))
    keep <- nzchar(b$to_name)
    if (is.na(s22) || !nzchar(s22)) {
      note <- sprintf("specifier %s- has no free use in WRB 2022; written without it", s)
    } else {
      comp <- paste0(s22, tolower(b$to_name))
      ok <- comp %in% t$qual22 | s22 %in% .WRBC_FREE_SPECIFIERS
      b$to_name[keep & ok] <- comp[keep & ok]
      if (any(keep & !ok))
        note <- sprintf("%s- is no free specifier in WRB 2022; written without it", s22)
    }
    return(out(b, b$from_name[1], note))
  }
  # a name of another edition (nearest first): read there, flagged
  eds <- if (other) setdiff(.WRBC_EDITIONS, ed) else character(0)
  eds <- eds[order(abs(as.integer(eds) - as.integer(ed)))]
  for (e2 in eds) {
    r <- .wrbc_read_qualifier(tok, e2, t, edition_given = FALSE, other = FALSE)
    if (!identical(r$flags[1], "not_read")) {
      r$note <- paste(c(sprintf("not a WRB %s qualifier; read as a WRB %s one", ed, e2),
                        if (nzchar(r$note[1])) r$note[1]), collapse = "; ")
      r$flags <- ifelse(nzchar(r$flags), paste0(r$flags, ";other_edition"), "other_edition")
      return(r)
    }
  }
  none(sprintf("'%s' is not a qualifier of WRB %s", tok, ed))
}

# Split the qualifier words of an old name: hyphenated combining forms
# ("Ferrali-Hypoluvic", "Endo-Petric"), commas and spaces.
.wrbc_qual_tokens <- function(txt, specs) {
  if (!length(txt) || !nzchar(trimws(txt))) return(character(0))
  w <- unlist(strsplit(txt, "[,;[:space:]]+"))
  w <- w[nzchar(w)]
  out <- character(0)
  for (x in w) {
    parts <- strsplit(x, "-", fixed = TRUE)[[1]]
    parts <- parts[nzchar(parts)]
    i <- 1L
    while (i <= length(parts)) {
      p <- parts[i]
      if (tolower(p) %in% tolower(specs) && i < length(parts)) {
        p <- paste0(p, tolower(parts[i + 1L])); i <- i + 1L
      }
      out <- c(out, p)
      i <- i + 1L
    }
  }
  gsub("[^A-Za-z]", "", out)
}

# Parse one label of edition ed: the old RSG and the qualifier words.
.wrbc_parse <- function(label, ed, t) {
  res <- list(rsg = NA_character_, rsg_edition = ed, prefix = character(0),
              suffix = character(0), trailing = character(0), notes = character(0))
  x <- trimws(gsub("[[:space:]]+", " ", .wrbc_ascii(label), useBytes = TRUE))
  if (is.na(label) || !nzchar(x)) {
    res$notes <- "empty label"
    return(res)
  }
  codes <- t$codes[t$codes$edition == ed & t$codes$level == "rsg", , drop = FALSE]
  # code notation: "AB", "Vr", "LVcr", "LV-cr-ha" (item 1: RSG codes always)
  m <- regmatches(x, regexec("^([A-Za-z]{2})(([-. _]*[a-z]{1,4})*)$", x))[[1]]
  if (length(m) && toupper(m[2]) %in% codes$code &&
      (nchar(x) == 2L || substring(x, 1, 2) == toupper(substring(x, 1, 2)))) {
    res$rsg <- codes$names[codes$code == toupper(m[2])][1]
    res$prefix <- strsplit(trimws(m[3]), "[-. _]+")[[1]]
    res$prefix <- res$prefix[nzchar(res$prefix)]
    res$notes <- sprintf("code %s read as %s", toupper(m[2]), res$rsg)
    return(res)
  }
  br <- regmatches(x, gregexpr("\\(([^)]*)\\)", x))[[1]]
  res$suffix <- gsub("^\\(|\\)$", "", br)
  main <- trimws(gsub("\\([^)]*\\)", " ", x))
  words <- strsplit(main, " ", fixed = TRUE)[[1]]
  words <- words[nzchar(words)]
  pos <- NA_integer_
  for (i in seq_along(words)) {
    w <- gsub("[^A-Za-z]", "", words[i])
    g <- .wrbc_rsg_word(w, ed, t)
    if (!is.na(g)) { res$rsg <- g; pos <- i; break }
  }
  if (is.na(pos)) {
    # a group name of another edition (e.g. Albeluvisols in a 2015 label)
    eds <- setdiff(.WRBC_EDITIONS, ed)
    for (e2 in eds[order(abs(as.integer(eds) - as.integer(ed)))]) {
      for (i in seq_along(words)) {
        g <- .wrbc_rsg_word(gsub("[^A-Za-z]", "", words[i]), e2, t)
        if (!is.na(g)) {
          res$rsg <- g; res$rsg_edition <- e2; pos <- i
          res$notes <- c(res$notes, sprintf("%s is not a WRB %s group; read as WRB %s", g, ed, e2))
          break
        }
      }
      if (!is.na(pos)) break
    }
  }
  if (is.na(pos)) {
    # a group name glued to the qualifier before it ("EndolepticCambisols")
    nm <- unique(t$rsg$from_name[t$rsg$from_edition == ed])
    for (i in seq_along(words)) {
      w <- gsub("[^A-Za-z-]", "", words[i])
      for (g in nm) {
        hit <- regmatches(w, regexec(sprintf("^(.+?)(%s|%s)$", g, sub("s$", "", g)), w,
                                     ignore.case = TRUE))[[1]]
        if (length(hit)) {
          words <- c(words[seq_len(i - 1L)], hit[2], g, words[-seq_len(i)])
          res$rsg <- g; pos <- i + 1L
          res$notes <- c(res$notes, sprintf("'%s' read as '%s %s'", w, hit[2], g))
          break
        }
      }
      if (!is.na(pos)) break
    }
  }
  if (is.na(pos)) {
    res$notes <- c(res$notes, sprintf("no WRB %s Reference Soil Group found in the label", ed))
    res$prefix <- words
    return(res)
  }
  res$prefix <- words[seq_len(pos - 1L)]
  res$trailing <- words[-seq_len(pos)]
  if (length(res$trailing))
    res$notes <- c(res$notes, sprintf("qualifier(s) after the group name read as qualifiers: %s",
                                      paste(res$trailing, collapse = " ")))
  res
}

# Build a 2022 name from a group code and translated qualifiers, with the
# lists of qualifiers.yaml (Ch 4) and the naming rules of Ch 2.2.
.wrbc_name_2022 <- function(rsg_name, rsg_code, quals) {
  quals <- unique(quals[!is.na(quals) & nzchar(quals)])
  qr <- tryCatch(.wrb_qualifier_rules(), error = function(e) NULL)
  per <- if (is.null(qr)) NULL else qr$rsg_qualifiers[[rsg_code]]
  if (is.null(per)) return(list(name = sub("s$", "", rsg_name), dropped = quals))
  known <- unique(unlist(strsplit(unlist(qr$rsg_qualifiers), "/", fixed = TRUE)))
  pidx <- function(list) {
    ent <- strsplit(as.character(list), "/", fixed = TRUE)
    function(b) { i <- which(vapply(ent, function(e) b %in% e, NA)); if (length(i)) i[1] else NA_integer_ }
  }
  pp <- pidx(per$principal); ss <- pidx(per$supplementary)
  base <- vapply(quals, .wrb_base_qualifier, character(1), known = known)
  ip <- vapply(base, pp, 0L); isup <- vapply(base, ss, 0L)
  prin <- quals[!is.na(ip)]; pix <- ip[!is.na(ip)]
  sup <- quals[is.na(ip) & !is.na(isup)]; sb <- base[is.na(ip) & !is.na(isup)]
  dropped <- quals[is.na(ip) & is.na(isup)]
  # one qualifier per entry (a slash group): the first one read
  prin <- prin[!duplicated(pix)]; pix <- pix[!duplicated(pix)]
  if (length(prin) > 1L && "Haplic" %in% prin) {
    pix <- pix[prin != "Haplic"]; prin <- prin[prin != "Haplic"]
  }
  prin <- rev(prin[order(pix)])
  if (length(sup)) {
    tex <- sb %in% .WRB_TEXTURE_QUALIFIERS
    o <- order(!tex, tolower(sb))
    sup <- sup[o]
  }
  list(name = format_wrb_name(rsg_name, prin, sup), dropped = dropped)
}

.wrbc_translate_one <- function(label, ed, t) {
  p <- .wrbc_parse(label, ed, t)
  notes <- p$notes
  specs <- unique(c(t$qual$from_name[t$qual$kind == "specifier"], .WRBC_FREE_SPECIFIERS))
  toks <- c(.wrbc_qual_tokens(paste(p$prefix, collapse = " "), specs),
            .wrbc_qual_tokens(paste(p$trailing, collapse = " "), specs),
            .wrbc_qual_tokens(paste(p$suffix, collapse = ", "), specs))
  toks <- toks[nzchar(toks)]
  qd <- if (length(toks))
    do.call(rbind, lapply(toks, function(tk) {
      r <- .wrbc_read_qualifier(tk, ed, t)
      r[, c("written", "read_as", "to_name", "is_default", "ambiguous", "inferred",
            "unresolved", "flags", "conditions", "changed_criteria", "pages", "note")]
    })) else NULL
  qdef <- if (is.null(qd)) qd else qd[qd$is_default, , drop = FALSE]
  read_as <- if (is.null(qd)) character(0) else unique(qd$read_as)
  out <- list(label = label, edition = ed, rsg_read = p$rsg, rsg_default = NA_character_,
              rsg_candidates = NA_character_, n_candidates = 0L, resolved_by = NA_character_,
              name_default = NA_character_,
              qualifiers_2022 = if (is.null(qdef)) "" else
                paste(ifelse(nzchar(qdef$to_name), qdef$to_name, "-"), collapse = "; "),
              ambiguous = FALSE, inferred = FALSE, inferred_from_isis = FALSE,
              unresolved = is.na(p$rsg) || any(qdef$unresolved %in% TRUE),
              details = list(rsg = NULL, qualifiers = qd))
  if (!is.null(qd)) {
    for (i in seq_len(nrow(qd)))
      if (nzchar(qd$note[i])) notes <- c(notes, qd$note[i])
    un <- unique(qd$written[qd$unresolved & qd$is_default])
    if (length(un)) notes <- c(notes, sprintf("qualifier(s) without a 2022 reading: %s",
                                              paste(un, collapse = ", ")))
    am <- unique(qd$written[qd$ambiguous])
    if (length(am)) notes <- c(notes, sprintf("qualifier(s) with more than one 2022 reading: %s",
                                              paste(am, collapse = ", ")))
  }
  if (is.na(p$rsg)) {
    out$notes <- paste(unique(notes), collapse = "; ")
    return(out)
  }
  rr <- t$rsg[t$rsg$key == paste(p$rsg_edition, tolower(p$rsg)), , drop = FALSE]
  def <- rr$to_name[rr$is_default][1]
  # readings of the full name that point to one candidate (item 2)
  res <- t$resolvers
  res <- res[vapply(strsplit(res$edition, " "), function(e) p$rsg_edition %in% e, NA), , drop = FALSE]
  fc <- rr$from_code[1]
  res <- res[vapply(strsplit(res$from_codes, " "), function(e) fc %in% e, NA), , drop = FALSE]
  hit <- res[vapply(strsplit(res$qualifiers, "+", fixed = TRUE),
                    function(q) all(tolower(q) %in% tolower(read_as)), NA) &
             res$to_code %in% rr$to_code, , drop = FALSE]
  if (nrow(hit)) {
    hit <- hit[order(match(hit$to_code, .WRBC_KEY_ORDER)), , drop = FALSE]
    new <- rr$to_name[rr$to_code == hit$to_code[1]][1]
    out$resolved_by <- hit$qualifiers[1]
    if (!identical(new, def))
      notes <- c(notes, sprintf("%s points to %s (%s); default without it: %s",
                                gsub("+", " and ", hit$qualifiers[1], fixed = TRUE), new,
                                hit$basis[1], def))
    def <- new
  }
  rr$is_default <- rr$to_name == def
  rr <- rr[order(!rr$is_default, match(rr$to_code, .WRBC_KEY_ORDER)), , drop = FALSE]
  out$rsg_default <- def
  out$rsg_candidates <- paste(rr$to_name, collapse = "; ")
  out$n_candidates <- nrow(rr)
  out$ambiguous <- nrow(rr) > 1L
  out$inferred <- isTRUE(rr$inferred[rr$is_default][1])
  # v0.9.501 (Hugo, 2026-12-09, corr follow-up 3): rows added after the ISIS
  # check are flagged apart from those inferred from the texts
  out$inferred_from_isis <- isTRUE(rr$inferred_from_isis[rr$is_default][1])
  if (out$ambiguous)
    notes <- c(notes, sprintf("%s (WRB %s) has %d WRB 2022 candidates; which one needs the data",
                              p$rsg, p$rsg_edition, nrow(rr)))
  if (out$inferred)
    notes <- c(notes, sprintf("the default %s rests on a target inferred from the keys", def))
  if (out$inferred_from_isis)
    notes <- c(notes, sprintf("the default %s rests on a row added after the ISIS check of 2026-12-09 (inferred_from_isis)", def))
  dc <- rr$to_code[rr$is_default][1]
  q22 <- if (is.null(qdef)) character(0) else qdef$to_name
  nm <- .wrbc_name_2022(def, dc, q22)
  out$name_default <- nm$name
  # Haplic and the qualifiers that chose the group need no 2022 place
  nm$dropped <- setdiff(nm$dropped, c("Haplic", if (!is.na(out$resolved_by))
    strsplit(out$resolved_by, "+", fixed = TRUE)[[1]]))
  if (length(nm$dropped))
    notes <- c(notes, sprintf("not in the WRB 2022 lists of the %s: %s", def,
                              paste(nm$dropped, collapse = ", ")))
  out$details$rsg <- rr[, c("from_edition", "from_name", "from_code", "to_name", "to_code",
                            "is_default", "inferred", "inferred_from_isis", "path", "conditions",
                            "changed_criteria",
                            "pages")]
  out$notes <- paste(unique(notes), collapse = "; ")
  out
}

#' Translate a WRB label of an older edition into WRB 2022
#'
#' Reads a soil name written in WRB 1998, 2006 (with its 2007 update), 2014 or
#' 2015 and gives the WRB 2022 (4th edition) Reference Soil Groups it can stand
#' for, a default among them, the 2022 readings of its qualifiers and flags
#' that say how far the translation can be trusted. The translation follows
#' the correspondence tables of \code{inst/extdata/wrb_correspondence/}, built
#' from the texts of each pair of consecutive editions; they are not keys. A
#' name translated from an older edition is not a WRB 2022 classification:
#' with \code{pedon}, the profile is classified with
#' \code{\link{classify_wrb2022}} and the result is set against the
#' candidates.
#'
#' The label may be written in the syntax of its edition: 1998 qualifiers
#' before the group name (with the combining forms "Calcari-", "Eutri-"),
#' 2006 and 2007 prefix qualifiers before it and suffix qualifiers in
#' brackets, 2014 and 2015 principal qualifiers before it and supplementary
#' ones in brackets, with specifiers (Epi-, Endo-, Bathy-, ...). The group may
#' be singular or plural, or its two-letter code ("AB"), which is read in any
#' edition; a qualifier code ("cr") is read only when it names a single
#' qualifier of that edition, otherwise the label is ambiguous and the
#' candidates are named. A name of another edition is read in the nearest
#' edition that has it, with a note.
#'
#' The full old name resolves a group that splits where it can: an Abruptic
#' Stagnic Albeluvisol points to the Planosols, an Umbric one to the
#' Umbrisols, a Technolithic Leptosol of 2015 to the Technosols
#' (\code{resolvers.csv}). A resolver changes only the default: the other
#' candidates, the old group among them, stay listed. Without such a qualifier
#' the default is the target the texts indicate (the Retisols for the
#' Albeluvisols, Stagnic ones included: ISRIC named all three Stagnic
#' Albeluvisols of ISIS Retisols in 2022).
#'
#' Flags: \code{ambiguous}, the group has more than one 2022 candidate (which
#' one needs the profile data); \code{inferred}, the default rests on a
#' target the texts do not state (inferred from the order of the keys and
#' their exclusion lists); \code{inferred_from_isis}, the default rests on
#' a 2015-2022 row added after a check against ISIS profiles that ISRIC named
#' in an older edition and in 2022 (the Plinthosols that take a plinthic,
#' pisoplinthic or petroplinthic horizon of any group keyed after them; the
#' Ferralsols that become argic groups), so not an independent result;
#' \code{unresolved}, the group could not be read, or
#' a qualifier has no 2022 reading (a qualifier dropped without equivalent,
#' such as Hyperochric or Solodic, a name printed without a definition, or the
#' 1998 Dystric and Eutric, which need the base saturation by depth). Since
#' v0.9.501 (decisions of 2026-12-09).
#'
#' @param label Character vector of WRB names.
#' @param from The edition of the labels: one of \code{"1998"},
#'   \code{"2006"}, \code{"2007"}, \code{"2014"}, \code{"2015"} (also
#'   \code{"WRB06"} or \code{2006}), one value or one per label. It must be
#'   given. AfSP "WRB06" labels are read as 2006.
#' @param pedon Optional \code{\link{PedonRecord}} (one label) or list of
#'   them, one per label.
#' @return A data frame, one row per label: \code{label}, \code{edition},
#'   \code{rsg_read} (the group as read, in its edition), \code{rsg_default},
#'   \code{rsg_candidates} (the 2022 candidates, default first, separated by
#'   "; "), \code{n_candidates}, \code{resolved_by} (the qualifier(s) of the
#'   old name that chose the default), \code{name_default} (a 2022 name built
#'   from the default group and the 2022 readings of the old qualifiers that
#'   its lists hold; a provisional name, since 2022 qualifiers that need data
#'   are not added), \code{qualifiers_2022} (the default reading of each old
#'   qualifier, "-" for none), \code{ambiguous}, \code{inferred},
#'   \code{inferred_from_isis},
#'   \code{unresolved}, \code{notes}; with \code{pedon} also
#'   \code{soilkey_rsg} and \code{compatible} (\code{"compatible"}, the 2022
#'   group of the profile is among the candidates; \code{"not compatible"};
#'   \code{"undecided"}, no group from the key or no group read from the
#'   label). The attribute \code{"details"} holds, for each label, the
#'   candidate groups with their conditions, paths and pages, and the
#'   candidates of each qualifier.
#' @seealso \code{\link{wrb06_code_to_rsg}}; the tables and their sources in
#'   \code{system.file("extdata", "wrb_correspondence", "README.md", package = "soilKey")}.
#' @examples
#' translate_wrb_label("Haplic Albeluvisol (Ferric)", from = "2006")
#' tr <- translate_wrb_label("Abruptic Stagnic Albeluvisol", from = "2006")
#' tr[, c("rsg_default", "resolved_by")]
#' x <- translate_wrb_label(c("Calcari-Gleyic Luvisols", "Hyperochric Calcisol", "AB"),
#'                          from = c("1998", "2006", "2007"))
#' x[, c("label", "rsg_default", "n_candidates", "ambiguous", "unresolved")]
#' attr(x, "details")[[3]]$rsg[, c("to_name", "is_default", "conditions")]
#' \donttest{
#' translate_wrb_label("Haplic Ferralsol (Rhodic)", from = "2006",
#'                     pedon = make_ferralsol_canonical())$compatible
#' }
#' @export
translate_wrb_label <- function(label, from = c("1998", "2006", "2007", "2014", "2015"),
                                pedon = NULL) {
  if (missing(from))
    rlang::abort("Give the WRB edition of the labels: `from` = \"1998\", \"2006\", \"2007\", \"2014\" or \"2015\".")
  label <- as.character(label)
  n <- length(label)
  if (!n) return(data.frame())
  if (!length(from) %in% c(1L, n))
    rlang::abort("`from` must have one value or one per label.")
  ed <- rep_len(.wrbc_edition(from), n)
  bad <- unique(rep_len(as.character(from), n)[is.na(ed)])
  if (length(bad))
    rlang::abort(sprintf("Unknown WRB edition(s): %s. Use 1998, 2006, 2007, 2014 or 2015 (WRB 2022 needs no translation).",
                         paste(bad, collapse = ", ")))
  if (!is.null(pedon)) {
    if (inherits(pedon, "PedonRecord")) pedon <- list(pedon)
    if (length(pedon) == 1L && n > 1L) pedon <- rep(pedon, n)
    if (length(pedon) != n) rlang::abort("`pedon` must have one PedonRecord per label.")
  }
  t <- .wrbc_tables()
  key <- paste(ed, label, sep = "\r")
  uk <- unique(key)
  one <- lapply(uk, function(k) {
    i <- match(k, key)
    .wrbc_translate_one(label[i], ed[i], t)
  })
  res <- one[match(key, uk)]
  cols <- c("label", "edition", "rsg_read", "rsg_default", "rsg_candidates", "n_candidates",
            "resolved_by", "name_default", "qualifiers_2022", "ambiguous", "inferred",
            "inferred_from_isis", "unresolved", "notes")
  df <- as.data.frame(lapply(stats::setNames(cols, cols), function(k)
    unlist(lapply(res, function(r) r[[k]] %||% NA))), stringsAsFactors = FALSE)
  df$n_candidates <- as.integer(df$n_candidates)
  if (!is.null(pedon)) {
    sk <- vapply(pedon, function(p) {
      w <- tryCatch(classify_wrb2022(p, on_missing = "silent"), error = function(e) NULL)
      if (is.null(w)) NA_character_ else as.character(w$rsg_or_order %||% NA_character_)
    }, character(1))
    df$soilkey_rsg <- sk
    cand <- strsplit(df$rsg_candidates, "; ", fixed = TRUE)
    df$compatible <- ifelse(is.na(sk) | is.na(df$rsg_default), "undecided",
                            ifelse(mapply(function(s, cc) tolower(s) %in% tolower(cc), sk, cand),
                                   "compatible", "not compatible"))
  }
  attr(df, "details") <- lapply(res, function(r) r$details)
  df
}

# v0.9.501 (Hugo, 2026-12-09, corr follow-up 4): the default WRB 2022 target
# of a group code of an older edition (AB -> RT), for readers of legacy maps
# and tables. A code the table does not know is returned as NA.
.wrbc_default_target <- function(code, edition = "2006", what = c("code", "name")) {
  what <- match.arg(what)
  t <- .wrbc_tables()
  r <- t$rsg[t$rsg$from_edition == .wrbc_edition(edition) & t$rsg$is_default, , drop = FALSE]
  v <- if (what == "code") r$to_code else r$to_name
  unname(stats::setNames(v, r$from_code)[toupper(trimws(as.character(code)))])
}
