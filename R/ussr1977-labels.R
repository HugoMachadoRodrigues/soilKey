# =============================================================================
# v0.9.514 (Hugo, 2026-12-14, roadmap item 16): a reader of names of the
# Soviet soil classification of 1977 (Klassifikatsiya i diagnostika pochv
# SSSR, Egorov et al. 1977).
#
# The 1977 system has no key in soilKey: it is a correspondence table (Hugo,
# 2026-12-09), and its names are read here. The classes (72 types, 185 genetic
# subtypes, the thermal facies and use words, the appendix terms and the
# synonyms the book prints) are in inst/rules/ussr1977/classes.yaml, names and
# pages only. The types of 2008 come from the correlation of chapter 6 of the
# Field Guide of 2008 (inst/rules/kidpr2008/correlation_1977.yaml), read the
# other way round by .kidpr_c77_types_of() (0.9.496). Decisions of Hugo,
# 2026-12-14:
#   D1 a name that is not of 1977 is read as a type of 2004/2008 when it is
#      one (status "read_2008"), which covers many names of the 1988 map
#      legend;
#   D2 a type of 1977 with no row in the table of 2008 (the soils of Central
#      Asia, the Caucasus and the subtropics) is read, with no type of 2008
#      and no WRB;
#   D5 no WRB until a published correlation is in hand;
#   D6 the synonyms the book prints, spelling variants (hyphens) and
#      "poimennye" for the alluvial soils are read, flagged.
# =============================================================================

#' The classes of 1977 (inst/rules/ussr1977/classes.yaml) and the lookup
#' tables built from them, cached.
#' @noRd
.u77_tables <- function() {
  if (!is.null(.kidpr_cache$u77)) return(.kidpr_cache$u77)
  f <- system.file("rules", "ussr1977", "classes.yaml", package = "soilKey")
  if (!nzchar(f)) rlang::abort("The classes of the 1977 classification are not installed.")
  y <- yaml::read_yaml(f)
  chr <- function(x) as.character(unlist(x %||% character(0)))
  # the dictionary of names: one row per written form
  d <- list()
  add <- function(key, level, type, subtype = NA_character_, group = NA_character_,
                  page = NA_integer_, via = "name", syn_page = NA_integer_) {
    d[[length(d) + 1L]] <<- data.frame(key = key, level = level, type = type, subtype = subtype,
                                       group = group, page = as.integer(page), via = via,
                                       syn_page = as.integer(syn_page), stringsAsFactors = FALSE)
  }
  ty <- list()
  for (t in y$types) {
    ty[[t$name]] <- t
    add(t$name, "type", t$name, page = t$page)
    tw <- .u77_words(t$name)
    for (s in t$subtypes %||% list()) {
      add(s$name, "subtype", t$name, s$name, page = s$page %||% t$page)
      sw <- .u77_words(s$name)
      # the subtype written after its type, as the table of 2008 does
      # ("chernozemy" + "tipichnye"), when the printed name does not begin
      # with the type
      if (!identical(sw[seq_len(min(length(sw), length(tw)))], tw))
        add(paste(t$name, s$name), "subtype", t$name, s$name, page = s$page %||% t$page)
    }
  }
  gr <- list()
  for (g in y$groups) {
    gr[[g$name]] <- chr(g$types)
    for (k in c(g$name, chr(g$aliases))) add(k, "group", NA_character_, group = g$name, page = g$page,
                                              via = if (identical(k, g$name)) "name" else "alias")
  }
  syn_words <- list()
  for (s in y$synonyms) {
    if (isTRUE(s$replace_word)) { syn_words[[s$name]] <- s$type; next }
    add(s$name, if (is.null(s$subtype)) "type" else "subtype", s$type, s$subtype %||% NA_character_,
        page = if (is.null(s$subtype)) ty[[s$type]]$page else NA_integer_,
        via = paste0("synonym_", s$source), syn_page = s$page %||% NA_integer_)
  }
  d <- do.call(rbind, d)
  d$words <- lapply(d$key, .u77_words)
  d$n <- lengths(d$words)
  sub_page <- function(tn, sn) {
    for (s in ty[[tn]]$subtypes %||% list()) if (identical(s$name, sn)) return(as.integer(s$page %||% ty[[tn]]$page))
    NA_integer_
  }
  i <- which(is.na(d$page) & !is.na(d$subtype))
  for (k in i) d$page[k] <- sub_page(d$type[k], d$subtype[k])
  mods <- unique(unlist(lapply(y$modifier_terms, function(m) chr(m$terms))))
  out <- list(dict = d, types = ty, groups = gr, syn_words = syn_words,
              drop = chr(y$drop_words), facies = chr(y$facies_words), use = chr(y$use_words),
              mods = mods[order(-nchar(mods))])
  .kidpr_cache$u77 <- out
  out
}

#' The words of a name, compared without case, the letter yo or hyphens.
#' @noRd
.u77_words <- function(x) {
  x <- gsub("\u0451", "\u0435", tolower(as.character(x)))
  w <- strsplit(trimws(gsub("[[:space:],;:.]+", " ", x)), " ", fixed = TRUE)[[1]]
  w <- gsub("-", "", w, fixed = TRUE)
  w[nzchar(w)]
}

#' Remove a phrase (a vector of words) wherever it occurs in `w`; returns the
#' words left and whether it was found.
#' @noRd
.u77_cut <- function(w, phrase) {
  p <- .u77_words(phrase); n <- length(p)
  if (!n || length(w) < n) return(list(w = w, hit = FALSE))
  for (i in seq_len(length(w) - n + 1L))
    if (identical(w[i:(i + n - 1L)], p)) return(list(w = w[-(i:(i + n - 1L))], hit = TRUE))
  list(w = w, hit = FALSE)
}

#' The types of 2008: code, English name and Russian name, cached.
#' @noRd
.u77_k08 <- function() {
  if (!is.null(.kidpr_cache$u77_k08)) return(.kidpr_cache$u77_k08)
  fs <- list.files(system.file("rules", "kidpr2008", "types", package = "soilKey"),
                   pattern = "[.]yaml$", full.names = TRUE)
  rows <- list()
  for (f in fs) for (dv in yaml::read_yaml(f)$types) for (t in dv)
    rows[[length(rows) + 1L]] <- data.frame(code = t$code, name = t$name %||% NA_character_,
                                            name_native = t$name_native %||% NA_character_,
                                            stringsAsFactors = FALSE)
  k <- do.call(rbind, rows)
  k$words <- lapply(k$name_native, .u77_words)
  k$n <- lengths(k$words)
  .kidpr_cache$u77_k08 <- k
  k
}

#' The longest entry of a dictionary (with list column `words` and `n`) whose
#' words begin `w`; all entries of that length.
#' @noRd
.u77_prefix <- function(w, d) {
  ok <- vapply(seq_len(nrow(d)), function(i) {
    n <- d$n[i]; n > 0L && n <= length(w) && identical(w[seq_len(n)], d$words[[i]])
  }, logical(1))
  if (!any(ok)) return(d[0, , drop = FALSE])
  d <- d[ok, , drop = FALSE]
  d[d$n == max(d$n), , drop = FALSE]
}

#' Read one label.
#' @noRd
.u77_read_one <- function(label, t) {
  na <- NA_character_
  r <- list(status = "not_read", level = na, type = na, subtype = na, group = na, page = NA_integer_,
            genus = na, facies = na, use = na, other = na, k08 = na, flags = character(0),
            notes = character(0))
  if (is.na(label) || !nzchar(trimws(label))) { r$notes <- "empty label"; return(r) }
  x <- gsub("\\([^)]*\\)", " ", label)
  w <- .u77_words(x)
  w <- w[!w %in% .u77_words(paste(t$drop, collapse = " "))]
  # D6: a word of later maps read as the 1977 one ("poimennye" -> alluvial)
  for (k in names(t$syn_words)) {
    kw <- .u77_words(k)
    if (length(kw) == 1L && kw %in% w) {
      w[w == kw] <- .u77_words(t$syn_words[[k]])
      r$flags <- c(r$flags, "synonym_soilkey")
      r$notes <- c(r$notes, sprintf("'%s' read as '%s' (soilKey's reading, not the book's)", k, t$syn_words[[k]]))
    }
  }
  # the facies phrases go wherever they are; the dictionary is tried on the
  # words as written first, so a subtype that holds a facies word (the
  # permafrost solonetz) is kept
  facies <- character(0)
  wf <- w
  for (f in t$facies) {
    repeat { c1 <- .u77_cut(wf, f); if (!c1$hit) break; wf <- c1$w; facies <- c(facies, f) }
  }
  m <- .u77_prefix(w, t$dict)
  rest <- if (nrow(m)) w[-seq_len(m$n[1])] else w
  if (!nrow(m) && length(wf) < length(w)) {
    m <- .u77_prefix(wf, t$dict)
    rest <- if (nrow(m)) wf[-seq_len(m$n[1])] else wf
  } else if (nrow(m)) {
    for (f in facies) { c1 <- .u77_cut(rest, f); if (c1$hit) rest <- c1$w }
    facies <- facies[vapply(facies, function(f) !all(.u77_words(f) %in% unlist(m$words[1])), logical(1))]
  }
  if (nrow(m) > 1L) {
    # the same written form in two types (the podzolic subtypes, also in the
    # cultivated podzolic type): the type whose own words are in the rest
    tws <- lapply(seq_len(nrow(m)), function(i) .u77_words(if (is.na(m$type[i])) m$group[i] else m$type[i]))
    own <- lapply(seq_len(nrow(m)), function(i) setdiff(tws[[i]], unlist(tws[-i])))
    hit <- vapply(own, function(o) length(o) > 0L && all(o %in% rest), logical(1))
    if (sum(hit) == 1L) {
      rest <- rest[!rest %in% own[[which(hit)]]]
      m <- m[hit, , drop = FALSE]
    } else if (any(m$level %in% c("type", "group"))) {
      # the name of a type is the type, not a subtype of the same name
      m <- m[m$level %in% c("type", "group"), , drop = FALSE][1, , drop = FALSE]
    } else {
      # otherwise the type with the fewest words (podzolic, not cultivated
      # podzolic) when that leaves one type
      nw <- lengths(lapply(m$type, .u77_words))
      if (sum(nw == min(nw)) == 1L || length(unique(m$type[nw == min(nw)])) == 1L)
        m <- m[which(nw == min(nw))[1], , drop = FALSE]
    }
  }
  if (nrow(m) == 1L) {
    r$level <- m$level; r$type <- m$type; r$subtype <- m$subtype; r$group <- m$group; r$page <- m$page
    r$status <- "read"
    if (m$via != "name" && m$via != "alias") {
      r$status <- "read_synonym"
      r$flags <- c(r$flags, m$via)
      r$notes <- c(r$notes, sprintf("'%s' is printed in the 1977 book as another name of %s (p. %s)",
                                    m$key, if (is.na(m$subtype)) m$type else m$subtype, m$syn_page))
    }
    if (!is.na(m$type) && is.na(r$group)) {
      g <- names(Filter(function(v) m$type %in% v, t$groups))
      if (length(g)) r$group <- g[1]
    }
    # a spelling variant: the words match only without the hyphens
    written <- tolower(gsub("\u0451", "\u0435", x))
    if (!grepl(m$key, written, fixed = TRUE) && m$via == "name" && !"synonym_soilkey" %in% r$flags)
      r$flags <- c(r$flags, "spelling_variant")
  } else if (nrow(m) > 1L) {
    r$status <- "ambiguous"
    r$level <- paste(unique(m$level), collapse = " / ")
    r$type <- paste(unique(m$type), collapse = " / ")
    r$subtype <- paste(unique(stats::na.omit(m$subtype)), collapse = " / ")
    r$notes <- c(r$notes, "the name is written the same in more than one type of 1977")
  }
  if (length(facies)) r$facies <- paste(unique(facies), collapse = "; ")
  # the use words, the genera of the type and the appendix terms in the rest
  use <- character(0)
  for (u in t$use) repeat { c1 <- .u77_cut(rest, u); if (!c1$hit) break; rest <- c1$w; use <- c(use, u) }
  if (length(use)) r$use <- paste(unique(use), collapse = "; ")
  if (r$status %in% c("read", "read_synonym") && !is.na(r$type)) {
    gen <- character(0)
    gl <- as.character(unlist(t$types[[r$type]]$genera %||% character(0)))
    for (g in gl[order(-nchar(gl))]) { c1 <- .u77_cut(rest, g); if (c1$hit) { rest <- c1$w; gen <- c(gen, g) } }
    if (length(gen)) r$genus <- paste(gen, collapse = "; ")
  }
  if (identical(r$level, "group") && length(rest)) {
    # the words after a group name may say which of its types (alluvial +
    # "kislye": the acid sod and meadow alluvial types)
    mem <- t$groups[[r$group]]
    ok <- vapply(mem, function(ty) all(rest %in% .u77_words(ty)), logical(1))
    if (sum(ok) == 1L) {
      r$level <- "type"; r$type <- mem[ok]; r$page <- as.integer(t$types[[mem[ok]]]$page)
      rest <- character(0)
    } else if (sum(ok) > 1L) {
      r$members <- mem[ok]
      r$notes <- c(r$notes, sprintf("'%s' narrows the group to: %s", paste(rest, collapse = " "),
                                    paste(mem[ok], collapse = "; ")))
      rest <- character(0)
    }
  }
  mods <- character(0)
  for (g in t$mods) { c1 <- .u77_cut(rest, g); if (c1$hit) { rest <- c1$w; mods <- c(mods, g) } }
  if (length(mods)) r$notes <- c(r$notes, sprintf("terms of the appendices read: %s", paste(mods, collapse = "; ")))
  orig <- strsplit(trimws(gsub("[[:space:],;:.]+", " ", tolower(gsub("\u0451", "\u0435", x)))), " ", fixed = TRUE)[[1]]
  as_written <- function(v) { o <- orig[match(v, gsub("-", "", orig, fixed = TRUE))]; ifelse(is.na(o), v, o) }
  if (length(rest)) r$other <- paste(as_written(rest), collapse = " ")
  if (r$status == "not_read") {
    # D1: a type of 2004/2008
    k <- .u77_prefix(w, .u77_k08())
    if (nrow(k) >= 1L) {
      r$status <- "read_2008"; r$level <- "type_2008"
      r$k08 <- paste(unique(k$code), collapse = "; ")
      rest <- w[-seq_len(k$n[1])]
      r$other <- if (length(rest)) paste(as_written(rest), collapse = " ") else na
      r$notes <- c(r$notes, "not a name of 1977; read as a type of the Field Guide of 2008")
      an <- unique(unlist(lapply(unique(k$code), function(cd) unlist(lapply(.kidpr_c77_rows(cd), function(rw)
        vapply(rw$analogues %||% list(), function(a) as.character(a$name), character(1)))))))
      if (length(an)) r$notes <- c(r$notes, sprintf("the table of 2008 gives as its 1977 units: %s", paste(an, collapse = "; ")))
    }
  }
  r
}

#' The rows of chapter 6 that name a unit inside a type of 1977 at any level
#' (the solonetz are named by subtype and species), optionally only those
#' whose name begins with the words of a subtype.
#' @noRd
.u77_rows_in_type <- function(type, starts = NULL) {
  out <- list()
  for (rw in .kidpr_c77_rules()) for (a in rw$analogues %||% list()) {
    it <- as.character(a$in_type %||% NA_character_)
    if (is.na(it) || .kidpr_c77_norm(it) != .kidpr_c77_norm(type)) next
    if (!is.null(starts) && !startsWith(.kidpr_c77_norm(a$name), .kidpr_c77_norm(starts))) next
    out[[length(out) + 1L]] <- data.frame(
      type = as.character(rw$type %||% NA_character_), row = as.integer(rw$row), page = as.integer(rw$page),
      name = as.character(a$name), level = as.character(a$level %||% NA_character_), in_type = it,
      extent = as.character(a$extent %||% NA_character_), distinguished = !isFALSE(rw$distinguished),
      stringsAsFactors = FALSE)
  }
  if (!length(out)) return(.kidpr_c77_types_of("", level = "none"))
  do.call(rbind, out)
}

# v0.9.520 (Hugo, 2026-12-15): the words of a name split at hyphens too, for
# comparing the book's names of 1977 with the table's shorter ones.
.u77_hwords <- function(x) {
  x <- gsub("\u0451", "\u0435", tolower(as.character(x)))
  w <- strsplit(trimws(gsub("[[:space:],;:.()-]+", " ", x)), " ", fixed = TRUE)[[1]]
  w[nzchar(w)]
}

# v0.9.520 (Hugo, 2026-12-15): the forms of a subtype's words that the table
# of 2008 may write inside its type: the words as printed, and the compound
# whose second part is a word of the type written as one adjective
# ("lugovato-chernozemnye" in the meadow-chernozemic type is "lugovatye").
.u77_sub_forms <- function(s, type) {
  sw <- .u77_hwords(s); tw <- .u77_hwords(type)
  forms <- list(sw)
  i <- which(grepl("\u043e$", sw[-length(sw)]) & sw[-1L] %in% tw)
  if (length(i)) {
    alt <- sw
    alt[i] <- sub("\u043e$", "\u044b\u0435", alt[i])
    forms[[2L]] <- alt[-(i + 1L)]
  }
  forms
}

# v0.9.520 (Hugo, 2026-12-15): does a name of the table (no parentheses)
# write the subtype `s` short inside its type? Its words are the subtype's
# words less some words of the type, and at least one of them is not a word
# of the type ("sobstvenno dernovye kislye" for "sobstvenno allyuvial'nye
# dernovye kislye").
.u77_is_short <- function(name, s, type) {
  rw <- .u77_hwords(name); tw <- .u77_hwords(type)
  if (!length(rw) || !length(setdiff(rw, tw))) return(FALSE)
  any(vapply(.u77_sub_forms(s, type), function(sw)
    all(rw %in% sw) && all(setdiff(sw, rw) %in% tw), logical(1)))
}

# v0.9.520 (Hugo, 2026-12-15): the rows inside a type that write the subtype
# short (no use form in parentheses).
.u77_short_rows <- function(s, type) {
  rin <- .u77_rows_in_type(type)
  if (!nrow(rin)) return(rin)
  ok <- vapply(seq_len(nrow(rin)), function(i) {
    nm <- rin$name[i]
    !grepl("(", nm, fixed = TRUE) && !identical(rin$level[i], "type") && .u77_is_short(nm, s, type)
  }, logical(1))
  rin[ok, , drop = FALSE]
}

# v0.9.520 (Hugo, 2026-12-15): the rows of the table that name the label's
# unit in the use form the label gives: the subtype or the type followed by
# the use word ("podzolistye osvoennye"), or the unit with the use word in
# parentheses ("dernovye kislye (pakhotnye varianty)", the subtype short).
.u77_use_rows <- function(r, t) {
  empty <- .kidpr_c77_types_of("", level = "none")
  if (is.na(r$use) || !r$status %in% c("read", "read_synonym") || is.na(r$type)) return(empty)
  uses <- strsplit(r$use, "; ", fixed = TRUE)[[1]]
  units <- unique(stats::na.omit(c(r$subtype, r$type)))
  same <- function(a, b) length(a) == length(b) && setequal(a, b)
  out <- list()
  for (rw in .kidpr_c77_rules()) for (a in rw$analogues %||% list()) {
    it <- as.character(a$in_type %||% NA_character_)
    if (!is.na(it) && .kidpr_c77_norm(it) != .kidpr_c77_norm(r$type)) next
    nm <- as.character(a$name)
    par <- regmatches(nm, regexpr("\\([^)]*\\)", nm))
    base <- .u77_hwords(gsub("\\([^)]*\\)", " ", nm))
    pw <- if (length(par)) .u77_hwords(par) else character(0)
    hit <- FALSE
    for (u in uses) {
      uw <- .u77_hwords(u)
      for (un in units) {
        unw <- .u77_hwords(un)
        if (all(uw %in% base) && same(setdiff(base, uw), unw)) hit <- TRUE
        if (length(pw) && all(uw %in% pw) &&
            (same(base, unw) ||
             (!identical(un, r$type) && .u77_is_short(paste(base, collapse = " "), un, r$type)) ||
             # the type written short inside itself ("dernovye kislye" in the
             # acid sod alluvial type)
             (identical(un, r$type) && !is.na(it) && length(base) && all(base %in% unw))))
          hit <- TRUE
      }
    }
    if (!hit) next
    out[[length(out) + 1L]] <- data.frame(
      type = as.character(rw$type %||% NA_character_), row = as.integer(rw$row), page = as.integer(rw$page),
      name = nm, level = as.character(a$level %||% NA_character_), in_type = it,
      extent = as.character(a$extent %||% NA_character_), distinguished = !isFALSE(rw$distinguished),
      stringsAsFactors = FALSE)
  }
  if (!length(out)) return(empty)
  unique(do.call(rbind, out))
}

#' The types of 2008 for a class of 1977 (chapter 6 of the Field Guide of
#' 2008, read the other way round): the rows that name the subtype, else the
#' lower units of the subtype, else the type; for a type, the rows of the
#' type and of its subtypes, else of its lower units; for a group, those of
#' its types.
#' @noRd
.u77_corr <- function(r, t) {
  empty <- .kidpr_c77_types_of("", level = "none")
  if (r$status == "read_2008") return(list(rows = empty, level = "2008 name"))
  if (!r$status %in% c("read", "read_synonym")) return(list(rows = empty, level = NA_character_))
  in_t <- function(rows, type) rows[is.na(rows$in_type) | .kidpr_c77_norm(rows$in_type) == .kidpr_c77_norm(type), , drop = FALSE]
  short_of <- function(s, type) paste(setdiff(.u77_words(s), .u77_words(type)), collapse = " ")
  if (r$level == "group") {
    parts <- lapply(r$members %||% t$groups[[r$group]], function(ty) .u77_corr(list(status = "read", level = "type", type = ty,
                                                                    subtype = NA_character_), t)$rows)
    rows <- unique(do.call(rbind, c(if (is.null(r$members)) list(.kidpr_c77_types_of(r$group)), parts)))
    return(list(rows = rows, level = if (nrow(rows)) "group (its types)" else NA_character_))
  }
  if (!is.na(r$subtype)) {
    short <- short_of(r$subtype, r$type)
    rows <- in_t(rbind(.kidpr_c77_types_of(r$subtype, level = "subtype"),
                       if (nzchar(short)) .kidpr_c77_types_of(short, in_type = r$type, level = "subtype")), r$type)
    if (nrow(rows)) return(list(rows = unique(rows), level = "subtype"))
    # v0.9.520 (Hugo, 2026-12-15): the subtype written short in its type
    rows <- .u77_short_rows(r$subtype, r$type)
    if (nrow(rows)) return(list(rows = unique(rows), level = "subtype (written short in the table)"))
    rows <- .u77_rows_in_type(r$type, starts = if (nzchar(short)) short else r$subtype)
    rows <- rows[!rows$level %in% c("type", "subtype"), , drop = FALSE]
    if (nrow(rows)) return(list(rows = unique(rows), level = "lower units of the subtype"))
    rows <- .kidpr_c77_types_of(r$type, level = "type")
    return(list(rows = rows, level = if (nrow(rows)) "type (the subtype is not in the table)" else NA_character_))
  }
  rows <- .kidpr_c77_types_of(r$type, level = "type")
  lv <- "type"
  subs <- vapply(t$types[[r$type]]$subtypes %||% list(), `[[`, "", "name")
  sr <- list()
  for (s in subs) {
    short <- short_of(s, r$type)
    sr[[length(sr) + 1L]] <- .kidpr_c77_types_of(s, level = "subtype")
    if (nzchar(short)) sr[[length(sr) + 1L]] <- .kidpr_c77_types_of(short, in_type = r$type, level = "subtype")
  }
  sr <- if (length(sr)) in_t(do.call(rbind, sr), r$type) else empty
  if (nrow(sr)) { rows <- rbind(rows, sr); lv <- if (nrow(rows) > nrow(sr)) "type and its subtypes" else "its subtypes" }
  if (!nrow(rows)) {
    rows <- .u77_rows_in_type(r$type)
    lv <- "lower units of the type"
  }
  list(rows = unique(rows), level = if (nrow(rows)) lv else NA_character_)
}

#' Read a name of the Soviet soil classification of 1977
#'
#' Reads a soil name of the classification of the USSR of 1977
#' (\emph{Klassifikatsiya i diagnostika pochv SSSR}, Egorov et al. 1977) and
#' gives its type and genetic subtype, with the types of the Russian
#' classification of 2004/2008 that correspond to it. The 1977 system has no
#' key in soilKey (it is not in force); its names are read, as
#' \code{translate_sk_mksp_label()} reads the Slovak ones.
#'
#' \strong{Classes}: the 72 types and 185 genetic subtypes of the book, as
#' printed (names and pages in
#' \code{system.file("rules", "ussr1977", "classes.yaml", package = "soilKey")}).
#' A name is written in Russian, the type and then the subtype
#' (\code{"chernozemy tipichnye"} in Cyrillic), or the subtype alone when the
#' book prints it so (\code{"dernovo-podzolistye"}). Case, the letter yo,
#' hyphens and the word "pochvy" do not matter; words in parentheses are not
#' read. The thermal facies words (\code{"umerenno kholodnye
#' promerzayushchie"}), the use words (\code{"osvoennye"},
#' \code{"oroshaemye"}), the genera of the type and the terms of the
#' appendices (texture, stoniness, salinity, gypsum, carbonates) are read and
#' reported; other words are returned in \code{other_words}, not read.
#'
#' \strong{Other names}: a synonym the book prints (\code{"burozemy"} for the
#' brown forest soils) is read, status \code{"read_synonym"}; a name written
#' with or without a hyphen where the book writes it otherwise is flagged
#' \code{spelling_variant}; the floodplain soils of later maps
#' (\code{"poimennye"}) are read as the alluvial soils of 1977, soilKey's
#' reading, flagged \code{synonym_soilkey}. A name that is not of 1977 but is
#' a type of the Field Guide of 2008 (podzols, podburs, palevye soils of the
#' 1988 map legend) is read as that type, status \code{"read_2008"}.
#'
#' \strong{Correspondence}: the types of 2008 come from the correlation of
#' chapter 6 of the Field Guide of 2008 (pp. 139-161), which gives for each
#' type of 2004 the units of 1977 it stands for; it is read the other way
#' round: the rows that name the subtype, or the type when the subtype is not
#' named (\code{correspondence_level}), with the extent the table gives
#' (full, mostly, partly, approximately). A subtype the table writes short
#' inside its type (without some words of the type) is found, and a label with
#' a use word also takes the rows that name its unit in that use form (since
#' v0.9.520). The table covers the soils of
#' Russia only: a type of 1977 of Central Asia, the Caucasus or the
#' subtropics (sierozems, takyrs, zheltozems, krasnozems, the irrigated
#' soils) is read with no type of 2008. No WRB name is given: there is no
#' published correlation of 1977 or 2008 with WRB in hand (Hugo,
#' 2026-12-14).
#'
#' Since v0.9.514 (decisions of 2026-12-14).
#'
#' @param label Character vector of names (Russian, Cyrillic). If missing and
#'   \code{pedon} is given, the site column \code{reference_ussr1977} of each
#'   pedon is read.
#' @param pedon Optional \code{\link{PedonRecord}} or list of them.
#' @return A data frame, one row per label: \code{label}, \code{status}
#'   (\code{"read"}, \code{"read_synonym"}, \code{"read_2008"},
#'   \code{"ambiguous"}, \code{"not_read"}), \code{level} (\code{"group"},
#'   \code{"type"}, \code{"subtype"}, \code{"type_2008"}), \code{group_1977},
#'   \code{type_1977}, \code{subtype_1977}, \code{page_1977},
#'   \code{genus_1977}, \code{facies}, \code{use}, \code{other_words},
#'   \code{kidpr2008_types} (codes), \code{kidpr2008_extent} (each code with
#'   the extent the table gives), \code{kidpr2008_names} (English) and
#'   \code{kidpr2008_names_native}, \code{correspondence_level},
#'   \code{flags} and \code{notes}. The attribute \code{"correspondence"}
#'   holds, for each label, the rows of the table of chapter 6 used.
#' @references Egorov, V. V., Fridland, V. M., Ivanova, E. N., Rozov, N. N.,
#'   Nosin, V. A., Friev, T. A. (1977). \emph{Klassifikatsiya i diagnostika
#'   pochv SSSR}. Kolos, Moscow.
#'
#'   Shishov, L. L., Tonkonogov, V. D., Lebedeva, I. I., Gerasimova, M. I.
#'   (2008). \emph{Polevoi opredelitel' pochv Rossii}. Pochvennyi institut im.
#'   V. V. Dokuchaeva, Moscow. Chapter 6.
#' @seealso \code{classify_kidpr2008()}, \code{translate_sk_mksp_label()},
#'   \code{translate_cn_genetic_label()}.
#' @examples
#' # typical chernozems; podzolic soils of the sod-podzolic subtype, with a
#' # facies and a use word; a sierozem (no type of 2008). Each label is
#' # written word by word to keep the lines short.
#' u <- function(...) paste0(...)
#' x <- translate_ussr1977_label(c(
#'   u("\u0447\u0435\u0440\u043d\u043e\u0437\u0435\u043c\u044b ",
#'     "\u0442\u0438\u043f\u0438\u0447\u043d\u044b\u0435"),
#'   u("\u0434\u0435\u0440\u043d\u043e\u0432\u043e-",
#'     "\u043f\u043e\u0434\u0437\u043e\u043b\u0438\u0441\u0442\u044b\u0435 ",
#'     "\u0443\u043c\u0435\u0440\u0435\u043d\u043d\u043e ",
#'     "\u0445\u043e\u043b\u043e\u0434\u043d\u044b\u0435 ",
#'     "\u043f\u0440\u043e\u043c\u0435\u0440\u0437\u0430\u044e\u0449\u0438\u0435 ",
#'     "\u043e\u0441\u0432\u043e\u0435\u043d\u043d\u044b\u0435"),
#'   u("\u0441\u0435\u0440\u043e\u0437\u0435\u043c\u044b ",
#'     "\u0442\u0435\u043c\u043d\u044b\u0435")))
#' x[, c("status", "level", "kidpr2008_extent", "correspondence_level")]
#' @export
translate_ussr1977_label <- function(label, pedon = NULL) {
  if (!is.null(pedon) && inherits(pedon, "PedonRecord")) pedon <- list(pedon)
  if (missing(label)) {
    if (is.null(pedon)) rlang::abort("Give `label`, or `pedon` with a reference_ussr1977 site column.")
    label <- vapply(pedon, function(p) as.character(p$site$reference_ussr1977 %||% NA_character_), character(1))
  }
  label <- as.character(label)
  n <- length(label)
  if (!n) return(data.frame())
  t <- .u77_tables()
  k08 <- .u77_k08()
  na <- NA_character_
  rows <- vector("list", n)
  corr <- vector("list", n)
  for (i in seq_len(n)) {
    r <- .u77_read_one(label[i], t)
    cr <- .u77_corr(r, t)
    # v0.9.520 (Hugo, 2026-12-15): the rows that name the unit in the use
    # form of the label are added to those of the unit
    ur <- .u77_use_rows(r, t)
    use_note <- character(0)
    if (nrow(ur)) {
      key <- function(d) paste(d$type, d$row, d$name)
      ur <- ur[!key(ur) %in% key(cr$rows), , drop = FALSE]
      if (nrow(ur)) {
        cr$rows <- unique(rbind(cr$rows, ur))
        cr$level <- if (is.na(cr$level)) "its use form" else paste(cr$level, "and its use form")
        use_note <- sprintf("the table names the use form: %s",
                            paste(unique(sprintf("%s (%s)", ur$name, ur$type)), collapse = "; "))
      }
    }
    codes <- if (r$status == "read_2008") strsplit(r$k08, "; ", fixed = TRUE)[[1]] else unique(cr$rows$type[!is.na(cr$rows$type)])
    notes <- c(r$notes, use_note)
    if (r$status %in% c("read", "read_synonym") && !length(codes)) {
      notes <- c(notes, if (nrow(cr$rows)) "the table of 2008 names it, with no type of 2008" else
        "no type of 2008: the table of chapter 6 of the Field Guide of 2008 does not name it")
    }
    if (nrow(cr$rows) && any(!cr$rows$distinguished))
      notes <- c(notes, "for some of these types the table says the soils were not distinguished in 1977")
    ext <- if (length(codes) && nrow(cr$rows)) vapply(codes, function(cd) {
      e <- unique(cr$rows$extent[cr$rows$type %in% cd & !is.na(cr$rows$extent)])
      if (length(e)) sprintf("%s %s", cd, paste(e, collapse = "/")) else cd
    }, "") else character(0)
    rows[[i]] <- data.frame(
      label = label[i], status = r$status, level = r$level, group_1977 = r$group, type_1977 = r$type,
      subtype_1977 = r$subtype, page_1977 = r$page, genus_1977 = r$genus, facies = r$facies, use = r$use,
      other_words = r$other,
      kidpr2008_types = if (length(codes)) paste(codes, collapse = "; ") else na,
      kidpr2008_extent = if (length(ext)) paste(ext, collapse = "; ") else na,
      kidpr2008_names = if (length(codes)) paste(k08$name[match(codes, k08$code)], collapse = "; ") else na,
      kidpr2008_names_native = if (length(codes)) paste(k08$name_native[match(codes, k08$code)], collapse = "; ") else na,
      correspondence_level = cr$level,
      flags = paste(unique(r$flags), collapse = ";"),
      notes = paste(unique(notes[nzchar(notes)]), collapse = "; "),
      stringsAsFactors = FALSE)
    corr[i] <- list(cr$rows)
  }
  df <- do.call(rbind, rows)
  df$page_1977 <- as.integer(df$page_1977)
  attr(df, "correspondence") <- corr
  df
}
