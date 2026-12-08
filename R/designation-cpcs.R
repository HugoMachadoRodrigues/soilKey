# =============================================================================
# v0.9.330 -- the horizon notation of the French soil classification (CPCS
# 1967, pp. 11-13): Aoo and Ao (with F and H), A1, A2, A3, AB, B, (B), B1 to
# B3, C, R, a Roman numeral for a change of parent material, and the symbols
# Ca, Can, Cs, Cn, g (pseudogley), G (gley), Sa, p, h, fe, t, x, m; (A) for
# the embryonic A of raw soils and G (Go, Gr) or g as a master horizon. The
# FAO and USDA letters (E, Bw, Bt, Bs, Bh, Ck, Cr, Oi ...), which most later
# French descriptions use, are read beside them.
# =============================================================================

.CPCS_DECLARED <- c("cpcs", "cpcs1967", "french", "francaise", "fr", "cpcs 1967")

# Is a profile written in the CPCS notation? Declared in
# site$designation_system, otherwise judged from its own tokens (Aoo or Ao,
# (A), (B), Bfe, Ca or Can, Cs, Cn, Sa, a G master), never from the country.
# Where the two notations clash (Cs, Cn, n), the CPCS reading needs this.
.cpcs_notation <- function(desig, site) {
  d <- tolower(trimws(as.character((site %||% list())$designation_system %||% NA)[1L]))
  # v0.9.495 (Hugo, 2026-12-08, audit C2): the declaration was matched
  # exactly, so "CPCS-1967", "cpcs_1967", "CPCS67" or "Classification CPCS"
  # fell to the FAO letters; it is now read as the RP declaration is
  # (.rp_declared_key(): case, accents and punctuation folded)
  if (!is.na(d) && nzchar(d) && d != "na") {
    if (d %in% .CPCS_DECLARED) return(TRUE)
    k <- .rp_declared_key(site)
    if (is.na(k)) return(FALSE)
    return(grepl("cpcs", k) || k %in% gsub("[^a-z0-9]", "", .CPCS_DECLARED))
  }
  v <- vapply(as.character(desig), .cpcs_symbol, "")
  v <- v[!is.na(v) & nzchar(v)]
  if (!length(v)) return(FALSE)
  any(grepl(paste0("^(A00|Aoo|AOO|A0|Ao|AO)$|^\\((A|B)\\)|fe|",
                   "^[IVX0-9]*[ABC][0-9]*(C(an?|s|n)|Sa)[0-9]*$|^[IVX0-9]*C[0-9]*c(an?|s|n)$|",
                   "^[IVX0-9]*C(s|n|Sa|sa)$|^[IVX0-9]*G[or0]?$|^[IVX0-9]*B[123]"), v))
}

# The symbol of a designation: a Roman or Arabic numeral written apart is
# joined to the master ("II B3", p. 12); a word after a space or a slash
# ("Btg/glossic") and a bracketed letter after the master (the New Zealand
# "Bw(h)") are notes; a designation written all in lower case takes a
# capital master.
.cpcs_symbol <- function(d) {
  if (is.na(d) || !nzchar(trimws(d))) return(NA_character_)
  s <- sub("^([IVX]+|[0-9]+)[[:space:]]+(?=[A-Z(])", "\\1", trimws(as.character(d)), perl = TRUE)
  s <- strsplit(s, "[[:space:]]+")[[1L]][1L]
  s <- sub("/[a-z]{3,}.*$", "", s)
  s <- gsub("(?<=[A-Za-z0-9])\\([a-z]{1,3}\\)", "", s, perl = TRUE)
  if (grepl("^[0-9]*[abcehor][a-z0-9]*$", s)) {
    m <- regmatches(s, regexec("^([0-9]*)([a-z])([a-z]?)(.*)$", s))[[1L]]
    # the first letter is the master; a second master letter makes a
    # transition (ab, bc, ac), except the r of a weathered rock (cr)
    two <- nzchar(m[4L]) && m[3L] %in% c("a", "b", "c", "e") && m[4L] %in% c("a", "b", "c", "e")
    s <- paste0(m[2L], toupper(m[3L]), if (two) toupper(m[4L]) else m[4L], m[5L])
  }
  s
}

# One designation: its master (role), and the symbols.
#   role: "O" (Aoo, Ao, L, F, H, O), "A" (A, A1, Ap, Ah, (A)), "E" (A2, E, or
#   a g master), "AB" (A3, AB, A/B, AE), "AC", "B" (B, (B), B1 to B3, BA,
#   BC), "C" (C, CB, Cr), "R", "G" (a gley master), "other" (unreadable).
#   bstruct: a structural or colour B ((B), Bw, or a B whose only symbols
#   are accumulations of carbonate, gypsum or salts, or slickensides);
#   benriched: an enriched B (Bt, Bh, Bs, Bfe, Bo, Bn, and a plain B, B2 or
#   Bg in the CPCS notation, where B alone means enriched); NA where the
#   FAO notation leaves it open (a plain B or Bg).
.cpcs_parse_one <- function(d, cpcs) {
  out <- list(role = NA_character_, known = FALSE, embryo = FALSE, bstruct = FALSE, benriched = FALSE,
              t = FALSE, h = FALSE, fe = FALSE, g = FALSE, G = FALSE, ca = FALSE, cs = FALSE, cn = FALSE,
              sa = FALSE, p = FALSE, x = FALSE, m = FALSE, frozen = FALSE, buried = FALSE, natric = FALSE,
              ss = FALSE, wrock = FALSE, trans = FALSE, lith = 1L)
  if (is.na(d) || !nzchar(trimws(d))) return(out)
  s <- .cpcs_symbol(d)
  # a Roman (or Arabic) numeral before the master: a change of parent material
  lm <- regmatches(s, regexpr("^([IVX]+|[0-9]+)(?=[A-Z(])", s, perl = TRUE))
  if (length(lm) && nzchar(lm)) {
    rom <- c("I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX", "X", "XI", "XII", "XIII", "XIV", "XV")
    out$lith <- if (grepl("^[0-9]+$", lm)) as.integer(lm) else { k <- match(lm, rom); if (is.na(k)) 2L else k }
    s <- substring(s, nchar(lm) + 1L)
  }
  out$known <- TRUE
  rest <- ""
  pick <- function(pat, role) {
    if (grepl(pat, s, perl = TRUE)) { rest <<- sub(pat, "", s, perl = TRUE); out$role <<- role; TRUE } else FALSE
  }
  if (cpcs && grepl("^[AB][0-9]*C(an?|s|n)([0-9]|$)", s)) {
    out$role <- substr(s, 1L, 1L); rest <- substring(s, 2L)
  }
  else if (pick("^\\(A\\)", "A")) out$embryo <- TRUE
  else if (pick("^\\(B\\)", "B")) out$bstruct <- TRUE
  else if (pick("^(A00|Aoo|AOO|A0|Ao|AO)(?![0-9])", "O")) NULL
  else if (pick("^(L|F|H|O)", "O")) NULL
  else if (cpcs && pick("^A2", "E")) NULL
  else if (pick("^E", "E")) NULL
  else if (pick("^(A3|AB|A/B|AE)", "AB")) NULL
  else if (pick("^(AC|A/C)", "AC")) NULL
  else if (pick("^A", "A")) NULL
  else if (pick("^(BA|BE|B/A|BC|B/C)", "B")) out$trans <- TRUE
  else if (pick("^B", "B")) { if (grepl("^[13]($|[^0-9])", rest)) out$trans <- TRUE }
  else if (pick("^(CB|C/B|C)", "C")) NULL
  else if (pick("^R", "R")) NULL
  else if (pick("^G", "G")) NULL
  else if (pick("^g", "E")) out$g <- TRUE
  else { out$role <- "other"; return(out) }

  r0 <- sub("^[0-9]+", "", rest)
  take <- function(pat) {
    hit <- grepl(pat, r0, perl = TRUE)
    if (hit) r0 <<- gsub(pat, "", r0, perl = TRUE)
    hit
  }
  # the CPCS two-letter symbols first, then the single letters
  # in the CPCS notation a C master followed by s or n is Cs (gypsum) or Cn
  # (concretions)
  if (cpcs && out$role %in% "C" && grepl("^(s|n)$", r0)) r0 <- paste0("C", r0)
  can <- take("[Cc]an")
  ca <- take("[Cc]a") || can
  cs <- if (cpcs) take("[Cc]s") else FALSE
  cn <- if (cpcs) take("[Cc]n") else FALSE
  sa <- take("[Ss]a")
  fe <- take("fe")
  ss <- take("ss")
  ch <- strsplit(gsub("[^A-Za-z]", "", r0), "")[[1L]]
  out$t <- "t" %in% ch
  out$h <- "h" %in% ch
  out$fe <- fe || "s" %in% ch
  out$g <- out$g || "g" %in% ch
  # r: reduced (Gr, Br); a Cr is weathered rock (the USDA letter), as in
  # the other national keys
  out$G <- "G" %in% ch || out$role %in% "G" || ("r" %in% ch && out$role %in% "B")
  out$wrock <- out$role %in% "C" && "r" %in% ch
  out$ca <- ca || "k" %in% ch
  out$cs <- cs || "y" %in% ch
  out$cn <- cn || "c" %in% ch
  out$sa <- sa || "z" %in% ch
  out$p <- "p" %in% ch
  out$x <- "x" %in% ch
  out$m <- "m" %in% ch
  out$frozen <- "f" %in% ch
  out$buried <- "b" %in% ch
  out$natric <- !cpcs && "n" %in% ch
  out$ss <- ss
  if (out$role %in% "B" && !out$bstruct) {
    if (out$t || out$h || out$fe || "o" %in% ch || out$natric || "v" %in% ch) out$benriched <- TRUE
    else if ("w" %in% ch || out$ca || out$cs || out$sa || ss) out$bstruct <- TRUE
    else if (cpcs && !any(!(ch %in% c("t", "h", "g", "G", "p", "x", "m")))) out$benriched <- TRUE
    else { out$benriched <- NA; out$bstruct <- NA }
  }
  out
}

# v0.9.495 (Hugo, 2026-12-08, audit C1): a profile declared in the RP
# notation was read with the FAO and CPCS letters, so LA, LE, F, FS, OX ...
# read as organic O, RT as a rock, the h of BTh as humus, the c of Ach as
# concretions. Its designations are now translated into the CPCS symbols by
# Annex 6 of the RP (p. 393) read in reverse: each RP code takes the first
# CPCS row that lists it (rows marked "not in the CPCS", soilKey's rows and
# the slips left out), a -g adds g, a ploughed layer is an Ap, and a
# lithological numeral is kept. A code Annex 6 does not list is left blank
# (the data route).
.cpcs_from_rp_map <- function() {
  if (!is.null(.cpcs_rp_cache$map)) return(.cpcs_rp_cache$map)
  rows <- .rp_vocabulary()$annex6
  map <- character(0)
  for (r in rows) {
    if (isTRUE(r$soilkey) || isTRUE(r$all) || isTRUE(grepl("not in the CPCS", r$note %||% ""))) next
    for (cd in setdiff(as.character(unlist(r$rp)), as.character(unlist(r$slips))))
      if (!cd %in% names(map)) map[cd] <- as.character(r$cpcs)
  }
  assign("map", map, envir = .cpcs_rp_cache)
  map
}
.cpcs_rp_cache <- new.env(parent = emptyenv())

.cpcs_from_rp <- function(desig, site) {
  rd <- tryCatch(.rp_designations(desig, site), error = function(e) NULL)
  if (is.null(rd) || !isTRUE(rd$rp)) return(NULL)
  map <- .cpcs_from_rp_map()
  rom <- c("I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX", "X")
  out <- vapply(seq_along(desig), function(i) {
    if (!isTRUE(rd$known[i])) return(NA_character_)
    cd <- rd$code[i]; fam <- rd$family[i]
    ov <- rd$overlay[[i]]; ft <- rd$features[[i]]
    sym <- if ("L" %in% ov && (fam %in% c("A", "E", "S", "BT") || cd %in% c("L", "LA", "LE", "LS", "LBT"))) "Ap"
           else if (!is.na(cd) && cd %in% names(map)) map[[cd]]
           else if (!is.na(fam) && fam %in% names(map)) map[[fam]]
           else NA_character_
    if (is.na(sym)) return(NA_character_)
    if ("g" %in% ft && !grepl("g", sym, fixed = TRUE) && !sym %in% c("G", "A00", "A0F", "A0H"))
      sym <- if (sym == "A2") "A2g" else paste0(sym, "g")
    lith <- rd$lith[i]
    if (isTRUE(lith > 1L) && lith <= length(rom)) sym <- paste0(rom[lith], sym)
    sym
  }, "")
  out
}

# All the designations of a profile, as vectors.
.cpcs_designations <- function(desig, site) {
  desig <- as.character(desig)
  cpcs <- .cpcs_notation(desig, site)
  if (!cpcs && .rp_key_is_rp(.rp_declared_key(site))) {
    tr <- .cpcs_from_rp(desig, site)
    if (!is.null(tr)) { desig <- tr; cpcs <- TRUE }
  }
  rows <- lapply(desig, .cpcs_parse_one, cpcs = cpcs)
  fields <- names(.cpcs_parse_one(NA, cpcs))
  out <- lapply(fields, function(f) {
    v <- lapply(rows, `[[`, f)
    if (f == "role") vapply(v, function(z) z %||% NA_character_, "") else
    if (f == "lith") vapply(v, function(z) as.integer(z), 1L) else
      vapply(v, function(z) if (is.na(z)) NA else isTRUE(z), NA)
  })
  names(out) <- fields
  # the Canadian, New Zealand and Australian notations (declared, or the
  # country when none is declared): f on a B is iron (the podzolic Bf), not
  # frozen
  ds <- tolower(as.character((site %||% list())$designation_system %||% NA)[1L])
  ct <- toupper(trimws(as.character((site %||% list())$country %||% NA)[1L]))
  other <- (!is.na(ds) && (grepl("cssc|canad|nzsc|new zealand|^nz$|asc|austral|field handbook|nchs", ds) ||
                            .nz_key_is_nz(.notation_key(ds)))) ||
    ((is.na(ds) || !nzchar(ds) || ds == "na") && !is.na(ct) &&
       ct %in% c("CA", "CAN", "CANADA", "NZ", "NZL", "NEW ZEALAND", "AU", "AUS", "AUSTRALIA"))
  if (other && !cpcs) {
    # their own letters: f iron, v vertic, y cryoturbated, z frozen (the
    # CSSC); not the FAO plinthite, gypsum and salts
    low <- vapply(desig, function(d) { sy <- .cpcs_symbol(d); if (is.na(sy)) "" else gsub("[^a-z]", "", sub("^[^A-Za-z(]*[A-Z(][^a-z]*", "", sy)) }, "")
    out$fe <- out$fe | (out$role %in% "B" & out$frozen %in% TRUE)
    out$frozen <- grepl("z", low)
    out$sa <- out$sa & !grepl("z", low)
    out$cs <- out$cs & !grepl("y", low)
    v <- grepl("v", low) & out$role %in% "B"
    out$ss <- out$ss | v
    out$benriched[v & !(out$t | out$h | out$fe)] <- FALSE
    out$bstruct[v] <- TRUE
  }
  out$cpcs <- cpcs
  out$any_known <- any(out$known)
  out
}
