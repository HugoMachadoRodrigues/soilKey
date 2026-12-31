# =============================================================================
# v0.9.521 (Hugo, 2026-12-15, sk_mksp) -- the criteria of the provisional key
# of the Morphogenetic Soil Classification System of Slovakia (MKSP): the
# criteria of MKSP 2000 (Saly et al. 2000, VUPOP, Bratislava; printed page =
# PDF page) under the class names of MKSP 2014 (SPS 2014, as Saksa and
# Fulajtar 2017, "SF", list them), with the three types new in 2014
# (Umbrizem, Hortizem, Technozem) read by the stand-ins of the decision
# sheet. Hugo decided on 2026-12-15 that the 2014 book will not be bought and
# accepted every recommendation of the sheet (items 1-30); they are recorded
# in inst/rules/sk_mksp/readings.yaml. Every result is provisional and
# graded C at most.
#
# Every criterion is computed once per pedon (.mksp_analyse(), memoised in a
# classification scope) as a three-valued result (TRUE, FALSE or NA with the
# attributes that would decide it) with notes naming the readings it rests
# on. The rule file reads them through criterion_mksp(). The three-valued
# helpers (.cz_tv, .cz_and, .cz_or, .cz_not, .cz_rowsum) are those of the
# Czech key (R/diagnostics-cz_tksp.R).
#
# Hugo's missing-data rules (sheet item 30): a field observation not recorded
# is absent; a measurement not recorded is undecided (except items 13 and
# 22); colour, structure, texture and boundary not recorded are undecided;
# no residual class (item 6); climate is never inferred; a measured value
# beats a designation letter.
# =============================================================================


# ---- the MKSP notation (item 30) --------------------------------------------------

# v0.9.521 (Hugo, 2026-12-15, sk_mksp item 30): the values of
# site$designation_system that declare the MKSP notation, as keys
# (.notation_key(): lower case, accents folded, only letters and digits), one
# list for the key, the shared reader (.desg_declared_notation_read()) and
# the schema.
.MKSP_DECLARED <- c("mksp", "mksp2000", "mksp2014", "skmksp", "sk", "slovak")
.mksp_key_is_mksp <- function(k) !is.na(k) && k %in% .MKSP_DECLARED

# Masters of the MKSP notation (2000 pp. 11-22); H is read for the peat of
# the FAO Guidelines when the profile is not in the MKSP notation.
.MKSP_MASTERS <- c("O", "H", "A", "E", "B", "G", "S", "C", "R", "D")

# Signs only the MKSP writes (item 30): Am-c-caron, Amn, Akp, Akm, Adi, Adr,
# Bsv, Bsh, Bvu, Bvn, Oo, Om, and the 2014 symbols Akj, Ako, Amm, Bva.
# v0.9.521 (Hugo, 2026-12-16, audit B10): Ot and Oh dropped (the TKSP writes
# Ot, KA5 and the Austrian and Irish notations write Oh); they still count
# when the MKSP is declared. Om does not match the Irish Omf (.mksp_strong()).
# v0.9.521 (Hugo, 2026-12-16, audit B4): Gro and Gor, written by the MKSP and
# the TKSP only, with the same meaning, are signs of the notation.
.MKSP_STRONG <- c("Am\u010d", "Amn", "Amm", "Akp", "Akm", "Akj", "Ako", "Adi", "Adr",
                  "Bsv", "Bsh", "Bvu", "Bvn", "Bva", "Oo", "Om", "Gro", "Gor")

# Whether the site declares the MKSP notation (TRUE), another notation
# soilKey knows (FALSE) or nothing (NA). Never inferred from the country.
.mksp_declared <- function(site) {
  k <- tryCatch(.desg_declared_key(site), error = function(e) NA_character_)
  if (is.na(k)) return(NA)
  if (.mksp_key_is_mksp(k)) return(TRUE)
  if (!is.na(tryCatch(.desg_declared_notation(site), error = function(e) NA_character_))) return(FALSE)
  NA
}

# Parse designations: the first master, all masters, the lower-case code
# after the first master (with c-caron kept), and whether it
# could be read. A slash (Ao/C) is read by its first part; leading digits
# and Roman numerals (a second layer) are dropped.
.mksp_parse <- function(x) {
  x <- as.character(x)
  n <- length(x)
  out <- data.frame(raw = x, master = rep(NA_character_, n), masters = rep(NA_character_, n),
                    code = rep("", n), lower_prefix = rep(FALSE, n), known = rep(FALSE, n),
                    stringsAsFactors = FALSE)
  for (i in seq_len(n)) {
    s <- gsub("[[:space:]]+", "", x[i])
    if (is.na(s) || !nzchar(s)) next
    s <- strsplit(s, "/", fixed = TRUE)[[1L]][1L]
    if (is.na(s) || !nzchar(s)) next
    s <- sub("^[0-9]+", "", s)
    s <- sub("^(I{1,3}|IV|V)(?=[A-Z])", "", s, perl = TRUE)
    if (grepl("^[a-z]+[A-Z]", s)) {
      out$lower_prefix[i] <- TRUE
      s <- sub("^[a-z]+", "", s)
    }
    caps <- regmatches(s, regexpr("^[A-Z]+", s))
    if (!length(caps)) next
    ups <- strsplit(caps, "")[[1L]]
    if (!all(ups %in% .MKSP_MASTERS)) next
    rest <- substring(s, nchar(caps) + 1L)
    code <- regmatches(rest, regexpr("^[a-z\u010d]*", rest))
    out$master[i] <- ups[1L]
    out$masters[i] <- paste(unique(ups), collapse = "")
    out$code[i] <- if (length(code)) code else ""
    out$known[i] <- TRUE
  }
  out
}

# The notation of a profile: mksp TRUE (the MKSP meanings are read), FALSE
# (read as the FAO Guidelines), NA (mixed: the MKSP-only readings stay
# undecided), with the reason (item 30).
.mksp_notation <- function(pedon) {
  site <- pedon$site %||% list()
  dec <- .mksp_declared(site)
  if (isTRUE(dec)) return(list(mksp = TRUE, why = "declared in site$designation_system"))
  if (isFALSE(dec)) {
    # another national notation declared: its letters are not read as the
    # FAO Guidelines (the TKSP's Aza is not a salic A); the FAO family is
    k <- tryCatch(.desg_declared_key(site), error = function(e) NA_character_)
    # v0.9.521 (Hugo, 2026-12-16, audit C4): every value of the FAO family
    # the shared reader knows (NASIS, Soil Taxonomy, SSM, guidelines, Santos,
    # CSSC, NZSC, SCSJ, CST, HSCS, Soviet, Irish SIS) and the old notations
    # are read with the FAO letters; only the notations with their own
    # letters (KA5, KA6, TKSP, ZA, RP, SRTS, Russian 2004 and, since
    # v0.9.528, the Austrian OeBS and the Polish SGP6) are not read
    fao <- !is.na(k) && (grepl("^(fao|wrb|usda|kst|sibcs)", k) || grepl(.DESG_PRESENT_DECLARED_RE, k) ||
                           k %in% .DESG_OLD_DECLARED || isTRUE(.asc_key_is_asc(k)))
    return(list(mksp = FALSE, fao = fao, why = if (fao) "site$designation_system declares the FAO Guidelines (or a notation of their family)"
                else "site$designation_system declares another national notation, whose letters are not read"))
  }
  des <- as.character(pedon$horizons$designation %||% character(0))
  des <- des[!is.na(des) & nzchar(trimws(des))]
  if (!length(des)) return(list(mksp = FALSE, why = "no designations"))
  first <- vapply(strsplit(gsub("[[:space:]]+", "", des), "/", fixed = TRUE), `[`, "", 1L)
  bare <- sub("^(I{1,3}|IV|V)(?=[A-Z])", "", sub("^[0-9]+", "", first), perl = TRUE)
  # v0.9.521 (Hugo, 2026-12-16, audit B10): Om does not match the Irish Omf
  strong <- any(vapply(.MKSP_STRONG, function(s)
    any(startsWith(bare, s) & !(s == "Om" & startsWith(bare, "Omf"))), NA))
  p <- .mksp_parse(des)
  foreign <- any(grepl("^B[a-z]*w|^A[hp]|^Bk|^Ck|^Bh|^Cr|^H", bare) | grepl("ss", bare, fixed = TRUE) |
                   p$lower_prefix | !p$known)
  if (strong && foreign) return(list(mksp = NA, why = "signs of the MKSP notation and of another one (mixed)"))
  if (strong) return(list(mksp = TRUE, why = "a sign only the MKSP notation writes"))
  list(mksp = FALSE, why = "no sign of the MKSP notation (read as the FAO Guidelines)")
}


# ---- the horizons -----------------------------------------------------------------

# Slovak, Czech and German accents folded to ASCII, lower case.
.mksp_fold <- function(x) tolower(.skm_ascii(as.character(x)))
.mksp_txt <- function(x) {
  x <- .mksp_fold(trimws(as.character(unlist(x))))
  x <- x[!is.na(x) & nzchar(x)]
  paste(x, collapse = " ")
}
.mksp_none <- "^(none|no|absent|0|not observed|nie|ziadne)"

# The rows read by the MKSP key, from the top, with the designations read,
# the depths counted from the mineral surface (item 28) and the properties
# the key needs.
.mksp_rows <- function(pedon) {
  h <- as.data.frame(pedon$horizons)
  # v0.9.521 (Hugo, 2026-12-16, D7 (a); audit C3): sorted by top depth only
  # when every top is recorded (as PedonRecord$validate() does); otherwise
  # the recorded order is kept, so a row with no top is not sent to the
  # bottom of the profile
  ord <- seq_len(nrow(h))
  if (nrow(h) && !anyNA(suppressWarnings(as.numeric(h$top_cm)))) ord <- order(h$top_cm)
  h <- h[ord, , drop = FALSE]
  n <- nrow(h)
  g <- function(nm) if (nm %in% names(h)) h[[nm]] else rep(NA, n)
  num <- function(nm) suppressWarnings(as.numeric(g(nm)))
  chr <- function(nm) { v <- .mksp_fold(trimws(as.character(g(nm)))); v[v %in% c("", "na")] <- NA; v }
  nt <- .mksp_notation(pedon)
  d <- .mksp_parse(g("designation"))
  x <- list(n = n, d = d, mksp = nt$mksp, fao = nt$fao %||% TRUE, notation_why = nt$why,
            site = if (is.list(pedon$site)) pedon$site else list(), ord = ord)
  x$raw_top <- num("top_cm"); x$raw_bot <- num("bottom_cm")
  x$clay <- num("clay_pct"); x$sand <- num("sand_pct"); x$oc <- num("oc_pct"); x$bs <- num("bs_pct")
  x$caco3 <- num("caco3_pct"); x$cf <- num("coarse_fragments_pct")
  x$ec <- ifelse(!is.na(num("ec_dS_m")), num("ec_dS_m"), num("ec_max_dS_m"))
  x$salts <- num("soluble_salts_pct"); x$ph <- num("ph_h2o"); x$ph_paste <- num("ph_saturation_extract")
  esp <- num("esp_pct"); na_c <- num("na_cmol"); cec <- num("cec_cmol")
  x$esp <- ifelse(!is.na(esp), esp, ifelse(!is.na(na_c) & !is.na(cec) & cec > 0, 100 * na_c / cec, NA))
  na_s <- num("soluble_salts_sodium_pct"); cl_s <- num("soluble_salts_chloride_pct")
  x$na_cl <- ifelse(!is.na(na_s) & !is.na(cl_s) & cl_s > 0, na_s / cl_s, NA)
  x$fe_dcb <- num("fe_dcb_pct"); x$fe_ox <- num("fe_ox_pct"); x$bd <- num("bulk_density_g_cm3")
  # v0.9.521 (Hugo, 2026-12-16, D3 (b)): free Al and pans for the Bs
  x$al_dcb <- num("al_dcb_pct"); x$al_ox <- num("al_ox_pct"); x$pan <- chr("pan_type")
  x$n_tot <- num("n_total_pct")
  # item 24: humus = OC x 1.724; combustible organic matter = loss on
  # ignition where recorded, else OC x 2 (noted)
  x$humus <- x$oc * 1.724
  loi <- num("loi_pct")
  x$comb <- ifelse(!is.na(loi), loi, x$oc * 2)
  x$comb_from_oc <- is.na(loi) & !is.na(x$oc)
  # colours: moist and dry kept apart (item 16)
  x$hue_m <- as.character(g("munsell_hue_moist")); x$hue_d <- as.character(g("munsell_hue_dry"))
  x$val_m <- num("munsell_value_moist"); x$val_d <- num("munsell_value_dry")
  x$chr_m <- num("munsell_chroma_moist"); x$chr_d <- num("munsell_chroma_dry")
  x$hue <- ifelse(is.na(x$hue_m), x$hue_d, x$hue_m)
  x$val <- ifelse(is.na(x$val_m), x$val_d, x$val_m)
  x$chr <- ifelse(is.na(x$chr_m), x$chr_d, x$chr_m)
  x$hue_rank <- .cst_hue_rank(x$hue)
  x$structure <- chr("structure_type")
  x$films <- chr("clay_films_amount"); x$films_ts <- num("clay_coatings_thin_section_pct")
  x$redox <- num("redoximorphic_features_pct")
  x$mottles <- as.logical(g("mottles_present"))
  x$reduced_pct <- suppressWarnings(pmax(num("reduced_matrix_pct"), num("reduction_colours_pct"), na.rm = TRUE))
  x$mottle_morph <- chr("mottle_morphology")
  # v0.9.521 (Hugo, 2026-12-16, audit A9): a marbled or mottled pattern
  # recorded is rust evidence (a field observation)
  x$mottled <- (!is.na(x$mottle_morph) & !grepl(.mksp_none, x$mottle_morph)) | (x$mottles %in% TRUE)
  x$structure_grade <- chr("structure_grade")
  x$nodules <- num("fe_mn_nodules_pct")
  x$slick <- chr("slickensides"); x$crack_w <- num("cracks_width_cm")
  x$artefacts <- num("artefacts_pct"); x$anthropic <- chr("anthropic_material")
  lo <- chr("layer_origin"); ro <- chr("rock_origin")
  x$origin <- trimws(paste(ifelse(is.na(lo), "", lo), ifelse(is.na(ro), "", ro)))
  x$rock_ka5 <- chr("parent_rock_ka5")
  x$recent <- as.logical(g("recent_deposit"))

  # organic rows (items 24, 28): combustible matter of 30 % or more (Oh and
  # Ot, p. 12), or of 25 % or more under an O letter (the Oo and Om, p. 11);
  # with nothing measured, the master O or H decides (a letter, noted)
  om <- d$known & d$master %in% c("O", "H")
  x$organic <- ifelse(!is.na(x$comb), x$comb >= 30 | (x$comb >= 25 & om),
               ifelse(om, TRUE, ifelse(d$known, FALSE, NA)))
  # v0.9.521 (Hugo, 2026-12-16, audit B9): OC x 2 and OC x 1.724 leave a band
  # (OC 15-17.4 %) where a row is both organic and a valid Am or Au; a row
  # designated A stays mineral unless the loss on ignition is measured at
  # 30 % or more
  x$organic[d$known & d$master == "A" & x$comb_from_oc] <- FALSE
  x$organic_letter <- is.na(x$comb) & om
  x$rock <- d$known & d$master == "R"

  # item 28: depths from the mineral surface; organic rows above it negative
  top0 <- x$raw_top
  # v0.9.521 (Hugo, 2026-12-16, audit B2): the zero is the first row that is
  # not organic; a row of unknown nature (no OC, no designation) no longer
  # moves it down
  first_min <- which(!(x$organic %in% TRUE))[1L]
  surf <- if (is.na(first_min)) suppressWarnings(min(top0, na.rm = TRUE)) else top0[first_min]
  if (!is.finite(surf)) surf <- 0
  x$surf <- surf
  x$top <- top0 - surf; x$bot <- x$raw_bot - surf
  x$mineral <- !(x$organic %in% TRUE) & !x$rock
  x$thick <- x$raw_bot - x$raw_top
  x
}

# Designation tests: in the MKSP notation (`tk`), in the FAO Guidelines
# (`fao`), with the mixed case read as undecided for the MKSP-only meanings.
.mksp_letter <- function(x, tk, fao = rep(FALSE, x$n)) {
  t <- x$mksp
  if (isFALSE(t) && isFALSE(x$fao)) return(rep(NA, x$n))
  if (isTRUE(t)) tk else if (isFALSE(t)) fao else ifelse(tk & !fao, NA, fao)
}
.mksp_code <- function(x, master, pattern) x$d$known & x$d$master %in% master & grepl(pattern, x$d$code)

# Item 29 (a): data decide where they can (a measured value beats a letter);
# otherwise the letter decides, noted; a row designated with another code of
# the same master (in the MKSP notation) or with a master that cannot hold
# the horizon is FALSE; with no designation, `absent` says whether the lack
# of data means absence (a field observation) or an undecided row.
.mksp_combine <- function(x, data, letter, absent = TRUE, hosts = "B") {
  out <- data
  und <- is.na(data)
  out[und & letter %in% TRUE] <- TRUE
  # v0.9.521 (Hugo, 2026-12-16, audit A8): a bare master letter of a host
  # ("B" with no code) names no horizon; it is read as no designation
  bare <- x$d$known & x$d$code == "" & x$d$master %in% hosts
  other <- und & (letter %in% FALSE) & x$d$known & !bare
  out[other & (absent | !(x$d$master %in% hosts) | isTRUE(x$mksp))] <- FALSE
  if (absent) out[und & (letter %in% FALSE) & (!x$d$known | bare)] <- FALSE
  out
}

# Thickness of the rows that are TRUE (sure) and of those TRUE or NA
# (possible); a depth not recorded leaves it open.
# v0.9.521 (Hugo, 2026-12-16, audit C7): summed within runs of contiguous
# rows (a gap over 0.5 cm, or a row that fails, ends a run), the thickest
# run counting, so two separate 8 cm Bv rows are not a 16 cm Bv
.mksp_runs <- function(x, ok) {
  runs <- list(); cur <- integer(0)
  for (i in seq_len(x$n)) {
    if (!ok[i]) { if (length(cur)) runs[[length(runs) + 1L]] <- cur; cur <- integer(0); next }
    if (length(cur)) {
      j <- cur[length(cur)]
      gap <- x$raw_top[i] - x$raw_bot[j]
      if (!is.na(gap) && abs(gap) > 0.5) { runs[[length(runs) + 1L]] <- cur; cur <- integer(0) }
    }
    cur <- c(cur, i)
  }
  if (length(cur)) runs[[length(runs) + 1L]] <- cur
  runs
}
.mksp_thick <- function(x, v) {
  t <- pmax(0, x$thick)
  sure_runs <- .mksp_runs(x, v %in% TRUE)
  poss_runs <- .mksp_runs(x, !(v %in% FALSE))
  sure <- max(c(0, vapply(sure_runs, function(r) sum(t[r], na.rm = TRUE), 0)))
  poss <- max(c(0, vapply(poss_runs, function(r) if (anyNA(t[r])) Inf else sum(t[r]), 0)))
  list(sure = sure, poss = poss)
}
.mksp_over <- function(x, v, lim, missing, notes = character(0), strict = TRUE) {
  th <- .mksp_thick(x, v)
  pass <- function(t) if (strict) t > lim else t >= lim
  if (pass(th$sure)) .cz_tv(TRUE, notes = notes)
  else if (pass(th$poss)) .cz_tv(NA, c(missing, if (is.infinite(th$poss)) c("top_cm", "bottom_cm")), notes)
  else .cz_tv(FALSE)
}

# The A rows at the top of the mineral soil: designated A (or S over A, as
# the Slanisko's SA); with no mineral row designated, the uppermost mineral
# row and the dark rows that follow it.
.mksp_a_rows <- function(x) {
  m <- which(x$mineral)
  if (!length(m)) return(integer(0))
  if (any(x$d$known[m])) {
    # v0.9.521 (Hugo, 2026-12-16, audits B5, C5): leading mineral rows that
    # cannot be the A (an O or H made mineral by its data, or a designation
    # the parser does not read, such as "L") are skipped; they stay mineral
    # and keep the zero of the depths
    lead <- x$d$master[m] %in% c("O", "H") | !x$d$known[m]
    k <- 1L
    while (k < length(m) && lead[k]) k <- k + 1L
    m <- m[k:length(m)]
    a <- m[x$d$known[m] & grepl("A", x$d$masters[m], fixed = TRUE)]
    # the contiguous A rows from the first mineral row
    run <- integer(0)
    for (i in a) {
      if (length(run) && !isTRUE(abs(x$top[i] - x$bot[run[length(run)]]) < 0.5)) break
      if (!length(run) && i != m[1L]) break
      run <- c(run, i)
    }
    return(run)
  }
  out <- m[1L]
  for (i in m[-1L]) {
    if (isTRUE(x$val[i] < 3.5 && x$chr[i] < 3.5 &&
               abs(x$top[i] - x$bot[out[length(out)]]) < 0.5)) out <- c(out, i) else break
  }
  out
}

# The reference row for the parent material (Bv against the C): the
# deepest mineral row designated C below `i`, else the deepest mineral row
# below it; NA when there is none.
.mksp_ref_row <- function(x, i) {
  # v0.9.521 (Hugo, 2026-12-16, audit B6): a gley horizon (Gr, Gro or a row
  # designated G) is formed in place and is not the parent material
  gley <- if (is.null(x$gley)) rep(FALSE, x$n) else x$gley
  m <- which(x$mineral & seq_len(x$n) > i & !gley)
  if (!length(m)) return(NA_integer_)
  cc <- m[x$d$known[m] & x$d$master[m] == "C"]
  if (length(cc)) return(cc[length(cc)])
  m[length(m)]
}

# Clay coatings over 10 % of the surfaces (Bt, 2000 p. 17; item 21): a
# thin-section share, else the abundance class (none, very few and few are
# under 10 %; many, abundant and dominant over it; common, 5-15 %, does not
# decide).
.mksp_films10 <- function(x) {
  cls <- x$films
  by_cls <- ifelse(is.na(cls), NA,
            ifelse(grepl(paste0(.mksp_none, "|very few|few"), cls), FALSE,
            ifelse(grepl("many|abundant|dominant|continuous", cls), TRUE, NA)))
  ifelse(!is.na(x$films_ts), x$films_ts > 10, by_cls)
}

# Rock class of the substrate (item 25 (a)): carbonate (Rendzina rocks:
# limestone, dolomite, and, as the footnote of p. 43 says, serpentinite and
# gypsum), carbonate-silicate (marl, flysch, calcareous sandstone),
# silicate, or unconsolidated sediment, read from rock names (Slovak, Czech,
# English, German) and from the MKSP substrate codes (2000 pp. 28-30); with
# no name, the carbonate measured on the rock or its debris: 75 % or more is
# carbonate (as the TKSP reading R5), under 0.3 % silicate (the C of p. 22),
# between them carbonate-silicate.
# v0.9.521 (Hugo, 2026-12-16, audit C1): the MKSP substrate codes (2000 pp.
# 28-30) of free-text fields, read only where a code stands alone in
# parentheses ("loess (ne2)") or is the whole value ("nf"), so that English
# words ("at", "no", "i", "m", "t") are not read as codes.
.mksp_codes <- function(v) {
  v <- .mksp_fold(trimws(as.character(unlist(v))))
  v <- v[!is.na(v) & nzchar(v)]
  out <- character(0)
  for (s in v) {
    m <- regmatches(s, gregexpr("\\(\\s*[a-z0-9]+\\s*\\)", s))[[1L]]
    out <- c(out, gsub("[^a-z0-9]", "", m))
    if (grepl("^[a-z0-9]+$", s)) out <- c(out, s)
  }
  unique(out)
}

.mksp_rock_class <- function(x) {
  site <- x$site
  words <- .mksp_txt(c(site[["parent_material"]], x$origin, x$rock_ka5))
  # v0.9.521 (Hugo, 2026-12-16, audit C1): codes only in parentheses or alone
  tok <- .mksp_codes(c(site[["parent_material"]], x$origin, x$rock_ka5))
  code <- function(cc) any(tok %in% cc)
  # v0.9.521 (Hugo, 2026-12-16, audit B8): the Slovak slien (marl) read; the
  # sediment words read at word starts ("sedimentary" and "sandy" are not
  # sediments); the first material named decides, in place of the sandstone
  # veto ("loess over sandstone" is a loess)
  pat <- c(
    unconsolidated = "spras|loess|loss|piesok|piesk[ uy]|pisek|\\bsands?\\b|strk|sterk|gravel|kies|naplav|nanos|alluv|aluv|fluv|\\bsediments?\\b|deluv|koluv|colluv|terras|terrace|proluv|eolick|aeol|blown|moren|morain|glacial|till",
    carbonate_silicate = "slin|slien|marl|mergel|flys|vapnit[a-z]* (piesk|piskov|bridl)|calcareous (sandstone|shale|siltstone|conglom)|opuk|kalksandstein",
    carbonate = "vapen|limestone|kalkstein|dolomit|chalk|kried|kreide|travertin|serpentin|sadrovec|gyps|sadr",
    silicate = "zul|granit|granodiorit|kremen|quartzit|rula|ruly|gneis|svor|schist|fylit|phyll|cadic|basalt|andezit|andesit|diorit|gabr|ryolit|rhyolit|syenit|amfibolit|amphibolit|droby|greywacke|grauwacke|pieskovec|piskovec|sandstone|sandstein|bridl|shale|slate|schiefer|tuf|porfyr|porphyr|kvarcit")
  # the sand of a sandstone is the rock, not a sediment
  pos <- vapply(names(pat), function(k) {
    w <- if (k == "unconsolidated") gsub("pieskovec|piskovec|sandstone|sandstein|kalksandstein", "#", words) else words
    r <- regexpr(pat[[k]], w, perl = TRUE)
    if (r > 0) as.numeric(r) else Inf
  }, 0)
  by_code <- if (any(grepl("^n[ftpdglms]$|^ne[123]$|^no$", tok))) "unconsolidated"
    else if (code(c("sb", "sm", "sbc", "smc"))) "carbonate_silicate"
    else if (code(c("sv", "se", "svc"))) "carbonate"
    else if (code(c("i", "m", "t"))) "silicate" else NA_character_
  # a code recorded decides; else the first material named (a sediment
  # named first: gravel of granite is a sediment)
  cls <- if (!is.na(by_code)) by_code else if (all(is.infinite(pos))) NA_character_
         else names(pos)[which.min(pos)]
  note <- character(0)
  possible <- c("carbonate", "carbonate_silicate", "silicate", "unconsolidated")
  if (is.na(cls)) {
    grade <- function(cc) if (cc >= 75) "carbonate" else if (cc < 0.3) "silicate" else "carbonate_silicate"
    # v0.9.521 (Hugo, 2026-12-16, D1 (a)): the carbonate measured gives the
    # class only where consolidation is known: an R row, or a C (or an
    # undesignated row) with 50 % or more coarse fragments
    cons <- x$rock | (!is.na(x$cf) & x$cf >= 50 & (!x$d$known | x$d$master == "C"))
    rr <- which(cons & !is.na(x$caco3))
    rc <- which(x$d$known & x$d$master == "C" & !is.na(x$caco3))
    if (length(rr)) {
      cls <- grade(x$caco3[rr[length(rr)]])
      note <- "item 25 (a): rock class from the carbonate measured on the rock or its debris (75 % and 0.3 %)"
    } else if (length(rc)) {
      # D1 (a): a C of unknown consolidation gives the carbonate grade only;
      # whether it is rock or a loose sediment stays undecided
      possible <- c(grade(x$caco3[rc[length(rc)]]), "unconsolidated")
      note <- "D1 (a): carbonate measured on a C of unknown consolidation; rock or sediment undecided (Hugo, 2026-12-16)"
    }
  }
  if (identical(cls, "carbonate") && grepl("serpentin|sadrovec|gyps|sadr", words))
    note <- c(note, "item 25: serpentinite and gypsum are Rendzina rocks (2000 p. 43, footnote)")
  list(class = cls, possible = if (is.na(cls)) possible else cls, notes = note)
}


# ---- the criteria -------------------------------------------------------------------

.mksp_analyse <- function(pedon) .memo(pedon, "mksp_analyse", list(), .mksp_analyse_compute(pedon))

.mksp_analyse_compute <- function(pedon) {
  x <- .mksp_rows(pedon)
  f <- list(x = x)
  n <- x$n
  site <- x$site
  if (n == 0L) return(f)
  idx <- seq_len(n)
  first_true <- function(v) { w <- which(v %in% TRUE); if (length(w)) w[1L] else NA_integer_ }
  mn <- x$mineral

  # ---- the surface A: Am, Au, Ao (items 16-18; 2000 pp. 12-13)
  a <- .mksp_a_rows(x)
  # item 16 (a): the moist colour decides; the dry value (under 5.5) only
  # where no moist colour is recorded
  dark <- ifelse(!is.na(x$val_m) | !is.na(x$chr_m),
                 .and3v(ifelse(is.na(x$val_m), NA, x$val_m < 3.5), ifelse(is.na(x$chr_m), NA, x$chr_m < 3.5)),
                 ifelse(is.na(x$val_d), NA, x$val_d < 5.5))
  hum <- ifelse(is.na(x$humus), NA, x$humus >= 1 & x$humus <= 30)
  # item 18: Am with base saturation of 50 % or more, Au under 50 %
  sat_m <- ifelse(is.na(x$bs), NA, x$bs >= 50)
  sat_u <- ifelse(is.na(x$bs), NA, x$bs < 50)
  run_of <- function(ok) {
    sure <- 0; poss <- 0; open <- FALSE; rows <- integer(0)
    for (i in a) {
      if (ok[i] %in% FALSE) break
      t <- x$bot[i] - max(x$top[i], 0)
      if (is.na(t)) { open <- TRUE; break }
      if (isTRUE(ok[i]) && sure == poss) sure <- sure + t
      poss <- poss + t
      rows <- c(rows, i)
    }
    list(sure = sure, poss = if (open) Inf else poss, rows = rows)
  }
  tv_over <- function(r, lim, strict, missing, notes = character(0)) {
    p <- function(t) if (strict) t > lim else t >= lim
    if (p(r$sure)) .cz_tv(TRUE, notes = notes) else if (p(r$poss)) .cz_tv(NA, missing, notes) else .cz_tv(FALSE)
  }
  miss_a <- c("munsell_value_moist", "munsell_chroma_moist", "oc_pct", "bs_pct")
  am_r <- run_of(.and3v(.and3v(dark, hum), sat_m))
  au_r <- run_of(.and3v(.and3v(dark, hum), sat_u))
  da_r <- run_of(.and3v(dark, hum))
  col_note <- if (any(is.na(x$val_m[a]) & !is.na(x$val_d[a]))) "item 16 (a): dry colour read where no moist colour is recorded"
  f$am <- tv_over(am_r, 10, TRUE, miss_a, c("items 16-18: Am over 10 cm, humus 1-30 %, moist value and chroma under 3.5, BS 50 % or more", col_note))
  f$au <- tv_over(au_r, 10, TRUE, miss_a, c("items 16-18: Au over 10 cm, humus 1-30 %, moist value and chroma under 3.5, BS under 50 %", col_note))
  # item 19 (a): the Am of the Cernozem is 30 cm or more (SF p. 59)
  f$am30 <- tv_over(am_r, 30, FALSE, miss_a, "item 19 (a): Am of 30 cm or more (2014, SF p. 59)")
  # item 7 (a): Umbrizem when the Au is over 30 cm (Jurani p. 97)
  f$au30 <- tv_over(au_r, 30, TRUE, miss_a, "item 7 (a): Au over 30 cm (Jurani's 30 cm, generalised; soilKey's reading)")
  f$dark_a <- tv_over(da_r, 10, TRUE, miss_a[1:3])
  # item 17 (a): C:N reported as a sign only (12 or less mollic, over 12 umbric)
  cn <- x$oc[a] / x$n_tot[a]
  if (any(!is.na(cn))) {
    s <- if (all(cn[!is.na(cn)] <= 12)) "12 or less (a mollic sign)" else "over 12 (an umbric sign)"
    f$am$notes <- c(f$am$notes, sprintf("item 17 (a): C:N of the A %s, a sign only", s))
    f$au$notes <- c(f$au$notes, sprintf("item 17 (a): C:N of the A %s, a sign only", s))
  }
  # the A kinds the types ask for: ochric (not Am, not Au); Au up to 30 cm
  # in the host types (item 7 (a))
  f$not_am <- .cz_not(f$am)
  f$ochric <- .cz_and(.cz_not(f$am), .cz_not(f$au))
  f$a_upto30 <- .cz_and(.cz_not(f$am), .cz_not(f$au30))
  f$a_any_upto30 <- .cz_not(f$au30)

  # ---- G horizons (items 15, 23, 29; 2000 pp. 19-20)
  red_col <- .reductimorphic_colour(x$hue, x$chr)
  red_col[grepl("^N", toupper(gsub("[[:space:]]", "", ifelse(is.na(x$hue), "", x$hue))))] <- TRUE
  rust <- x$redox
  # item 23: Gr with chroma of 1 or less, Gro with 2 or less
  # v0.9.521 (Hugo, 2026-12-16, audit A9): a marbled or mottled pattern
  # recorded counts as rust of 10 % or more when no share is recorded
  rust <- ifelse(!is.na(x$redox), x$redox, ifelse(x$mottled, 10, NA))
  gr_col <- .and3v(red_col, ifelse(is.na(x$chr), NA, x$chr <= 1))
  # v0.9.521 (Hugo, 2026-12-16, D6 (a)): the Gro is a grey matrix (chroma 2
  # or less, no hue asked) with oxidation features of 10 % or more; rust
  # not recorded is absent (a field observation) where the row's colour or
  # reduced share is recorded, so the data decide; with nothing recorded,
  # the letter decides
  gro_col <- ifelse(is.na(x$chr), NA, x$chr <= 2)
  rust_ok <- !is.na(rust) & rust >= 10
  gr_data <- ifelse(!is.na(x$reduced_pct), x$reduced_pct > 90,
             ifelse(gr_col %in% TRUE, ifelse(is.na(rust), TRUE, rust < 10),
             ifelse(gr_col %in% FALSE, FALSE, NA)))
  gro_data <- ifelse(!is.na(x$reduced_pct), x$reduced_pct >= 10 & x$reduced_pct <= 90 & rust_ok,
              ifelse(gro_col %in% TRUE, rust_ok,
              ifelse(gro_col %in% FALSE | (!is.na(rust) & rust < 10), FALSE, NA)))
  gr_tk <- .mksp_code(x, "G", "^r") & !.mksp_code(x, "G", "^ro")
  # v0.9.521 (Hugo, 2026-12-16, audit B4): the FAO reduced suffix r, not the
  # Gro or Gor of the Czech-Slovak notations
  gr_fao <- .mksp_code(x, c("B", "C", "G"), "r") & !grepl("ro|or", x$d$code)
  # a row designated with another horizon is not a G (hosts G only)
  gr <- .mksp_combine(x, gr_data, .mksp_letter(x, gr_tk, gr_fao), absent = FALSE, hosts = "G")
  gro <- .mksp_combine(x, gro_data, .mksp_letter(x, .mksp_code(x, "G", "^ro"), rep(FALSE, n)),
                       absent = FALSE, hosts = "G")
  not_g <- !mn | (x$d$known & x$d$master %in% c("A", "E", "O", "H", "R")) | idx %in% a
  gr[not_g] <- FALSE; gro[not_g] <- FALSE
  # no designations: the uppermost mineral row is the A
  g_miss <- c("munsell_hue_moist", "munsell_chroma_moist", "reduced_matrix_pct")
  in50 <- is.na(x$top) | x$top <= 50
  # v0.9.521 (Hugo, 2026-12-16, audit C2): a Gr (or Gro) at a depth not
  # recorded is a possible one, not an absent one
  gr50 <- if (any(gr %in% TRUE & !is.na(x$top) & x$top <= 50)) .cz_tv(TRUE)
          else if (any(!(gr %in% FALSE) & in50)) .cz_tv(NA, c(g_miss, if (any(gr %in% TRUE & is.na(x$top))) "top_cm"))
          else .cz_tv(FALSE)
  in100 <- is.na(x$top) | x$top <= 100
  gr_any100 <- if (any((gr %in% TRUE | gro %in% TRUE) & !is.na(x$top) & x$top <= 100)) .cz_tv(TRUE)
               else if (any((!(gr %in% FALSE) | !(gro %in% FALSE)) & in100)) .cz_tv(NA, g_miss)
               else .cz_tv(FALSE)
  # v0.9.521 (Hugo, 2026-12-16, audit B6): the gley rows, which are not the
  # parent material of the Bv and Bs comparisons (.mksp_ref_row())
  x$gley <- (gr %in% TRUE) | (gro %in% TRUE) | (x$d$known & x$d$master == "G")
  f$x <- x
  # item 16 (a): the comparison with the C only where both colours are
  # recorded, as a support sign
  # v0.9.521 (Hugo, 2026-12-16, audit C9): noted only when there is an Am
  r0 <- .mksp_ref_row(x, if (length(a)) max(a) else 0L)
  if (isTRUE(f$am$value) && length(a) && !is.na(r0) && !is.na(x$val_m[a[1L]]) && !is.na(x$val_m[r0])) {
    darker <- x$val_m[r0] - x$val_m[a[1L]] >= 1 ||
      (!is.na(x$chr_m[a[1L]]) && !is.na(x$chr_m[r0]) && x$chr_m[r0] - x$chr_m[a[1L]] >= 2)
    f$am$notes <- c(f$am$notes, sprintf("item 16 (a): the A is %sdarker than the C (a support sign only)",
                                        if (darker) "" else "not "))
  }
  # item 28: in light soils (sand over 70 %, clay under 15 %, the light
  # layer of p. 21) a mean water table within 50 cm identifies the Glej
  # (2000 p. 56)
  up <- which(mn & !is.na(x$top) & x$top < 50)
  light <- if (!length(up)) NA else if (any(!is.na(x$clay[up]) & x$clay[up] >= 15) ||
                                         any(!is.na(x$sand[up]) & x$sand[up] <= 70)) FALSE
           else if (anyNA(c(x$clay[up], x$sand[up]))) NA else TRUE
  gw <- suppressWarnings(as.numeric(site[["groundwater_mgw_cm"]] %||% NA))[1L]
  if (is.na(gw)) gw <- suppressWarnings(as.numeric(site[["groundwater_depth_cm"]] %||% NA))[1L]
  gw_light <- isTRUE(light) && !is.na(gw) && gw <= 50
  f$glej <- if (gw_light) .cz_tv(TRUE, notes = "item 28: a light soil with a water table within 50 cm (2000 p. 56)")
            else gr50
  if (isTRUE(f$glej$value) && !gw_light) f$glej$notes <- c(f$glej$notes, "item 15 (a): a reduced Gr starting within 50 cm")
  f$gr50 <- gr50

  # ---- the anthropogenic soils (items 8-10)
  dck <- .mksp_txt(site[["deep_cultivation_kind"]])
  mix <- suppressWarnings(as.numeric(site[["mechanical_mixing_depth_cm"]] %||% NA))[1L]
  terr <- isTRUE(as.logical(site[["terraced"]] %||% NA))
  lu <- .mksp_txt(site[["land_use"]])
  cult <- (nzchar(dck) && !grepl(.mksp_none, dck)) || !is.na(mix) || terr
  akm <- .mksp_letter(x, .mksp_code(x, "A", "^k[mj]"), rep(FALSE, n)) %in% TRUE
  akm_deep <- any(akm & !is.na(x$bot) & x$bot > 35)
  # v0.9.521 (Hugo, 2026-12-16, audit C2): an Akm or Akj with no bottom
  # recorded may reach below 35 cm
  akm_open <- any(akm & is.na(x$bot))
  # item 10 (a): deep cultivation recorded with a depth over 35 cm, or an
  # Akm or Akj reaching below 35 cm; a recorded depth beats the letter
  f$kultizem <- if (!is.na(mix)) {
      if (mix > 35) .cz_tv(TRUE, notes = "item 10 (a): cultivation recorded deeper than 35 cm")
      else .cz_tv(FALSE, notes = if (akm_deep) "item 10: the mixing depth recorded beats the Akm letter")
    } else if (akm_deep) .cz_tv(TRUE, notes = "item 10 (a): Akm or Akj reaching below 35 cm read from the designation")
    else if (akm_open) .cz_tv(NA, c("bottom_cm", "mechanical_mixing_depth_cm"))
    else if (cult) .cz_tv(NA, "mechanical_mixing_depth_cm")
    else .cz_tv(FALSE, notes = "item 30: cultivation features not recorded, read as absent")
  # item 8: the hortic horizon of WRB 2022 (hortic()); or a Kultizem with a
  # garden use recorded (item 8 (b)); or the 2014 Ako
  garden <- grepl("garden|hort|allotment|kitchen|zahrad", lu) || identical(dck, "garden")
  ako <- any(.mksp_letter(x, .mksp_code(x, "A", "^ko"), rep(FALSE, n)) %in% TRUE)
  # v0.9.521 (Hugo, 2026-12-16, D2 (b)): only a garden use or an Ako
  # suggests a hortic use; extractable P recorded alone is not a sign
  hort_sign <- garden || ako
  # v0.9.521 (Hugo, 2026-12-16, D2 (a)): the hortic horizon of WRB 2022 in
  # full, inside the MKSP key: hortic() (start within 5 cm, OC, P, 20 cm;
  # shared with WRB and unchanged) and, on its rows (else the surface A),
  # moist value and chroma of 3 or less, BS of 50 % or more and animal
  # pores of 25 % or more; pores not recorded leave it undecided
  ho <- FALSE
  if (hort_sign) {
    hr <- tryCatch(hortic(pedon), error = function(e) NULL)
    hp <- if (is.null(hr)) NA else hr$passed
    hl <- if (is.null(hr)) integer(0) else match(as.integer(hr$layers %||% integer(0)), x$ord)
    hl <- hl[!is.na(hl)]
    if (!length(hl)) hl <- a
    worm <- suppressWarnings(as.numeric(pedon$horizons$worm_holes_pct %||% rep(NA, n)))[x$ord]
    ext <- if (!length(hl)) NA else Reduce(.and3v, list(
      ifelse(is.na(x$val_m[hl]), NA, x$val_m[hl] <= 3), ifelse(is.na(x$chr_m[hl]), NA, x$chr_m[hl] <= 3),
      ifelse(is.na(x$bs[hl]), NA, x$bs[hl] >= 50), ifelse(is.na(worm[hl]), NA, worm[hl] >= 25)))
    ext <- if (any(ext %in% FALSE)) FALSE else if (any(is.na(ext))) NA else TRUE
    ho <- .and3v(hp, ext)
  }
  # v0.9.522 (Hugo, 2026-12-16, Hortizem letter): a measured value beats the
  # Ako letter, as everywhere in the key (item 30): an Ako whose recorded
  # data fail the full hortic test (worm holes measured at 5 %, say) is not
  # a Hortizem by its letter; only where the hortic measurements leave the
  # test undecided does the Ako decide, with a note
  f$hortizem <- if (isTRUE(ho)) .cz_tv(TRUE, notes = "item 8 (a), D2 (a): the hortic horizon of WRB 2022, all its criteria")
    else if (ako && is.na(ho)) .cz_tv(TRUE, notes = c("item 8: the hortic Ako read from the designation",
      "v0.9.522: the hortic measurements not all recorded, so the Ako decides by its letter"))
    else if (garden && isTRUE(f$kultizem$value)) .cz_tv(TRUE, notes = "item 8 (b): a Kultizem with a garden use recorded")
    else if (!hort_sign) .cz_tv(FALSE, notes = "item 8: no sign of hortic use recorded (garden use, Ako), read as absent (soilKey's reading; D2 (b))")
    else if (is.na(ho)) .cz_tv(NA, c("p_mehlich3_mg_kg", "oc_pct", "worm_holes_pct", "munsell_value_moist",
                                    "munsell_chroma_moist", "bs_pct"))
    else .cz_tv(FALSE, notes = if (ako) "v0.9.522: a measured value fails the hortic horizon of WRB 2022, and it beats the Ako letter")
  # item 9 (a): Technozem by the Technosols of WRB 2022, or by a transported
  # material of the technogenic class (at); Antrozem by transported material
  # of 35 cm or more that is not technogenic. Not recorded: absent.
  pm <- .mksp_txt(site[["parent_material"]])
  # v0.9.521 (Hugo, 2026-12-16, audit C1): codes in parentheses or alone
  pm_tok <- .mksp_codes(site[["parent_material"]])
  trans_words <- "transport|fill|navoz|nasyp|made ground|dump|halda|spoil|anthrop|antrop|technogen|rekultiv|reclaim"
  tech_words <- "rubble|(^| )ash|slag|waste|sludge|industrial|landfill|refuse|garbage|popol|troska|odpad|technolog|construct|stavebn"
  ad <- .mksp_letter(x, .mksp_code(x, "A", "^d"), rep(FALSE, n)) %in% TRUE
  tr_row <- (!is.na(x$anthropic) & !grepl(.mksp_none, x$anthropic)) | grepl(trans_words, x$origin) | ad
  # a transported substrate named for the site (codes ap, az, at of 2000
  # pp. 29-30, or words) is the material of every mineral row
  if (any(pm_tok %in% c("ap", "az", "at")) || grepl(trans_words, pm)) tr_row <- tr_row | mn
  # the transported cover: rows from the surface
  run <- integer(0)
  for (i in which(mn)) { if (tr_row[i]) run <- c(run, i) else break }
  # v0.9.521 (Hugo, 2026-12-16, audit C2): a depth not recorded leaves the
  # thickness open (sure and possible), not zero
  tr_t <- if (length(run)) pmax(0, x$bot[run] - pmax(x$top[run], 0)) else 0
  tr_th <- sum(tr_t, na.rm = TRUE)
  tr_poss <- if (anyNA(tr_t)) Inf else tr_th
  at_class <- any(pm_tok == "at") || grepl(tech_words, pm) ||
    any(grepl(tech_words, paste(x$anthropic[run], x$origin[run])))
  tech <- tryCatch(technic_features(pedon)$passed, error = function(e) NA)
  f$technozem <- if (isTRUE(tech)) .cz_tv(TRUE, notes = "item 9 (a): the Technosols of WRB 2022 (artefacts, technic hard material, geomembrane)")
    else if (tr_th >= 35 && at_class) .cz_tv(TRUE, notes = "item 9 (a): transported material of the technogenic class (at, 2000 pp. 29-30), 35 cm or more (soilKey's reading)")
    else if (is.na(tech) || (tr_poss >= 35 && at_class)) .cz_tv(NA, c("artefacts_pct", if (tr_poss >= 35 && at_class) c("top_cm", "bottom_cm")))
    else .cz_tv(FALSE, notes = "item 9: artefacts and transported material not recorded are absent")
  tr35 <- if (tr_th >= 35) .cz_tv(TRUE, notes = "item 9 (a): transported material of 35 cm or more (2000 p. 61)")
    else if (tr_poss >= 35) .cz_tv(NA, c("top_cm", "bottom_cm")) else .cz_tv(FALSE)
  f$antrozem <- .cz_and(tr35, .cz_not(f$technozem))

  # ---- Organozem (item 12; 2000 pp. 12, 57; SF p. 62): peat Ot (combustible
  # matter over 50 %) over 30 cm, or humolit Oh (30-50 %) with it over 50
  # cm, measured from the top of the peat (item 28); on hard rock, Ot of 10
  # cm or more or Oh of 50 cm (Organozem litozemna of 2000)
  peat_l <- .mksp_letter(x, .mksp_code(x, "O", "^t"), x$d$known & x$d$master == "H")
  humo_l <- .mksp_letter(x, .mksp_code(x, "O", "^h"), rep(FALSE, n))
  peat <- ifelse(!is.na(x$comb), x$comb > 50, ifelse(peat_l %in% TRUE, TRUE, ifelse(x$organic %in% TRUE, NA, FALSE)))
  humo <- ifelse(!is.na(x$comb), x$comb >= 30 & x$comb <= 50, ifelse(humo_l %in% TRUE, TRUE, ifelse(x$organic %in% TRUE, NA, FALSE)))
  # v0.9.521 (Hugo, 2026-12-16, audit A5): combustible matter cannot tell
  # litter from peat, so the letter decides that part: the Oo (litter) and
  # Om (sod) of MKSP 2000 p. 11, and an O of the FAO Guidelines with the
  # suffix i, e or a, are neither peat nor humolit (Litozem organogenna,
  # thick mor); only an Ot, Oh, H or an unlettered organic row is peat
  litter <- .mksp_letter(x, .mksp_code(x, "O", "^[om]"), .mksp_code(x, "O", "^[iea]")) %in% TRUE
  # v0.9.521 (Hugo, 2026-12-16, audit A5): only the FAO Guidelines (and the
  # WRB) keep peat in H; Soil Taxonomy, NASIS and the SSM write peat as Oi,
  # Oe, Oa. Declared as one of those, the O with i, e or a is read by its
  # combustible matter; with nothing declared, the letter cannot tell
  # litter from peat and the row is undecided
  dk <- tryCatch(.desg_declared_key(pedon$site %||% list()), error = function(e) NA_character_)
  if (isFALSE(x$mksp) && !isTRUE(grepl("^(fao|faowrb|wrbfao|faoguidelines|guidelines|wrb)", dk))) {
    fao_o <- .mksp_code(x, "O", "^[iea]") & litter
    litter[fao_o] <- FALSE
    if (!isTRUE(grepl("^(usda|kst|soiltaxonomy|keystosoiltaxonomy|nasis|ncss|ssm|soilsurveymanual)", dk))) {
      peat[fao_o & peat %in% TRUE] <- NA; humo[fao_o & humo %in% TRUE] <- NA
    }
  }
  peat[litter] <- FALSE; humo[litter] <- FALSE
  # v0.9.521 (Hugo, 2026-12-16, audit A6): the Organozem kultizemna (an Akp
  # over the peat, 2000 p. 57): the peat run may start below mineral A rows
  # of 35 cm or less at the surface, and is measured from its own top
  k <- 0L
  a_lead <- 0
  while (k < n && isTRUE(x$organic[k + 1L] %in% FALSE) && !x$rock[k + 1L] &&
         isTRUE(x$d$known[k + 1L] && x$d$master[k + 1L] == "A") &&
         !is.na(x$thick[k + 1L]) && a_lead + x$thick[k + 1L] <= 35) {
    a_lead <- a_lead + x$thick[k + 1L]; k <- k + 1L
  }
  if (!(k > 0L && k < n && x$organic[k + 1L] %in% TRUE)) k <- 0L
  k0 <- k
  t_p <- 0; t_ph <- 0; t_poss <- 0; open <- FALSE
  while (k < n && (x$organic[k + 1L] %in% TRUE | is.na(x$organic[k + 1L])) && !x$rock[k + 1L]) {
    k <- k + 1L
    t <- x$thick[k]
    if (is.na(t)) { open <- TRUE; next }
    if (isTRUE(peat[k])) t_p <- t_p + t
    if (isTRUE(peat[k]) || isTRUE(humo[k])) t_ph <- t_ph + t
    if (!isFALSE(peat[k]) || !isFALSE(humo[k])) t_poss <- t_poss + t
  }
  on_rock <- k < n && x$rock[k + 1L]
  below <- if (k < n) k + 1L else NA_integer_
  org_ok <- if (on_rock) (t_p >= 10 || t_ph >= 50) else (t_p > 30 || t_ph > 50)
  org_poss <- if (on_rock) t_poss >= 10 else t_poss > 30
  pk <- if (k > k0) (k0 + 1L):k else integer(0)
  ln <- c(if (any(x$organic_letter[pk])) "item 24: an organic horizon with no OC or loss on ignition recorded read by its letter",
          if (any(x$comb_from_oc[pk])) "item 24: combustible matter as OC x 2, loss on ignition not recorded",
          if (k0 > 0L) "audit A6: the peat under an A of 35 cm or less (Organozem kultizemna, 2000 p. 57)")
  f$organozem <- if (org_ok) .cz_tv(TRUE, notes = c(ln,
      if (on_rock) "item 12 (a): Ot of 10 cm or more (or Oh of 50 cm) on hard rock (Organozem litozemna, 2000 p. 57)"
      else "item 12 (a): Ot over 30 cm or Ot and Oh over 50 cm (SF p. 62), from the top of the peat",
      if (is.na(below)) "item 12: nothing recorded below the peat; the G, En or rock under it does not decide"))
    else if (org_poss || (open && k > k0)) .cz_tv(NA, c("loi_pct", "oc_pct", "top_cm", "bottom_cm"), ln)
    else .cz_tv(FALSE)

  # ---- Slanisko: the S horizon (item 22 (b); 2000 pp. 14-15, 58)
  s_let <- .mksp_letter(x, x$d$known & grepl("S", x$d$masters, fixed = TRUE),
                        .mksp_code(x, c("A", "B", "C"), "z")) %in% TRUE
  salt_sign <- any(s_let) || any(!is.na(x$ec)) || any(!is.na(x$salts)) ||
    any(suppressWarnings(as.numeric(unlist(pedon$horizons$halite_visible_pct %||% NA))) > 0, na.rm = TRUE) ||
    nzchar(.mksp_txt(pedon$horizons$salt_crust_pattern %||% NA)) || isTRUE(site[["salinised"]])
  s_data <- .and3v(.and3v(ifelse(is.na(x$ec), NA, x$ec > 15), ifelse(is.na(x$salts), NA, x$salts > 1)),
                   ifelse(is.na(x$ph_paste), NA, x$ph_paste <= 8.4))
  s_rows <- .mksp_combine(x, s_data, s_let, absent = FALSE, hosts = c("S", "A", "B", "C"))
  s_rows[!mn] <- FALSE
  f$slanisko <- if (!salt_sign) .cz_tv(FALSE, notes = "item 22 (b): no EC or salts measured and no sign of salts recorded, the S horizon read as absent")
    else .mksp_over(x, s_rows, 15, c("ec_dS_m", "soluble_salts_pct", "ph_saturation_extract"),
                    notes = c("item 22: S horizon over 15 cm (EC over 15 mS/cm, salts over 1 %, paste pH 8.4 or less)",
                              if (any(s_let & is.na(s_data))) "item 29: S read from the designation, its limits not all measured"))

  # ---- Slanec: the Bn horizon (item 22 (b); 2000 pp. 21, 59)
  n_let <- .mksp_letter(x, .mksp_code(x, "B", "^n"), .mksp_code(x, "B", "n")) %in% TRUE
  colum <- !is.na(x$structure) & grepl("column", x$structure)
  na_sign <- any(n_let) || any(!is.na(x$esp)) || any(colum)
  n_data <- .and3v(.and3v(ifelse(is.na(x$esp), NA, x$esp > 15), ifelse(is.na(x$ph), NA, x$ph > 8.4)),
                   ifelse(is.na(x$na_cl), NA, x$na_cl > 1))
  n_rows <- .mksp_combine(x, n_data, n_let, absent = FALSE)
  n_rows[!mn | idx %in% a] <- FALSE
  f$slanec <- if (!na_sign) .cz_tv(FALSE, notes = "item 22 (b): no exchangeable Na measured and no sign of a solonetz horizon recorded, read as absent")
    else .mksp_over(x, n_rows, 15, c("esp_pct", "ph_h2o", "soluble_salts_sodium_pct", "soluble_salts_chloride_pct"),
                    notes = c("item 22: Bn over 15 cm (Na over 15 %, pH over 8.4, Na:Cl over 1)",
                              if (any(n_let & is.na(n_data))) "item 29: Bn read from the designation, its limits not all measured"))

  # ---- Smonica (item 11 (b); 2000 pp. 14, 46): an Am with clay over 30 %
  # to 60 cm, cracks over 1 cm and slickensides; the wedge-shaped peds
  # (tilted 10-60 degrees, item 23) are a sign only
  r60 <- which(mn & !is.na(x$top) & x$top < 60)
  clay60 <- if (!length(r60)) .cz_tv(NA, "clay_pct")
    else if (any(!is.na(x$clay[r60]) & x$clay[r60] <= 30)) .cz_tv(FALSE)
    # v0.9.521 (Hugo, 2026-12-16, audit C6): no max() warning (replayed by
    # the memo) when no bottom is recorded within 60 cm
    else if (anyNA(x$clay[r60]) || all(is.na(x$bot[r60])) || isTRUE(max(x$bot[r60], na.rm = TRUE) < 60)) .cz_tv(NA, c("clay_pct", "bottom_cm"))
    else .cz_tv(TRUE)
  sl <- !is.na(x$slick) & !grepl(.mksp_none, x$slick)
  crw <- !is.na(x$crack_w) & x$crack_w > 1
  vl <- .mksp_letter(x, .mksp_code(x, "A", "^m[nm]"), .mksp_code(x, c("A", "B", "C"), "ss")) %in% TRUE
  vl <- vl & is.na(x$slick) & is.na(x$crack_w)
  ar <- a
  below_a <- if (length(ar)) which(mn & !is.na(x$top) & abs(x$top - x$bot[max(ar)]) < 0.5) else integer(0)
  vert <- (any(crw[ar]) && any(sl[c(ar, below_a)])) || any(vl[ar])
  wedge <- any(grepl("wedge|klin|lentic|rhomb", x$structure[c(ar, below_a)]))
  f$smonica <- .cz_and(f$am, clay60, .cz_tv(vert, notes = c(
    if (!vert) "item 11: cracks and slickensides not recorded together in the A, read as absent",
    if (vert && any(vl[ar])) "item 29: the smonica features read from the designation",
    if (vert && !wedge) "item 11 (b): wedge-shaped peds not recorded (a sign only)")))

  # ---- Ciernica (item 15 (a); 2000 pp. 13-14, 48): an Am with oxidation
  # features (Amc-caron) and a Gr or Gro within 100 cm
  ox <- (!is.na(x$nodules) & x$nodules > 0) | (!is.na(x$redox) & x$redox > 0) | (x$mottles %in% TRUE)
  amc <- .mksp_letter(x, .mksp_code(x, "A", "^m\u010d"), rep(FALSE, n)) %in% TRUE
  am_rows <- if (length(am_r$rows)) am_r$rows else a
  oxa <- any(ox[am_rows]) || any(amc[am_rows])
  # v0.9.521 (Hugo, 2026-12-16, audit C9): the note only where there is an Am
  f$ciernica <- .cz_and(f$am, .cz_tv(oxa, notes = if (!oxa && isTRUE(f$am$value)) "item 15: oxidation features in the Am not recorded, read as absent"),
                        gr_any100)
  if (isTRUE(f$ciernica$value)) f$ciernica$notes <- c(f$ciernica$notes,
    "item 15 (a): a Gr or Gro within 100 cm stands for the reduction features of 2014 (soilKey's reading; 2014 may have another limit)")

  # ---- Andozem (item 13 (a); reading R6 of the TKSP): andic properties of
  # WRB 2022 under a dark A rich in C, read only where something suggests
  # volcanic material
  volc <- grepl("vulkan|volcan|tefr|tephr|popol|(^| )ash|pumic|pemz|tuf|andezit|andesit", .mksp_txt(c(site[["parent_material"]], x$origin))) ||
    any(!is.na(suppressWarnings(as.numeric(pedon$horizons$al_ox_pct %||% NA)))) ||
    any(!is.na(suppressWarnings(as.numeric(pedon$horizons$volcanic_glass_pct %||% NA)))) ||
    any(.mksp_letter(x, .mksp_code(x, "B", "^v[na]"), .mksp_code(x, c("A", "B"), "^a$")) %in% TRUE)
  f$andozem <- if (!volc) .cz_tv(FALSE, notes = "item 13: no sign of volcanic material recorded, andic properties read as absent")
    else {
      ap <- tryCatch(andic_properties(pedon)$passed, error = function(e) NA)
      .cz_and(.cz_tv(ap, c("al_ox_pct", "fe_ox_pct", "bulk_density_g_cm3", "phosphate_retention_pct"),
                     notes = "item 13 (a): andic properties of WRB 2022, the 2000 formula being the inverse"),
              f$dark_a)
    }

  # ---- Bt, El (items 21, 22, 29; 2000 pp. 16-18)
  hum_a <- suppressWarnings(max(x$humus[a], na.rm = TRUE)); if (!is.finite(hum_a)) hum_a <- NA
  # item 22 (b): the limits "under" of the Bt and the Bg fail a row only
  # when measured above them
  lim22 <- (!is.na(x$esp) & x$esp >= 5) | (!is.na(x$fe_ox) & x$fe_ox >= 2.5) |
    (!is.na(x$humus) & (x$humus >= 1 | (!is.na(hum_a) & x$humus > hum_a / 2)))
  bt_data <- .mksp_films10(x)
  bt_rows <- .mksp_combine(x, bt_data, .mksp_letter(x, .mksp_code(x, "B", "^t"), .mksp_code(x, "B", "t")), absent = TRUE)
  bt_rows[!mn | idx %in% a | lim22] <- FALSE
  btf <- first_true(bt_rows)
  luvic <- .cz_tv(FALSE); bt_run <- integer(0)
  if (!is.na(btf)) {
    bt_run <- btf
    while (bt_run[length(bt_run)] < n && !(bt_rows[bt_run[length(bt_run)] + 1L] %in% FALSE) &&
           mn[bt_run[length(bt_run)] + 1L]) bt_run <- c(bt_run, bt_run[length(bt_run)] + 1L)
    # v0.9.521 (Hugo, 2026-12-16, audit C2): a depth not recorded leaves the
    # thickness of the Bt open, not zero
    th <- sum(pmax(0, x$thick[bt_run]), na.rm = TRUE)
    th_poss <- if (anyNA(x$thick[bt_run])) Inf else th
    upr <- which(mn & idx < btf)
    upr <- if (length(upr)) upr[length(upr)] else NA
    cu <- if (is.na(upr)) NA else x$clay[upr]
    win <- bt_run[!is.na(x$top[bt_run]) & x$top[bt_run] <= x$top[btf] + 30]
    cb <- suppressWarnings(max(x$clay[win], na.rm = TRUE)); if (!is.finite(cb)) cb <- NA
    # item 21 (a): 3 points under 15 % clay, a ratio over 1.2 from 15 to
    # 40 %, 8 points over 40 %
    incr <- if (is.na(upr)) FALSE else if (is.na(cu) || is.na(cb)) NA
            else if (cu < 15) cb - cu >= 3 else if (cu <= 40) cb / cu > 1.2 + 1e-9 else cb - cu >= 8
    let_bt <- any(.mksp_letter(x, .mksp_code(x, "B", "^t"), .mksp_code(x, "B", "t"))[bt_run] %in% TRUE)
    inote <- character(0)
    if (is.na(incr) && let_bt) { incr <- TRUE; inote <- "item 29: clay increase not measured, the Bt read from the designation" }
    luvic <- .cz_and(.cz_tv(if (th > 15) TRUE else if (th_poss > 15) NA else FALSE, c("top_cm", "bottom_cm")),
                     .cz_tv(incr, "clay_pct", inote))
    if (any(is.na(bt_data[bt_run]))) luvic$notes <- c(luvic$notes, "item 21: clay coatings not recorded (or 'common'), the Bt read from the designation")
    f$ratio <- if (is.na(cu) || is.na(cb) || cu <= 0) NA else cb / cu
  } else if (any(is.na(bt_rows) & mn)) luvic <- .cz_tv(NA, "clay_films_amount")
  f$luvic <- luvic
  # El (2000 p. 16): one value step lighter than the rows above and below,
  # chroma not higher; humus under 1 % (item 22 (b))
  el_data <- rep(NA, n)
  for (i in which(mn)) {
    up_i <- which(mn & idx < i); dn_i <- which(mn & idx > i)
    if (!length(up_i) || !length(dn_i)) { el_data[i] <- FALSE; next }
    u <- up_i[length(up_i)]; d1 <- dn_i[1L]
    if (anyNA(c(x$val[c(i, u, d1)], x$chr[c(i, u, d1)]))) next
    # v0.9.521 (Hugo, 2026-12-16, audit B11): lighter and less saturated
    # (chroma lower, not equal) than the rows above and below, over 3 cm
    el_data[i] <- x$val[i] >= x$val[u] + 1 && x$val[i] >= x$val[d1] + 1 &&
      x$chr[i] < x$chr[u] && x$chr[i] < x$chr[d1] && !isTRUE(x$thick[i] <= 3)
  }
  el_data[!is.na(x$humus) & x$humus >= 1] <- FALSE
  el_tk <- .mksp_code(x, "E", "^l")
  e_fao <- x$d$known & x$d$master == "E"
  el <- .mksp_combine(x, el_data, .mksp_letter(x, el_tk, e_fao), absent = FALSE, hosts = "E")
  el[!mn | idx %in% a] <- FALSE
  el_above <- if (is.na(btf)) .cz_tv(FALSE) else .cz_rowsum(el[idx < btf], c("munsell_value_moist", "munsell_chroma_moist"))
  f$luvizem <- .cz_and(luvic, el_above, f$ochric)
  f$hnedozem <- .cz_and(luvic, f$not_am)

  # ---- Bs (item 29 (a); 2000 p. 18): hue 10YR or redder, chroma above the
  # row below (or a redder hue); free Fe higher than above and below where
  # measured; no clay coatings; over 15 cm. With Fe not measured, the colour
  # and the letter together.
  bs_tk <- .mksp_code(x, "B", "^s")
  bs_fao <- .mksp_code(x, "B", "^(s|hs|h)")
  bs_let <- .mksp_letter(x, bs_tk, bs_fao)
  bs_rows <- ifelse(mn, NA, FALSE)
  fe <- ifelse(!is.na(x$fe_dcb), x$fe_dcb, x$fe_ox)
  # v0.9.521 (Hugo, 2026-12-16, D3 (b)): the free Fe decides the Bs only
  # where the free Al is also measured (dithionite, else oxalate) and one
  # sign of list (d) of 2000 p. 18 is present: pH under 5, BS under 30 %,
  # an organic-sesquioxide accumulation (OC higher than in the row above, or
  # a Bhs or Bsh letter), a placic pan, or no clay coatings; "no coatings"
  # alone does not count against a Bv or Bt letter. Otherwise the letter
  # decides, as where Fe is not measured.
  al <- ifelse(!is.na(x$al_dcb), x$al_dcb, x$al_ox)
  let_bvt <- .mksp_letter(x, .mksp_code(x, "B", "^[vt]"), .mksp_code(x, "B", "[wt]")) %in% TRUE
  bsh_let <- .mksp_letter(x, .mksp_code(x, "B", "^(sh|hs)"), .mksp_code(x, "B", "^(hs|sh)")) %in% TRUE
  placic <- !is.na(x$pan) & grepl("placic|iron ?pan|ironpan|thin iron", x$pan)
  films_rec <- .mksp_films10(x)
  for (i in which(mn)) {
    if (i %in% a) { bs_rows[i] <- FALSE; next }
    dn_i <- which(mn & idx > i); up_i <- which(mn & idx < i)
    films <- isTRUE(.mksp_films10(x)[i])
    if (films) { bs_rows[i] <- FALSE; next }
    red <- if (is.na(x$hue_rank[i])) NA else x$hue_rank[i] <= 20
    col <- if (!length(dn_i)) NA else {
      d1 <- dn_i[1L]
      if (anyNA(c(x$chr[i], x$chr[d1]))) NA
      else x$chr[i] > x$chr[d1] || (!is.na(x$hue_rank[i]) && !is.na(x$hue_rank[d1]) && x$hue_rank[i] < x$hue_rank[d1])
    }
    c1 <- .and3v(red, col)
    # free Fe higher than in the eluvial (or surface) rows above and in the
    # substrate (the reference row)
    e_up <- up_i[x$d$known[up_i] & x$d$master[up_i] %in% c("E", "A")]
    if (!length(e_up)) e_up <- up_i
    r_i <- .mksp_ref_row(x, i)
    # the designated E or A rows, else the poorest row above (the eluvial one)
    fe_e <- if (!length(e_up)) NA else if (any(x$d$known[up_i])) suppressWarnings(max(fe[e_up], na.rm = TRUE))
            else suppressWarnings(min(fe[e_up], na.rm = TRUE))
    if (!is.finite(fe_e)) fe_e <- NA
    fe_ok <- if (is.na(fe[i]) || is.na(fe_e) || is.na(r_i) || is.na(fe[r_i])) NA
             else fe[i] > fe_e && fe[i] > fe[r_i]
    # D3 (b): Al measured and a sign of (d), else the Fe does not decide
    u1 <- if (length(up_i)) up_i[length(up_i)] else NA
    sign_d <- isTRUE(x$ph[i] < 5) || isTRUE(x$bs[i] < 30) || bsh_let[i] || placic[i] ||
      (!is.na(u1) && isTRUE(x$oc[i] > x$oc[u1])) ||
      (isFALSE(films_rec[i]) && !let_bvt[i])
    if (is.na(al[i]) || !sign_d) fe_ok <- NA
    if (isFALSE(c1)) { bs_rows[i] <- FALSE; next }
    if (!is.na(fe_ok)) { bs_rows[i] <- .and3v(c1, fe_ok); next }
    # Fe not measured: the colour and the letter
    bs_rows[i] <- if (isTRUE(bs_let[i])) c1 else if (isFALSE(bs_let[i]) && x$d$known[i]) FALSE else if (isTRUE(c1)) NA else c1
  }
  f$podzol <- .cz_and(.mksp_over(x, bs_rows, 15, c("fe_dcb_pct", "munsell_hue_moist", "munsell_chroma_moist"),
                                 notes = "item 14 (a): the Podzol by its Bs; an Ep is not required"),
                      f$not_am)
  if (any(is.na(fe[bs_rows %in% TRUE])) && isTRUE(f$podzol$value))
    f$podzol$notes <- c(f$podzol$notes, "item 29 (a): free Fe not measured, the Bs read from its colour and letter")

  # ---- Bg, the marbled horizon (item 29 (a); 2000 pp. 18-19): marbled
  # pattern recorded, or grey and rusty over 80 % of the matrix; a field
  # observation not recorded is absent
  marb <- !is.na(x$mottle_morph) & grepl("marbl|mramor|mramorov", x$mottle_morph)
  share <- suppressWarnings(rowSums(cbind(x$redox, x$reduced_pct), na.rm = TRUE))
  share[is.na(x$redox) & is.na(x$reduced_pct)] <- NA
  bg_data <- ifelse(marb, TRUE, ifelse(is.na(share), NA, share > 80))
  bg_tk <- .mksp_code(x, "B", "^g")
  # v0.9.521 (Hugo, 2026-12-16, audit B11): the FAO Eg is a stagnic E (the
  # En of MKSP), not a marbled Bg
  bg_fao <- .mksp_code(x, "B", "^g")
  bg <- .mksp_combine(x, bg_data, .mksp_letter(x, bg_tk, bg_fao), absent = TRUE)
  bg[!mn | idx %in% a | lim22 | gr %in% TRUE | (x$d$known & x$d$master %in% c("A", "C", "G"))] <- FALSE
  # v0.9.521 (Hugo, 2026-12-16, audit C2): a Bg with no top recorded keeps
  # its value (it may start within 100 cm)
  bg100 <- bg; bg100[!is.na(x$top) & x$top > 100] <- FALSE
  # item 5 (b): the Pseudoglej has no developed Bt; soilKey reads its Bg
  # within 100 cm (the depth of the 2000 subtypes)
  f$pseudoglej <- .cz_and(.mksp_over(x, bg100, 15, c("redoximorphic_features_pct", "mottle_morphology"),
                                     notes = "item 29: Bg over 15 cm starting within 100 cm (soilKey's depth)"),
                          .cz_not(luvic), f$not_am)

  # ---- the fluvial origin (item 27; 2000 p. 41), read before the Bv
  ow <- .mksp_txt(c(x$origin, site[["landform"]], site[["landform_element"]], site[["parent_material"]]))
  # v0.9.521 (Hugo, 2026-12-16, audit C1): codes in parentheses or alone
  ow_tok <- .mksp_codes(c(x$origin, site[["landform"]], site[["landform_element"]], site[["parent_material"]]))
  # v0.9.521 (Hugo, 2026-12-16, audit C11): glaciofluvial (and fluvioglacial)
  # deposits are Pleistocene, not the Holocene fluvial sediments of p. 41
  ow_f <- gsub("glacio[a-z]*fluv[a-z]*|fluvio[a-z]*glac[a-z]*", "glacial", ow)
  # v0.9.521 (Hugo, 2026-12-16, audit A10): a river terrace (the codes nt, np,
  # nd, or the word) is a separate substrate (p. 28), not Holocene alluvium
  terrace <- grepl("terrace|terasa|terras", ow) || any(ow_tok %in% c("nt", "np", "nd"))
  fluv_re <- "fluv|alluv|aluv|naplav|flood|niva|nivn|river|stream|potok|rieka|riecn"
  fluv <- !terrace && (grepl(fluv_re, ow_f) || any(ow_tok == "nf") ||
    any(x$recent %in% TRUE & grepl("fluv|alluv", x$origin)))
  other_origin <- nzchar(ow) && !fluv
  fl <- .cz_tv(if (fluv) TRUE else if (other_origin) FALSE else NA,
               c("layer_origin", "site$landform", "site$parent_material"),
               notes = if (!fluv && !other_origin) "item 27 (a): no origin recorded, Fluvizem and Regozem left undecided")
  # v0.9.522 (Hugo, 2026-12-16, Fluvizem layering): the rows whose alluvial
  # layering is recorded: the fluvial origin of the site, or a fluvial
  # layer_origin or rock_origin of the row (glaciofluvial excluded)
  row_fluv <- fluv | (!terrace & grepl(fluv_re, gsub("glacio[a-z]*fluv[a-z]*|fluvio[a-z]*glac[a-z]*", "glacial", x$origin)))

  # ---- Bv (item 29 (a); 2000 pp. 19, 51)
  # v0.9.521 (Hugo, 2026-12-16, D4 (a)): computed before the rock types,
  # which now need no Bv over 15 cm
  bv_data <- rep(NA, n)
  strat_note <- FALSE
  strong_st <- function(s) grepl("block|prism|granul|crumb|angular|subang|polyed|column", s)
  weak_st <- function(s) grepl("massive|single|none|structureless", s)
  # v0.9.521 (Hugo, 2026-12-16, audit B11): the structure grade, where
  # recorded in both rows, also gives the structure sign (a more distinct
  # structure than the C)
  grade_n <- function(g) ifelse(is.na(g), NA, ifelse(grepl("strong", g), 3, ifelse(grepl("moderate|medium", g), 2,
                         ifelse(grepl("weak", g), 1, ifelse(grepl("none|structureless|massive|single", g), 0, NA)))))
  sg <- grade_n(x$structure_grade)
  for (i in which(mn)) {
    if (i %in% a) { bv_data[i] <- FALSE; next }
    if (!is.na(x$caco3[i]) && x$caco3[i] >= 0.3) { bv_data[i] <- FALSE; next }
    if (!is.na(x$cf[i]) && x$cf[i] >= 75) { bv_data[i] <- FALSE; next }
    r <- .mksp_ref_row(x, i)
    if (is.na(r)) { bv_data[i] <- if (x$d$known[i]) NA else FALSE; next }
    s1 <- if (anyNA(c(x$chr[i], x$chr[r]))) NA else x$chr[i] >= x$chr[r] + 1 ||
      (!is.na(x$hue_rank[i]) && !is.na(x$hue_rank[r]) && x$hue_rank[i] <= x$hue_rank[r] - 2.5 && x$chr[i] >= x$chr[r])
    s2 <- if (anyNA(c(x$fe_dcb[i], x$fe_dcb[r])) || x$fe_dcb[r] <= 0) NA else x$fe_dcb[i] >= 1.2 * x$fe_dcb[r]
    s3t <- if (anyNA(c(x$structure[i], x$structure[r]))) NA else strong_st(x$structure[i]) && weak_st(x$structure[r])
    s3g <- if (anyNA(c(sg[i], sg[r]))) NA else sg[i] > sg[r]
    s3 <- if (isTRUE(s3t) || isTRUE(s3g)) TRUE else if (is.na(s3t) && is.na(s3g)) NA else if (is.na(s3t) || is.na(s3g)) NA else FALSE
    dn <- which(mn & idx > i)
    s4 <- if (!length(dn) || anyNA(c(x$clay[i], x$clay[dn[1L]]))) NA else x$clay[i] > x$clay[dn[1L]]
    # v0.9.522 (Hugo, 2026-12-16, Fluvizem layering): recorded alluvial
    # layering is not evidence of a Bv: where the row or the row below is
    # fluvial, a clay contrast comes from the layers, so the "more clay than
    # below" sign does not count (the other signs still do)
    if (row_fluv[i] || (length(dn) && row_fluv[dn[1L]])) {
      if (isTRUE(s4)) strat_note <- TRUE
      s4 <- NULL
    }
    v <- c(s1, s2, s3, s4)
    bv_data[i] <- if (any(v %in% TRUE)) TRUE else if (any(is.na(v))) NA else FALSE
  }
  bv <- .mksp_combine(x, bv_data, .mksp_letter(x, .mksp_code(x, "B", "^v"), .mksp_code(x, "B", "w")), absent = FALSE)
  # v0.9.521 (Hugo, 2026-12-16, audit C8): a row designated S (or D) is not
  # a Bv either
  bv[!mn | idx %in% a | bt_rows %in% TRUE | bg %in% TRUE | bs_rows %in% TRUE | n_rows %in% TRUE |
       (x$d$known & x$d$master %in% c("A", "C", "G", "E", "S", "D"))] <- FALSE
  # v0.9.521 (Hugo, 2026-12-16, audit A8): where sodium is suggested and the
  # Bn is undecided, the Bv is undecided too (it must fail the Bn, p. 19 e)
  if (na_sign) bv[bv %in% TRUE & is.na(n_rows)] <- NA
  bvf <- first_true(bv)
  e_any <- (x$d$known & x$d$master == "E") | el %in% TRUE
  e_above <- !is.na(bvf) && any(e_any[idx < bvf])
  bv15 <- .mksp_over(x, bv, 15, c("munsell_chroma_moist", "structure_type", "fe_dcb_pct"),
                     notes = "item 29 (a): Bv over 15 cm, one alteration sign against the C")
  if (strat_note) bv15$notes <- c(bv15$notes,
    "v0.9.522: a clay contrast between fluvial layers is alluvial layering, not a sign of a Bv")

  # ---- rock: Litozem, Ranker, Rendzina, Pararendzina (items 25, 26)
  rk <- which(x$rock)
  rock_d <- if (length(rk)) x$top[rk[1L]] else Inf
  f$litozem <- if (is.na(rock_d)) .cz_tv(NA, c("top_cm")) else .cz_tv(rock_d <= 10,
    notes = if (rock_d <= 10) "2000 p. 39: hard rock within 10 cm")
  rc <- .mksp_rock_class(x)
  # v0.9.521 (Hugo, 2026-12-16, D1 (a)): a class that is one of the possible
  # ones (a C of unknown consolidation) is undecided; the others are FALSE
  cls_tv <- function(k) .cz_tv(if (!is.na(rc$class)) rc$class == k else if (k %in% rc$possible) NA else FALSE,
                               c("site$parent_material", "caco3_pct", "coarse_fragments_pct"), rc$notes)
  # item 26: over 50 % coarse fragments in the horizon under the A (SF p.
  # 57); an A directly on hard rock counts
  # v0.9.521 (Hugo, 2026-12-16, D5 (a)): coarse fragments not recorded under
  # the A leave the test undecided (the skeleton is part of the MKSP
  # texture, 2000 p. 25; texture not recorded is undecided); the Ranker is
  # then undecided on silicate rock and FALSE elsewhere (by the rock class)
  sub_i <- which(mn & !(idx %in% a))
  sub_i <- if (length(sub_i)) sub_i[1L] else NA
  skel <- if (is.na(sub_i)) {
      if (length(rk) && length(a)) .cz_tv(TRUE, notes = "item 26: the A lies directly on hard rock (soilKey's reading)") else .cz_tv(FALSE)
    } else if (is.na(x$cf[sub_i])) .cz_tv(NA, "coarse_fragments_pct", notes = "D5 (a): coarse fragments not recorded under the A, the Ranker undecided")
    else .cz_tv(x$cf[sub_i] > 50, notes = if (x$cf[sub_i] > 50) "item 26: over 50 % coarse fragments under the A (SF p. 57)")
  f$ranker <- .cz_and(.cz_tv(length(a) > 0), cls_tv("silicate"), skel)
  # v0.9.521 (Hugo, 2026-12-16, D4 (a)): note 2 of 2000 p. 43 (and p. 45):
  # a decarbonated Bv over 15 cm makes a Kambizem rendzinova or
  # pararendzinova (Au-Bv-Cc, p. 52), so the Rendzina and the Pararendzina
  # need no Bv over 15 cm
  no_bv <- .cz_not(bv15)
  # v0.9.522 (Hugo, 2026-12-16, D4 note): the note only where the substrate
  # is carbonate or carbonate-silicate rock; on other rocks the Bv has
  # nothing to do with the Rendzina and the note misled
  carb <- .cz_or(cls_tv("carbonate"), cls_tv("carbonate_silicate"))
  if (isFALSE(no_bv$value))
    no_bv$notes <- if (isTRUE(carb$value)) "D4 (a): a Bv over 15 cm on carbonate or carbonate-silicate rock is a Kambizem (2000 p. 43, note 2)"
                   else character(0)
  # Rendzina (2000 p. 43): Am (or an Au up to 30 cm, item 7) on hard
  # carbonate rock
  f$rendzina <- .cz_and(.cz_or(f$am, .cz_and(f$au, f$a_any_upto30)), cls_tv("carbonate"), no_bv)
  # Pararendzina (2000 p. 45): a mollic, ochric or umbric A up to 30 cm on
  # carbonate-silicate rock
  f$pararendzina <- .cz_and(.cz_tv(length(a) > 0), f$a_any_upto30, cls_tv("carbonate_silicate"), no_bv)

  # ---- Umbrizem (item 7 (a))
  f$umbrizem <- f$au30

  # ---- Cernozem (item 19 (a)): Am of 30 cm or more on unconsolidated rocks
  unc <- cls_tv("unconsolidated")
  f$cernozem <- .cz_and(f$am30, unc)

  # ---- Kambizem (item 29 (a); 2000 pp. 19, 51)
  # v0.9.521 (Hugo, 2026-12-16, D4 (a)): any A (an Am included) on carbonate
  # or carbonate-silicate rock (the KMv and KMi of note 2, p. 43); `carb`
  # is computed with the rock types above
  f$kambizem <- .cz_and(bv15,
                        .cz_tv(!e_above, notes = if (e_above) "item 5 (b): an E above the Bv excludes the Kambizem"),
                        .cz_or(f$not_am, carb))

  # ---- Fluvizem and Regozem (items 5, 27; 2000 pp. 40-41); the fluvial
  # origin (`fl`) is read with the Bv above
  f$fluvizem <- .cz_and(fl, f$ochric, .cz_not(gr50))
  # v0.9.522 (Hugo, 2026-12-16, Regozem A): the Regozem takes only an ochric
  # A (Ao), as in MKSP 2000 p. 40, or an Au up to 30 cm (item 7): an A that
  # is an Am by the key's own colour, humus and saturation criteria (items
  # 16-18) is not an Ao at any thickness, so a dark, base-saturated A of
  # 10 cm or less no longer passes as ochric; its colour or saturation not
  # recorded leaves the Ao undecided (item 30)
  am_like <- .and3v(.and3v(dark, hum), sat_m)[a]
  ao <- if (!length(a)) .cz_tv(FALSE)
    else if (any(am_like %in% TRUE)) .cz_tv(FALSE, notes = "v0.9.522: the A is an Am by its colour, humus and saturation (whatever its thickness), not the Ao of the Regozem")
    else if (anyNA(am_like)) .cz_tv(NA, miss_a, "v0.9.522: the colour or saturation of the A not recorded, so whether it is the Ao of the Regozem stays undecided")
    else .cz_tv(TRUE)
  f$regozem <- .cz_and(unc, .cz_not(fl), f$a_upto30, ao)
  # v0.9.522 (Hugo, 2026-12-16, thin mollic A): an A that is an Am by its
  # colour, humus and saturation (items 16-18) but thinner than the 30 cm of
  # the Cernozem (2014, SF p. 59; MKSP 2000 asked only the Am, item 19),
  # including one of 10 cm or less, fits no type on loose sediments or over
  # a luvic B or a Bv (the Regozem asks an Ao, the Hnedozem, the Luvizem and,
  # off carbonate rock, the Kambizem an ochric or umbric A). Hugo's rule (no
  # type silently, no invented class): the type is left undecided between
  # the neighbouring types the key's order gives (Cernozem and Hnedozem, or
  # Luvizem with an E above the Bt, over a luvic B; Kambizem, and Cernozem on
  # loose sediments, over a Bv; Cernozem and Regozem on loose sediments).
  # Generalised the same day from the Am of 11 to 29 cm.
  if (any(am_like %in% TRUE) && !isTRUE(f$am30$value)) {
    thin <- "v0.9.522: an Am (by colour, humus and saturation) thinner than the 30 cm of the Cernozem (2014); the type is left undecided between the neighbouring types (Hugo, 2026-12-16)"
    cand <- function(k) .cz_tv(NA, notes = c(thin, sprintf("v0.9.522: the %s is a candidate", k)))
    if (isTRUE(luvic$value)) {
      if (!isFALSE(unc$value) && isFALSE(f$cernozem$value)) f$cernozem <- cand("Cernozem (hnedozemna)")
      if (isTRUE(el_above$value)) { if (isFALSE(f$luvizem$value)) f$luvizem <- cand("Luvizem (an E above the Bt)") }
      else if (isFALSE(f$hnedozem$value)) f$hnedozem <- cand("Hnedozem")
      f$thin_am_note <- thin
    } else if (isTRUE(bv15$value) && isFALSE(f$kambizem$value) && !e_above) {
      f$kambizem <- cand("Kambizem")
      if (isTRUE(unc$value) && isFALSE(f$cernozem$value)) f$cernozem <- cand("Cernozem")
      f$thin_am_note <- thin
    } else if (isTRUE(unc$value) && isFALSE(f$cernozem$value)) {
      f$cernozem <- cand("Cernozem")
      if (!isTRUE(fl$value) && isFALSE(f$regozem$value)) f$regozem <- cand("Regozem")
      f$thin_am_note <- thin
    }
  }
  f
}


#' A criterion of the Slovak MKSP key
#'
#' The predicate the rule file of \code{sk_mksp} calls: one type test of the
#' provisional MKSP key (MKSP 2000 criteria under MKSP 2014 names), as
#' soilKey reads it (\code{system.file("rules", "sk_mksp", "readings.yaml",
#' package = "soilKey")}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param name The criterion (e.g. \code{"organozem"}, \code{"glej"}).
#' @param negate Whether the class needs the criterion not met.
#' @return A \code{\link{DiagnosticResult}}; its evidence lists the readings
#'   the result rests on (\code{mksp_notes}).
#' @keywords internal
#' @noRd
criterion_mksp <- function(pedon, name, negate = FALSE) {
  a <- .mksp_analyse(pedon)
  r <- a[[name]]
  if (is.null(r) || !is.list(r) || is.null(r$value)) {
    return(DiagnosticResult$new(name = name, passed = NA, missing = paste0("diagnostic_", name),
                                notes = sprintf("Unknown MKSP criterion '%s'", name)))
  }
  v <- r$value
  if (isTRUE(negate)) v <- !v
  DiagnosticResult$new(
    name = if (isTRUE(negate)) paste0("not ", name) else name,
    passed = v,
    evidence = list(mksp_notes = r$notes),
    missing = if (is.na(v)) r$missing else character(0),
    reference = "MKSP 2000 (Saly et al. 2000) pp. 11-61 under the MKSP 2014 names (Saksa and Fulajtar 2017)",
    notes = if (length(r$notes)) paste(r$notes, collapse = "; ") else NA_character_)
}
