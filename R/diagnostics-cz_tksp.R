# =============================================================================
# v0.9.517 (Hugo, 2026-12-14, cz_tksp) -- the criteria of the Czech Taxonomic
# Soil Classification System (TKSP, Nemecek et al. 2011), built from the CZU
# teaching texts (Zadorova and Penizek 2020, "ZP I" and "ZP II"; Penizek and
# Zadorova 2021, "CV I") and the web list of the first edition (2001,
# klasifikace.pedologie.czu.cz, "WEB"), as Hugo decided on 2026-12-09
# (sheet item 1, option b) and confirmed on 2026-12-14. The 2011 book was not
# in hand: every class is provisional (evidence grade C at most) and is to be
# revised when the book arrives. Pages are the printed pages of ZP I unless
# another text is named. The readings are recorded in
# inst/rules/cz_tksp/readings.yaml (items of the decision sheet, all decided
# as recommended, and readings R1-R9 the implementation needed).
#
# Every criterion is computed once per pedon (.cz_analyse(), memoised in a
# classification scope) as a three-valued result: TRUE, FALSE or NA with the
# attributes that would decide it, and notes naming the readings it rests on
# (a designation read for missing data, a field observation not recorded read
# as absent, a measurement not recorded read as absent where nothing in the
# profile suggests it). The key reads them through criterion_tksp().
#
# Hugo's missing-data rules: a field observation not recorded is absent; a
# measurement not recorded is undecided; colour and structure not recorded
# are undecided; a measured value beats a designation letter; no residual
# class (item 6).
# =============================================================================


# ---- three-valued results ---------------------------------------------------------

.cz_tv <- function(value, missing = character(0), notes = character(0)) {
  list(value = as.logical(value)[1L], missing = unique(as.character(missing)),
       notes = unique(as.character(notes)))
}
.cz_and <- function(...) {
  p <- Filter(Negate(is.null), list(...))
  v <- vapply(p, function(e) e$value, NA)
  if (any(v %in% FALSE)) {
    return(.cz_tv(FALSE, notes = unlist(lapply(p[v %in% FALSE], `[[`, "notes"))))
  }
  notes <- unlist(lapply(p, `[[`, "notes"))
  if (any(is.na(v))) return(.cz_tv(NA, unlist(lapply(p[is.na(v)], `[[`, "missing")), notes))
  .cz_tv(TRUE, notes = notes)
}
.cz_or <- function(...) {
  p <- Filter(Negate(is.null), list(...))
  v <- vapply(p, function(e) e$value, NA)
  if (any(v %in% TRUE)) {
    return(.cz_tv(TRUE, notes = unlist(lapply(p[v %in% TRUE], `[[`, "notes"))))
  }
  notes <- unlist(lapply(p, `[[`, "notes"))
  if (any(is.na(v))) return(.cz_tv(NA, unlist(lapply(p[is.na(v)], `[[`, "missing")), notes))
  .cz_tv(FALSE, notes = notes)
}
.cz_not <- function(x) { x$value <- !x$value; x }

# A row vector (TRUE/FALSE/NA) with the missing attributes and notes it
# would carry, summarised as one result: TRUE if any row is TRUE.
.cz_rowsum <- function(v, missing = character(0), notes = character(0)) {
  if (any(v %in% TRUE)) return(.cz_tv(TRUE, notes = notes))
  if (any(is.na(v))) return(.cz_tv(NA, missing, notes))
  .cz_tv(FALSE, notes = notes)
}

# Czech, German and other accents folded to ASCII, lower case.
.cz_fold <- function(x) {
  x <- tolower(as.character(x))
  chartr(paste0("\u00e1\u010d\u010f\u00e9\u011b\u00ed\u0148\u00f3\u0159\u0161\u0165\u00fa",
                "\u016f\u00fd\u017e\u00e4\u00f6\u00fc"),
         "acdeeinorstuuyzaou", x)
}
.cz_txt <- function(x) {
  x <- .cz_fold(trimws(as.character(unlist(x))))
  x <- x[!is.na(x) & nzchar(x)]
  paste(x, collapse = " ")
}


# ---- the horizons -------------------------------------------------------------------

# The rows read by the Czech key, from the top, with the designations read,
# the depths counted from the mineral surface (item 8) and the properties
# the key needs.
.cz_rows <- function(pedon) {
  h <- as.data.frame(pedon$horizons)
  # v0.9.521 (Hugo, 2026-12-16, sk_mksp D7 (a); audit C3 of sk_mksp): sorted
  # by top depth only when every top is recorded (as PedonRecord$validate()
  # does); otherwise the recorded order is kept, so a row with no top is not
  # sent to the bottom of the profile
  if (nrow(h) && !anyNA(suppressWarnings(as.numeric(h$top_cm)))) h <- h[order(h$top_cm), , drop = FALSE]
  n <- nrow(h)
  g <- function(nm) if (nm %in% names(h)) h[[nm]] else rep(NA, n)
  num <- function(nm) suppressWarnings(as.numeric(g(nm)))
  chr <- function(nm) { v <- .cz_fold(trimws(as.character(g(nm)))); v[v %in% c("", "na")] <- NA; v }
  nt <- .cz_notation(pedon)
  d <- .cz_parse(g("designation"))
  x <- list(n = n, d = d, tksp = nt$tksp, notation_why = nt$why,
            site = if (is.list(pedon$site)) pedon$site else list())
  x$raw_top <- num("top_cm"); x$raw_bot <- num("bottom_cm")
  x$clay <- num("clay_pct"); x$oc <- num("oc_pct"); x$bs <- num("bs_pct")
  x$caco3 <- num("caco3_pct"); x$ec <- num("ec_dS_m"); x$cf <- num("coarse_fragments_pct")
  esp <- num("esp_pct")
  na_c <- num("na_cmol"); cec <- num("cec_cmol")
  x$esp <- ifelse(!is.na(esp), esp, ifelse(!is.na(na_c) & !is.na(cec) & cec > 0, 100 * na_c / cec, NA))
  x$phys_clay <- num("phys_clay_pct"); x$bd <- num("bulk_density_g_cm3")
  # moist colour; the dry one where no moist one is recorded
  hm <- g("munsell_hue_moist"); hd <- g("munsell_hue_dry")
  vm <- num("munsell_value_moist"); vd <- num("munsell_value_dry")
  cm <- num("munsell_chroma_moist"); cd <- num("munsell_chroma_dry")
  x$hue <- ifelse(is.na(hm), as.character(hd), as.character(hm))
  x$val <- ifelse(is.na(vm), vd, vm); x$chr <- ifelse(is.na(cm), cd, cm)
  x$hue_rank <- .cst_hue_rank(x$hue)
  x$hue_neutral <- grepl("^N", toupper(gsub("[[:space:]]", "", ifelse(is.na(x$hue), "", x$hue))))
  x$structure <- chr("structure_type")
  x$films <- chr("clay_films_amount")
  x$humus_films <- num("humus_clay_films_pct"); x$coat_val <- num("coatings_value_moist")
  x$tongue <- pmax(num("tongue_vol_pct"), num("tongue_depth_cm"), na.rm = TRUE)
  x$redox <- num("redoximorphic_features_pct")
  x$mottles <- g("mottles_present")
  x$reduced_pct <- pmax(num("reduced_matrix_pct"), num("reduction_colours_pct"), na.rm = TRUE)
  x$mottle_morph <- chr("mottle_morphology"); x$redox_loc <- chr("redox_segregations_location")
  x$nodules <- num("fe_mn_nodules_pct")
  x$slick <- chr("slickensides"); x$crack_w <- num("cracks_width_cm"); x$crack_d <- num("cracks_depth_cm")
  x$artefacts <- num("artefacts_pct"); x$anthropic <- chr("anthropic_material")
  lo <- chr("layer_origin"); ro <- chr("rock_origin")
  x$origin <- trimws(paste(ifelse(is.na(lo), "", lo), ifelse(is.na(ro), "", ro)))
  x$rock_ka5 <- chr("parent_rock_ka5")
  x$strat <- chr("stratification_pattern"); x$pressure <- chr("pressure_faces")

  # organic rows (items 13, 18): OC of 12 % with no clay to 18 % with 60 %
  # clay or more (FAO 1988); where OC is not measured, the master O, T or
  # the forest floor L, F, H decides (a letter, noted).
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp item 13; audits B2, C6): with clay
  # not recorded (as on most organic layers), OC between 12 and 18 % is
  # decided by the master O, T, L, F or H, else by a mineral master, else by
  # the clay-free line of 12 %, noted
  thr <- 12 + 0.1 * pmin(x$clay, 60)
  org_m <- d$known & d$master %in% c("O", "T", "L", "F", "H")
  band <- !is.na(x$oc) & is.na(x$clay) & x$oc >= 12 & x$oc < 18
  x$organic <- ifelse(band, ifelse(org_m | !d$known, TRUE, FALSE),
               ifelse(!is.na(x$oc) & !is.na(x$clay), x$oc >= thr,
               ifelse(!is.na(x$oc), x$oc >= 18,
               ifelse(org_m, TRUE, ifelse(d$known, FALSE, NA)))))
  x$organic_letter <- (is.na(x$oc) | band) & org_m
  x$organic_band <- band & !d$known
  x$rock <- d$known & d$master == "R"

  # item 8: depths from the mineral surface; organic rows above it negative;
  # the zero is at the first row that is not organic (audit B2)
  top0 <- x$raw_top
  first_min <- which(x$organic %in% FALSE)[1L]
  surf <- if (is.na(first_min)) suppressWarnings(min(top0, na.rm = TRUE)) else top0[first_min]
  if (!is.finite(surf)) surf <- 0
  x$surf <- surf
  x$top <- top0 - surf; x$bot <- x$raw_bot - surf
  x$mineral <- !(x$organic %in% TRUE) & !x$rock
  # item 7 (c): horizons counted for classes and types reach below 25 cm
  x$counted <- !is.na(x$bot) & x$bot > 25
  x$buried <- d$fossil | (d$known & !x$tksp %in% TRUE & grepl("b", d$code, fixed = TRUE))
  x
}

# Designation tests: in the TKSP notation (`tk`), in the FAO Guidelines
# (`fao`), with the mixed case read as undecided for the TKSP-only meanings.
.cz_letter <- function(x, tk, fao = rep(FALSE, x$n)) {
  t <- x$tksp
  if (isTRUE(t)) tk else if (isFALSE(t)) fao else ifelse(tk & !fao, NA, fao)
}
.cz_code <- function(x, master, pattern) x$d$known & x$d$master %in% master & grepl(pattern, x$d$code)

# Combine a data reading with a letter reading, row by row: data decide
# where they can (a measured value beats a letter); otherwise the letter; a
# row designated with a master that cannot hold the horizon (`hosts`), or
# with another code in the TKSP notation, is FALSE; with no designation, `absent` says whether the lack of data means
# absence (a field observation, TRUE) or an undecided row (FALSE).
.cz_combine <- function(x, data, letter, absent = TRUE, hosts = "B") {
  out <- data
  und <- is.na(data)
  out[und & letter %in% TRUE] <- TRUE
  # v0.9.517 (audit C3): a letter left undecided (mixed notation) leaves
  # the row undecided
  other <- und & (letter %in% FALSE) & x$d$known
  # in the TKSP notation another code on the same master is another horizon
  out[other & (absent | !(x$d$master %in% hosts) | isTRUE(x$tksp))] <- FALSE
  if (absent) out[und & (letter %in% FALSE) & !x$d$known] <- FALSE
  out
}

# Whether a row's moist matrix colour is grey or reduced (item 18: the G
# needs a reduced matrix of typical colour, ZP II p. 28): a reductimorphic
# colour of WRB 2022 3.2.6 criterion 1, or a chroma of 1 or less with a
# value of 4 or more (reading R2).
.cz_grey <- function(x) {
  red <- .reductimorphic_colour(x$hue, x$chr)
  grey <- !is.na(x$chr) & !is.na(x$val) & x$chr <= 1 & x$val >= 4
  ifelse(grey | red %in% TRUE, TRUE, ifelse(is.na(x$chr) | is.na(x$val) | is.na(x$hue), NA, FALSE))
}

# The A rows at the top of the mineral soil: designated A; with no
# mineral row designated, the uppermost mineral row and the dark rows that
# follow it (moist value and chroma 3.5 or less).
.cz_a_rows <- function(x) {
  m <- which(x$mineral)
  if (!length(m)) return(integer(0))
  if (any(x$d$known[m])) return(m[x$d$known[m] & x$d$masters[m] %in% c("A", "AC")])
  out <- m[1L]
  for (i in m[-1L]) {
    if (isTRUE(x$val[i] <= 3.5 && x$chr[i] <= 3.5 &&
               abs(x$top[i] - x$bot[out[length(out)]]) < 0.5)) out <- c(out, i) else break
  }
  out
}

# The reference row for the colour of the parent material (Bv): the deepest
# mineral row designated C (not buried), else the deepest mineral row that
# is not buried; NA when there is none below `i`.
.cz_ref_row <- function(x, i) {
  m <- which(x$mineral & !x$buried & seq_len(x$n) > i)
  if (!length(m)) return(NA_integer_)
  cc <- m[x$d$known[m] & x$d$master[m] == "C"]
  if (length(cc)) return(cc[length(cc)])
  m[length(m)]
}


# ---- horizon readings, row by row -------------------------------------------------------------

# Bv, the brown cambic horizon (ZP I p. 30; item 18): stronger chroma or a
# browner hue than the parent material, with a structure and no clay films.
.cz_bv_rows <- function(x) {
  a <- .cz_a_rows(x)
  cand <- x$mineral & !x$buried & !(seq_len(x$n) %in% a)
  data <- rep(NA, x$n)
  for (i in which(cand)) {
    r <- .cz_ref_row(x, i)
    if (is.na(r)) { data[i] <- if (x$d$known[i]) NA else FALSE; next }
    films <- !is.na(x$films[i]) && !grepl("^(none|no|absent|0)", x$films[i])
    if (films) { data[i] <- FALSE; next }
    st <- x$structure[i]
    if (!is.na(st) && grepl("massive|single|none|rock", st)) { data[i] <- FALSE; next }
    if (anyNA(c(x$chr[i], x$chr[r]))) next
    browner <- x$chr[i] > x$chr[r] ||
      (!is.na(x$hue_rank[i]) && !is.na(x$hue_rank[r]) && x$hue_rank[i] < x$hue_rank[r] && x$chr[i] >= x$chr[r])
    data[i] <- if (!browner) FALSE else if (is.na(st)) NA else TRUE
  }
  tk <- .cz_code(x, "B", "^[vjp]") & !.cz_code(x, "B", "^vs")
  fao <- .cz_code(x, "B", "w")
  lt <- .cz_letter(x, tk, fao)
  out <- .cz_combine(x, data, lt, absent = FALSE)
  out[!cand] <- FALSE
  out
}

# Bt, the luvic horizon's rows (ZP I p. 31): clay films recorded; with films
# not recorded, the letter Bt; a field observation not recorded is absent.
.cz_bt_rows <- function(x) {
  data <- ifelse(is.na(x$films), NA, !grepl("^(none|no|absent|0)", x$films))
  lt <- .cz_code(x, "B", "^t")
  out <- .cz_combine(x, data, lt, absent = TRUE)
  out[!x$mineral | x$buried] <- FALSE
  out
}

# Eluvial rows: albic (chroma under 3, value 6-7) and pale-brown Ev (chroma
# 3-5, value 4-5) (ZP I pp. 28-29; moist colour, else dry).
.cz_albic_rows <- function(x) {
  data <- ifelse(is.na(x$chr) | is.na(x$val), NA, x$chr < 3 & x$val >= 6)
  tk <- x$d$known & x$d$master == "E" & !grepl("^v", x$d$code)
  fao <- x$d$known & x$d$master == "E"
  lt <- .cz_letter(x, tk, fao)
  out <- .cz_combine(x, data, lt, absent = FALSE, hosts = "E")
  out[!x$mineral] <- FALSE
  # the uppermost mineral row is a surface horizon, not an eluvial one
  a <- .cz_a_rows(x)
  out[a] <- FALSE
  out
}

# G rows (ZP I pp. 32-33, ZP II p. 28; item 18): a grey or reduced matrix
# (reduced or reduction colours over half of the horizon, else the matrix
# colour, reading R2) with hydromorphic evidence (redox features recorded,
# groundwater within 150 cm not perched, or the reduced share recorded), not
# marbled and not an eluvial or surface horizon.
.cz_g_rows <- function(x, marbled) {
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp item 18; audit B1): reduced colours
  # over half of the horizon, or a reductimorphic matrix colour, are a G on
  # their own; a grey matrix (chroma 1 or less, value 4 or more) needs
  # hydromorphic evidence, three-valued: NA when nothing is recorded, so
  # that the letter decides
  red <- ifelse(!is.na(x$reduced_pct), x$reduced_pct >= 50,
                .reductimorphic_colour(x$hue, x$chr))
  grey <- ifelse(!is.na(x$reduced_pct), x$reduced_pct >= 50, .cz_grey(x))
  gw <- .groundwater_within_150(x$site)
  ev_yes <- (!is.na(x$redox) & x$redox > 0) | (x$mottles %in% TRUE) | isTRUE(gw)
  ev_no <- ((!is.na(x$redox) & x$redox == 0) | (x$mottles %in% FALSE)) & isFALSE(gw)
  hydro <- ifelse(ev_yes, TRUE, ifelse(ev_no, FALSE, NA))
  data <- ifelse(red %in% TRUE, TRUE,
          ifelse(grey %in% FALSE, FALSE,
          ifelse(grey %in% TRUE, hydro, NA)))
  data[marbled %in% TRUE] <- FALSE
  tk <- x$d$known & x$d$master == "G"
  fao <- .cz_code(x, c("B", "C"), "r")
  lt <- .cz_letter(x, tk, fao)
  out <- .cz_combine(x, data, lt, absent = TRUE)
  ex <- !x$mineral | x$buried | (x$d$known & x$d$master %in% c("A", "E"))
  if (!any(x$d$known)) ex[.cz_a_rows(x)] <- TRUE
  out[ex] <- FALSE
  out
}

# Bm rows, the marbled horizon (ZP I p. 32; item 18): pale ped faces and
# rusty ped interiors, recorded as a marbled pattern (mottle_morphology) or
# as mottles of 5 % or more inside the peds or in the matrix of a horizon
# whose matrix is not reduced (the stagnic reading of WRB 2022 3.2.14 that
# soilKey applies, reading R3); a field observation not recorded is absent.
.cz_bm_rows <- function(x) {
  marb <- !is.na(x$mottle_morph) & grepl("marbl|mramor", x$mottle_morph)
  inside <- !is.na(x$redox_loc) & grepl("within|interior|matrix", x$redox_loc)
  faces <- !is.na(x$redox_loc) & grepl("face|void|pore|channel|root|skeletan", x$redox_loc)
  grey <- ifelse(!is.na(x$reduced_pct), x$reduced_pct >= 50, .cz_grey(x))
  gw <- .groundwater_within_150(x$site)
  mott <- !is.na(x$redox) & x$redox >= 5
  data <- rep(NA, x$n)
  data[marb] <- TRUE
  none <- (!is.na(x$redox) & x$redox < 5) | (x$mottles %in% FALSE & is.na(x$redox))
  data[!marb & none] <- FALSE
  k <- !marb & mott
  data[k & inside & !(grey %in% TRUE)] <- TRUE
  data[k & faces & !inside] <- FALSE
  # mottles with no location: stagnic unless the matrix is grey or a water
  # table that is not perched lies within 150 cm (Hugo's WRB reading,
  # 2026-10-29)
  nl <- k & !inside & !faces
  data[nl] <- ifelse(grey[nl] %in% TRUE | isTRUE(gw), FALSE, ifelse(is.na(grey[nl]) | is.na(gw), NA, TRUE))
  tk <- .cz_code(x, "B", "^m")
  fao <- .cz_code(x, c("B", "E"), "g")
  lt <- .cz_letter(x, tk, fao)
  out <- .cz_combine(x, data, lt, absent = TRUE)
  out[!x$mineral | x$buried | (x$d$known & x$d$master %in% c("A", "C", "G"))] <- FALSE
  if (!any(x$d$known)) out[.cz_a_rows(x)] <- FALSE
  out
}

# Rock class of the substrate (item 21 (a), ZP I pp. 37-38): silicate,
# carbonate (limestone, dolomite) or carbonate-silicate (opuka, marlstone,
# calcareous sandstone, flysch), read from rock names in Czech, English and
# German; else (item 21 (b)) from the carbonate measured on the rock or its
# debris (R or Cr, or a row with 50 % coarse fragments or more): 75 % or more
# carbonate, under 2 % silicate, between them carbonate-silicate (numbers of
# soilKey, reading R5).
.cz_rock_class <- function(x) {
  site <- x$site
  words <- .cz_txt(c(site[["parent_material"]], x$origin, x$rock_ka5))
  has <- function(p) grepl(p, words)
  cs <- has("opuk|slinov|marl|mergel|vapnit[a-z]* (piskov|brid|slepen)|calcareous (sand|shale|conglom)|kalksandstein|flys|flysch|calcareous flysch")
  ca <- has("vapen|limestone|kalkstein|dolomit|chalk|kreide|kras")
  si <- has("zul|granit|granodiorit|kvarcit|quartzit|rul|gneis|svor|schist|fyl|phyll|cedic|basalt|andezit|andesit|diorit|gabr|hadec|serpentin|porfyr|porphyr|ryolit|rhyolit|syenit|amfibolit|amphibolit|droby|greywacke|grauwacke|piskov|sandstone|sandstein|brid|shale|slate|schiefer|tuf")
  cls <- if (cs) "carbonate_silicate" else if (ca) "carbonate" else if (si) "silicate" else NA_character_
  note <- character(0)
  if (is.na(cls)) {
    rr <- which((x$rock | (x$tksp %in% TRUE & .cz_code(x, "C", "^r")) | (!is.na(x$cf) & x$cf >= 50)) & !is.na(x$caco3))
    if (length(rr)) {
      cc <- x$caco3[rr[length(rr)]]
      cls <- if (cc >= 75) "carbonate" else if (cc < 2) "silicate" else "carbonate_silicate"
      note <- "item 21 (b): rock class from the carbonate measured on the rock or its debris (75 % and 2 %, reading R5)"
    }
  }
  list(class = cls, notes = note)
}

# Unconsolidated parent material (Regosoly, ZP I p. 38).
.cz_unconsolidated <- function(x) {
  words <- .cz_txt(c(x$site[["parent_material"]], x$origin))
  if (grepl("pisek|pisk[uy]|sand|sterk|gravel|kies|spras|loess|loss|vaty|blown|aeol|eol|alluv|fluv|sediment|nanos|deluv|koluv|colluv|terras|terrace", words) &&
      !grepl("piskovec|sandstone|sandstein", words)) return(.cz_tv(TRUE))
  if (any(x$rock) || any(x$tksp %in% TRUE & .cz_code(x, "C", "^r"))) return(.cz_tv(FALSE))
  if (nzchar(words)) return(.cz_tv(FALSE))
  .cz_tv(NA, "parent_material")
}


# ---- the criteria -----------------------------------------------------------------------------

.cz_analyse <- function(pedon) .memo(pedon, "cz_analyse", list(), .cz_analyse_compute(pedon))

.cz_analyse_compute <- function(pedon) {
  x <- .cz_rows(pedon)
  f <- list(x = x)
  n <- x$n
  site <- x$site
  if (n == 0L) return(f)
  idx <- seq_len(n)
  cnt <- x$counted & x$mineral

  # ---- Organosoly (item 14, ZP I p. 53): organic horizons of 50 cm or more
  # (30 cm or more on hard rock), measured from the top of the peat (item 8)
  org <- x$organic
  k <- 0L; th <- 0; th_hi <- 0; open_th <- FALSE
  while (k < n && !(org[k + 1L] %in% FALSE) && !x$rock[k + 1L]) {
    k <- k + 1L
    t <- x$raw_bot[k] - x$raw_top[k]
    # v0.9.517 (audit C1): a depth not recorded leaves the thickness open
    if (is.na(t)) { open_th <- TRUE; next }
    th_hi <- th_hi + t; if (isTRUE(org[k])) th <- th + t
  }
  on_rock <- k < n && x$rock[k + 1L]
  lim <- if (on_rock) 30 else 50
  ln <- c(if (any(x$organic_letter[seq_len(k)])) "item 13: an organic horizon with no OC recorded (or OC of 12-18 % with no clay) read as organic by its master",
          if (any(x$organic_band[seq_len(k)])) "item 13: OC of 12-18 % with no clay recorded and no designation read by the clay-free line of 12 %")
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp A2, B7): "nad 50 cm" is strictly over 50 cm
  f$organic <- if (if (on_rock) th >= lim else th > lim) .cz_tv(TRUE, notes = c(ln, if (on_rock) "item 14: 30 cm of organic horizons on hard rock"))
    else if (if (on_rock) th_hi >= lim else th_hi > lim) .cz_tv(NA, c("oc_pct", "clay_pct"))
    else if (open_th && any(org[seq_len(k)] %in% TRUE)) .cz_tv(NA, c("top_cm", "bottom_cm"))
    else .cz_tv(FALSE)

  # ---- Antroposoly (item 24, ZP I pp. 53-54)
  dck <- .cz_txt(site[["deep_cultivation_kind"]])
  mix <- suppressWarnings(as.numeric(site[["mechanical_mixing_depth_cm"]] %||% NA))[1L]
  az <- which(.cz_letter(x, .cz_code(x, "A", "^z"), rep(FALSE, n)) %in% TRUE & x$mineral)
  az_th <- if (length(az)) sum(pmax(0, x$bot[az] - pmax(x$top[az], 0)), na.rm = TRUE) else 0
  deep <- nzchar(dck) && !grepl("^(none|no)", dck)
  f$kultizem <- if (!deep) .cz_tv(FALSE, notes = if (!nzchar(dck)) "item 24: deep cultivation not recorded (site$deep_cultivation_kind), read as absent")
    else if (az_th >= 30 || (!is.na(mix) && mix >= 30)) .cz_tv(TRUE, notes = "item 24: Kultizem read from the deep cultivation recorded (soilKey's reading)")
    else if (is.na(mix) && !length(az)) .cz_tv(NA, "mechanical_mixing_depth_cm") else .cz_tv(FALSE)
  am <- (!is.na(x$artefacts) & x$artefacts >= 20) |
    (!is.na(x$anthropic) & !grepl("^(none|no)", x$anthropic))
  up <- which(x$mineral & x$top < 50)
  cover <- length(up) && all(am[up]) && isTRUE(suppressWarnings(max(x$bot[up], na.rm = TRUE)) >= 50) &&
    isTRUE(min(x$top[up]) <= 0)
  tech <- tryCatch(technic_features(pedon)$passed, error = function(e) NA)
  f$antropozem <- if (cover) .cz_tv(TRUE, notes = "item 24: transported material or artefacts (20 % or more) from the surface to 50 cm (soilKey's reading)")
    else if (isTRUE(tech)) .cz_tv(TRUE, notes = "item 24: technic features of WRB 2022")
    # v0.9.521 (Hugo, 2026-12-16, D7 follow-up): the material is there but a
    # top or bottom depth of the upper rows is not recorded: undecided
    else if (length(up_na <- which(x$mineral & (is.na(x$top) | x$top < 50))) && all(am[up_na]) &&
             (anyNA(x$top[up_na]) || anyNA(x$bot[up_na]))) .cz_tv(NA, c("top_cm", "bottom_cm"))
    else .cz_tv(FALSE, notes = "item 24: artefacts and transported material not recorded are absent")

  # ---- Salisoly (item 15, ZP I p. 34): EC of the saturated extract 8 dS/m
  # or more in a horizon starting within 60 cm, over 16 dS/m below 60 cm
  sal <- ifelse(is.na(x$ec), NA, ifelse(x$top < 60, x$ec >= 8, x$ec > 16))
  sal[!cnt] <- FALSE
  s_let <- .cz_letter(x, x$d$known & x$d$master == "S", .cz_code(x, c("A", "B", "C"), "z")) %in% TRUE
  salt_sign <- any(s_let) || any(!is.na(x$ec)) ||
    any(suppressWarnings(as.numeric(unlist(pedon$horizons$halite_visible_pct %||% NA))) > 0, na.rm = TRUE) ||
    nzchar(.cz_txt(pedon$horizons$salt_crust_pattern %||% NA)) || isTRUE(site[["salinised"]])
  f$salic <- if (any(sal %in% TRUE)) .cz_tv(TRUE)
    else if (!salt_sign) .cz_tv(FALSE, notes = "reading R6: no EC measured and no sign of salts recorded, the salic horizon read as absent")
    else if (any(is.na(sal) & cnt)) {
      if (any(s_let & is.na(x$ec) & cnt)) .cz_tv(TRUE, notes = "item 18: salic S read from the designation, EC not measured")
      else .cz_tv(NA, "ec_dS_m")
    } else .cz_tv(FALSE)

  # ---- Natrisoly (item 3, WEB 2001 natrisoly): a natric horizon, Na over
  # 15 % of the exchange complex within 50 cm
  nat <- ifelse(is.na(x$esp), NA, x$esp > 15)
  nat[!(x$mineral & x$top <= 50 & x$bot > 25)] <- FALSE
  n_let <- .cz_letter(x, .cz_code(x, "B", "^n"), .cz_code(x, "B", "n")) %in% TRUE
  colum <- !is.na(x$structure) & grepl("column", x$structure)
  na_sign <- any(n_let) || any(!is.na(x$esp)) || any(colum)
  f$natric <- if (any(nat %in% TRUE)) .cz_tv(TRUE, notes = "item 3: natric horizon by the definition of 2001")
    else if (!na_sign) .cz_tv(FALSE, notes = "reading R6: no exchangeable Na measured and no sign of a natric horizon recorded, read as absent")
    else if (any(is.na(nat) & x$mineral & x$top <= 50)) {
      if (any(n_let & is.na(x$esp))) .cz_tv(TRUE, notes = "item 18: natric Bn read from the designation, Na not measured")
      else .cz_tv(NA, c("esp_pct", "na_cmol", "cec_cmol"))
    } else .cz_tv(FALSE)

  # ---- redox: Bm and G (items 5, 18)
  bm <- .cz_bm_rows(x)
  g <- .cz_g_rows(x, bm)
  bm_c <- bm; bm_c[!cnt] <- FALSE
  g_c <- g; g_c[!cnt] <- FALSE
  first_true <- function(v) { w <- which(v %in% TRUE); if (length(w)) w[1L] else NA_integer_ }
  gi <- first_true(g_c); bi <- first_true(bm_c)
  g50 <- .cz_rowsum(g_c & x$top <= 50, c("munsell_hue_moist", "munsell_chroma_moist", "reduced_matrix_pct"))
  bm50 <- .cz_rowsum(bm_c & x$top <= 50, c("redoximorphic_features_pct", "redox_segregations_location", "mottle_morphology"))
  bm_any <- .cz_rowsum(bm_c, c("redoximorphic_features_pct", "redox_segregations_location"))
  # Glejsoly (item 5, ZP I p. 52): a G starting within 50 cm, with no
  # marbled Bm starting within 50 cm (v0.9.517 (Hugo, 2026-12-14, cz_tksp A4, C2; reading R1): a G
  # within 50 cm over a Bm starting below 50 cm is a Glej
  f$glej <- .cz_and(g50, .cz_not(bm50))
  if (isTRUE(f$glej$value)) f$glej$notes <- c(f$glej$notes, "item 5: G horizon starting within 50 cm")
  if (isTRUE(f$glej$value) && isTRUE(bm_any$value))
    f$glej$notes <- c(f$glej$notes, "reading R1: the marbled Bm starts below 50 cm and does not exclude the Glejsoly")
  if (isTRUE(g50$value) && isTRUE(bm50$value))
    f$glej$notes <- c(f$glej$notes, "reading R1: a G with a marbled Bm starting within 50 cm keys to the Stagnosoly")
  # Stagnosoly (item 5, ZP I p. 51): a Bm starting within 50 cm
  f$stagno <- bm50
  # Stagnoglej (p. 52): a G above the Bm
  above_gb <- if (!is.na(gi) && !is.na(bi)) x$top[gi] < x$top[bi] else FALSE
  f$stagnoglej <- if (isTRUE(above_gb)) .cz_tv(TRUE)
    else if (is.na(above_gb)) .cz_tv(NA, c("top_cm"))
    else if (!is.na(bi) && any(is.na(g_c) & idx < bi)) .cz_tv(NA, g50$missing)
    else .cz_tv(FALSE)
  f$pseudoglej <- bm50


  # ---- Leptosoly, shallow or skeletal (ZP I pp. 37-38; WEB leptosoly;
  # items 5, 21; reading R7), read before the Cernosoly (audit A1)
  rk <- which(x$rock)
  rock_d <- if (length(rk)) x$top[rk[1L]] else Inf
  if (is.na(rock_d)) rock_d <- NA_real_
  cr_let <- .cz_letter(x, .cz_code(x, "C", "^r"), rep(FALSE, n))
  skel_data <- ifelse(is.na(x$cf), NA, x$cf > 50)
  skel <- .cz_combine(x, skel_data, cr_let, absent = TRUE)
  win <- x$mineral & !is.na(x$top) & !is.na(x$bot) & x$top <= 50 & x$bot > 25
  skel[!win] <- FALSE
  # reading R7: skeletal = a horizon with over 50 % coarse fragments starting
  # within 50 cm (counted, item 7)
  skel_note <- if (any(skel %in% TRUE)) "reading R7: a horizon of over 50 % coarse fragments starting within 50 cm"
    else if (any(win & is.na(x$cf) & !(cr_let %in% TRUE))) "reading R7: coarse fragments not recorded read as absent (a field observation)"
  shallow <- .cz_or(.cz_tv(rock_d <= 30), .cz_rowsum(skel, "coarse_fragments_pct", notes = skel_note))

  # ---- dark A rows: Ac, As (items 7, 9, 10, 11, 12)
  a <- .cz_a_rows(x)
  run <- integer(0)
  if (length(a)) {
    for (i in a) {
      if (length(run) && !isTRUE(abs(x$top[i] - x$bot[run[length(run)]]) <= 0.5)) break
      run <- c(run, i)
    }
  }
  dark <- function(i) .and3v(ifelse(is.na(x$val[i]), NA, x$val[i] <= 3.5), ifelse(is.na(x$chr[i]), NA, x$chr[i] <= 3.5))
  sat <- function(i) ifelse(is.na(x$bs[i]), NA, x$bs[i] >= 50)
  crumb <- function(i) ifelse(is.na(x$structure[i]), NA, grepl("crumb|granul|drobt|zrnit", x$structure[i]))
  dark_run <- function(need_structure) {
    ok <- vapply(run, function(i) {
      v <- .and3v(dark(i), sat(i))
      if (need_structure) v <- .and3v(v, crumb(i))
      v
    }, NA)
    # the uppermost rows that are sure, then those undecided
    sure <- 0; poss <- 0; bot_sure <- 0; bot_poss <- 0; open <- FALSE
    for (j in seq_along(run)) {
      i <- run[j]
      if (ok[j] %in% FALSE) break
      t <- x$bot[i] - max(x$top[i], 0)
      # v0.9.517 (audit C1): a depth not recorded leaves the thickness open
      if (is.na(t)) { open <- TRUE; break }
      poss <- poss + t; bot_poss <- x$bot[i]
      if (isTRUE(ok[j]) && sure == poss - t) { sure <- sure + t; bot_sure <- x$bot[i] }
    }
    stop_at <- which(ok %in% FALSE)[1L]
    rows <- if (is.na(stop_at)) run else run[seq_len(stop_at - 1L)]
    list(sure = sure, poss = if (open) Inf else poss, bot_sure = bot_sure, rows = rows)
  }
  ac <- dark_run(TRUE)
  # item 10 (a): 30 cm; item 7 (c): the whole horizon counts when it reaches
  # below 25 cm
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp A2, B7): "nad 30 cm" is strictly over 30 cm, for the Ac and the As
  f$chernic <- if (ac$sure > 30 && ac$bot_sure > 25) .cz_tv(TRUE, notes = "items 9-12: Ac over 30 cm, moist value and chroma 3.5 or less, BS 50 % or more, crumb or granular structure")
    else if (ac$poss > 30) .cz_tv(NA, c("munsell_value_moist", "munsell_chroma_moist", "bs_pct", "structure_type", "bottom_cm"))
    else .cz_tv(FALSE)
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp item 5; audit A1): a dark A on hard
  # rock or rock debris is the melanic Am of the Leptosoly (ZP I p. 37), not
  # an Ac: the Cernosoly fail where the shallow or skeletal test passes
  if (!isFALSE(f$chernic$value) && isTRUE(shallow$value))
    f$chernic <- .cz_tv(FALSE, notes = "item 5: a dark A over hard rock or a skeletal horizon is the Am of the Leptosoly, not an Ac")
  if (isTRUE(f$chernic$value)) {
    cn <- suppressWarnings(as.numeric(pedon$horizons$oc_pct) / as.numeric(pedon$horizons$n_total_pct))
    cn <- cn[ac$rows]
    if (any(!is.na(cn))) f$chernic$notes <- c(f$chernic$notes, sprintf("item 11 (b): C:N in the Ac %s 10 (a support sign only)",
                                                                   if (all(cn[!is.na(cn)] < 10)) "under" else "not under"))
  }
  as_run <- dark_run(FALSE)
  f$tirsic <- if (as_run$sure > 30 && as_run$bot_sure > 25) .cz_tv(TRUE)
    else if (as_run$poss > 30) .cz_tv(NA, c("munsell_value_moist", "munsell_chroma_moist", "bs_pct")) else .cz_tv(FALSE)
  # ---- Vertisoly and Smonice (ZP I pp. 35, 40, 47; v0.9.517 (Hugo, 2026-12-14, cz_tksp A3): the
  # vertic features are cracks (1 cm or wider, reaching 50 cm) and
  # slickensides together, and the Smonice has them inside the dark tirs As
  # (over 30 cm); a Cernozem with weaker vertic features stays a Cernozem
  # (its vertic subtype is not keyed). Cracks and slickensides not recorded
  # are absent; the letter As or ss reads them from the designation.
  sl <- !is.na(x$slick) & !grepl("^(absent|none|no|0)", x$slick)
  crw <- !is.na(x$crack_w) & x$crack_w >= 1
  cr <- crw & ((!is.na(x$crack_d) & x$crack_d >= 50) | (!is.na(x$bot) & x$bot >= 50))
  vl <- .cz_letter(x, .cz_code(x, "A", "^s"), .cz_code(x, c("A", "B", "C"), "ss")) %in% TRUE
  # v0.9.518 (Hugo, 2026-12-14, cz_tksp item 18 (c)): the letter reads the
  # vertic features only where neither slickensides nor cracks are recorded;
  # data recorded as none prevail over an As or ss
  vl <- vl & is.na(x$slick) & is.na(x$crack_w)
  vert_prof <- (any(sl & cnt) && any(cr)) || any(vl & cnt)
  asr <- as_run$rows
  in_as <- length(asr) > 0 && ((any(sl[asr]) && any(crw[asr])) || any(vl[asr]))
  f$vertic <- .cz_and(f$tirsic, .cz_tv(vert_prof && in_as,
    notes = c(if (any(vl & cnt) && !(any(sl & cnt) && any(cr))) "item 18: vertic features read from the designation",
              if (vert_prof && !in_as) "A3: vertic features outside the dark As do not make a Smonice")))

  # Cernice (item 23 (a)): Fe-Mn nodules or redox features recorded in the
  # Ac or the horizon directly below it
  below <- if (length(ac$rows)) which(x$mineral & !is.na(x$top) & abs(x$top - x$bot[ac$rows[length(ac$rows)]]) < 0.5) else integer(0)
  hr <- c(ac$rows, below)
  hyd <- length(hr) && any((!is.na(x$nodules[hr]) & x$nodules[hr] > 0) | (!is.na(x$redox[hr]) & x$redox[hr] > 0) |
                             (x$mottles[hr] %in% TRUE) | (x$d$known[hr] & grepl("[ng]$", x$d$code[hr])))
  f$cernice <- .cz_and(f$chernic, .cz_tv(hyd, notes = if (!hyd) "item 23 (a): no nodules or redox features recorded in or below the Ac, read as absent"))
  f$cernozem <- .cz_and(f$chernic, .cz_tv(!hyd))

  # ---- Podzosoly (ZP I pp. 30, 50-51; item 18)
  alb <- .cz_albic_rows(x)
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp item 7; audit B3): an E above 25 cm
  # is a variety, not a class criterion
  alb[!cnt] <- FALSE
  bhs_data <- rep(NA, n); bs_data <- rep(NA, n)
  for (i in which(x$mineral)) {
    above <- which(x$mineral & idx < i); bel <- which(x$mineral & idx > i)
    films <- !is.na(x$films[i]) && !grepl("^(none|no|absent|0)", x$films[i])
    red <- if (is.na(x$hue_rank[i])) NA else x$hue_rank[i] <= 17.5
    if (films || isFALSE(red)) { bhs_data[i] <- FALSE; bs_data[i] <- FALSE; next }
    oc_up <- if (length(above)) x$oc[above[length(above)]] else NA
    oc_dn <- if (length(bel)) x$oc[bel[1L]] else NA
    more <- if (is.na(x$oc[i]) || is.na(oc_up)) NA else x$oc[i] > oc_up && (is.na(oc_dn) || x$oc[i] > oc_dn)
    bhs_data[i] <- .and3v(red, more)
    bs_data[i] <- .and3v(red, if (is.na(x$chr[i])) NA else x$chr[i] >= 6)
  }
  sp_tk <- .cz_code(x, "B", "^(hs|sd|h$|hk|hg)")
  bs_tk <- .cz_code(x, "B", "^s")
  bhs <- .cz_combine(x, bhs_data, .cz_letter(x, sp_tk, .cz_code(x, "B", "^(hs|h)")), absent = FALSE)
  bs <- .cz_combine(x, bs_data, .cz_letter(x, bs_tk, .cz_code(x, "B", "^s")), absent = FALSE)
  a_rows <- .cz_a_rows(x)
  # the parent material (the deepest mineral row, not designated B) is not a
  # spodic or a rusty horizon
  ref <- .cz_ref_row(x, 0L)
  not_b <- c(a_rows, if (!is.na(ref) && !(x$d$known[ref] && x$d$master[ref] == "B")) ref)
  bhs[not_b] <- FALSE; bs[not_b] <- FALSE
  spod <- .any3v(bhs, bs)
  spod[!cnt] <- FALSE
  # an albic E (Ep) above a spodic horizon
  sure <- FALSE; poss <- FALSE
  for (j in which(!(spod %in% FALSE))) {
    above <- alb[idx < j]
    if (isTRUE(spod[j]) && any(above %in% TRUE)) sure <- TRUE
    else if (any(above %in% TRUE | is.na(above))) poss <- TRUE
  }
  f$podzol <- if (sure) .cz_tv(TRUE)
    else if (poss) .cz_tv(NA, c("munsell_hue_moist", "munsell_chroma_moist", "oc_pct"))
    else .cz_tv(FALSE)
  # Bvs (item 19): 5YR to 7.5YR, value 4-6, chroma 6-8, bulk density under
  # 1.0; no clay films
  bvs_col <- ifelse(is.na(x$hue_rank) | is.na(x$val) | is.na(x$chr), NA,
                    x$hue_rank >= 15 & x$hue_rank <= 17.5 & x$val >= 4 & x$val <= 6 & x$chr >= 6 & x$chr <= 8)
  bvs_data <- .and3v(bvs_col, ifelse(is.na(x$bd), NA, x$bd < 1.0))
  bt_r <- .cz_bt_rows(x)
  bvs_data[bt_r %in% TRUE] <- FALSE
  bvs <- .cz_combine(x, bvs_data, .cz_letter(x, .cz_code(x, "B", "^vs"), rep(FALSE, n)), absent = FALSE)
  bvs[not_b] <- FALSE
  bvs[!cnt] <- FALSE
  f$kryptopodzol <- .cz_rowsum(bvs, c("bulk_density_g_cm3", "munsell_hue_moist"),
                               notes = "item 19: Bvs hue read as 5YR to 7.5YR")

  # ---- Luvisoly (ZP I p. 31; item 17)
  bt <- bt_r; bt[!cnt] <- FALSE
  bt_first <- first_true(bt)
  luvic <- .cz_tv(FALSE); ratio <- NA_real_; light <- NA; tongues <- FALSE
  if (!is.na(bt_first)) {
    # the run of Bt rows from the first
    rr <- bt_first
    while (rr[length(rr)] < n && isTRUE(bt[rr[length(rr)] + 1L])) rr <- c(rr, rr[length(rr)] + 1L)
    thick <- sum(pmax(0, x$bot[rr] - x$top[rr]), na.rm = TRUE)
    up <- which(x$mineral & idx < bt_first)
    up <- if (length(up)) up[length(up)] else NA
    cu <- if (is.na(up)) NA else x$clay[up]
    cb <- suppressWarnings(max(x$clay[rr], na.rm = TRUE)); if (!is.finite(cb)) cb <- NA
    pc <- if (is.na(up)) NA else x$phys_clay[up]
    light <- if (!is.na(pc)) pc < 20 else if (!is.na(cu)) cu < 15 else NA
    ratio <- if (is.na(cu) || is.na(cb) || cu <= 0) NA else cb / cu
    # v0.9.528 (Hugo, 2026-12-30, item 1): both limits by .limit_gt() and
    # .limit_ge(), as the 1.8 of the Luvizem below (25.2 / 14; 0.9.518)
    incr <- if (is.na(cu) || is.na(cb)) NA else if (isTRUE(light)) .limit_gt(cb - cu, 3) else .limit_ge(cb / cu, 1.3)
    bs_ok <- if (any(is.na(x$bs[rr]))) NA else all(x$bs[rr] >= 30)
    ln <- c(if (any(is.na(x$films[rr]))) "item 18: Bt read from the designation, clay films not recorded",
            if (is.na(pc) && !is.na(light)) "item 17 (a): light texture read from the clay of the E (under 15 %), Novak's physical clay not recorded")
    luvic <- .cz_and(.cz_tv(thick > 15), .cz_tv(incr, c("clay_pct")), .cz_tv(bs_ok, "bs_pct"))
    luvic$notes <- c(luvic$notes, ln)
    tongues <- any(!is.na(x$tongue[rr]) & x$tongue[rr] > 0) || any(.cz_code(x, "B", "^td")[rr]) ||
      any(!is.na(x$tongue[up]) & x$tongue[up] > 0)
  } else if (any(is.na(bt_r) & cnt)) luvic <- .cz_tv(NA, "clay_films_amount")
  f$luvic <- luvic
  bth <- (!is.na(x$humus_films) & x$humus_films > 0) | (!is.na(x$coat_val) & x$coat_val <= 3) | .cz_code(x, "B", "^th")
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp; audit B4): a dark A (moist value
  # and chroma 3.5 or less, or an Ame) over the Bth (ZP I p. 48)
  # that counts by item 7 (reaches below 25 cm); an eluvial E between them,
  # as the El of a Luvizem, means the A is not that A
  dark_a <- if (is.na(bt_first)) .cz_tv(FALSE) else {
    ar <- a[a < bt_first & cnt[a]]
    v <- vapply(ar, function(i) if (isTRUE(.cz_code(x, "A", "^me")[i])) TRUE else dark(i), NA)
    last_a <- if (length(ar)) max(ar) else 0L
    btw <- idx > last_a & idx < bt_first
    e_btw <- any(btw & ((x$d$known & x$d$master == "E") | .cz_albic_rows(x) %in% TRUE))
    if (e_btw) .cz_tv(FALSE) else
      .cz_tv(if (any(v %in% TRUE)) TRUE else if (any(is.na(v))) NA else FALSE,
             c("munsell_value_moist", "munsell_chroma_moist"))
  }
  f$sedozem <- .cz_and(luvic, .cz_tv(!is.na(bt_first) && any(bth & bt)), dark_a)
  el <- !is.na(bt_first) && any(alb[idx < bt_first] %in% TRUE)
  # v0.9.518 (Hugo, 2026-12-14, cz_tksp R10): the 1.8 compared with a
  # tolerance, so 25.2 / 14 is not lost to floating point
  f$luvizem <- .cz_and(luvic, .cz_tv(if (is.na(ratio)) NA else ratio >= 1.8 - 1e-9, "clay_pct"),
                       .cz_tv(el || tongues))
  f$hnedozem <- .cz_and(luvic, .cz_tv(!tongues))
  f$ratio <- ratio

  # ---- Andosoly (item 3; reading R6): andic properties of WRB 2022, read
  # only where something in the profile suggests volcanic material
  volc <- grepl("vulkan|volcan|tefr|tephr|popel|(^| )ash|pumic|pemz|tuf", .cz_txt(c(site[["parent_material"]], x$origin))) ||
    any(!is.na(suppressWarnings(as.numeric(pedon$horizons$al_ox_pct %||% NA)))) ||
    any(!is.na(suppressWarnings(as.numeric(pedon$horizons$volcanic_glass_pct %||% NA)))) ||
    any(.cz_letter(x, .cz_code(x, c("A", "B"), "^a$"), rep(FALSE, n)) %in% TRUE) ||
    any(!is.na(x$bd) & x$bd < 0.9 & x$mineral)
  f$andic <- if (!volc) .cz_tv(FALSE, notes = "reading R6: no sign of volcanic material recorded, andic properties read as absent")
    else {
      ap <- tryCatch(andic_properties(pedon)$passed, error = function(e) NA)
      .cz_tv(ap, c("al_ox_pct", "fe_ox_pct", "bulk_density_g_cm3", "phosphate_retention_pct"),
             notes = "item 3: Andozem by the andic properties (definition of 2001)")
    }

  # ---- Fluvisoly (ZP I p. 38; WEB fluvisoly; reading R4): humus rising
  # again with depth within 1 m (an increase of 0.1 % OC or more to a
  # horizon with humus of 0.3 % or more, OC x 1.724, item 16), not in an
  # illuvial horizon; or a stratification recorded; or the M of the TKSP
  illuv <- bt %in% TRUE | bhs %in% TRUE | bs %in% TRUE | bvs %in% TRUE
  m <- which(x$mineral & !is.na(x$top) & x$top < 100)
  irr <- NA
  if (length(m) >= 2L) {
    oc <- x$oc[m]
    # v0.9.517 (audit C7): a rise counts only after a fall above it (the
    # lowest OC above the step is under the OC of the uppermost row)
    steps <- vapply(seq_len(length(m) - 1L), function(j) {
      a1 <- oc[j]; b1 <- oc[j + 1L]
      if (illuv[m[j + 1L]]) return(FALSE)
      if (is.na(a1) || is.na(b1)) return(NA)
      if (j == 1L) return(FALSE)
      lo <- min(oc[seq_len(j)])
      if (is.na(lo)) return(NA)
      lo < oc[1L] && b1 - a1 >= 0.1 && b1 * 1.724 >= 0.3
    }, NA)
    irr <- if (any(steps %in% TRUE)) TRUE else if (any(is.na(steps))) NA else FALSE
  } else irr <- FALSE
  strat <- any(!is.na(x$strat) & !grepl("^(none|no|absent)", x$strat))
  mlet <- any(.cz_letter(x, x$d$known & x$d$master == "M", rep(FALSE, n)) %in% TRUE)
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp A5): a colluvial Aza thicker than 50 cm is read like the
  # soil-sediment M (reading R4)
  aza <- .cz_letter(x, .cz_code(x, "A", "^z"), rep(FALSE, n)) %in% TRUE
  aza_th <- if (any(aza)) sum(pmax(0, x$bot[aza] - pmax(x$top[aza], 0)), na.rm = TRUE) else 0
  azlet <- aza_th > 50
  f$fluvic <- .cz_or(.cz_tv(irr, "oc_pct", notes = if (isTRUE(irr)) "reading R4: humus rising again with depth within 1 m"),
                     .cz_tv(strat), .cz_tv(mlet, notes = if (mlet) "item 18: soil sediment M read from the designation"),
                     .cz_tv(azlet, notes = if (azlet) "reading A5: a colluvial Aza over 50 cm read like the soil sediment M"))
  # item 22: the origin decides Fluvizem and Koluvizem
  ow <- .cz_txt(c(x$origin, site[["landform"]], site[["landform_element"]], site[["parent_material"]]))
  fluv <- grepl("fluv|alluv|aluv|flood|niva|nivn|river|stream|potok|reka", ow)
  coll <- grepl("colluv|koluv|deluv|footslope|toeslope|foot slope|toe slope|upati|uval|upad|dry valley|hollow", ow)
  if (!coll && any(aza)) coll <- TRUE
  f$fluvizem <- .cz_and(f$fluvic, .cz_tv(if (fluv && !coll) TRUE else if (coll) FALSE else NA,
                                         c("layer_origin", "site$landform", "site$landform_element")))
  # Koluvizem: colluvial, accumulated layer over 50 cm (ZP I p. 39)
  colr <- which(grepl("colluv|koluv|deluv", .cz_fold(paste(x$origin))) | aza)
  bur <- which(x$buried & x$mineral)
  acc <- if (length(bur)) x$top[bur[1L]] else if (length(colr)) sum(pmax(0, x$bot[colr] - pmax(x$top[colr], 0)), na.rm = TRUE) else NA
  f$koluvizem <- .cz_and(f$fluvic, .cz_tv(if (coll && !fluv) TRUE else if (fluv && !coll) FALSE else NA,
                                          c("layer_origin", "site$landform", "site$landform_element")),
                         .cz_tv(if (is.na(acc)) NA else acc > 50, "layer_origin"))

  # ---- Leptosoly (ZP I pp. 37-38; WEB leptosoly; items 5, 21)
  bv <- .cz_bv_rows(x); bv[!cnt] <- FALSE
  bv_any <- .cz_rowsum(bv, c("munsell_chroma_moist", "structure_type"))
  rc <- .cz_rock_class(x)
  carb <- .cz_tv(if (is.na(rc$class)) NA else rc$class == "carbonate", c("site$parent_material", "caco3_pct"), rc$notes)
  carbsil <- .cz_tv(if (is.na(rc$class)) NA else rc$class == "carbonate_silicate", c("site$parent_material", "caco3_pct"), rc$notes)
  silic <- .cz_tv(if (is.na(rc$class)) NA else rc$class == "silicate", c("site$parent_material", "caco3_pct"), rc$notes)
  f$litozem <- .cz_tv(rock_d <= 10)
  f$ranker <- .cz_and(shallow, silic, .cz_not(bv_any))
  if (isTRUE(f$ranker$value)) f$ranker$notes <- c(f$ranker$notes, "item 5: Ranker, skeletal or shallow, with no Bv")
  f$rendzina <- .cz_and(shallow, carb)
  f$pararendzina <- .cz_and(shallow, carbsil)
  f$lepto <- .cz_or(f$litozem, .cz_and(shallow, .cz_or(.cz_not(bv_any), carb, carbsil)))

  # ---- Kambisoly (ZP I pp. 30, 49-50; items 5, 18)
  pf <- !is.na(x$pressure) & !grepl("^(none|no|absent)", x$pressure)
  # v0.9.517 (audit B5): a subsurface row (not A, C or R, not buried) with
  # clay over 35 % and pressure faces; no colour condition
  bp_cand <- x$mineral & !x$buried & !(idx %in% a) & !(x$d$known & x$d$master %in% c("C", "R"))
  pf_rec <- !is.na(x$pressure)
  bp_data <- ifelse(pf_rec & !pf, FALSE, ifelse(!pf_rec | is.na(x$clay), NA, x$clay > 35))
  bp_data[!bp_cand] <- FALSE
  bp <- .cz_combine(x, bp_data, .cz_letter(x, .cz_code(x, "B", "^p"), rep(FALSE, n)), absent = TRUE)
  bp[!cnt] <- FALSE
  f$pelozem <- .cz_rowsum(bp, "clay_pct", notes = "item 5: Pelozem by a Bp, clay over 35 % with pressure faces")
  f$kambizem <- bv_any
  f$kambi <- .cz_or(f$pelozem, f$kambizem)

  # ---- Regosoly (ZP I p. 38; item 6): an A over C on unconsolidated
  # material, with no subsurface diagnostic horizon
  sub_let <- x$d$known & x$mineral & x$d$master %in% c("E", "B", "G", "K", "S")
  # a counted Az (colluvial or anthropic accumulation) blocks the Regozem
  # (v0.9.517 (Hugo, 2026-12-14, cz_tksp A5)
  subs <- .cz_or(bv_any, .cz_rowsum(bt %in% TRUE | spod %in% TRUE | bvs %in% TRUE | bm_c %in% TRUE | g_c %in% TRUE |
                                      (sub_let & cnt) | (aza & cnt), "designation"))
  f$regozem <- .cz_and(.cz_not(subs), .cz_unconsolidated(x), .cz_tv(length(a) > 0))
  f
}


#' A criterion of the Czech Taxonomic Soil Classification System
#'
#' The predicate the rule files of \code{cz_tksp} call: one class or type
#' test of the TKSP (2011) as soilKey reads it from the CZU teaching texts
#' (\code{system.file("rules", "cz_tksp", "readings.yaml", package =
#' "soilKey")}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param name The criterion (e.g. \code{"organic"}, \code{"glej"},
#'   \code{"chernic"}).
#' @param negate Whether the class needs the criterion not met.
#' @return A \code{\link{DiagnosticResult}}; its evidence lists the readings
#'   the result rests on (\code{tksp_notes}).
#' @keywords internal
#' @noRd
criterion_tksp <- function(pedon, name, negate = FALSE) {
  a <- .cz_analyse(pedon)
  r <- a[[name]]
  if (is.null(r) || !is.list(r) || is.null(r$value)) {
    return(DiagnosticResult$new(name = name, passed = NA, missing = paste0("diagnostic_", name),
                                notes = sprintf("Unknown TKSP criterion '%s'", name)))
  }
  v <- r$value
  if (isTRUE(negate)) v <- !v
  DiagnosticResult$new(
    name = if (isTRUE(negate)) paste0("not ", name) else name,
    passed = v,
    evidence = list(tksp_notes = r$notes),
    missing = if (is.na(v)) r$missing else character(0),
    reference = "TKSP 2011 as summarised by Zadorova and Penizek (2020), ZP I pp. 20-54",
    notes = if (length(r$notes)) paste(r$notes, collapse = "; ") else NA_character_)
}
