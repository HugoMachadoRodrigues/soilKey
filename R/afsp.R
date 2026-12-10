# =============================================================================
# AfSP (Africa Soil Profiles) loader + benchmark (v0.9.77)
#
# AfSP is the Africa Soil Profiles database (Leenaars et al. 2014),
# 18,533 georeferenced profiles harmonised by ISRIC across 41 sub-
# Saharan African countries. It ships WRB 2006 (RSG-level) and FAO 1988
# classifications, plus rich morphological + lab data:
# Munsell colours, structure, exchangeable bases (Ca, Mg, Na, K),
# exchangeable acidity, base saturation, CaCO3, CaSO4, organic carbon,
# texture, bulk density, EC -- everything needed for WRB classification.
#
# Source data: AF-AfSP1.2.zip from
#   https://files.isric.org/public/afsp/AF-AfSP1.2.zip
#
# Reference:
#   Leenaars, J. G. B., van Oostrum, A. J. M., & Ruiperez Gonzalez, M.
#   (2014). Africa Soil Profiles Database, Version 1.2. ISRIC Report
#   2014/01. ISRIC -- World Soil Information, Wageningen.
#   Project page: https://isric.org/projects/africa-soil-profiles-database-afsp
# =============================================================================


#' WRB 2006 RSG code -> 2022 RSG name
#'
#' AfSP ships WRB 2006 RSG codes (2-letter, e.g.\ LV, AC, AR). The two-letter
#' codes of the Reference Soil Groups are stable across WRB editions; what a
#' group covers is not. This helper gives, for each code, the default WRB 2022
#' group of the correspondence tables (\code{\link{translate_wrb_label}}),
#' in the singular, as \code{classify_wrb2022} names them.
#'
#' Since v0.9.501 the answer comes from the WRB 2006 table of
#' \code{inst/extdata/wrb_correspondence/} (the 2006 code read as 2006, then
#' the 2006-2007 step and the later ones). The return is unchanged for every
#' code, but a default is not the only possibility: AB (Albeluvisols) has
#' conditional targets in WRB 2014 and later. Its default is the Retisols; it
#' may also become a Stagnosol, Planosol, Umbrisol or Gleysol, and many other
#' groups have candidates too. Use \code{translate_wrb_label(code, from =
#' "2006")} for the candidates, their conditions and the flags.
#'
#' @param code Character vector of WRB 2006 codes.
#' @return Character vector of singular WRB 2022 RSG names (the default
#'   target); \code{NA} for unrecognised codes.
#' @seealso \code{\link{translate_wrb_label}}
#' @examples
#' wrb06_code_to_rsg(c("AB", "LV", "vr", "XX"))
#' translate_wrb_label("AB", from = "2006")$rsg_candidates
#' @export
wrb06_code_to_rsg <- function(code) {
  # v0.9.501 (Hugo, 2026-12-09, corr items 1, 2 and 7): the default target of
  # the WRB 2006 correspondence table; until v0.9.500 a fixed list that sent
  # every AB to Retisols with no condition.
  t <- .wrbc_tables()
  r <- t$rsg[t$rsg$from_edition == "2006" & t$rsg$is_default, , drop = FALSE]
  m <- stats::setNames(sub("s$", "", r$to_name), r$from_code)
  # a WRB 2014/2022 code (RT) reads as itself, as before v0.9.501
  m22 <- stats::setNames(sub("s$", "", t$rsg22$to_name), t$rsg22$to_code)
  m <- c(m, m22[setdiff(names(m22), names(m))])
  out <- m[toupper(trimws(as.character(code)))]
  unname(out)
}


#' Convert AfSP NoData sentinel (-9999) to NA
#' @noRd
.afsp_unna <- function(x) {
  if (is.numeric(x)) {
    x[!is.na(x) & x == -9999] <- NA_real_
  } else if (is.character(x)) {
    x[!is.na(x) & x == "-9999"] <- NA_character_
    x[!is.na(x) & x == "NA"]    <- NA_character_
  }
  x
}


#' Parse AfSP Munsell colour string (e.g. "10YR 4/3") into hue/value/chroma
#' @noRd
.afsp_parse_munsell <- function(s) {
  if (is.na(s) || !nzchar(s)) return(list(hue = NA_character_,
                                              value = NA_real_,
                                              chroma = NA_real_))
  s <- trimws(s)
  # AfSP packs hue+value with NO space: "10YR3/2", "2.5YR3/6", "7.5YR4/4".
  # Some legacy datasets DO use a space ("10YR 4/3") -- accept both.
  m <- regmatches(s, regexec("^([0-9.]+[A-Z]+)\\s*([0-9]+)/([0-9]+)$", s))[[1]]
  if (length(m) >= 4L) {
    return(list(
      hue    = m[2],
      value  = as.numeric(m[3]),
      chroma = as.numeric(m[4])
    ))
  }
  list(hue = NA_character_, value = NA_real_, chroma = NA_real_)
}


# v0.9.312: AfSP records the structure as class codes of the FAO-ISRIC (1990)
# and FAO (2006) guidelines, defined in its dictionary
# AfSP012Qry_DictioClassValues (StrType, StrGrade, StrSize). Until v0.9.311 the
# codes reached the diagnostic tests unread, and the tests look for words: a
# massive "M" or a single-grain "N" read as structure not recorded.
.AFSP_STR_TYPE <- c(P = "platy", R = "prismatic", C = "columnar",
                    A = "angular blocky", S = "subangular blocky",
                    G = "granular", B = "crumb", M = "massive",
                    N = "single grain", W = "wedge-shaped",
                    K = "rock structure", BL = "blocky",
                    SN = "nutty subangular blocky")
# a range of grades is read by its lower end, as the ISIS reader does
# (W is "(very weak to) weak")
.AFSP_STR_GRADE <- c(N = "structureless", W = "weak", WM = "weak",
                     M = "moderate", MS = "moderate", S = "strong")
# a range of sizes keeps both ends; soilKey reads a size range by its upper end
.AFSP_STR_SIZE <- c(V = "very fine", F = "fine", M = "medium", C = "coarse",
                    X = "very coarse", E = "extremely coarse",
                    FF = "very fine and fine", VM = "very fine to medium",
                    FM = "fine and medium", FC = "fine to coarse",
                    MC = "medium and coarse", MV = "medium to very coarse",
                    CV = "coarse and very coarse")
.AFSP_STR_FIELDS <- list(
  structure_type  = list(field = "StrType",  codes = .AFSP_STR_TYPE),
  structure_grade = list(field = "StrGrade", codes = .AFSP_STR_GRADE),
  structure_size  = list(field = "StrSize",  codes = .AFSP_STR_SIZE))


# v0.9.397: the other AfSP class codes soilKey reads (AfSP dictionary
# AfSP012Qry_DictioClassValues). Mottling holds presence only: Y is
# mottles_present TRUE (amount and colours not recorded), N FALSE.
.AFSP_MOTTLING <- c(Y = TRUE, N = FALSE)
# ClyMinera to the clay_mineralogy words; chloritic, sesquioxidic,
# allophane, a kaolinite-illite mixture and gibbsite have no clay_mineralogy
# word and are read as not recorded. ClyMinera is an estimate (a dominant
# clay mineral given to the layer, not a measurement of it): its provenance
# is inferred_prior, so the evidence grade of a result drops to D.
.AFSP_CLAY_MINERALOGY <- c(MO = "smectite", SM = "smectite", KA = "kaolinite", IL = "illite",
                           VE = "vermiculite", IN = "interstratified")
.AFSP_CLAY_MINERALOGY_UNREAD <- c(CH = "chloritic", SE = "sesquioxidic", AL = "allophane",
                                  "KA/IL" = "kaolinite and illite", GI = "gibbsite")
.AFSP_CLAY_MINERALOGY_CONFIDENCE <- 0.5
# Sticknss (FAO 2006: non sticky, slightly sticky, sticky, very sticky) to
# the stickiness words; "sticky" is the third class, moderately sticky.
.AFSP_STICKINESS <- c(NST = "non-sticky", SST = "slightly sticky",
                      ST = "moderately sticky", VST = "very sticky")
# v0.9.399: Drain (profile) to drainage_class.
.AFSP_DRAINAGE <- c(E = "excessively drained", S = "somewhat excessively drained",
                    W = "well drained", M = "moderately well drained",
                    I = "imperfectly drained", P = "poorly drained",
                    V = "very poorly drained")

# The horizon codes beside the structure: Mottling, ClyMinera, Sticknss, as
# columns of the raw layers (`raw`, the AfSP field values) read into the
# horizons `hz`; each code read or not read goes to the provenance.
.afsp_decode_layer_codes <- function(hz, raw) {
  prov <- list()
  add <- function(idx, attr, notes, conf, source = "measured") {
    if (length(idx)) prov[[length(prov) + 1L]] <<- data.frame(
      horizon_idx = idx, attribute = attr, source = source, confidence = conf,
      notes = notes, stringsAsFactors = FALSE)
  }
  code <- function(f) {
    v <- if (is.null(raw[[f]])) rep(NA_character_, nrow(hz)) else trimws(as.character(raw[[f]]))
    v[!is.na(v) & (v %in% c("", "NA", "-9999"))] <- NA_character_
    v
  }
  mo <- code("Mottling")
  k <- which(mo %in% names(.AFSP_MOTTLING))
  hz$mottles_present <- unname(.AFSP_MOTTLING[mo])
  add(k, rep("mottles_present", length(k)),
      sprintf("AfSP Mottling %s: mottles %s, amount and colours not recorded", mo[k],
              ifelse(mo[k] == "Y", "present", "absent")), 1)
  k <- which(!is.na(mo) & !mo %in% names(.AFSP_MOTTLING))
  add(k, rep("mottles_present", length(k)), sprintf("AfSP Mottling code %s not read", mo[k]), NA_real_)
  cm <- code("ClyMinera")
  hz$clay_mineralogy <- unname(.AFSP_CLAY_MINERALOGY[cm])
  k <- which(cm %in% names(.AFSP_CLAY_MINERALOGY))
  add(k, rep("clay_mineralogy", length(k)),
      sprintf("AfSP ClyMinera %s, read as %s: an estimate, not a measurement", cm[k], .AFSP_CLAY_MINERALOGY[cm[k]]),
      .AFSP_CLAY_MINERALOGY_CONFIDENCE, source = "inferred_prior")
  k <- which(!is.na(cm) & !cm %in% names(.AFSP_CLAY_MINERALOGY))
  add(k, rep("clay_mineralogy", length(k)),
      sprintf("AfSP ClyMinera %s (%s) has no clay_mineralogy word: read as not recorded", cm[k],
              ifelse(cm[k] %in% names(.AFSP_CLAY_MINERALOGY_UNREAD), .AFSP_CLAY_MINERALOGY_UNREAD[cm[k]], "not in the dictionary")),
      NA_real_)
  st <- code("Sticknss")
  hz$stickiness <- unname(.AFSP_STICKINESS[st])
  k <- which(st %in% names(.AFSP_STICKINESS))
  add(k, rep("stickiness", length(k)), sprintf("AfSP Sticknss %s, read as %s", st[k], .AFSP_STICKINESS[st[k]]), 1)
  k <- which(!is.na(st) & !st %in% names(.AFSP_STICKINESS))
  add(k, rep("stickiness", length(k)), sprintf("AfSP Sticknss code %s not read", st[k]), NA_real_)
  list(horizons = hz, provenance = if (length(prov)) do.call(rbind, prov) else NULL)
}

# One field of an AfSP row as a trimmed string, NA when absent or empty (v0.9.399).
.afsp_field <- function(row, name) {
  v <- row[[name]]
  if (is.null(v) || !length(v) || is.na(v[1L])) return(NA_character_)
  v <- trimws(as.character(v[1L]))
  if (!nzchar(v) || v %in% c("NA", "-9999")) NA_character_ else v
}

# The words of an AfSP dictionary code of a property: the description
# without its leading code; NA when the code or the dictionary is missing.
.afsp_dict_words <- function(dict, property, code) {
  code <- trimws(as.character(code))
  if (is.null(dict) || length(code) != 1L || is.na(code) || !nzchar(code) || code %in% c("NA", "-9999"))
    return(NA_character_)
  d <- dict[dict$ProprtyCod == property & trimws(dict$ValueCode) == code, , drop = FALSE]
  if (!nrow(d)) return(NA_character_)
  w <- trimws(as.character(d$ValueDescr[1L]))
  w <- trimws(sub(sprintf("^%s\\s+", code), "", w))
  if (!nzchar(w)) NA_character_ else w
}

# v0.9.399: the parent material of an AfSP ParMat code, the words of the code
# composed with those of its ancestors (VA "volcanic rocks, acid"; UY2F
# "clayey, fluvial, calcareous"). The unconsolidated deposits U<texture>
# <carbonates><origin> are decoded by the dictionary's own pattern when the
# code itself is not in it (U00C colluvial, US00 sandy, UT2 silty, loamy,
# calcareous); the words "unknown" and "unspecified" are left out. NA when
# nothing is read.
.afsp_parmat_words <- function(dict, code) {
  code <- trimws(as.character(code))
  if (is.null(dict) || length(code) != 1L || is.na(code) || !nzchar(code) || code %in% c("NA", "-9999"))
    return(NA_character_)
  w <- function(k) .afsp_dict_words(dict, "ParMat", k)
  keep <- function(v) { v <- trimws(v[!is.na(v)]); v[nzchar(v) & !grepl("unknown|unspecified", v)] }
  if (grepl("^U", code)) {
    m <- regmatches(code, regexec("^U([A-Z0x])?([0-9x])?([A-Z0x]*)$", code))[[1L]]
    if (!length(m)) return(NA_character_)
    # an origin needs the carbonate digit before it (UQUC is no code)
    if (grepl("^U[QSTUY0x]", code) && nzchar(m[4L]) && !nzchar(m[3L])) return(NA_character_)
    if (identical(code, "U")) return(w("U"))
    # UA, UI, UL, UO, UP, UR, UX ...: the dictionary's words with their parent
    d <- w(code)
    if (!grepl("^U[QSTUY0x]([0-9x]|$)", code)) {
      parent <- if (nchar(code) > 2L) w(substr(code, 1L, 2L)) else NA_character_
      v <- keep(c(parent, d))
      return(if (length(v)) paste(v, collapse = ", ") else NA_character_)
    }
    tex <- m[2L]; calc <- m[3L]; org <- m[4L]
    tw <- if (nzchar(tex) && tex %in% c("Q", "S", "T", "U", "Y")) w(paste0("U", tex)) else NA_character_
    cw <- if (identical(calc, "1")) "not calcareous" else if (identical(calc, "2")) "calcareous" else NA_character_
    ow <- NA_character_
    if (nzchar(org) && !org %in% c("0", "X", "x")) {
      ow <- .afsp_parmat_origin(dict, org)
      if (is.na(ow)) return(NA_character_)
    }
    v <- keep(c(tw, ow, cw))
    return(if (length(v)) paste(v, collapse = ", ") else NA_character_)
  }
  d <- w(code)
  if (is.na(d)) return(NA_character_)
  anc <- unique(c(substr(code, 1L, 1L), substr(code, 1L, 2L)))
  anc <- anc[anc != code]
  v <- keep(c(vapply(anc, w, ""), d))
  # an ancestor whose words the next one repeats ("acid metamorphic rocks"
  # after "metamorphic rocks") is left out
  if (length(v) > 1L) v <- v[c(!vapply(seq_len(length(v) - 1L), function(k) grepl(v[k], v[k + 1L], fixed = TRUE), NA), TRUE)]
  if (length(v)) paste(v, collapse = ", ") else NA_character_
}

# The origin words of the unconsolidated deposits, by the letters the
# dictionary gives them (U<texture><carbonates><origin>: C colluvial, F
# fluvial, CF collo-fluvial ...); letters not given together are read one by
# one ("FC": fluvial and colluvial).
.afsp_parmat_origin <- function(dict, org) {
  d <- dict[dict$ProprtyCod == "ParMat" & grepl("^U[QSTUY0][0-9]", dict$ValueCode), , drop = FALSE]
  ow <- function(o) {
    k <- d[sub("^U[QSTUY0][0-9]", "", d$ValueCode) == o, , drop = FALSE]
    if (!nrow(k)) return(NA_character_)
    t <- sub("^\\S+\\s+", "", trimws(k$ValueDescr[1L]))
    t <- sub(",.*$", "", t)
    trimws(sub("^subgroup unknown\\s+", "", t))
  }
  one <- ow(org)
  if (!is.na(one)) return(one)
  parts <- vapply(strsplit(org, "")[[1L]], ow, "")
  if (any(is.na(parts))) NA_character_ else paste(parts, collapse = " and ")
}

# v0.9.399: the AfSP landforms read into landform, only those that say
# something of the origin of the material (depositional or receiving
# positions): a depression, a low-gradient footslope, a valley floor. The
# general relief classes (level, sloping, steep land, plain, plateau,
# dissected plain, hill, mountain, escarpment zone, valley) say nothing of it
# and are not read.
.AFSP_LANDFORM_READ <- c("LD", "LF", "LV")

#' Read the AfSP structure codes into soilKey's words
#'
#' A value that is a code (one or two capital letters) becomes the words of
#' the AfSP dictionary; a code the dictionary does not define (StrGrade V, A,
#' R and StrSize S occur in AfSP 1.2) becomes NA. Words are left as they are,
#' so the step can run twice. Each code read goes to the provenance with the
#' code itself.
#' @return A list with \code{horizons} and \code{provenance} (a data.frame,
#'   possibly with no rows).
#' @noRd
.afsp_decode_structure <- function(hz) {
  prov <- list()
  for (col in names(.AFSP_STR_FIELDS)) {
    if (is.null(hz[[col]])) next
    f <- .AFSP_STR_FIELDS[[col]]
    v <- as.character(hz[[col]])
    code <- trimws(v)
    is_code <- !is.na(code) & grepl("^[A-Z]{1,2}$", code)
    if (!any(is_code)) next
    known <- is_code & code %in% names(f$codes)
    words <- v
    words[known] <- unname(f$codes[code[known]])
    words[is_code & !known] <- NA_character_
    hz[[col]] <- words
    idx <- which(is_code)
    prov[[length(prov) + 1L]] <- data.frame(
      horizon_idx = idx, attribute = col, source = "measured",
      confidence = ifelse(known[idx], 1, NA_real_),
      notes = ifelse(known[idx],
                     sprintf("AfSP %s code %s, read by the AfSP dictionary", f$field, code[idx]),
                     sprintf("AfSP %s code %s is not in the AfSP dictionary: read as not recorded", f$field, code[idx])),
      stringsAsFactors = FALSE)
  }
  prov <- if (length(prov)) do.call(rbind, prov) else
    data.frame(horizon_idx = integer(0), attribute = character(0),
               source = character(0), confidence = numeric(0),
               notes = character(0), stringsAsFactors = FALSE)
  list(horizons = hz, provenance = prov)
}


#' An AfSP profile with its structure codes read (see .afsp_decode_structure);
#' the same object when there is no code to read. Profiles built before
#' v0.9.312, such as the bundled sample, hold the codes.
#' @noRd
.afsp_decode_pedon <- function(p) {
  if (!inherits(p, "PedonRecord") || is.null(p$horizons)) return(p)
  d <- .afsp_decode_structure(p$horizons)
  if (!nrow(d$provenance)) return(p)
  prov <- data.table::as.data.table(d$provenance)
  if (!is.null(p$provenance) && nrow(p$provenance))
    prov <- data.table::rbindlist(list(p$provenance, prov), fill = TRUE)
  PedonRecord$new(site = p$site, horizons = d$horizons, provenance = prov)
}


#' Build a soilKey PedonRecord from AfSP Profiles + Layers rows
#' @noRd
.afsp_to_pedon <- function(profile_row, layer_rows, dict = NULL) {
  # Map AfSP Layers fields -> soilKey horizon schema
  hz_list <- lapply(seq_len(nrow(layer_rows)), function(i) {
    L <- layer_rows[i, ]
    # Parse Munsell colours
    cm <- .afsp_parse_munsell(.afsp_unna(L$ColorM))
    cd <- .afsp_parse_munsell(.afsp_unna(L$ColorD))
    # Compute CEC: prefer CecSoil (NH4OAc), fall back to Ecec
    cec <- as.numeric(.afsp_unna(L$CecSoil))
    ecec <- as.numeric(.afsp_unna(L$Ecec))
    if (is.na(cec) && !is.na(ecec)) cec <- ecec
    # Bases
    ca <- as.numeric(.afsp_unna(L$ExCa))
    mg <- as.numeric(.afsp_unna(L$ExMg))
    k  <- as.numeric(.afsp_unna(L$ExK))
    na <- as.numeric(.afsp_unna(L$ExNa))
    al <- as.numeric(.afsp_unna(L$ExAl))
    # OC: g/kg in AfSP -> %
    oc_gkg <- as.numeric(.afsp_unna(L$OrgC))
    oc_pct <- if (!is.na(oc_gkg)) oc_gkg / 10 else NA_real_
    # bsat
    bs <- as.numeric(.afsp_unna(L$Bsat))

    list(
      top_cm                  = as.numeric(.afsp_unna(L$UpDpth)),
      bottom_cm               = as.numeric(.afsp_unna(L$LowDpth)),
      designation             = .afsp_unna(as.character(L$HorDes)),
      munsell_hue_moist       = cm$hue,
      munsell_value_moist     = cm$value,
      munsell_chroma_moist    = cm$chroma,
      munsell_hue_dry         = cd$hue,
      munsell_value_dry       = cd$value,
      munsell_chroma_dry      = cd$chroma,
      structure_grade         = .afsp_unna(as.character(L$StrGrade)),
      structure_size          = .afsp_unna(as.character(L$StrSize)),
      structure_type          = .afsp_unna(as.character(L$StrType)),
      clay_pct                = as.numeric(.afsp_unna(L$Clay)),
      silt_pct                = as.numeric(.afsp_unna(L$Silt)),
      sand_pct                = as.numeric(.afsp_unna(L$Sand)),
      coarse_fragments_pct    = as.numeric(.afsp_unna(L$CfPc)),
      ph_h2o                  = as.numeric(.afsp_unna(L$PHH2O)),
      ph_kcl                  = as.numeric(.afsp_unna(L$PHKCl)),
      ph_cacl2                = as.numeric(.afsp_unna(L$PHCaCl2)),
      ec_dS_m                 = as.numeric(.afsp_unna(L$EC)),
      oc_pct                  = oc_pct,
      n_total_pct             = as.numeric(.afsp_unna(L$TotalN)) / 10,
      cec_cmol                = cec,
      ecec_cmol               = ecec,
      bs_pct                  = bs,
      ca_cmol                 = ca,
      mg_cmol                 = mg,
      k_cmol                  = k,
      na_cmol                 = na,
      al_cmol                 = al,
      caco3_pct               = as.numeric(.afsp_unna(L$CaCO3)),
      caso4_pct               = as.numeric(.afsp_unna(L$CaSO4)),
      bulk_density_g_cm3      = as.numeric(.afsp_unna(L$BlkDens))
    )
  })
  hz <- data.table::rbindlist(hz_list, fill = TRUE)
  # v0.9.397: Mottling, ClyMinera and Sticknss, in the order of the layers
  lc <- .afsp_decode_layer_codes(hz, layer_rows)
  hz <- lc$horizons
  ord <- if ("top_cm" %in% colnames(hz)) order(hz$top_cm) else seq_len(nrow(hz))
  # Sort by depth
  hz <- hz[ord, ]
  hz <- ensure_horizon_schema(hz)
  dec <- .afsp_decode_structure(hz)
  hz <- dec$horizons
  if (!is.null(lc$provenance)) {
    lp <- lc$provenance
    lp$horizon_idx <- match(lp$horizon_idx, ord)
    dec$provenance <- rbind(dec$provenance, lp)
  }

  PedonRecord$new(
    provenance = if (nrow(dec$provenance)) data.table::as.data.table(dec$provenance),
    site = list(
      id                       = as.character(profile_row$ProfileID),
      country                  = as.character(profile_row$Country),
      reference_wrb            = wrb06_code_to_rsg(profile_row$WRB06rg),
      reference_wrb06_full     = as.character(profile_row$WRB06),
      # v0.9.501 (Hugo, 2026-12-09, corr items 5 and 7): the labels are WRB
      # 2006 ("WRB06", read as 2006 and then the 2006-2007 step); with the code
      # as recorded, a benchmark can tell an edition change from a key error
      reference_wrb06_code     = as.character(profile_row$WRB06rg),
      reference_wrb_edition    = "2006",
      reference_fao88          = as.character(profile_row$FAO88),
      reference_usda           = as.character(profile_row$USDA),
      reference_source         = "ISRIC AfSP v1.2 (Leenaars et al. 2014)",
      # v0.9.399: drainage, parent material and landform as recorded
      drainage_class           = unname(.AFSP_DRAINAGE[.afsp_field(profile_row, "Drain")]),
      parent_material          = .afsp_parmat_words(dict, .afsp_field(profile_row, "ParMat")),
      landform                 = if (.afsp_field(profile_row, "LndForm") %in% .AFSP_LANDFORM_READ)
                                   .afsp_dict_words(dict, "LndForm", .afsp_field(profile_row, "LndForm")) else NA_character_
    ),
    horizons = hz
  )
}


#' Load Africa Soil Profiles (AfSP) v1.2 as PedonRecord objects
#'
#' Reads the AfSP DBase tables shipped inside \code{AF-AfSP1.2.zip}
#' (downloadable from
#' \code{https://files.isric.org/public/afsp/AF-AfSP1.2.zip}) and
#' converts each profile + its horizons to a soilKey
#' \code{\link{PedonRecord}}. Filters to profiles with a populated
#' WRB 2006 RSG code (i.e.\ classifiable; AfSP has ~7000 of these of
#' the total 18,533).
#'
#' The structure type, grade and size are AfSP class codes (FAO-ISRIC 1990,
#' FAO 2006). Since v0.9.312 they are read by the AfSP dictionary
#' (\code{AfSP012Qry_DictioClassValues}) into soilKey's words: a range of grades
#' by its lower end, a range of sizes with both ends, and a code the dictionary
#' does not define as not recorded. Each code goes to the provenance.
#'
#' Since v0.9.397 the loader also reads, as recorded: \code{Mottling} into
#' \code{mottles_present} (Y \code{TRUE}, N \code{FALSE}; the amount and the
#' colours of the mottles are not recorded by AfSP), \code{ClyMinera} into
#' \code{clay_mineralogy} (montmorillonitic and SM as smectite, kaolinitic,
#' illitic, vermiculitic, interstratified; chloritic, sesquioxidic, allophane,
#' KA/IL and gibbsite have no \code{clay_mineralogy} word and are read as not
#' recorded; the value is an estimate, recorded with the provenance
#' \code{inferred_prior}, so the evidence grade of a result drops to D),
#' and \code{Sticknss} into \code{stickiness} (sticky as moderately sticky).
#' Since v0.9.399 it reads on the site \code{Drain} into
#' \code{drainage_class}, and \code{ParMat} and \code{LndForm} into
#' \code{parent_material} and \code{landform} by the words of the AfSP
#' dictionary when \code{AfSP012Qry_DictioClassValues.dbf} is in
#' \code{afsp_dir}: a parent material with the words of its ancestors
#' ("volcanic rocks, acid"; "clayey, fluvial, calcareous"), the codes of the
#' unconsolidated deposits the dictionary does not list decoded by its
#' pattern; only the landforms that say something of the origin of the
#' material (depression, low-gradient footslope, valley floor).
#'
#' @param afsp_dir Directory containing the extracted AfSP DBase
#'        tables (\code{AfSP012Qry_Profiles.dbf},
#'        \code{AfSP012Qry_Layers.dbf}).
#' @param max_n Optional integer; take a random sample of this size
#'        from the classifiable profiles.
#' @param countries Optional character vector of ISO country codes to
#'        keep (e.g.\ \code{c("MW", "ET", "TZ")}).
#' @param wrb_codes Optional character vector of WRB 2006 RSG codes
#'        to keep (e.g.\ \code{c("VR", "FR", "AC")}).
#' @param verbose Print progress.
#'
#' @return A list of \code{\link{PedonRecord}} objects.
#'
#' @section References:
#' Leenaars, J. G. B., van Oostrum, A. J. M., & Ruiperez Gonzalez, M.
#' (2014). Africa Soil Profiles Database, Version 1.2. ISRIC Report
#' 2014/01. ISRIC -- World Soil Information, Wageningen.
#' Project page:
#' \code{https://isric.org/projects/africa-soil-profiles-database-afsp}.
#'
#' @export
load_afsp_pedons <- function(afsp_dir,
                              max_n = NULL,
                              countries = NULL,
                              wrb_codes = NULL,
                              verbose = TRUE) {
  if (!requireNamespace("foreign", quietly = TRUE))
    stop("install.packages('foreign') required to read AfSP DBF files")
  prof_path <- file.path(afsp_dir, "AfSP012Qry_Profiles.dbf")
  lay_path  <- file.path(afsp_dir, "AfSP012Qry_Layers.dbf")
  if (!file.exists(prof_path)) stop(sprintf("Profiles DBF not found: %s", prof_path))
  if (!file.exists(lay_path))  stop(sprintf("Layers DBF not found: %s", lay_path))

  if (isTRUE(verbose)) cat("[afsp] reading Profiles DBF ...\n")
  prof <- foreign::read.dbf(prof_path, as.is = TRUE)
  prof <- prof[!is.na(prof$WRB06rg) & nzchar(prof$WRB06rg) &
                 prof$WRB06rg != "NA", ]
  if (!is.null(countries))
    prof <- prof[prof$Country %in% countries, ]
  if (!is.null(wrb_codes))
    prof <- prof[prof$WRB06rg %in% wrb_codes, ]
  if (!is.null(max_n) && nrow(prof) > max_n)
    prof <- prof[sample(nrow(prof), max_n), ]
  if (nrow(prof) == 0L) {
    warning("No profiles match the filter")
    return(list())
  }

  if (isTRUE(verbose)) cat(sprintf("[afsp] %d classifiable profiles selected\n",
                                      nrow(prof)))

  if (isTRUE(verbose)) cat("[afsp] reading Layers DBF (large, ~4 min) ...\n")
  lay <- foreign::read.dbf(lay_path, as.is = TRUE)
  lay <- lay[lay$ProfileID %in% prof$ProfileID, ]

  if (isTRUE(verbose)) cat(sprintf("[afsp] building %d PedonRecords ...\n",
                                      nrow(prof)))
  # v0.9.399: the dictionary decodes ParMat and LndForm (when it is there)
  dict_path <- file.path(afsp_dir, "AfSP012Qry_DictioClassValues.dbf")
  dict <- if (file.exists(dict_path)) foreign::read.dbf(dict_path, as.is = TRUE) else NULL
  pedons <- vector("list", nrow(prof))
  for (i in seq_len(nrow(prof))) {
    p_row <- prof[i, ]
    l_rows <- lay[lay$ProfileID == p_row$ProfileID, ]
    pedons[[i]] <- tryCatch(.afsp_to_pedon(p_row, l_rows, dict = dict),
                              error = function(e) NULL)
  }
  pedons <- pedons[!vapply(pedons, is.null, logical(1))]

  if (isTRUE(verbose)) cat(sprintf("[afsp] returned %d pedons\n",
                                      length(pedons)))
  pedons
}


#' The profiles of an AfSP object
#'
#' \code{\link{load_afsp_sample}} returns a list that holds the profiles in
#' \code{$pedons}, beside the date, source and filter of the snapshot;
#' \code{\link{load_afsp_pedons}} returns the profiles themselves. This takes
#' either and returns the list of \code{\link{PedonRecord}} objects, or stops
#' when it is something else.
#' @noRd
.afsp_as_pedons <- function(x) {
  if (is.list(x) && !is.null(x[["pedons"]])) x <- x[["pedons"]]
  if (!is.list(x) ||
        !all(vapply(x, inherits, logical(1L), what = "PedonRecord"))) {
    stop("benchmark_afsp(): `pedons` must be a list of PedonRecord objects ",
         "(load_afsp_pedons()) or the list load_afsp_sample() returns.",
         call. = FALSE)
  }
  # v0.9.312: profiles built before v0.9.312 hold the structure codes
  lapply(x, .afsp_decode_pedon)
}


#' Load the bundled AfSP stratified sample (v0.9.77)
#'
#' Returns a 120-profile snapshot from AfSP v1.2 stratified by WRB
#' RSG (5 profiles per RSG x 24 RSGs), pre-built so users can run
#' the African WRB benchmark offline without the 35 MB ZIP download.
#'
#' This is the African analogue of
#' \code{\link{load_wosis_stratified_sample}} (global WoSIS) and
#' \code{\link{load_kssl_nasis_sample}} (US KSSL+NASIS).
#'
#' The snapshot was built in v0.9.77 and holds the AfSP structure codes; since
#' v0.9.312 they are read into words when it is loaded, as
#' \code{\link{load_afsp_pedons}} reads them.
#'
#' @return A list with \code{pedons} (the \code{\link{PedonRecord}}
#'   objects), \code{pulled_on}, \code{source}, \code{filter}.
#'   \code{\link{benchmark_afsp}} takes this list as it is, or its
#'   \code{$pedons}.
#'
#' @section Reference:
#' Leenaars, J. G. B., van Oostrum, A. J. M., & Ruiperez Gonzalez, M.
#' (2014). Africa Soil Profiles Database, Version 1.2. ISRIC Report
#' 2014/01.
#'
#' @export
load_afsp_sample <- function() {
  # v0.9.94: routed through the lazy-fetch helper. The .rds is no
  # longer bundled in CRAN releases; the helper looks in
  # `inst/extdata/` (back-compat for developer checkouts), then in
  # the user cache at `tools::R_user_dir("soilKey", "data")`,
  # then offers an on-demand download from GitHub Release.
  x <- .lazy_fetch_readRDS("afsp_sample")
  # v0.9.312: the snapshot was built in v0.9.77 and holds the structure codes
  if (is.list(x) && !is.null(x[["pedons"]]))
    x[["pedons"]] <- lapply(x[["pedons"]], .afsp_decode_pedon)
  x
}


#' Benchmark soilKey WRB predictions against AfSP ground truth
#'
#' @param pedons A list of \code{\link{PedonRecord}} objects, as
#'        \code{\link{load_afsp_pedons}} returns, or the list that
#'        \code{\link{load_afsp_sample}} returns (the profiles are then
#'        taken from its \code{$pedons}; until v0.9.222 that list stopped
#'        with "$ operator is invalid for atomic vectors").
#' @param verbose Print progress.
#'
#' @return List with \code{accuracy}, \code{n_compared}, \code{confusion},
#'   \code{per_class_recall}. Since v0.9.501 also \code{edition} (\code{"2006"},
#'   the edition of the AfSP labels) and \code{disagreement}, one value per
#'   profile: \code{"agree"}; \code{"edition_change"}, soilKey's group differs
#'   from the reference (the default WRB 2022 group of the 2006 code) but is
#'   among the WRB 2022 candidates of the AfSP label
#'   (\code{\link{translate_wrb_label}}, the full name where it can be read,
#'   else the code); \code{"key_or_data"}, it is not among them; \code{NA},
#'   not compared. \code{n_edition_change} counts the second kind.
#' @export
benchmark_afsp <- function(pedons, verbose = TRUE) {
  pedons <- .afsp_as_pedons(pedons)
  if (length(pedons) == 0L) stop("Empty pedon list.")
  # v0.9.500 (Hugo, 2026-12-09): profiles without horizons are skipped and
  # counted in n_no_horizons (R/benchmark-no-horizons.R).
  nh <- .benchmark_drop_no_horizons(pedons); pedons <- nh$pedons
  if (isTRUE(verbose)) {
    cat(sprintf("[afsp] benchmarking %d pedons\n", length(pedons)))
    if (nh$n_no_horizons) cat(.benchmark_no_horizons_note("afsp", nh$n_no_horizons), "\n")
  }

  preds <- vapply(pedons, function(pr) {
    res <- tryCatch(classify_wrb2022(pr, on_missing = "silent"),
                     error = function(e) NULL)
    if (is.null(res)) NA_character_ else sub("s$", "", res$rsg_or_order)
  }, character(1))
  refs <- vapply(pedons, function(p) p$site$reference_wrb %||% NA_character_,
                  character(1))

  in_scope <- !is.na(refs) & !is.na(preds)
  n_correct <- sum(in_scope & refs == preds)
  n_total   <- sum(in_scope)
  acc <- if (n_total > 0L) n_correct / n_total else NA_real_

  conf <- table(reference = refs[in_scope], predicted = preds[in_scope])
  per_class <- data.frame(
    reference_rsg = rownames(conf),
    n             = rowSums(conf),
    n_correct     = vapply(rownames(conf),
                            function(r) if (r %in% colnames(conf)) conf[r, r] else 0L,
                            integer(1)),
    stringsAsFactors = FALSE
  )
  per_class$recall <- per_class$n_correct / per_class$n

  # v0.9.501 (Hugo, 2026-12-09, corr item 5): a disagreement whose soilKey
  # group is among the WRB 2022 candidates of the AfSP label is an edition
  # change, not a key error. The label: the full WRB06 name where its group
  # can be read, else the code (older snapshots: the 2006 group of the
  # reference, the only 2006 group whose default it is).
  lab <- .afsp_wrb06_labels(pedons, refs)
  cand <- rep(list(character(0)), length(pedons))
  ok <- !is.na(lab)
  if (any(ok)) {
    tr <- translate_wrb_label(lab[ok], from = "2006")
    cand[ok] <- strsplit(ifelse(is.na(tr$rsg_candidates), "", tr$rsg_candidates), "; ", fixed = TRUE)
  }
  in_cand <- mapply(function(p, cc) !is.na(p) && any(tolower(c(p, paste0(p, "s"))) %in% tolower(cc)),
                    preds, cand, USE.NAMES = FALSE)
  disagreement <- ifelse(!in_scope, NA_character_,
                         ifelse(refs == preds, "agree",
                                ifelse(in_cand, "edition_change", "key_or_data")))
  n_ed <- sum(disagreement %in% "edition_change")

  if (isTRUE(verbose)) {
    cat(sprintf("[afsp] accuracy = %.1f%% on n = %d\n", 100 * acc, n_total))
    cat(sprintf("[afsp] of the %d disagreements, %d are among the WRB 2022 candidates of the WRB 2006 label (edition change)\n",
                n_total - n_correct, n_ed))
  }

  list(accuracy = acc, n_compared = n_total, n_total = length(pedons),
       n_no_horizons = nh$n_no_horizons,
       confusion = conf, per_class_recall = per_class,
       refs = refs, preds = preds, edition = "2006",
       disagreement = unname(disagreement), n_edition_change = n_ed)
}

# The WRB 2006 label of each AfSP pedon for translate_wrb_label(): the full
# name when its group can be read, else the code, else the 2006 group whose
# default is the reference (pedons of older snapshots).
.afsp_wrb06_labels <- function(pedons, refs) {
  t <- .wrbc_tables()
  r06 <- t$rsg[t$rsg$from_edition == "2006" & t$rsg$is_default, , drop = FALSE]
  inv <- stats::setNames(r06$from_code, sub("s$", "", r06$to_name))
  vapply(seq_along(pedons), function(i) {
    s <- pedons[[i]]$site
    full <- s$reference_wrb06_full %||% NA_character_
    code <- s$reference_wrb06_code %||% NA_character_
    if (!is.na(full) && nzchar(full) && full != "NA" &&
        !is.na(.wrbc_parse(full, "2006", t)$rsg)) return(full)
    if (!is.na(code) && nzchar(code) && code != "NA") return(code)
    if (!is.na(refs[i]) && refs[i] %in% names(inv)) return(unname(inv[refs[i]]))
    NA_character_
  }, character(1))
}
