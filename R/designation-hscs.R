# =============================================================================
# v0.9.305 -- horizon designations for the Hungarian diagnostic classification
# (HSCS 2024, Micheli et al.), which adopts the FAO (2006) notation for its
# genetic horizons: a lithologic prefix (2, 3 ...), a master horizon (H peat,
# O, A, E, B, C, R; I ice, L limnic, W water), a second master for a
# transition (AB, BC) or an intermingled one (A/B, C/R), suffix letters, a
# suffix in parentheses for a weak expression (C(k)), and trailing digits
# (A2, Bt1).
#
# The FAO (2006) suffixes the key reads: b buried, g stagnic (perched water),
# i slickensides, k carbonates, l capillary fringe (groundwater) mottling,
# m cementation, n sodium, p ploughing, r strong reduction, t clay
# accumulation, u artefacts (urban), w colour or structure, x fragipan,
# y gypsum, z soluble salts. Unlike the New Zealand notation, r is strong
# reduction (a Cr is a reduced C, not weathered rock) and i is slickensides.
# =============================================================================

# The parse of one designation: prefix digits, the master horizon(s), the
# suffix letters (strong and weak, apart), trailing digits. NULL when it does
# not fit.
.parse_designation_hscs1 <- function(d) {
  d <- trimws(as.character(d))
  if (is.na(d) || !nzchar(d)) return(NULL)
  d <- sub("[[:space:]].*$", "", d)          # a note after the designation
  d <- sub("\\?+$", "", d)
  m <- regmatches(d, regexec("^([0-9]*)(b?)([HOLAEBCRIW])(/?)([HOLAEBCRIW]?)(.*)$", d))[[1]]
  if (!length(m)) return(NULL)
  rest <- m[7L]
  digits <- sub("^.*?([0-9]*)$", "\\1", rest)
  rest <- sub("[0-9]*$", "", rest)
  weak <- regmatches(rest, gregexpr("\\(([a-z]+)\\)", rest))[[1]]
  weak <- unlist(strsplit(gsub("[()]", "", paste(weak, collapse = "")), ""))
  strong_s <- gsub("\\([a-z]+\\)", "", rest)
  # USDA writes slickensides ss; FAO writes i
  ss <- grepl("ss", strong_s, fixed = TRUE)
  strong_s <- gsub("ss", "i", strong_s, fixed = TRUE)
  if (grepl("[^a-z@]", strong_s)) return(NULL)
  list(prefix = m[2L], buried_prefix = nzchar(m[3L]), master = m[4L],
       intermingled = nzchar(m[5L]), master2 = m[6L],
       strong = strsplit(gsub("@", "", strong_s), "")[[1]], weak = weak, digits = digits,
       ss = ss)
}

# v0.9.495 (Hugo, 2026-12-08, audit C1, decision 13): the notation a profile
# declares in site$designation_system. The text adopts the FAO (2006)
# notation (Table 1, p. 6): "fao" for FAO, WRB or HSCS, for nothing declared
# and for a value soilKey does not know; "usda" (Soil Survey Manual, KST,
# NASIS); "cssc" (Canadian); "old" (a declared older notation: FAO 1974 or
# 1977, CPCS 1967, the Soil Survey Manual of 1951 or 1962, the Australian
# handbook); "other" (another notation of today: SiBCS, NZSC, Japanese,
# Chinese, Soviet, South African, German, French and, since v0.9.528,
# Austrian and Polish).
.hscs_notation <- function(site) {
  k <- .desg_declared_key(site)
  if (is.na(k)) return("fao")
  if (identical(.desg_declared_notation(site), "old")) return("old")
  if (grepl("^((fao|faowrb|wrbfao|faoguidelines|guidelines|wrb)([0-9]{4})?|hscs[0-9]*)$", k)) return("fao")
  if (grepl("^(usda|kst|soiltaxonomy|keystosoiltaxonomy|nasis|ncss|ssm|soilsurveymanual)([0-9]{1,4})?$", k))
    return("usda")
  if (grepl("^(cssc[0-9]*|canadian|canada)$", k)) return("cssc")
  if (identical(.desg_declared_notation(site), "present")) return("other")
  "fao"
}

# v0.9.495 (Hugo, 2026-12-08, audit C1, decision 13): a designation of a
# declared older notation in the terms of FAO (2006): the A2 is an E, the B3
# a BC and the "(B)" a cambic Bw (as .desg_master_read() reads them, keeping
# the lithologic prefix).
.hscs_old_to_fao <- function(d) {
  d <- trimws(as.character(d))
  d <- sub("^([0-9]*)\\(\\s*B\\s*([0-9a-z]*)\\s*\\)", "\\1Bw\\2", d)
  d <- sub("^([0-9]*)A2", "\\1E", d)
  sub("^([0-9]*)B3", "\\1BC", d)
}

# v0.9.495 (Hugo, 2026-12-08, audit C1, decision 13): the suffixes read in a
# declared notation other than FAO (2006): those of the same meaning. USDA:
# all but r (weathered bedrock there, strong reduction in FAO) and g (strong
# gleying of any water there, stagnic in FAO); CSSC: b, k, n, p, t (m, y, z
# are modified, cryoturbated and frozen there; g pairs with both the FAO g
# and r in the CSSC's own correlation, Table 6, p. 154); another notation:
# b, k, n, p, t, y, z; a declared older notation the same and the w its "(B)"
# is read as. Outside FAO an i is read only where it is written ss
# (slickensides; a USDA Oi or a SiBCS Bi is not). NULL: every suffix.
.HSCS_NOTATION_SUFFIXES <- list(
  fao = NULL,
  usda = c("b", "i", "k", "l", "m", "n", "p", "t", "u", "w", "x", "y", "z"),
  cssc = c("b", "i", "k", "n", "p", "t", "x"),
  other = c("b", "i", "k", "n", "p", "t", "y", "z"),
  old = c("b", "i", "k", "n", "p", "t", "w", "y", "z"))

# The role and flags of each horizon. role: H, O, A, E, B, C, R (and the
# transitions as written: AB, BC, A/B, C/R ...), "other" (not readable) or
# NA (no designation).
.hscs_designations <- function(designation, notation = "fao") {
  d <- as.character(designation %||% character(0))
  n <- length(d)
  # v0.9.495 (Hugo, 2026-12-08, audit C1, decision 13): a declared older
  # notation is read in the terms of FAO (2006)
  if (identical(notation, "old")) d <- .hscs_old_to_fao(d)
  role <- rep(NA_character_, n); strong <- vector("list", n); weak <- vector("list", n)
  prefix <- rep("", n); bpre <- rep(FALSE, n); ss <- rep(FALSE, n)
  for (i in seq_len(n)) {
    strong[[i]] <- character(0); weak[[i]] <- character(0)
    if (is.na(d[i]) || !nzchar(trimws(d[i]))) next
    p <- .parse_designation_hscs1(d[i])
    if (is.null(p)) { role[i] <- "other"; next }
    m1 <- p$master; m2 <- p$master2
    # v0.9.495 (Hugo, 2026-12-08, audit C1): the Canadian L, F and H are folic layers (the O
    # of FAO 2006) and its O is the peat of the Organic order (the FAO H);
    # its Ae is the E
    if (identical(notation, "cssc")) {
      sw <- c(L = "O", F = "O", H = "O", O = "H")
      if (m1 %in% names(sw)) m1 <- sw[[m1]]
      if (m2 %in% names(sw)) m2 <- sw[[m2]]
      if (m1 == "A" && !nzchar(m2) && "e" %in% p$strong) m1 <- "E"
    }
    role[i] <- if (nzchar(m2) && m2 != m1) paste0(m1, if (p$intermingled) "/" else "", m2) else m1
    strong[[i]] <- p$strong; weak[[i]] <- p$weak
    prefix[i] <- p$prefix; bpre[i] <- p$buried_prefix; ss[i] <- isTRUE(p$ss)
  }
  read <- .HSCS_NOTATION_SUFFIXES[[notation]]
  ok_l <- function(l) is.null(read) || l %in% read
  has <- function(l) {
    v <- vapply(strong, function(s) l %in% s, NA)
    if (ok_l(l)) v else rep(FALSE, n)
  }
  has_any <- function(l) {
    v <- vapply(seq_len(n), function(i) l %in% c(strong[[i]], weak[[i]]), NA)
    if (ok_l(l)) v else rep(FALSE, n)
  }
  known <- !is.na(role) & role != "other"
  org <- role %in% c("H", "O")
  i_flag <- has("i")
  if (!is.null(read)) i_flag <- i_flag & ss
  g_all <- vapply(seq_len(n), function(i) "g" %in% c(strong[[i]], weak[[i]]), NA)
  list(role = role, known = known, strong = strong, weak = weak, prefix = prefix,
       buried = bpre | (has("b") & !org), notation = notation,
       g = has_any("g"), i = i_flag, k = has_any("k"), l = has_any("l"), m = has("m"),
       n = has("n"), p = has("p"), r = has_any("r"), t = has("t"), u = has("u"),
       w = has("w"), x = has("x"), y = has("y"), z = has_any("z"),
       # v0.9.495 (Hugo, 2026-12-08, audit C1): a g of a notation where it may be either water
       # regime: the stagnic pattern it would show is undecided
       g_unsure = g_all & !ok_l("g"))
}
