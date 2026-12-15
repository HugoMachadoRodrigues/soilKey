# =============================================================================
# v0.9.517 (Hugo, 2026-12-14, cz_tksp items 25, 26) -- the horizon notation of
# the Czech Taxonomic Soil Classification System (TKSP 2011), as the CZU
# teaching texts summarise it (Zadorova and Penizek 2020, ZP I Table 1,
# pp. 21-34; Penizek and Zadorova 2021, CV I key, pp. 22-23), read for the
# Czech key (classify_cz_tksp()).
#
# Masters: O (forest floor L, F, H; hydrogenic Ot), T (peat: Tf, Tm, Ts,
# Th), A, E, B, G, K (calcic), S (salic), C, M (soil sediment), R (hard rock)
# and D (a different underlying rock). Lower-case letters after the master
# are the TKSP codes (Ap, Ad, Az, Aza, Azp, Ai, Ah, Am, Ac, Aa, As, Au, Ao,
# Ahe, Ame, At; Ev, Ep, Eh, El, Es, Ee, En, Ew; Bv, Bj, Bp, Ba, Bz, Bvs,
# Bhs, Bs, Bh, Bsd, Bt, Bth, Btb, Btd, Btg, Bn, Bm, Bmp, Bmt; Gr, Go, Gor,
# Gro) followed by the suffixes n (Fe-Mn nodules), g (hydromorphic without
# nodules), k (carbonates) and s (salts). A prefix f marks a fossil or buried
# horizon (fBt, fAc); a Roman numeral (IIC) or a digit a second layer;
# trailing digits are sub-horizons (Aza1); a slash (Ac/Ck) is read by its
# first part.
#
# Item 25 (a): the forest floor is L, F, H as the text writes it (Table 1's
# L, H, M is a slip); the colluvial Az is Aza (CV I), the deep-cultivated one
# Azp; the gley horizon of Table 1 written G is read as Gr only when nothing
# follows the G.
# Item 26 (b): the TKSP meanings (Cr rock debris, Bm marbled, Bv brown, T
# peat, M sediment, K calcic, S salic, Az anthropic) are read when the site
# declares the notation (site$designation_system "tksp", "tksp2011", "cz",
# "czech") or, with nothing declared, when a designation carries a sign only
# TKSP writes (Ev, El, Ep, En, Ew, Ee, Btd, Btb, Bth, Bmt, Bmp, Bvs, Bsd, Acn,
# Ahn, Ame, Aza, Gro) and none only another notation writes (Bw, ss, j, a
# KA5 S master with w or d, a lower-case prefix other than the fossil f).
# Never inferred from the country.
# =============================================================================

.CZ_MASTERS <- c("O", "L", "F", "H", "T", "A", "E", "B", "G", "K", "S", "C", "M", "R", "D")

.CZ_STRONG <- c("Ev", "El", "Ep", "En", "Ew", "Ee", "Btd", "Btb", "Bth", "Bmt", "Bmp",
                "Bvs", "Bsd", "Acn", "Ahn", "Ame", "Aza", "Gro")

# v0.9.517 (Hugo, 2026-12-14, cz_tksp item 26; audit C5): the values of
# site$designation_system that declare the TKSP notation, one list for the
# Czech key, the shared reader (.desg_declared_notation_read()) and the
# schema (inst/schemas/site-attributes.yaml), as keys (.notation_key()).
.CZ_DECLARED <- c("tksp", "tksp2011", "cz", "czech")
.cz_key_is_tksp <- function(k) !is.na(k) && k %in% .CZ_DECLARED

# Whether the site declares the TKSP notation (TRUE), another notation
# soilKey knows (FALSE) or nothing (NA). A value soilKey does not know is
# NA, so that the designations decide (Hugo's decision Q7, 2026-11-10).
.cz_declared <- function(site) {
  k <- tryCatch(.desg_declared_key(site), error = function(e) NA_character_)
  if (is.na(k)) return(NA)
  if (.cz_key_is_tksp(k)) return(TRUE)
  if (!is.na(tryCatch(.desg_declared_notation(site), error = function(e) NA_character_))) return(FALSE)
  NA
}

# Parse designations: one row per designation with the first master
# (`master`), all masters (`masters`), the lower-case code after the first
# master (`code`, e.g. "hs", "za", "ro"), the fossil prefix (`fossil`), a
# lower-case prefix other than f (`lower_prefix`) and whether it could be
# read (`known`).
.cz_parse <- function(x) {
  x <- as.character(x)
  n <- length(x)
  out <- data.frame(raw = x, master = rep(NA_character_, n), masters = rep(NA_character_, n),
                    code = rep("", n), fossil = rep(FALSE, n), lower_prefix = rep(FALSE, n),
                    known = rep(FALSE, n), stringsAsFactors = FALSE)
  for (i in seq_len(n)) {
    s <- gsub("[[:space:]]+", "", x[i])
    if (is.na(s) || !nzchar(s)) next
    s <- strsplit(s, "/", fixed = TRUE)[[1L]][1L]
    if (is.na(s) || !nzchar(s)) next
    s <- sub("^[0-9]+", "", s)
    s <- sub("^(I{1,3}|IV|V)(?=[A-Z])", "", s, perl = TRUE)
    if (grepl("^f[A-Z]", s)) {
      out$fossil[i] <- TRUE
      s <- substring(s, 2L)
    } else if (grepl("^[a-z]+[A-Z]", s)) {
      out$lower_prefix[i] <- TRUE
      s <- sub("^[a-z]+", "", s)
    }
    caps <- regmatches(s, regexpr("^[A-Z]+", s))
    if (!length(caps)) next
    ups <- strsplit(caps, "")[[1L]]
    if (!all(ups %in% .CZ_MASTERS)) next
    rest <- substring(s, nchar(caps) + 1L)
    code <- regmatches(rest, regexpr("^[a-z]*", rest))
    out$master[i] <- ups[1L]
    out$masters[i] <- paste(unique(ups), collapse = "")
    out$code[i] <- if (length(code)) code else ""
    out$known[i] <- TRUE
  }
  out
}

# The notation of a profile: tksp TRUE (the TKSP meanings are read), FALSE
# (read as the FAO Guidelines), NA (mixed: the TKSP-only readings stay
# undecided), with the reason.
.cz_notation <- function(pedon) {
  site <- pedon$site %||% list()
  dec <- .cz_declared(site)
  if (isTRUE(dec)) return(list(tksp = TRUE, why = "declared in site$designation_system"))
  if (isFALSE(dec)) return(list(tksp = FALSE, why = "site$designation_system declares another notation"))
  des <- as.character(pedon$horizons$designation %||% character(0))
  des <- des[!is.na(des) & nzchar(trimws(des))]
  if (!length(des)) return(list(tksp = FALSE, why = "no designations"))
  first <- vapply(strsplit(gsub("[[:space:]]+", "", des), "/", fixed = TRUE), `[`, "", 1L)
  bare <- sub("^f(?=[A-Z])", "", sub("[0-9]+$", "", sub("^[0-9]+", "", first)), perl = TRUE)
  strong <- any(bare %in% .CZ_STRONG | sub("[kgns]$", "", bare) %in% .CZ_STRONG)
  p <- .cz_parse(des)
  foreign <- any(grepl("^B[a-z]*w", bare) | grepl("ss", bare, fixed = TRUE) |
                   grepl("^[AC-Z][a-z]*j", bare) | grepl("^S[wd]", bare) | p$lower_prefix |
                   !p$known)
  if (strong && foreign) return(list(tksp = NA, why = "signs of the TKSP notation and of another one (mixed)"))
  if (strong) return(list(tksp = TRUE, why = "a sign only the TKSP notation writes"))
  list(tksp = FALSE, why = "no sign of the TKSP notation (read as the FAO Guidelines)")
}
