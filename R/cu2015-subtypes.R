# =============================================================================
# v0.9.506 -- the subtypes (subtipos) and the computed part of the genus
# (genero) of the Cuban soil classification (2015), and the diagnostic-profile
# formula (perfil diagnostico) as output. The closed list of subtypes is
# inst/rules/cu2015/subtypes.yaml (pp. 38-80 and the summary table, pp.
# 81-88; 193 subtypes).
#
# v0.9.506 (Hugo, 2026-12-09, cu_2015 item 3): closed list. The adjectives of
# the profile that pass, within the vocabulary of the type, must equal one
# listed subtype; otherwise the subtype is "combination not listed" and the
# name stops at the type, the adjectives in a note. Haplico only where it
# is listed, and only when no adjective of the type's vocabulary passes.
# v0.9.506 (Hugo, 2026-12-09, cu_2015 item 5): one A, one qualifier of the
# A: erogenico, then agrogenico, then hiperhumico, then humico (saturated or
# desaturated); mullido and arenico are independent and add.
# An undecided adjective: every completion (TRUE or FALSE) is tried; the
# subtype is decided only when every completion gives the same outcome,
# else the name stops at the type with the candidates in the warnings.
# v0.9.506 (Hugo, 2026-12-09, cu_2015 item 31): the genus is computed only
# from the data: the leaching of carbonates and eutric or dystric; the
# genera by parent material, the species and the variety are left out.
# =============================================================================

.cu_tables <- function() {
  key <- "\001cu2015_tables"
  if (!is.null(.rules_cache[[key]])) return(.rules_cache[[key]])
  v <- yaml::read_yaml(system.file("rules", "cu2015", "subtypes.yaml", package = "soilKey"))
  assign(key, v, envir = .rules_cache)
  v
}

.CU_A_PRECEDENCE <- c("erogenico", "agrogenico", "hiperhumico", "humico", "humico_desaturado")

# ---- the adjectives ------------------------------------------------------------------

# Cultivation recorded: an Ap row, or a land use naming crops.
.cu_cultivated <- function(pedon, x) {
  ap <- any(grepl("^([IVX]+|[0-9]+)?A[0-9]*p", gsub("\\s+", "", as.character(x$h$designation %||% ""))))
  lu <- .cu_site_txt(pedon, "land_use")
  ap || (!is.na(lu) && grepl("crop|cultiv|arable|agric|tillage|sugar|cane|tobacco|rice|paddy|maize|vegetable|tuber|banana|citrus|coffee|cultivo|ca\u00f1a|tabaco|arroz", lu))
}

# Agrogenico (p. 25; item 23): cultivation recorded, and the morphology of
# the upper A: coarse blocks or prisms (size coarse or very coarse, or peds
# of 20 mm or more) or a high bulk density (1.40 g/cm3 or more, soilKey's
# threshold). The organic matter under 2.5 % is not required. Without the
# record of cultivation: absent (a note in the result).
.cu_agrogenico <- function(pedon, x, thresholds = TRUE) {
  if (!.cu_cultivated(pedon, x)) return(FALSE)
  a <- .cu_rows_A(x)
  if (!length(a)) return(FALSE)
  r <- a[1L]
  st <- x$st[r]; sz <- x$st_size[r]
  blk <- if (is.na(st)) NA else grepl("block|prism|angular|polyhed", st)
  # v0.9.506 (Hugo, 2026-12-09, cu_2015 item 34): the 20 mm and 1.40 g/cm3
  # are soilKey's numbers, not the text's; thresholds = FALSE leaves them
  # out, so that a decision resting on them can be found and graded C
  by_size <- if (is.na(sz)) NA else grepl("coarse|thick|very", sz)
  coarse <- if (!is.na(x$ped_mm[r]) && thresholds) .cu_or(x$ped_mm[r] >= 20, by_size) else by_size
  morph <- .cu_and(blk, coarse)
  dense <- if (is.na(x$bd[r]) || !thresholds) NA else x$bd[r] >= 1.40
  .cu_or(morph, dense)
}

# Erogenico (p. 27; item 23): an erosion degree recorded at Eg2 or more (a
# loss of 25 % or more of the A; KA5 classes) or as moderate or stronger,
# and cultivation. Not recorded: absent (a note in the result).
.cu_erogenico <- function(pedon, x) {
  eg <- .cu_site_txt(pedon, "erosion_degree")
  if (is.na(eg)) return(FALSE)
  n <- suppressWarnings(as.integer(sub("^eg?", "", eg)))
  strong <- if (!is.na(n)) n >= 2L else grepl("moderate|severe|strong|extreme|very|gully|decapit", eg)
  strong && .cu_cultivated(pedon, x)
}

# Mullido (p. 31; item 14): the upper A granular or crumb (not massive),
# moist value and chroma under 3.5, dry value and chroma under 5.5, base
# saturation 50 % or more, 18 cm thick or more (10 cm over rock), citric
# P2O5 under 1500 mg/kg (confirmatory: tested where measured).
.cu_mullido <- function(pedon, x) {
  a <- .cu_rows_A(x)
  if (!length(a)) return(FALSE)
  row_ok <- function(i) .cu_and(.cu_granular(x$st[i]),
    if (is.na(x$val[i]) || is.na(x$chr[i])) NA else x$val[i] < 3.5 && x$chr[i] < 3.5,
    if (is.na(x$val_d[i]) || is.na(x$chr_d[i])) NA else x$val_d[i] < 5.5 && x$chr_d[i] < 5.5,
    if (is.na(x$bs[i])) NA else x$bs[i] >= 50,
    if (is.na(x$p2o5[i])) TRUE else x$p2o5[i] < 1500)
  st <- rep(FALSE, x$n); st[a] <- vapply(a, row_ok, NA)
  .cu_run(x, st, if (.cu_has_R(pedon, x)) 10 else 18)
}

# Arenico (p. 32; item 19): sandy loam or coarser over more than 30 cm from
# the mineral surface (within 100 cm).
.cu_arenico <- function(x) {
  if (is.na(x$ms)) return(FALSE)
  s <- ifelse(is.na(x$tex), NA, toupper(x$tex) %in% c("S", "LS", "SL"))
  s[!x$mineral] <- FALSE
  # contiguous from the mineral surface
  ord <- order(x$top); keep <- rep(FALSE, x$n); go <- TRUE
  for (i in ord) { if (!x$mineral[i] || x$top[i] < x$ms) next; if (go && !(s[i] %in% FALSE)) keep[i] <- TRUE else go <- FALSE }
  .cu_run(x, ifelse(keep, s, FALSE), 30.0001, x$ms, x$ms + 100)
}

# Compactado (p. 28; item 24): a B row of 15 kg/cm2 (1471 kPa) or more and
# 1.5 times the penetration resistance of the surface; without the
# measurement, undecided.
.cu_compactado <- function(x) {
  b <- .cu_rows_B(x)
  if (!length(b)) return(FALSE)
  a <- .cu_rows_A(x)
  s <- if (length(a)) x$pen[a[1L]] else NA
  v <- vapply(b, function(i) {
    if (is.na(x$pen[i])) return(NA)
    if (x$pen[i] < 1471) return(FALSE)
    if (is.na(s)) NA else x$pen[i] >= 1.5 * s
  }, NA)
  .cu_any(v)
}

# Hidratado (p. 28; item 24): over 2 % of yellowish mottles (chroma above 4,
# value above 6) in a B or C row; mottles not recorded: absent.
.cu_hidratado <- function(x) {
  rows <- union(.cu_rows_B(x, 200), .cu_rows_C(x))
  v <- vapply(rows, function(i) {
    mc <- x$mottles[i]
    if (is.na(mc) || !nzchar(mc)) return(FALSE)
    cols <- trimws(strsplit(mc, "[;,]")[[1L]])
    yel <- any(vapply(cols, function(cc) {
      m <- regmatches(cc, regexec("([0-9.]+[A-Z]+)\\s+([0-9.]+)\\s*/\\s*([0-9.]+)", toupper(cc)))[[1L]]
      if (length(m) < 4L) return(FALSE)
      hn <- .cu_hue(m[2L]); val <- as.numeric(m[3L]); chr <- as.numeric(m[4L])
      !is.na(hn) && hn >= 5 && hn < 30 && val > 6 && chr > 4
    }, NA))
    if (!yel) return(FALSE)
    if (is.na(x$redox[i])) NA else x$redox[i] > 2
  }, NA)
  if (!length(v)) FALSE else .cu_any(v)
}

# Vertico as a subtype ((v), p. 34): vertic properties short of a vertico
# horizon, a row within 100 cm with slickensides recorded or cracks.
.cu_vertic_prop <- function(pedon, x) {
  if (isTRUE(.cu_vertico(pedon)$passed)) return(FALSE)
  w <- !is.na(x$top) & x$top < 100 & x$mineral
  any(w & (.cu_slick_any(x$slick) | (!is.na(x$cracks) & x$cracks > 0)))
}

# Eslitico (p. 34): 40 cm or more of clay (40 % or more), subangular blocks
# to prisms over 10 cm, no slickensides.
.cu_eslitico <- function(x) {
  cl <- ifelse(is.na(x$clay), NA, x$clay >= 40)
  big <- ifelse(is.na(x$ped_mm), ifelse(is.na(x$st), NA, ifelse(grepl("block|prism", x$st), NA, FALSE)),
                x$ped_mm > 100 & (is.na(x$st) | grepl("block|prism|angular", x$st)))
  r <- .cu_vand(.cu_vand(cl, big), !.cu_slick_any(x$slick))
  r[!x$mineral] <- FALSE
  .cu_run(x, r, 40)
}

# Calcico (pp. 27-28; item 18): 15 cm or more with CaCO3 above 10 % and 5
# points above the row below (no such condition on marl, or for the last
# row).
.cu_calcico <- function(pedon, x) {
  marl <- .cu_is_marl(.cu_rock_text(pedon, x))
  ord <- order(x$top)
  r <- rep(FALSE, x$n)
  for (k in seq_along(ord)) {
    i <- ord[k]
    if (!x$mineral[i]) next
    if (is.na(x$caco3[i])) { r[i] <- if (x$k1[i] %in% FALSE) FALSE else NA; next }
    if (x$caco3[i] <= 10) next
    below <- if (k < length(ord)) x$caco3[ord[k + 1L]] else NA
    r[i] <- if (marl || k == length(ord)) TRUE else if (is.na(below)) NA else x$caco3[i] >= below + 5
  }
  .cu_run(x, r, 15)
}

# Empardecido (p. 28; item 24): a (B) or Bw of 10 cm or more with hue 7.5YR or
# 10YR.
.cu_empardecido <- function(x) {
  if (!x$designated) return(NA)
  rows <- which(x$paren | x$bw)
  if (!length(rows)) return(FALSE)
  v <- vapply(rows, function(i) {
    if (!is.na(x$thick[i]) && x$thick[i] < 10) return(FALSE)
    if (is.na(x$hue[i])) NA else x$hue[i] %in% c(17.5, 20)
  }, NA)
  .cu_any(v)
}

# The type colour of the B in the rice Antrosols (p. 78): ferralico (CEC of
# the clay 20 to 30) yellow or red, in the thickest B row.
.cu_ant_ferralico <- function(x, class) {
  b <- .cu_rows_B(x)
  if (!length(b)) return(NA)
  r <- b[which.max(ifelse(is.na(x$thick[b]), 0, x$thick[b]))]
  .cu_and(if (is.na(x$cecc[r])) NA else x$cecc[r] >= 20 && x$cecc[r] <= 30, .cu_colour(x, r, class))
}

# The value of one adjective (TRUE, FALSE or NA).
.cu_adj_value <- function(id, pedon, x, type) {
  hu <- function() .cu_humus(pedon)
  v <- switch(id,
    humico = hu()$h,
    humico_desaturado = hu()$hd,
    hiperhumico = hu()$h1,
    mullido = .cu_mullido(pedon, x),
    agrogenico = .cu_agrogenico(pedon, x),
    erogenico = .cu_erogenico(pedon, x),
    arenico = .cu_arenico(x),
    nodular = any(.cu_nodular_rows(x)),
    petroferrico = .cu_petroferric(x),
    compactado = .cu_compactado(x),
    hidratado = .cu_hidratado(x),
    # item 16: gleyic from 80 cm or less (gleyico), from 80 to 200 cm (g1)
    gleyico = .cu_gleyic(pedon, 80)$passed,
    gleyico_prof = .cu_and(.cu_not(.cu_gleyic(pedon, 80)$passed), .cu_gleyic(pedon, 200)$passed),
    estagnico = tryCatch(stagnic_properties(pedon, max_top_cm = 100)$passed, error = function(e) NA),
    vertico = .cu_vertic_prop(pedon, x),
    eslitico = .cu_eslitico(x),
    calcico = .cu_calcico(pedon, x),
    empardecido = .cu_empardecido(x),
    albico = tryCatch(albic(pedon)$passed, error = function(e) NA),
    antracuico = tryCatch(anthraquic(pedon)$passed, error = function(e) NA),
    hidragrico = tryCatch(hydragric(pedon)$passed, error = function(e) NA),
    cromico = {
      vr <- .cu_vertico(pedon)$rows
      if (!length(vr)) NA else {
        r <- vr[which.max(ifelse(is.na(x$thick[vr]), 0, x$thick[vr]))]
        if (is.na(x$chr[r]) || is.na(x$val[r])) NA else x$chr[r] > 2 && x$val[r] > 2
      }
    },
    subacuatico = {
      w <- suppressWarnings(as.numeric(.cu_site(pedon, "water_table_cm_above_surface")))
      if (!is.na(w)) w > 0 && w <= 100 else isTRUE(as.logical(.cu_site(pedon, "subaqueous")))
    },
    # Histosols (pp. 72-73): hidrico, saturated from or near the surface (a
    # water table recorded at 30 cm or less); limnico, limnic material of
    # more than 5 cm in the H
    hidrico = {
      g <- suppressWarnings(as.numeric(.cu_site(pedon, "groundwater_depth_cm")))
      w <- suppressWarnings(as.numeric(.cu_site(pedon, "water_table_cm_above_surface")))
      (!is.na(g) && g <= 30) || (!is.na(w) && w >= 0)
    },
    limnico = {
      l <- tryCatch(limnic_material(pedon), error = function(e) NULL)
      # a material observed in the field: not recorded, absent
      if (is.null(l) || !isTRUE(l$passed)) FALSE else sum(x$thick[l$layers %||% integer(0)], na.rm = TRUE) > 5
    },
    # Protorrendzinas (p. 76): the A red (5YR or redder) or black
    roja = { a <- .cu_rows_A(x); if (!length(a) || is.na(x$hue[a[1L]])) NA else x$hue[a[1L]] >= 0 && x$hue[a[1L]] <= 15 },
    negra = { a <- .cu_rows_A(x); if (!length(a) || is.na(x$hue[a[1L]])) NA else x$hue[a[1L]] < 0 || x$hue[a[1L]] > 15 },
    ferralico_amarillento = .cu_ant_ferralico(x, "amarillo"),
    ferralico_rojo = .cu_ant_ferralico(x, "rojo"),
    stop("Unknown Cuban adjective ", id))
  v <- as.logical(v)
  if (length(v) != 1L) NA else v
}

# The subtype of a set of adjective values (named logical, no NA): the
# listed subtype whose set equals the adjectives that pass after the
# precedence of item 5; "" for haplico, NA when not listed.
.cu_match_subtype <- function(vals, lst) {
  on <- names(vals)[vals]
  a_on <- intersect(.CU_A_PRECEDENCE, on)
  if (length(a_on) > 1L) on <- setdiff(on, a_on[-1L])
  for (k in seq_along(lst)) {
    adj <- unlist(lst[[k]]$adj) %||% character(0)
    if (setequal(adj, on)) return(k)
  }
  NA_integer_
}

.cu_add_subtype <- function(res, pedon) {
  lv <- res$levels
  if (is.null(lv) || !nrow(lv) || !any(lv$level == "types")) return(res)
  type <- lv$code[lv$level == "types"][1L]
  tb <- .cu_tables()
  spec <- tb$subtypes[[type]]
  if (is.null(spec)) return(res)
  lst <- spec$list
  x <- .cu_x(pedon)
  vocab <- unique(unlist(lapply(lst, function(s) unlist(s$adj))))
  vals <- vapply(vocab, function(id) tryCatch(.cu_adj_value(id, pedon, x, type), error = function(e) NA), NA)
  names(vals) <- vocab
  und <- names(vals)[is.na(vals)]
  # every completion of the undecided adjectives (at most 2^10 tried)
  outcomes <- integer(0)
  if (length(und) > 10L) {
    outcomes <- c(-1L, -2L)
  } else {
    grid <- if (length(und)) as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), length(und)))) else matrix(nrow = 1L, ncol = 0L)
    for (g in seq_len(nrow(grid))) {
      v <- vals; v[und] <- as.logical(grid[g, ])
      k <- .cu_match_subtype(v, lst)
      outcomes <- c(outcomes, if (is.na(k)) 0L else k)
    }
  }
  outcomes <- unique(outcomes)
  adj_lab <- function(ids) vapply(ids, function(i) tb$adjectives[[i]]$label %||% i, "")
  passing <- names(vals)[vals %in% TRUE]
  status <- data.frame(adjective = names(vals), label = adj_lab(names(vals)), value = unname(vals),
                       stringsAsFactors = FALSE)
  res$qualifiers <- list(adjectives = status)
  notes <- character(0)
  if (.cu_cultivated(pedon, x) || !is.na(.cu_site_txt(pedon, "erosion_degree"))) NULL else
    if (any(c("agrogenico", "erogenico") %in% vocab))
      notes <- c(notes, paste("Agrogenico and erogenico need the history of the site (cultivation, erosion degree);",
                              "none is recorded, so they are read as absent (item 23)."))
  # item 34: the subtype rests on soilKey's agrogenico thresholds when,
  # without them, agrogenico would be undecided and the outcome could change
  rests_on_34 <- FALSE
  if ("agrogenico" %in% vocab && !is.na(vals[["agrogenico"]])) {
    alt <- tryCatch(.cu_agrogenico(pedon, x, thresholds = FALSE), error = function(e) NA)
    if (is.na(alt)) {
      v2 <- vals; v2[["agrogenico"]] <- !vals[["agrogenico"]]
      if (!length(und)) rests_on_34 <- !identical(.cu_match_subtype(v2, lst), .cu_match_subtype(vals, lst))
      else rests_on_34 <- TRUE
    }
  }
  if (length(outcomes) == 1L && outcomes > 0L) {
    s <- lst[[outcomes]]
    if (rests_on_34) {
      if (!is.na(res$evidence_grade) && res$evidence_grade %in% c("A", "B")) res$evidence_grade <- "C"
      notes <- c(notes, paste("Agrogenico is decided by soilKey's thresholds (peds of 20 mm, bulk density",
                              "1.40 g/cm3), which the text does not give (item 34): the evidence grade is at most C."))
    }
    add <- data.frame(level = "subtypes", code = paste0(type, paste(vapply(unlist(s$adj) %||% character(0),
             function(i) tb$adjectives[[i]]$code %||% "", ""), collapse = "")), name = s$name, stringsAsFactors = FALSE)
    for (cn in setdiff(names(lv), names(add))) add[[cn]] <- if (cn == "name_native") s$name else NA_character_
    res$levels <- rbind(lv, add[, names(lv), drop = FALSE])
    res$name <- s$name
    if (length(und))
      notes <- c(notes, sprintf("The subtype holds whatever the undecided adjectives (%s) turn out to be.",
                                paste(adj_lab(und), collapse = ", ")))
    res <- .cu_add_genus(res, pedon, x, spec, s)
  } else if (length(outcomes) == 1L && outcomes == 0L) {
    res$warnings <- c(res$warnings, sprintf(paste(
      "Subtype: the adjectives of %s that pass (%s) are not a combination listed in the text (item 3);",
      "the name stops at the type."), type, if (length(passing)) paste(adj_lab(passing), collapse = ", ") else "none"))
  } else {
    cand <- unique(vapply(outcomes[outcomes > 0L], function(k) lst[[k]]$name, ""))
    res$warnings <- c(res$warnings, sprintf(paste(
      "Subtype undecided: the data leave %s undecided, so the subtype could be %s%s;",
      "the name stops at the type."), paste(adj_lab(und), collapse = ", "),
      if (length(cand)) paste(cand, collapse = ", ") else "none listed",
      if (any(outcomes == 0L)) ", or a combination not listed" else ""))
  }
  if (length(notes)) res$warnings <- c(res$warnings, notes)
  res
}

# ---- genus (item 31) ------------------------------------------------------------------

# Carbonate leaching (pp. 32-33; item 18): carbonatado, carbonate above 1 %
# in the first mineral A; medianamente lavado, not in the A but in a B, AB,
# AC or BC; lavado, only in the C or R; sin carbonatos, none. Measured
# CaCO3, else the field reaction (.cu_x()$k1).
.cu_carbonate_genus <- function(x) {
  a <- .cu_rows_A(x)
  # an organic soil (no mineral A): the uppermost row
  if (!length(a)) a <- which(!is.na(x$top))[order(x$top[!is.na(x$top)])][1L]
  if (!length(a) || anyNA(a)) return(NA_character_)
  if (!x$designated) {
    if (!length(a)) return(NA_character_)
    k_a <- x$k1[a[1L]]
    rest <- x$k1[-a]
    if (isTRUE(k_a)) return("carbonatado")
    if (any(rest %in% TRUE) || any(is.na(c(k_a, rest)))) return(NA_character_)
    return("sin carbonatos")
  }
  k_a <- .cu_any(x$k1[a])
  mid <- setdiff(which(x$role %in% c("AB", "B", "BC", "AC", "H", "O")), a)
  # an R row without a record: carbonate where the rock is recorded as
  # limestone, else left out (no fine earth to test)
  low <- which(x$role %in% "C" | (x$role %in% "R" & !is.na(x$k1)))
  k_m <- if (length(mid)) .cu_any(x$k1[mid]) else FALSE
  k_l <- if (length(low)) .cu_any(x$k1[low]) else FALSE
  pm <- as.character((x$site %||% list())$parent_material %||% NA)[1L]
  if (any(x$role %in% "R" & is.na(x$k1)) && .cu_is_limestone(tolower(pm))) k_l <- TRUE
  if (isTRUE(k_a)) return("carbonatado")
  if (is.na(k_a)) return(NA_character_)
  if (isTRUE(k_m)) return("medianamente lavado")
  if (is.na(k_m)) return(NA_character_)
  if (isTRUE(k_l)) return("lavado")
  if (is.na(k_l)) return(NA_character_)
  "sin carbonatos"
}

# Eutric or dystric (p. 33; item 22): eutrico, base saturation 50 % or more
# throughout the upper 100 cm; districo, under 50 % somewhere in it.
.cu_saturation_genus <- function(x) {
  w <- !is.na(x$top) & x$top < 100 & x$mineral
  if (!any(w)) return(NA_character_)
  b <- x$bs[w]
  if (any(!is.na(b) & b < 50)) return("d\u00edstrico")
  if (any(is.na(b))) return(NA_character_)
  "\u00e9utrico"
}

.cu_add_genus <- function(res, pedon, x, spec, s) {
  kinds <- unlist(spec$genus) %||% character(0)
  if (!length(kinds)) return(res)
  parts <- character(0); und <- character(0)
  if ("carbonates" %in% kinds) {
    g <- .cu_carbonate_genus(x)
    if (is.na(g)) und <- c(und, "carbonate leaching") else parts <- c(parts, g)
  }
  if ("saturation" %in% kinds) {
    g <- .cu_saturation_genus(x)
    if (is.na(g)) und <- c(und, "eutric or dystric") else parts <- c(parts, g)
  }
  if (length(und)) {
    res$warnings <- c(res$warnings, sprintf(
      "Genus: %s undecided (CaCO3 or base saturation missing); the name stops at the subtype.",
      paste(und, collapse = " and ")))
    return(res)
  }
  gname <- if (length(parts) == 2L) paste(parts, collapse = " y ") else parts
  full <- paste0(s$name, ", ", gname)
  lv <- res$levels
  add <- data.frame(level = "genera", code = paste(parts, collapse = "+"), name = full, stringsAsFactors = FALSE)
  for (cn in setdiff(names(lv), names(add))) add[[cn]] <- if (cn == "name_native") full else NA_character_
  res$levels <- rbind(lv, add[, names(lv), drop = FALSE])
  res$name <- full
  res
}

# ---- the diagnostic-profile formula (item 4) ---------------------------------------------

# The formula of pp. 36-37 written from the data, horizon by horizon: the
# genetic label (A, AB, B, B1, (B), C, R ...; G for a C row with gleyic
# properties) followed by the codes of the horizons and properties the
# key found in that row (item 29: soilKey writes the codes of the list:
# hd in an A is humico desaturado, hdt is not written; (v), g1, G). The
# designation letters are read as hints only, never as diagnostics.
.cu_formula <- function(pedon, res) {
  x <- .cu_x(pedon)
  if (!x$designated) return(NA_character_)
  m <- .cu_main(pedon)
  hu <- .cu_humus(pedon)
  a <- .cu_rows_A(x)
  g80 <- .cu_gleyic(pedon, 80); g200 <- .cu_gleyic(pedon, 200)
  vr <- .cu_vertico(pedon)$rows
  sal <- .cu_salico(pedon)$rows
  nat <- .cu_natrico(pedon)$rows
  arg <- .cu_argilico(pedon)
  arg_rows <- if (isTRUE(arg$passed)) arg$layers else integer(0)
  nod <- which(.cu_nodular_rows(x))
  # the main code of the B written is that of the agrupamiento assigned
  grp <- if (!is.null(res$levels) && nrow(res$levels)) res$levels$code[res$levels$level == "groupings"][1L] else NA
  main_k <- c("1" = "al", "2" = "frt", "3" = "fral", "4" = "frc", "5" = "frs", "6" = "sial")[as.character(grp)]
  main_k <- if (length(main_k) && !is.na(main_k)) unname(main_k) else NA_character_
  ord <- order(x$top)
  out <- character(0)
  for (i in ord) {
    lab <- x$label[i]
    if (is.na(lab)) next
    codes <- character(0)
    if (i %in% a && i == a[1L]) {
      if (isTRUE(hu$h1)) codes <- c(codes, "h1") else if (isTRUE(hu$h) || isTRUE(hu$hd)) codes <- c(codes, if (isTRUE(hu$hd)) "hd" else "h")
      if (isTRUE(.cu_agrogenico(pedon, x))) codes <- c("ag", setdiff(codes, c("h", "hd", "h1")))
      if (isTRUE(.cu_erogenico(pedon, x))) codes <- c("er", setdiff(codes, c("ag", "h", "hd", "h1")))
    }
    if (i %in% arg_rows && x$role[i] %in% c("B", "BC")) codes <- c(codes, "t")
    if (!is.na(main_k) && isTRUE(m[[main_k]][i])) codes <- c(codes, main_k)
    if (i %in% vr) codes <- c(codes, "v")
    if (i %in% sal) codes <- c(codes, "sa")
    if (i %in% nat) codes <- c(codes, "na")
    if (i %in% nod) codes <- c(codes, "nf")
    if (isTRUE(x$k1[i])) codes <- c(codes, "k")
    gl <- i %in% (g200$layers %||% integer(0))
    if (gl && x$role[i] %in% "C") lab <- sub("C", "G", lab, fixed = TRUE)
    else if (gl) codes <- c(codes, if (!is.na(x$top[i]) && x$top[i] > 80) "g1" else "g")
    out <- c(out, paste0(lab, paste(unique(codes), collapse = "")))
  }
  if (!length(out)) NA_character_ else paste(out, collapse = "-")
}
