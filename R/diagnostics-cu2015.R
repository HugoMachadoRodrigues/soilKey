# =============================================================================
# v0.9.506 -- the Cuban soil classification (Clasificacion de los Suelos de
# Cuba 2015, Hernandez Jimenez et al., Ediciones INCA): the profile as the
# key reads it, the main horizons, and the gates of the 15 agrupamientos and
# of their 40 genetic types. The text gives no key; the readings of the
# reading sheet (32 items, all accepted by Hugo on 2026-12-09) are in
# inst/rules/cu2015/readings.yaml. Pages are the printed pages of the book.
#
# Three-valued throughout: TRUE, FALSE, NA (undecided, with the columns that
# would decide it in `missing`). Hugo's rules for missing data: a field
# observation that is not recorded (slickensides, mottles, nodules,
# artefacts, cultivation, erosion) is absent; a measurement that is not
# recorded leaves the test undecided; colour, structure, texture and
# boundaries that are not recorded are undecided; the climate is never read
# from the coordinates; a measured value beats a designation letter.
# =============================================================================

.CU_REF <- "Hern\u00e1ndez Jim\u00e9nez et al. (2015), Clasificaci\u00f3n de los Suelos de Cuba 2015,"

# v0.9.506 (Hugo, 2026-12-09, cu_2015 item 14): organic matter = 1.724 x
# organic carbon (the book gives no factor)
.CU_OM <- 1.724

.cu_result <- function(name, passed, layers = integer(0), evidence = list(),
                       missing = character(0), where = "", notes = NA_character_) {
  DiagnosticResult$new(name = name, passed = passed, layers = as.integer(layers),
                       evidence = evidence, missing = unique(as.character(missing)),
                       reference = sprintf("%s %s", .CU_REF, where), notes = notes)
}

.cu_and <- function(...) { v <- unlist(list(...)); if (any(v %in% FALSE)) FALSE else if (length(v) && all(v %in% TRUE)) TRUE else NA }
.cu_or  <- function(...) { v <- unlist(list(...)); if (any(v %in% TRUE)) TRUE else if (all(v %in% FALSE)) FALSE else NA }
.cu_not <- function(a) if (length(a) != 1L || is.na(a)) NA else !a
.cu_any <- function(v) if (any(v %in% TRUE)) TRUE else if (all(v %in% FALSE)) FALSE else NA
.cu_all <- function(v) if (any(v %in% FALSE)) FALSE else if (all(v %in% TRUE)) TRUE else NA
# element-wise three-valued and / or of logical vectors
.cu_vand <- function(a, b) ifelse(a %in% FALSE | b %in% FALSE, FALSE, ifelse(a %in% TRUE & b %in% TRUE, TRUE, NA))
.cu_vor  <- function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(a %in% FALSE & b %in% FALSE, FALSE, NA))
.cu_num <- function(h, name) {
  v <- h[[name]]
  if (is.null(v)) rep(NA_real_, nrow(h)) else suppressWarnings(as.numeric(v))
}
.cu_txt <- function(h, name) {
  v <- h[[name]]
  if (is.null(v)) return(rep(NA_character_, nrow(h)))
  v <- tolower(trimws(as.character(v)))
  ifelse(is.na(v) | !nzchar(v), NA_character_, v)
}
.cu_site <- function(pedon, name) {
  v <- (pedon$site %||% list())[[name]]
  if (is.null(v) || length(v) == 0L || all(is.na(v))) NA else v[1L]
}
.cu_site_txt <- function(pedon, name) {
  v <- .cu_site(pedon, name)
  if (is.na(v)) NA_character_ else { v <- tolower(trimws(as.character(v))); if (nzchar(v)) v else NA_character_ }
}

# ---- designations ------------------------------------------------------------

# The genetic horizon of each designation (pp. 16-19): the master letters
# read as hints only (item 4): a leading Roman or Arabic numeral of a
# discontinuity is dropped, "(B)" is a B in formation (written (B), the
# empardecido of the Humico Calcimorficos, p. 28). role: O, H, A, AB, AC, E,
# B, BC, C, R, W or NA; label: the letters and digits the diagnostic-profile
# formula writes (A11, B2, (B), IIC).
.cu_designations <- function(d) {
  d <- trimws(as.character(d))
  n <- length(d)
  role <- rep(NA_character_, n); label <- rep(NA_character_, n)
  paren <- rep(FALSE, n); disc <- rep(NA_character_, n)
  for (i in seq_len(n)) {
    s <- d[i]
    if (is.na(s) || !nzchar(s)) next
    s <- gsub("\\s+", "", s)
    m <- regmatches(s, regexpr("^([IVX]+|[0-9]+)(?=[A-Z(])", s, perl = TRUE))
    if (length(m)) { disc[i] <- m; s <- substring(s, nchar(m) + 1L) }
    if (grepl("^\\(B", s)) { paren[i] <- TRUE; s <- sub("^\\(B[^)]*\\)", "B", s) }
    caps <- regmatches(s, regexpr("^[A-Z]+", s))
    if (!length(caps)) next
    dig <- regmatches(s, regexpr("[0-9]+", s))
    r <- if (caps %in% c("AB")) "AB" else if (caps %in% c("AC", "CA")) "AC"
         else if (caps %in% c("BC")) "BC" else if (caps %in% c("BA")) "B"
         else switch(EXPR = substr(caps, 1L, 1L), O = "O", H = "H", A = "A", E = "E", B = "B",
                     C = "C", G = "C", R = "R", W = "W", NA_character_)
    role[i] <- r
    label[i] <- paste0(if (!is.na(disc[i])) disc[i] else "",
                       if (paren[i]) "(B)" else caps,
                       if (length(dig) && !paren[i]) dig else "")
  }
  list(role = role, label = label, paren = paren, disc = disc,
       bw = grepl("^([IVX]+|[0-9]+)?Bw", gsub("\\s+", "", d)))
}

# ---- Munsell -------------------------------------------------------------------

.cu_hue <- function(hue) {
  hn <- .nzsc_hue_num(hue)
  ifelse(grepl("^\\s*N", toupper(as.character(hue))), -1, hn)   # -1: neutral
}

# The colour classes of p. 32 and their readings (item 9), for the moist
# matrix colour of each row: rojo (hue redder than 5YR, value 6 or less, dry
# value not more than one unit above the moist one when recorded, chroma above
# 2), rojo oscuro (rojo with a moist value of 3 or less, item 9: soilKey's
# value), rojo amarillento (hue 5YR, item 9), amarillo (7.5YR or yellower,
# value 4 or more, chroma 5 or more), pardo rojizo (5YR, value and chroma 2 or
# more). NA where the colour is not recorded, and for every class where the
# colour is 7.5YR with a chroma under 5 (no class: the type is undecided,
# item 9).
.cu_colour <- function(x, rows, class) {
  hn <- x$hue[rows]; v <- x$val[rows]; c <- x$chr[rows]; vd <- x$val_d[rows]
  known <- !is.na(hn) & !is.na(v) & !is.na(c)
  neu <- known & hn < 0
  gap <- known & !neu & hn == 17.5 & c < 5
  red <- !neu & hn < 15 & v <= 6 & c > 2 & (is.na(vd) | vd <= v + 1)
  out <- switch(class,
    rojo = red,
    rojo_oscuro = red & v <= 3,
    rojo_amarillento = !neu & hn == 15,
    amarillo = !neu & hn >= 17.5 & hn < 30 & v >= 4 & c >= 5,
    pardo_rojizo = !neu & hn == 15 & v >= 2 & c >= 2,
    ferr = (red | (!neu & hn == 15) | (!neu & hn >= 17.5 & hn < 30 & v >= 4 & c >= 5)),
    stop("unknown colour class ", class))
  ifelse(!known | gap, NA, out)
}

# ---- the profile -----------------------------------------------------------------

.cu_x <- function(pedon) .memo(pedon, "cu2015_x", list(), .cu_x_uncached(pedon))

.cu_x_uncached <- function(pedon) {
  h <- pedon$horizons
  n <- nrow(h)
  top <- .cu_num(h, "top_cm"); bot <- .cu_num(h, "bottom_cm")
  thick <- ifelse(is.na(top) | is.na(bot), NA_real_, pmax(0, bot - top))
  ds <- .cu_designations(if (is.null(h$designation)) rep(NA_character_, n) else h$designation)
  designated <- any(!is.na(ds$role))
  oc <- .cu_num(h, "oc_pct")
  organic <- ds$role %in% c("O", "H") | (is.na(ds$role) & !is.na(oc) & oc >= 20)
  mineral <- !organic & !(ds$role %in% c("R", "W"))
  ms_row <- which(mineral & !is.na(top))[1L]
  ms <- if (is.na(ms_row)) NA_real_ else top[ms_row]
  clay <- .cu_num(h, "clay_pct")
  cec <- .cu_num(h, "cec_cmol")
  # item 7: CEC of the clay = CEC x 100 / clay, no organic-matter correction
  cecc <- ifelse(!is.na(cec) & !is.na(clay) & clay > 0, cec * 100 / clay, NA_real_)
  ca <- .cu_num(h, "ca_cmol"); mg <- .cu_num(h, "mg_cmol")
  k <- .cu_num(h, "k_cmol"); na <- .cu_num(h, "na_cmol")
  bases <- ifelse(is.na(ca) | is.na(mg), NA_real_, ca + mg + ifelse(is.na(k), 0, k) + ifelse(is.na(na), 0, na))
  bs <- .cu_num(h, "bs_pct")
  bs <- ifelse(is.na(bs) & !is.na(bases) & !is.na(cec) & cec > 0, pmin(100, 100 * bases / cec), bs)
  al <- .cu_num(h, "al_cmol"); al <- ifelse(is.na(al), .cu_num(h, "al_kcl_cmol"), al)
  # item 8: Al saturation on Al + exchangeable bases (soilKey's al_sat_pct)
  alsat <- .cu_num(h, "al_sat_pct")
  alsat <- ifelse(is.na(alsat) & !is.na(al) & !is.na(bases) & (al + bases) > 0, 100 * al / (al + bases), alsat)
  nod <- .cu_num(h, "ferric_nodules_pct")
  nod <- ifelse(is.na(nod), .cu_num(h, "fe_mn_nodules_pct"), nod)
  caco3 <- .cu_num(h, "caco3_pct")
  eff <- .cu_txt(h, "effervescence_class")
  # carbonate above 1 % (p. 32): measured first; the field reaction where it
  # is not measured (none: absent; moderate or stronger: present; slight:
  # undecided)
  k1 <- ifelse(!is.na(caco3), caco3 > 1,
         ifelse(is.na(eff), NA, ifelse(grepl("^(none|non|no)", eff), FALSE,
                ifelse(grepl("slight|very slight|weak", eff), NA, TRUE))))
  st1 <- .cu_txt(h, "structure_type"); st2 <- .cu_txt(h, "structure_type_secondary")
  list(
    h = h, n = n, site = pedon$site %||% list(), top = top, bot = bot, thick = thick,
    role = ds$role, label = ds$label, paren = ds$paren, bw = ds$bw, disc = ds$disc,
    designated = designated, organic = organic, mineral = mineral, ms = ms, ms_row = ms_row,
    clay = clay, silt = .cu_num(h, "silt_pct"), sand = .cu_num(h, "sand_pct"),
    tex = tryCatch(.wrb_texture_class(h), error = function(e) rep(NA_character_, n)),
    oc = oc, om = oc * .CU_OM, cec = cec, cecc = cecc, bases = bases, bs = bs,
    ca = ca, mg = mg, k = k, na = na, alsat = alsat,
    ph_kcl = .cu_num(h, "ph_kcl"), ph_h2o = .cu_num(h, "ph_h2o"),
    hue = .cu_hue(h$munsell_hue_moist %||% rep(NA_character_, n)),
    val = .cu_num(h, "munsell_value_moist"), chr = .cu_num(h, "munsell_chroma_moist"),
    val_d = .cu_num(h, "munsell_value_dry"), chr_d = .cu_num(h, "munsell_chroma_dry"),
    nod = nod, caco3 = caco3, k1 = k1,
    fe_dcb = .cu_num(h, "fe_dcb_pct"), fe_tot = .cu_num(h, "fe_total_pct"),
    # item 10: Fe2O3 of the sulfuric attack, else total Fe x 1.43 (Fe2O3)
    fe2o3 = ifelse(is.na(.cu_num(h, "fe2o3_sulfuric_pct")), .cu_num(h, "fe_total_pct") * 1.43,
                   .cu_num(h, "fe2o3_sulfuric_pct")),
    salts = .cu_num(h, "soluble_salts_pct"), ec = .cu_num(h, "ec_dS_m"), ec_max = .cu_num(h, "ec_max_dS_m"),
    esp = .cu_num(h, "esp_pct"),
    st = ifelse(is.na(st1), st2, ifelse(is.na(st2), st1, paste(st1, st2))),
    st_grade = .cu_txt(h, "structure_grade"), st_size = .cu_txt(h, "structure_size"),
    ped_mm = .cu_num(h, "ped_size_max_mm"),
    slick = .cu_txt(h, "slickensides"), cracks = .cu_num(h, "cracks_width_cm"),
    plast = .cu_txt(h, "plasticity"), rupture = .cu_txt(h, "rupture_resistance"),
    redox = .cu_num(h, "redoximorphic_features_pct"), mottles = as.character(h$mottle_colors %||% rep(NA_character_, n)),
    pen = .cu_num(h, "penetration_resistance_kpa"), bd = .cu_num(h, "bulk_density_g_cm3"),
    fibre = ifelse(is.na(.cu_num(h, "fiber_content_unrubbed_pct")), .cu_num(h, "fiber_content_rubbed_pct"),
                   .cu_num(h, "fiber_content_unrubbed_pct")),
    art = .cu_num(h, "artefacts_pct"), thm = .cu_num(h, "technic_hardmaterial_pct"),
    cover = .cu_num(h, "lateral_cover_pct"), anth = .cu_txt(h, "anthropic_material"),
    coarse = .cu_num(h, "coarse_fragments_pct"), clay_min = .cu_txt(h, "clay_mineralogy"),
    ki_clay = .cu_num(h, "sio2_al2o3_clay"), weath = .cu_num(h, "weatherable_minerals_pct"),
    p2o5 = .cu_num(h, "p2o5_citric_mg_kg"), cement = .cu_txt(h, "cementation_class"),
    pan = .cu_txt(h, "pan_type"), rock_origin = .cu_txt(h, "rock_origin"),
    absent_unless = isTRUE(as.logical(.cu_site(pedon, "absent_unless_recorded")))
  )
}

# Rows of each part of the profile. A: the A rows from the mineral surface
# (the first mineral row when nothing is designated); AB: the AB rows right
# under them; B: the B, BA, (B) and BC rows starting within 100 cm (without
# designations, the mineral rows under the first one starting within 100 cm,
# x$designated FALSE); C: C, G and AC rows. item 4: the letters are hints
# to place the horizons, never proof of a diagnostic.
.cu_rows_A <- function(x) {
  if (is.na(x$ms_row)) return(integer(0))
  if (!x$designated) return(x$ms_row)
  out <- integer(0)
  for (i in seq(x$ms_row, x$n)) {
    if (x$role[i] %in% "A") out <- c(out, i) else break
  }
  if (!length(out) && is.na(x$role[x$ms_row])) out <- x$ms_row
  out
}
.cu_rows_AB <- function(x) {
  a <- .cu_rows_A(x)
  if (!length(a) || !x$designated) return(integer(0))
  out <- integer(0)
  i <- max(a) + 1L
  while (i <= x$n && x$role[i] %in% "AB") { out <- c(out, i); i <- i + 1L }
  out
}
.cu_rows_B <- function(x, max_top = 100) {
  w <- !is.na(x$top) & x$top < max_top
  if (x$designated) return(which(w & x$role %in% c("B", "BC")))
  if (is.na(x$ms_row)) return(integer(0))
  which(w & seq_len(x$n) > x$ms_row & x$mineral)
}
.cu_rows_C <- function(x) which(x$role %in% c("C", "AC"))

# The thickness of the runs of TRUE rows (NA rows counted as possible) within
# a depth window: TRUE when a run of TRUE rows reaches min_thick, NA when a
# run of TRUE or NA rows does, FALSE otherwise. contiguous = FALSE adds the
# thickness of all rows instead.
.cu_run <- function(x, state, min_thick, win_top = 0, win_bot = Inf, contiguous = TRUE) {
  t <- pmax(x$top, win_top); b <- pmin(x$bot, win_bot)
  th <- ifelse(is.na(t) | is.na(b), 0, pmax(0, b - t))
  ord <- order(x$top, na.last = NA)
  best <- function(ok) {
    if (!contiguous) return(sum(th[ok], na.rm = TRUE))
    run <- 0; mx <- 0; last_bot <- NA
    for (i in ord) {
      if (ok[i] && th[i] > 0 && (is.na(last_bot) || abs(x$top[i] - last_bot) < 1e-6 || run == 0)) {
        run <- run + th[i]
      } else if (ok[i] && th[i] > 0) {
        run <- th[i]
      } else run <- 0
      last_bot <- x$bot[i]
      mx <- max(mx, run)
    }
    mx
  }
  if (best(state %in% TRUE) >= min_thick) TRUE
  else if (best(!(state %in% FALSE)) >= min_thick) NA else FALSE
}

# ---- main horizons (pp. 20-25) --------------------------------------------------

# Structure words: blocky or polyhedral (alitico, ferralitico); granular or
# crumb (humificado, mullido).
.cu_blocky <- function(st) ifelse(is.na(st), NA, grepl("block|polyhed|nut|angular", st))
.cu_granular <- function(st) ifelse(is.na(st), NA, grepl("granul|crumb|nut", st))

# The confirmatory criteria of item 6: tested only where measured, a
# measured value against the horizon makes it fail. kind: fral, frc, frs,
# sial. Returns a logical vector (FALSE: refuted by a measured value).
.cu_confirm <- function(x, kind) {
  ok <- rep(TRUE, x$n)
  mi <- x$clay_min
  two1 <- !is.na(mi) & grepl("smect|montmor|vermic|illit|2:1", mi) & !grepl("kaolin|1:1", mi)
  one1 <- !is.na(mi) & grepl("kaolin|1:1|halloys", mi) & !grepl("smect|montmor|vermic|illit|2:1", mi)
  ratio <- ifelse(!is.na(x$fe_dcb) & !is.na(x$fe_tot) & x$fe_tot > 0, 100 * x$fe_dcb / x$fe_tot, NA_real_)
  if (kind == "fral") {
    ok <- ok & !(two1) & !(!is.na(x$ki_clay) & x$ki_clay >= 2.3) &
      !(!is.na(x$weath) & x$weath >= 10) & !(!is.na(ratio) & ratio <= 60)
  } else if (kind == "frc") {
    ok <- ok & !(!is.na(x$ki_clay) & x$ki_clay > 2.3) & !(!is.na(ratio) & ratio <= 60)
  } else if (kind %in% c("frs", "sial")) {
    ok <- ok & !one1
  }
  ok
}

# The main horizons of each row (memoised): al, frt, fral, frc, frs, sial
# (B rows only; FALSE elsewhere), and frs_si / sial_si: the row was decided
# by the colour standing in for free iron (item 11; a lower grade).
.cu_main <- function(pedon) .memo(pedon, "cu2015_main", list(), .cu_main_uncached(pedon))

.cu_main_uncached <- function(pedon) {
  x <- .cu_x(pedon)
  b <- .cu_rows_B(x)
  inB <- seq_len(x$n) %in% b
  f <- function(v) ifelse(inB, v, FALSE)
  # item 6 and 8: alitico, Al saturation above 50 % and pH KCl 4.5 or less
  al <- f(.cu_vand(ifelse(is.na(x$alsat), NA, x$alsat > 50), ifelse(is.na(x$ph_kcl), NA, x$ph_kcl <= 4.5)))
  # item 6 and 10: ferrico, Fe2O3 above 50 % and CEC of the clay under 12
  frt <- f(.cu_vand(ifelse(is.na(x$fe2o3), NA, x$fe2o3 > 50), ifelse(is.na(x$cecc), NA, x$cecc < 12)))
  # item 6: ferralitico, CEC of the clay under 20, red or yellow colours and
  # blocky or polyhedral structure decisive; the rest confirmatory
  fral <- .cu_vand(ifelse(is.na(x$cecc), NA, x$cecc < 20), .cu_colour(x, seq_len(x$n), "ferr"))
  fral <- .cu_vand(fral, .cu_blocky(x$st))
  fral <- f(ifelse(.cu_confirm(x, "fral"), fral, FALSE))
  # item 6 and 7: ferralico, CEC of the clay 20 to 30
  frc <- f(ifelse(.cu_confirm(x, "frc"), ifelse(is.na(x$cecc), NA, x$cecc >= 20 & x$cecc <= 30), FALSE))
  # item 11: fersialico or sialico, CEC of the clay above 30 and free Fe;
  # with Fe measured it decides, without it the colour stands in (flagged)
  ratio <- ifelse(!is.na(x$fe_dcb) & !is.na(x$fe_tot) & x$fe_tot > 0, 100 * x$fe_dcb / x$fe_tot, NA_real_)
  pm <- .cu_site_txt(pedon, "parent_material")
  ultra <- !is.na(pm) && grepl("basalt|serpentin|ultrab|ultramaf|peridot|dunit", pm)
  low_clay <- !is.na(x$clay) & x$clay < 15
  lo <- if (ultra) 35 else 40
  fe_frs <- ifelse(!is.na(x$fe_dcb) & !is.na(ratio),
                   (x$fe_dcb > 3 | low_clay) & ratio >= lo & ratio <= 60,
            ifelse(!is.na(x$fe_dcb), ifelse(low_clay & x$fe_dcb <= 3, NA, x$fe_dcb > 3), NA))
  fe_sial <- ifelse(!is.na(x$fe_dcb) & !is.na(ratio), x$fe_dcb < 3 & ratio < 40,
             ifelse(!is.na(x$fe_dcb), ifelse(low_clay & x$fe_dcb < 3, NA, x$fe_dcb < 3), NA))
  si <- is.na(x$fe_dcb)
  hn <- x$hue; known <- !is.na(hn) & !is.na(x$chr)
  col_frs <- ifelse(!known, NA, ifelse(hn >= 0 & hn <= 15 & x$chr > 3, TRUE,
                                ifelse(hn >= 17.5 & hn < 30, FALSE, NA)))
  col_sial <- ifelse(!known, NA, ifelse(hn >= 17.5 & hn < 30, TRUE,
                                 ifelse(hn >= 0 & hn <= 15 & x$chr > 3, FALSE, NA)))
  fe_frs <- ifelse(si, col_frs, fe_frs)
  fe_sial <- ifelse(si, col_sial, fe_sial)
  c30 <- ifelse(is.na(x$cecc), NA, x$cecc > 30)
  frs <- f(ifelse(.cu_confirm(x, "frs"), .cu_vand(c30, fe_frs), FALSE))
  sial <- f(ifelse(.cu_confirm(x, "sial"), .cu_vand(c30, fe_sial), FALSE))
  # v0.9.512 (Hugo, 2026-12-11, item 8): without designations every mineral
  # row under the first is taken as a possible B; a row of single-grain
  # structure, or of loamy sand or coarser (the sandy limit of p. 35, item
  # 19), cannot be shown to be a B (the main horizons of pp. 20-22 all have
  # a B structure), so a main horizon that would pass there is undecided
  doubt <- rep(FALSE, x$n)
  if (!x$designated) {
    sg <- !is.na(x$st) & grepl("single ?grain|loose", x$st)
    sandy <- !is.na(x$tex) & toupper(x$tex) %in% c("S", "LS")
    doubt <- inB & (sg | sandy)
    und <- function(v) ifelse(doubt & v %in% TRUE, NA, v)
    al <- und(al); frt <- und(frt); fral <- und(fral); frc <- und(frc); frs <- und(frs); sial <- und(sial)
  }
  list(B = b, al = al, frt = frt, fral = fral, frc = frc, frs = frs, sial = sial,
       frs_si = inB & si & !(c30 %in% FALSE), sial_si = inB & si & !(c30 %in% FALSE), doubt = doubt)
}

# The thickest B row carrying a main code (item 9: the colour and the CEC of
# the clay of the type are read there; the upper one on a tie).
.cu_main_row <- function(x, v) {
  r <- which(v %in% TRUE)
  if (!length(r)) return(NA_integer_)
  th <- x$thick[r]; th[is.na(th)] <- 0
  r[which.max(th)]
}

# Missing columns of a main horizon, for the trace.
.CU_MAIN_COLS <- list(
  al = c("al_sat_pct", "al_cmol", "ph_kcl"), frt = c("fe2o3_sulfuric_pct", "fe_total_pct", "cec_cmol", "clay_pct"),
  fral = c("cec_cmol", "clay_pct", "munsell_hue_moist", "structure_type"), frc = c("cec_cmol", "clay_pct"),
  frs = c("cec_cmol", "clay_pct", "fe_dcb_pct", "munsell_hue_moist"),
  sial = c("cec_cmol", "clay_pct", "fe_dcb_pct", "munsell_hue_moist"))

.cu_main_gate <- function(pedon, code, name, where) {
  x <- .cu_x(pedon)
  m <- .cu_main(pedon)
  v <- m[[code]]
  passed <- if (!length(m$B)) FALSE else .cu_any(v[m$B])
  si <- character(0)
  if (code %in% c("frs", "sial") && length(m$B)) {
    used <- m$B[m[[paste0(code, "_si")]][m$B]]
    if (length(used)) si <- sprintf(paste(
      "Stand-in (item 11): free Fe is not measured in %s, so the colour of the B decides",
      "the %s horizon; a lower grade of evidence."), paste(x$label[used] %||% used, collapse = ", "),
      if (code == "frs") "fersialico" else "sialico")
  }
  .cu_result(name, passed, which(v %in% TRUE),
             list(B_rows = m$B, rows = which(v %in% TRUE), stand_in = length(si) > 0L),
             if (is.na(passed)) c(.CU_MAIN_COLS[[code]], if (any(m$doubt[m$B])) "designation") else character(0), where,
             notes = {
               dn <- if (any(m$doubt[m$B] & is.na(v[m$B]))) paste(
                 "No designations (item 8): rows of single-grain structure or of loamy sand or coarser",
                 "are not taken as a B; the horizon is undecided there.") else character(0)
               nn <- c(si, dn)
               if (length(nn)) paste(nn, collapse = " ") else if (!length(m$B)) "No B horizon within 100 cm." else NA_character_
             })
}

# ---- other horizons and properties --------------------------------------------------

# Slickensides "bien manifiestas" (p. 23): common or more; a slickenside
# that is not recorded is absent (field observation).
.cu_slick_clear <- function(s) !is.na(s) & grepl("common|many|continu|abundant|present|yes|frequent", s)
.cu_slick_any <- function(s) !is.na(s) & !grepl("^(no|none|absent|0)", s)

# Vertico horizon (p. 23; item 12): 60 cm or more within 150 cm, clay above
# 40 % throughout and clear slickensides decisive; prisms of 10 cm or more,
# plasticity and cracks confirmatory (a recorded value against them
# refutes the row); gilgai descriptive.
.cu_vertic_rows <- function(x) {
  cl <- ifelse(is.na(x$clay), NA, x$clay > 40)
  sl <- .cu_slick_clear(x$slick)
  row <- .cu_vand(cl, sl)
  contra <- (!is.na(x$ped_mm) & x$ped_mm < 100 & !is.na(x$st) & grepl("prism", x$st)) |
    (!is.na(x$plast) & grepl("non|slightly", x$plast)) | (!is.na(x$cracks) & x$cracks <= 0)
  ifelse(contra | !x$mineral, FALSE, row)
}
.cu_vertico <- function(pedon) {
  x <- .cu_x(pedon)
  r <- .cu_vertic_rows(x)
  p <- .cu_run(x, r, 60, 0, 150)
  list(passed = p, rows = which(r %in% TRUE & !is.na(x$top) & x$top < 150))
}

# Salico horizon (p. 23; item 13): 20 cm or more anywhere, soluble salts
# above 1 % in a clayey texture, 0.8 % or more in a clay loam (and in the
# loams and silts, which the text leaves out), above 0.6 % in a sand or sandy
# loam; or an EC of 15 dS/m or more. An upper bound of the EC under 15
# rules a row out.
.cu_salic_rows <- function(x) {
  tex <- toupper(x$tex)
  thr <- ifelse(is.na(tex), ifelse(!is.na(x$clay) & x$clay >= 40, 1, NA),
          ifelse(tex %in% c("C", "SC", "SIC"), 1, ifelse(tex %in% c("S", "LS", "SL"), 0.6, 0.8)))
  by_salt <- ifelse(is.na(x$salts), NA,
              ifelse(!is.na(thr), ifelse(thr == 0.8, x$salts >= 0.8, x$salts > thr),
                     ifelse(x$salts > 1, TRUE, ifelse(x$salts <= 0.6, FALSE, NA))))
  by_ec <- ifelse(!is.na(x$ec), x$ec >= 15, ifelse(!is.na(x$ec_max) & x$ec_max < 15, FALSE, NA))
  # v0.9.506 (Hugo, 2026-12-09, cu_2015 item 13): an EC measured, or known
  # by an upper bound, below 15 dS/m rules the row out, whatever the soluble
  # salts (a measured value decides)
  ifelse(by_ec %in% FALSE, FALSE, .cu_vor(by_salt, by_ec))
}
.cu_salico <- function(pedon) {
  x <- .cu_x(pedon)
  r <- .cu_salic_rows(x)
  list(passed = .cu_run(x, r, 20), rows = which(r %in% TRUE))
}

# Natrico horizon (p. 24; item 13): exchangeable Na 15 % or more of the sum
# of the exchangeable bases (as printed); esp_pct only where the bases are
# missing, flagged; in a horizon with the clay increase of the argilico
# (soilKey's reading of "contenido en arcilla similar al Bt argilico").
.cu_natrico <- function(pedon) {
  x <- .cu_x(pedon)
  nab <- ifelse(!is.na(x$na) & !is.na(x$bases) & x$bases > 0, 100 * x$na / x$bases, NA_real_)
  esp_used <- is.na(nab) & !is.na(x$esp)
  nab <- ifelse(is.na(nab), x$esp, nab)
  arg <- .cu_argilico(pedon)
  na15 <- ifelse(is.na(nab), NA, nab >= 15)
  inarg <- if (isTRUE(arg$passed)) seq_len(x$n) %in% arg$layers else if (isFALSE(arg$passed)) rep(FALSE, x$n) else rep(NA, x$n)
  row <- .cu_vand(na15, inarg)
  row[!(seq_len(x$n) %in% .cu_rows_B(x, 150)) & x$designated] <- FALSE
  list(passed = .cu_any(row), rows = which(row %in% TRUE),
       stand_in = any(esp_used & row %in% TRUE))
}

# Argilico (pp. 26-27; item 17): the Soil Taxonomy argillic increases (3
# points under 15 % clay, 1.2 times from 15 to 40 %, 8 points above 40 %,
# within 30 cm), a B of 15 cm or more: soilKey's argic(system = "usda"),
# which also excludes an increase across a lithological discontinuity.
.cu_argilico <- function(pedon) {
  .memo(pedon, "cu2015_argilico", list(), {
    r <- tryCatch(argic(pedon, min_thickness = 15, system = "usda"), error = function(e) NULL)
    if (is.null(r)) list(passed = NA, layers = integer(0)) else list(passed = r$passed, layers = r$layers %||% integer(0))
  })
}

# Gleyic properties starting at max_top_cm or less (p. 34; item 16): soilKey's
# WRB 2022 gleyic_properties().
.cu_gleyic <- function(pedon, max_top_cm) {
  .memo(pedon, "cu2015_gley", list(max_top_cm), {
    r <- tryCatch(gleyic_properties(pedon, max_top_cm = max_top_cm), error = function(e) NULL)
    if (is.null(r)) list(passed = NA, layers = integer(0)) else list(passed = r$passed, layers = r$layers %||% integer(0))
  })
}

# Histico horizon (p. 24; item 15): 20 cm or more from the surface (the 60 cm
# of the text is no ceiling) whose organic C reaches 12 + 0.1 x clay (12 to
# 18 %), or 8 + 0.133 x clay (8 to 16 %) in a cultivated Ap of 25 cm; with
# clay missing, the upper end decides a pass and the lower end a failure.
.cu_histico_rows <- function(pedon, x) {
  cultivated <- grepl("^A[0-9]*p", gsub("\\s+", "", as.character(x$h$designation %||% rep("", x$n))))
  lo <- ifelse(cultivated, 8, 12); hi <- ifelse(cultivated, 16, 18)
  thr <- ifelse(is.na(x$clay), NA, ifelse(cultivated, 8 + 0.133 * pmin(x$clay, 60), 12 + 0.1 * pmin(x$clay, 60)))
  ifelse(is.na(x$oc), NA, ifelse(!is.na(thr), x$oc >= thr, ifelse(x$oc >= hi, TRUE, ifelse(x$oc < lo, FALSE, NA))))
}
.cu_histico <- function(pedon) {
  x <- .cu_x(pedon)
  r <- .cu_histico_rows(pedon, x)
  first <- which(!is.na(x$top))[1L]
  if (is.na(first)) return(list(passed = NA, rows = integer(0)))
  # contiguous from the uppermost row
  ord <- order(x$top); keep <- rep(FALSE, x$n); st <- TRUE
  for (i in ord) { if (st && !(r[i] %in% FALSE)) keep[i] <- TRUE else st <- FALSE }
  p <- .cu_run(x, ifelse(keep, r, FALSE), 20, 0, Inf)
  list(passed = p, rows = which(keep & r %in% TRUE))
}

# Fluvic properties within 50 cm (p. 35; item 19): soilKey's WRB 2022
# fluvic_material().
.cu_fluvic <- function(pedon) {
  .memo(pedon, "cu2015_fluvic", list(), {
    r <- tryCatch(fluvic_material(pedon, max_top_cm = 50), error = function(e) NULL)
    if (is.null(r)) list(passed = NA, layers = integer(0)) else list(passed = r$passed, layers = r$layers %||% integer(0))
  })
}

# Rock words of the parent material (item 25), read from site$parent_material
# and the rock_origin of the rows.
.cu_rock_text <- function(pedon, x) {
  pm <- .cu_site_txt(pedon, "parent_material")
  ro <- unique(stats::na.omit(x$rock_origin))
  txt <- paste(c(if (!is.na(pm)) pm, ro), collapse = "; ")
  if (!nzchar(txt)) NA_character_ else txt
}
.cu_is_marl <- function(t) !is.na(t) && grepl("marl|marga|calcareous clay|arcilla calc", t)
.cu_is_limestone <- function(t) !is.na(t) && grepl("limestone|caliza|calcar|coral|chalk|creta|dolom|carbonat", t)
.cu_is_acid_igneous <- function(t) !is.na(t) && grepl("granit|granodior|tonalit|rhyolit|riolit|acid igneous|ignea acida|\u00edgnea \u00e1cida|aplit|pegmatit|quartz porph", t)

# A lithic contact within 50 cm (p. 32; item 20): an R row, or soilKey's
# continuous rock, starting under 50 cm. Field observation: absent when
# nothing records it.
.cu_lithic50 <- function(pedon, x) {
  r <- which(x$role %in% "R" & !is.na(x$top) & x$top < 50)
  if (length(r)) return(TRUE)
  cr <- tryCatch(continuous_rock(pedon), error = function(e) NULL)
  if (!is.null(cr) && isTRUE(cr$passed) && length(cr$layers) &&
      any(!is.na(x$top[cr$layers]) & x$top[cr$layers] < 50)) return(TRUE)
  FALSE
}
.cu_has_R <- function(pedon, x) {
  if (any(x$role %in% "R")) return(TRUE)
  cr <- tryCatch(continuous_rock(pedon), error = function(e) NULL)
  isTRUE(cr$passed)
}

# Humus of the A (pp. 30-31; items 5 and 14): the mean organic matter (C x
# 1.724) over the upper `depth` cm of the A (with the AB when the A alone is
# thinner than `depth`; for the desaturated humus, 15 cm of A or else 20 cm of
# A and AB) and its base saturation. Returns h (humico saturado: 4 % or more
# over 20 cm, V 50 % or more), hd (humico desaturado: 4 % or more over 15 cm,
# V under 50 %; also above 6 % when desaturated, item 14), h1 (hiperhumico:
# above 6 % over 20 cm, saturated).
.cu_humus <- function(pedon) .memo(pedon, "cu2015_humus", list(), .cu_humus_uncached(pedon))
.cu_humus_uncached <- function(pedon) {
  x <- .cu_x(pedon)
  a <- .cu_rows_A(x); ab <- .cu_rows_AB(x)
  if (!length(a)) return(list(h = FALSE, hd = FALSE, h1 = FALSE, missing = character(0)))
  thick_a <- sum(x$thick[a], na.rm = TRUE)
  mean_over <- function(rows, depth) {
    t0 <- x$top[rows[1L]]
    w <- pmax(0, pmin(x$bot[rows], t0 + depth) - x$top[rows]); w[is.na(w)] <- 0
    if (sum(w) < depth - 1e-6) return(list(om = NA_real_, bs = NA_real_, short = TRUE))
    om <- x$om[rows]; bs <- x$bs[rows]
    list(om = if (any(is.na(om[w > 0]))) NA_real_ else sum(om * w) / sum(w),
         bs = if (any(is.na(bs[w > 0]))) NA_real_ else sum(bs * w) / sum(w), short = FALSE)
  }
  m20 <- if (thick_a >= 20) mean_over(a, 20) else mean_over(c(a, ab), 20)
  m15 <- if (thick_a >= 15) mean_over(a, 15) else mean_over(c(a, ab), 20)
  tst <- function(m, cond_om, cond_bs) {
    if (isTRUE(m$short)) return(FALSE)
    om <- if (is.na(m$om)) NA else cond_om(m$om)
    bs <- if (is.na(m$bs)) NA else cond_bs(m$bs)
    .cu_and(om, bs)
  }
  h1 <- tst(m20, function(o) o > 6, function(b) b >= 50)
  h <- tst(m20, function(o) o >= 4, function(b) b >= 50)
  hd <- tst(m15, function(o) o >= 4, function(b) b < 50)
  miss <- c(if (is.na(m20$om) || is.na(m15$om)) "oc_pct", if (is.na(m20$bs) || is.na(m15$bs)) c("bs_pct", "cec_cmol"))
  list(h = h, hd = hd, h1 = h1, om20 = m20$om, bs20 = m20$bs, missing = miss)
}

# Humificado horizon (pp. 22-23): an A over 15 cm, dark (black, dark grey,
# very dark and dark greyish brown: moist value 4 or less and chroma 2 or
# less), granular or crumb, CEC of the clay above 20 cmol/kg.
.cu_humificado <- function(pedon) {
  x <- .cu_x(pedon)
  a <- .cu_rows_A(x)
  if (!length(a)) return(list(passed = FALSE, missing = character(0)))
  dark <- ifelse(is.na(x$val[a]) | is.na(x$chr[a]), NA, x$val[a] <= 4 & x$chr[a] <= 2)
  th <- .cu_run(x, ifelse(seq_len(x$n) %in% a, { v <- rep(FALSE, x$n); v[a] <- dark; v }, FALSE), 15.0001)
  gr <- .cu_granular(x$st[a[1L]])
  cc <- if (is.na(x$cecc[a[1L]])) NA else x$cecc[a[1L]] > 20
  p <- .cu_and(th, gr, cc)
  list(passed = p, missing = if (is.na(p)) c("munsell_value_moist", "structure_type", "cec_cmol", "clay_pct") else character(0))
}

# B horizons of the profile: any B (Poco Evolucionados: none), a defined B
# (Humico Sialiticos: none but a (B) or Bw, p. 57). Without designations an
# argilico is a defined B, else undecided.
.cu_has_B <- function(pedon, x, defined = FALSE) {
  if (x$designated) {
    b <- x$role %in% c("B", "BC") | (x$role %in% "AB" & !defined)
    if (defined) b <- b & !x$paren & !x$bw
    return(any(b))
  }
  arg <- .cu_argilico(pedon)$passed
  if (isTRUE(arg)) return(TRUE)
  # a profile sandy to 100 cm has no B (p. 35)
  if (!defined && isTRUE(.cu_sandy_1m(x)$passed)) return(FALSE)
  NA
}

# Sandy sediment (p. 35; item 19): loamy sand or coarser to 100 cm or more
# from the mineral surface, under 35 % rock fragments (not recorded:
# absent).
.cu_sandy_1m <- function(x) {
  if (is.na(x$ms)) return(list(passed = NA))
  w <- !is.na(x$top) & x$top < x$ms + 100 & x$mineral
  sandy <- ifelse(is.na(x$tex), NA, toupper(x$tex) %in% c("S", "LS"))
  cf <- ifelse(is.na(x$coarse), TRUE, x$coarse < 35)
  st <- .cu_vand(sandy, cf)
  deep <- max(x$bot[w], na.rm = TRUE) >= x$ms + 100
  list(passed = if (!any(w) || !deep) FALSE else .cu_all(st[w]))
}

# Nodular ferruginoso (p. 31; item 21): 10 to 50 % nodules (volume) in a row
# within 100 cm; petroferrico: more than 50 % over more than 15 cm, or a
# cemented iron pan, within 100 cm. Not recorded: absent.
.cu_nodular_rows <- function(x) !is.na(x$nod) & x$nod >= 10 & x$nod <= 50 & !is.na(x$top) & x$top < 100
.cu_petroferric <- function(x) {
  r <- ifelse(!is.na(x$nod) & x$nod > 50, TRUE, FALSE)
  pan <- (!is.na(x$pan) & grepl("ferricrete|ironpan|iron pan|petroferr|laterit|ironstone", x$pan)) |
    (!is.na(x$cement) & grepl("cement|indurat", x$cement) & !is.na(x$nod) & x$nod > 10)
  r[!is.na(x$top) & x$top >= 100] <- FALSE
  isTRUE(.cu_run(x, r, 15.0001, 0, 100)) || any(pan & !is.na(x$top) & x$top < 100)
}

# ---- the agrupamientos -----------------------------------------------------------------

# Tecnosoles (p. 79): a layer with 20 % or more artefacts within 100 cm, or a
# hard cover (technic hard material of 95 % or more from within 5 cm, or a
# geomembrane). Artefacts not recorded: absent.
tecnosol_cu2015 <- function(pedon) {
  x <- .cu_x(pedon)
  art <- any(!is.na(x$art) & x$art >= 20 & !is.na(x$top) & x$top < 100)
  hard <- any(!is.na(x$thm) & x$thm >= 95 & !is.na(x$top) & x$top <= 5) ||
    isTRUE(as.logical(.cu_site(pedon, "geomembrane_present")))
  .cu_result("tecnosol_cu2015", art || hard, which(!is.na(x$art) & x$art >= 20),
             list(artefacts_20 = art, hard_cover = hard), character(0), "p. 79")
}

# Antrosoles (pp. 25, 76-78): the antropico agricola horizon of one of the
# three types.
antrosol_cu2015 <- function(pedon) {
  a <- .cu_antorg(pedon); s <- .cu_antss(pedon); q <- .cu_antah(pedon)
  p <- .cu_or(a$passed, s$passed, q$passed)
  .cu_result("antrosol_cu2015", p, integer(0),
             list(organic_applied = a$passed, secondary_salinisation = s$passed, antracuico_hidragrico = q$passed),
             if (is.na(p)) c(a$missing, s$missing) else character(0), "pp. 25, 76-78",
             notes = c(s$note))
}

# Antrosol con residuales organicos (p. 77; item 26): anthropic material
# recorded as organic over 30 cm or more from the surface.
.cu_antorg <- function(pedon) {
  x <- .cu_x(pedon)
  org <- !is.na(x$anth) & grepl("organ|manure|compost|peat|sludge|estiercol|holorg", x$anth)
  list(passed = isTRUE(.cu_run(x, org, 30, 0, Inf)), missing = character(0))
}

# Antrosol Salino Secundario (pp. 25, 78; items 26 and 27): secondary
# salinisation recorded (site irrigated or salinised), 1 % or more soluble
# salts (or an EC of 15 dS/m or more) within 150 cm, and not a salico horizon
# with the Solonchak morphology (salt crust, salt patches, halophytes, platy
# top). Without the record: absent.
.cu_antss <- function(pedon) {
  x <- .cu_x(pedon)
  sec <- isTRUE(as.logical(.cu_site(pedon, "salinised"))) || isTRUE(as.logical(.cu_site(pedon, "irrigated")))
  if (!sec) return(list(passed = FALSE, missing = character(0), note = NULL))
  w <- !is.na(x$top) & x$top < 150
  s1 <- ifelse(!is.na(x$salts), x$salts >= 1, ifelse(!is.na(x$ec), x$ec >= 15, NA))
  salts <- .cu_any(s1[w])
  morph <- .cu_solonchak_morphology(pedon, x)
  sal <- .cu_salico(pedon)$passed
  not_schk <- .cu_not(.cu_and(sal, morph))
  list(passed = .cu_and(salts, not_schk), missing = if (is.na(salts)) c("soluble_salts_pct", "ec_dS_m") else character(0),
       note = NULL)
}
.cu_solonchak_morphology <- function(pedon, x) {
  crust <- suppressWarnings(as.numeric(.cu_site(pedon, "surface_crust_thickness_cm")))
  sc <- .cu_site_txt(pedon, "surface_condition"); veg <- .cu_site_txt(pedon, "vegetation")
  platy <- any(!is.na(x$st) & grepl("platy|laminar", x$st) & !is.na(x$top) & x$top < 30)
  (!is.na(crust) && crust > 0) || (!is.na(sc) && grepl("salt|crust|efflor", sc)) ||
    (!is.na(veg) && grepl("halophyt|halofit", veg)) || platy
}

# Antrosol Antracuico-Hidragrico (p. 78): soilKey's WRB anthraquic() and
# hydragric() both pass.
.cu_antah <- function(pedon) {
  a <- tryCatch(anthraquic(pedon)$passed, error = function(e) NA)
  if (isFALSE(a)) return(list(passed = FALSE, missing = character(0)))
  b <- tryCatch(hydragric(pedon)$passed, error = function(e) NA)
  list(passed = .cu_and(a, b), missing = character(0))
}

histosol_cu2015 <- function(pedon) {
  r <- .cu_histico(pedon)
  .cu_result("histosol_cu2015", r$passed, r$rows, list(histico = r$passed),
             if (is.na(r$passed)) c("oc_pct", "clay_pct") else character(0), "pp. 24, 71")
}

halomorfico_cu2015 <- function(pedon) {
  n <- .cu_natrico(pedon); s <- .cu_salico(pedon)
  p <- .cu_or(n$passed, s$passed)
  .cu_result("halomorfico_cu2015", p, union(n$rows, s$rows),
             list(natrico = n$passed, salico = s$passed, stand_in = isTRUE(n$stand_in) && isTRUE(n$passed)),
             if (is.na(p)) c("soluble_salts_pct", "ec_dS_m", "na_cmol", "clay_pct") else character(0),
             "pp. 23-24, 68",
             notes = if (isTRUE(n$stand_in) && isTRUE(n$passed))
               "Stand-in (item 13): the bases are missing, so the ESP stands in for Na on the sum of bases." else NA_character_)
}

gleysol_cu2015 <- function(pedon) {
  g <- .cu_gleyic(pedon, 50)
  .cu_result("gleysol_cu2015", g$passed, g$layers, list(gleyic_50 = g$passed),
             if (is.na(g$passed)) c("munsell_hue_moist", "redoximorphic_features_pct") else character(0), "pp. 33-34, 63")
}

vertisol_cu2015 <- function(pedon) {
  v <- .cu_vertico(pedon)
  .cu_result("vertisol_cu2015", v$passed, v$rows, list(vertico = v$passed),
             if (is.na(v$passed)) c("clay_pct", "slickensides") else character(0), "pp. 23, 60")
}

fluvisol_cu2015 <- function(pedon) {
  f <- .cu_fluvic(pedon)
  .cu_result("fluvisol_cu2015", f$passed, f$layers, list(fluvic_50 = f$passed),
             if (is.na(f$passed)) c("oc_pct", "clay_pct", "layer_origin") else character(0), "pp. 35, 70")
}

alitico_cu2015 <- function(pedon) .cu_main_gate(pedon, "al", "alitico_cu2015", "pp. 20, 38")
ferritico_cu2015 <- function(pedon) .cu_main_gate(pedon, "frt", "ferritico_cu2015", "pp. 20-21, 43")
ferralitico_cu2015 <- function(pedon) .cu_main_gate(pedon, "fral", "ferralitico_cu2015", "pp. 21, 45")
ferralico_cu2015 <- function(pedon) .cu_main_gate(pedon, "frc", "ferralico_cu2015", "pp. 21, 48")
fersialitico_cu2015 <- function(pedon) .cu_main_gate(pedon, "frs", "fersialitico_cu2015", "pp. 21-22, 50")
pardo_cu2015 <- function(pedon) .cu_main_gate(pedon, "sial", "pardo_cu2015", "pp. 22, 53")

humico_sialitico_cu2015 <- function(pedon) {
  x <- .cu_x(pedon)
  hu <- .cu_humificado(pedon)
  nb <- .cu_not(.cu_has_B(pedon, x, defined = TRUE))
  p <- .cu_and(hu$passed, nb)
  .cu_result("humico_sialitico_cu2015", p, .cu_rows_A(x), list(humificado = hu$passed, no_defined_B = nb),
             if (is.na(p)) c(hu$missing, if (is.na(nb)) "designation") else character(0), "pp. 22-23, 57")
}

poco_evolucionado_cu2015 <- function(pedon) {
  x <- .cu_x(pedon)
  nb <- .cu_not(.cu_has_B(pedon, x))
  .cu_result("poco_evolucionado_cu2015", nb, integer(0), list(no_B = nb),
             if (is.na(nb)) "designation" else character(0), "pp. 14, 74")
}

# ---- the genetic types ------------------------------------------------------------------

#' The agrupamiento and type tests of the Cuban soil classification (2015)
#'
#' Internal gates of \code{\link{classify_cu2015}}: \code{type_cu2015()} tests
#' one genetic type (pp. 38-80) by its printed code.
#' @noRd
type_cu2015 <- function(pedon, type) {
  x <- .cu_x(pedon)
  m <- .cu_main(pedon)
  ev <- list(); miss <- character(0)
  col_at <- function(code, class) {
    r <- .cu_main_row(x, m[[code]])
    if (is.na(r)) return(NA)
    v <- .cu_colour(x, r, class)
    if (is.na(v)) miss <<- c(miss, "munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist")
    v
  }
  cecc_at <- function(code, f) {
    r <- .cu_main_row(x, m[[code]])
    if (is.na(r) || is.na(x$cecc[r])) { miss <<- c(miss, "cec_cmol", "clay_pct"); return(NA) }
    f(x$cecc[r])
  }
  arg <- function() { a <- .cu_argilico(pedon)$passed; if (is.na(a)) miss <<- c(miss, "clay_pct"); a }
  rock <- .cu_rock_text(pedon, x)
  need_rock <- function() if (is.na(rock)) miss <<- c(miss, "parent_material")
  a_hue <- function() {
    a <- .cu_rows_A(x)
    if (!length(a) || is.na(x$hue[a[1L]])) { miss <<- c(miss, "munsell_hue_moist"); return(NA) }
    x$hue[a[1L]]
  }
  p <- switch(type,
    # Tecnosoles (p. 79; item 26)
    TEK = any(!is.na(x$thm) & x$thm >= 95 & !is.na(x$top) & x$top <= 5 & !is.na(x$cover) & x$cover >= 95),
    TEU = isTRUE(.cu_run(x, !is.na(x$art) & x$art >= 20, 20, 0, 100)),
    # Antrosoles (pp. 77-78; item 26)
    Antorg = .cu_antorg(pedon)$passed,
    AntSS = .cu_antss(pedon)$passed,
    "Ant Atc-Hdg" = .cu_antah(pedon)$passed,
    # Histosoles (pp. 72-73; item 15): the fibre class of the thickest
    # row of the histico decides; the bulk density does not
    HF = , HM = , HS = {
      hr <- .cu_histico(pedon)$rows
      if (!length(hr)) NA else {
        r <- hr[which.max(ifelse(is.na(x$thick[hr]), 0, x$thick[hr]))]
        fb <- x$fibre[r]
        if (is.na(fb)) { miss <- c(miss, "fiber_content_unrubbed_pct"); NA }
        else switch(type, HF = fb >= 200 / 3, HM = fb >= 100 / 3 & fb < 200 / 3, HS = fb < 100 / 3)
      }
    },
    # Halomorficos (pp. 68-70; items 13 and 27)
    SN = .cu_natrico(pedon)$passed,
    SCHK = .cu_salico(pedon)$passed,
    # Gleysoles (pp. 63-68; item 2: GV, GNF, GH, GFL)
    GV = .cu_vertico(pedon)$passed,
    GNF = any(.cu_nodular_rows(x)) || .cu_petroferric(x),
    GH = { hu <- .cu_humus(pedon); miss <- c(miss, hu$missing); .cu_or(hu$h, hu$hd, hu$h1) },
    GFL = .cu_fluvic(pedon)$passed,
    # Vertisoles (p. 62): Cromico, moist chroma and value above 2 in the
    # thickest row of the vertico horizon
    VP = , VC = {
      vr <- .cu_vertico(pedon)$rows
      if (!length(vr)) NA else {
        r <- vr[which.max(ifelse(is.na(x$thick[vr]), 0, x$thick[vr]))]
        if (is.na(x$chr[r]) || is.na(x$val[r])) { miss <- c(miss, "munsell_chroma_moist"); NA }
        else { vc <- x$chr[r] > 2 && x$val[r] > 2; if (type == "VC") vc else !vc }
      }
    },
    FL = .cu_fluvic(pedon)$passed,
    # Aliticos (pp. 38-43): all five need an argilico; ABA under 20 cmol/kg
    # clay, AAA 20 or more, in the thickest alitico row
    ABAR = .cu_and(arg(), cecc_at("al", function(v) v < 20), col_at("al", "rojo")),
    ABARA = .cu_and(arg(), cecc_at("al", function(v) v < 20), col_at("al", "rojo_amarillento")),
    ABAA = .cu_and(arg(), cecc_at("al", function(v) v < 20), col_at("al", "amarillo")),
    AAARA = .cu_and(arg(), cecc_at("al", function(v) v >= 20), col_at("al", "rojo_amarillento")),
    AAAA = .cu_and(arg(), cecc_at("al", function(v) v >= 20), col_at("al", "amarillo")),
    # Ferriticos (pp. 43-45; item 2: the red only for the FRO)
    FRO = col_at("frt", "rojo_oscuro"),
    FA = {
      r <- .cu_main_row(x, m$frt)
      ph <- if (is.na(r) || is.na(x$ph_h2o[r]) || is.na(x$ph_kcl[r])) { miss <- c(miss, "ph_h2o", "ph_kcl"); NA } else x$ph_h2o[r] <= x$ph_kcl[r]
      .cu_and(col_at("frt", "amarillo"), cecc_at("frt", function(v) v < 10), ph)
    },
    # Ferraliticos (pp. 45-48)
    FRR = .cu_and(col_at("fral", "rojo"), .cu_not(arg())),
    FRRL = .cu_and(col_at("fral", "rojo"), arg()),
    FRAL = .cu_and(col_at("fral", "amarillo"), arg()),
    # Ferralicos (pp. 48-49)
    FRCR = col_at("frc", "rojo"),
    FRCA = col_at("frc", "amarillo"),
    # Fersialiticos (pp. 50-53); the pardo rojizo also has free Fe above 3 %
    # and 40 to 60 % of the total (confirmatory)
    FrsPR = {
      r <- .cu_main_row(x, m$frs)
      conf <- if (is.na(r)) TRUE else {
        rat <- if (!is.na(x$fe_dcb[r]) && !is.na(x$fe_tot[r]) && x$fe_tot[r] > 0) 100 * x$fe_dcb[r] / x$fe_tot[r] else NA
        !(!is.na(x$fe_dcb[r]) && x$fe_dcb[r] <= 3 && !(!is.na(x$clay[r]) && x$clay[r] < 15)) &&
          !(!is.na(rat) && (rat < 40 || rat > 60))
      }
      if (!conf) FALSE else col_at("frs", "pardo_rojizo")
    },
    FrsR = col_at("frs", "rojo"),
    FrsA = col_at("frs", "amarillo"),
    # Pardos Sialiticos (pp. 53-57; item 25): by the parent rock
    P = { need_rock(); if (is.na(rock)) NA else !.cu_is_acid_igneous(rock) },
    PG = { need_rock(); if (is.na(rock)) NA else .cu_is_acid_igneous(rock) },
    # Humico Sialiticos (pp. 57-60; item 25): marl and no R (HC); limestone
    # with R, the A red (RR) or dark (RN)
    HC = { need_rock(); if (is.na(rock)) NA else .cu_is_marl(rock) && !.cu_has_R(pedon, x) },
    RR = , RN = {
      need_rock()
      # item 20: a Rendzina has an AC or C between the A and the R
      rr <- which(x$role %in% "R")
      ac <- if (!x$designated || !length(rr)) NA else any(x$role %in% c("AC", "C") & x$top < min(x$top[rr], na.rm = TRUE))
      if (is.na(rock)) NA else if (.cu_is_marl(rock) || !.cu_is_limestone(rock) || !.cu_has_R(pedon, x) || isFALSE(ac)) FALSE else {
        hu <- a_hue(); if (is.na(hu)) NA else .cu_and(ac, if (type == "RR") hu >= 0 && hu <= 15 else hu < 0 || hu > 15)
      }
    },
    # Poco Evolucionados (pp. 74-76; items 19, 20, 25)
    AR = { s <- .cu_sandy_1m(x)$passed; .cu_and(s, !.cu_lithic50(pedon, x), !.cu_petroferric(x)) },
    LT = { need_rock(); l <- .cu_lithic50(pedon, x); if (!l) FALSE else if (is.na(rock)) NA else !.cu_is_limestone(rock) },
    PRD = { need_rock(); l <- .cu_lithic50(pedon, x); if (!l) FALSE else if (is.na(rock)) NA else .cu_is_limestone(rock) },
    stop("Unknown Cuban type ", type)
  )
  p <- as.logical(p)
  if (length(p) != 1L) p <- NA
  .cu_result(paste0("type_cu2015:", type), p, integer(0), ev,
             if (is.na(p)) unique(miss) else character(0), "pp. 38-80")
}
