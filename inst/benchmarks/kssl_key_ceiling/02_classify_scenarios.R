# Run the USDA key on the KSSL panel under a ladder of information scenarios and
# record, for each pedon, the predicted classes and WHY the order was wrong.
#
#   A  lab only, strict                      (what a property map could feed)
#   B  lab + NASIS morphology, strict
#   C  B + morphological inference from horizon designations
#   D  C + temperature regime from the record (oracle)
#   E  C + moisture regime from the record    (oracle)
#   F  C + both regimes                       (oracle)
#   G/H C + regimes from PRISM climate (Thornthwaite / Hargreaves SMR)
#   S  SOLUS100 properties only + climate regimes (H), no designations
#   U  S + the lab horizon designations (with designation inference)
#   T  S resampled to the SOLUS depth slices (0-5-15-30-60-100-150-200 cm)
#   V  S + base saturation (NH4OAc) + moist and dry Munsell colour
#   W  V + structure (type, grade, size) and consistence (rupture, moist)
#   X  W + clay films
#   Y  X + exchangeable Na + lab designations (with designation inference)
#   Z  Y + slickensides, COLE, oxalate Al/Fe/Si and the bases and CEC at
#      pH 8.2 (base saturation by sum of cations)
#   Z2 Z + phosphate retention (New Zealand method) and volcanic glass
#      (grain counts), the measured andic tests
#   Z3 Z2 + pH in NaF and the field-moist bulk density where the 33 kPa and
#      oven-dry ones are missing
#   Z4 Z3 + the share of the fine earth in 0.02-2.0 mm (coarse silt + sand)
#   Z5 Z4 + the dry and moist rupture resistance of NASIS (consistence)
#   Z6 Z5 + the NASIS effervescence (CaCO3) and the KSSL estimated organic
#      carbon where no organic carbon is measured
#   Z7 Z6 + base saturation by sum of cations as a lower bound of the NH4OAc
#      one, where that is missing and the sum gives 50 % or more
#   Z8 Z7 + the dry Munsell value estimated from the moist one where it is
#      not recorded (moist + 2 below a moist value of 4, moist + 1 above)
#   Z9 Z8 + the dry Munsell chroma estimated from the moist one where it is
#      not recorded (equal to it; 1 where the moist chroma is 0)
#   Z10 Z9 + the dry Munsell hue taken as the moist one where it is not
#      recorded
#   Z11 Z10 + the field texture class of NASIS, which the key reads where
#      clay and sand are not measured
#   Z12 Z11 + the field estimate of clay (% of NASIS) where lab clay is
#      missing
#
# "Oracle" regimes are read off the pedologist's own classification, so they
# bound from above what a perfect climate-derived regime could add. They are
# circular for regime-defined classes (e.g. Aridisols) and are reported only
# as an upper bound.
#
# Usage: Rscript 02_classify_scenarios.R <cache_dir> <out_dir> [cores] [scenarios, e.g. S,U,T]
# (environment: SOILKEY_PKG, a package copy; PEDON_KEYS, a file of pedon keys)

args  <- commandArgs(trailingOnly = TRUE)
cache <- args[1]; out <- args[2]
cores <- if (length(args) >= 3) as.integer(args[3]) else 8L
only  <- if (length(args) >= 4) strsplit(args[4], ",")[[1]] else NULL
dir.create(out, showWarnings = FALSE, recursive = TRUE)

SK <- "/Users/rodrigues.h/Library/CloudStorage/OneDrive-Personal/Packages/soilKey"
suppressMessages(pkgload::load_all(Sys.getenv("SOILKEY_PKG", SK), quiet = TRUE))  # SOILKEY_PKG: pinned package copy
library(data.table)

pan  <- readRDS(file.path(cache, "kssl_panel.rds"))
# PEDON_KEYS: a file of pedon keys (one per line) restricting the run to them
if (nzchar(Sys.getenv("PEDON_KEYS"))) {
  keep <- readLines(Sys.getenv("PEDON_KEYS"))
  k <- which(vapply(pan$nasis, function(p) p$site$id, "") %in% keep)
  pan$lab <- pan$lab[k]; pan$nasis <- pan$nasis[k]
  pan$meta <- pan$meta[as.character(pedon_key) %in% keep]
}
meta <- pan$meta

# ---- oracle regimes from the reference classification -----------------------
smr_from_label <- function(order, suborder, gg, moistscl) {
  o <- tolower(order); s <- tolower(suborder); g <- tolower(gg)
  m <- tolower(trimws(moistscl))
  txt <- paste(s, g)
  if (isTRUE(o == "aridisols")) return("aridic")
  if (grepl("aqu", txt))  return("aquic")
  if (grepl("torr", txt)) return("aridic")
  if (grepl("^per|perud", txt)) return("perudic")
  if (grepl("ust", txt))  return("ustic")
  if (grepl("xer", txt))  return("xeric")
  if (grepl("ud", txt))   return("udic")
  if (isTRUE(m %in% c("udic", "ustic", "xeric", "aquic"))) return(m)
  if (isTRUE(grepl("aridic|torric", m))) return("aridic")
  NA_character_
}
str_from_label <- function(tempregime, gg) {
  t <- tolower(trimws(tempregime))
  if (!is.na(t) && nzchar(t)) return(t)
  if (grepl("cry", tolower(gg))) return("cryic")
  NA_character_
}

ORDER_CODE <- c(Gelisols = "GE", Histosols = "HI", Spodosols = "SP",
                Andisols = "AD", Oxisols = "OX", Vertisols = "VE",
                Aridisols = "AS", Ultisols = "UT", Mollisols = "MO",
                Alfisols = "AF", Inceptisols = "IN", Entisols = "EN")
KEY_ORDER <- names(ORDER_CODE)

# PedonRecord is an R6 object: the NASIS enrichment in 01 mutated the "lab"
# list too. Build the lab-only twin explicitly: deep copy, field morphology
# blanked (laboratory designations kept, as the lab gpkg carries them).
MORPH_COLS <- c("munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist",
                "munsell_hue_dry", "munsell_value_dry", "munsell_chroma_dry",
                "structure_grade", "structure_size", "structure_type",
                "clay_films_amount", "clay_films_strength", "slickensides",
                "cracks_width_cm", "cracks_depth_cm")
strip_morph <- function(p) {
  q <- p$clone(deep = TRUE)
  h <- data.table::copy(q$horizons)
  for (cc in intersect(MORPH_COLS, names(h))) h[[cc]] <- h[[cc]][NA_integer_]
  q$horizons <- h
  q$site$nasis_diagnostic_features <- NULL
  q
}

# The soilKey KSSL loader does not read EC, gypsum, ESP or the pH 8.2 CEC /
# acidity (needed for base saturation by sum of cations) although the lab
# database has them; add them by depth match (laboratory data, all scenarios).
GPKG <- file.path(SK, "soil_data/KSSL/ncss_labdata.gpkg")
add_lab_salts <- function(peds) {
  con <- DBI::dbConnect(RSQLite::SQLite(), GPKG); on.exit(DBI::dbDisconnect(con))
  keys <- vapply(peds, function(p) p$site$id, "")
  q <- sprintf("SELECT l.pedon_key, l.hzn_top, l.hzn_bot,
                       c.electrical_conductivity_satx AS ec,
                       c.corrected_gypsum_lt_2_mm AS gyp,
                       c.sum_of_cations_cec_pH_8_2 AS cec82,
                       c.acidity_bacl2_tea_ph_8_2 AS acid82
                  FROM lab_layer l JOIN lab_chemical_properties c USING (layer_key)
                 WHERE l.pedon_key IN (%s)", paste(keys, collapse = ","))
  s <- as.data.table(DBI::dbGetQuery(con, q)); s[, pedon_key := as.character(pedon_key)]
  for (p in peds) {
    h <- data.table::copy(p$horizons); ss <- s[pedon_key == p$site$id]
    if (!nrow(ss)) next
    i <- match(paste(h$top_cm, h$bottom_cm), paste(ss$hzn_top, ss$hzn_bot))
    if (!"ec_dS_m" %in% names(h)) h$ec_dS_m <- NA_real_
    if (!"caso4_pct" %in% names(h)) h$caso4_pct <- NA_real_
    h$ec_dS_m   <- fifelse(is.na(h$ec_dS_m), as.numeric(ss$ec[i]), h$ec_dS_m)
    h$caso4_pct <- fifelse(is.na(h$caso4_pct), as.numeric(ss$gyp[i]), h$caso4_pct)
    for (cc in c("cec_ph82_cmol", "extractable_acidity_ph82_cmol"))
      if (!cc %in% names(h)) h[[cc]] <- NA_real_
    h$cec_ph82_cmol <- fifelse(is.na(h$cec_ph82_cmol), as.numeric(ss$cec82[i]), h$cec_ph82_cmol)
    h$extractable_acidity_ph82_cmol <- fifelse(is.na(h$extractable_acidity_ph82_cmol),
                                               as.numeric(ss$acid82[i]), h$extractable_acidity_ph82_cmol)
    # NH4OAc base saturation is not reported for calcareous layers (treated
    # as 100 % by convention); elsewhere compute it from bases / CEC7.
    if (all(c("bs_pct", "ca_cmol", "mg_cmol", "k_cmol", "na_cmol", "cec_cmol") %in% names(h))) {
      bases <- h$ca_cmol + h$mg_cmol + h$k_cmol + h$na_cmol
      h$bs_pct <- fifelse(is.na(h$bs_pct) & !is.na(bases) & h$cec_cmol > 0,
                          pmin(100, 100 * bases / h$cec_cmol), h$bs_pct)
      if ("caco3_pct" %in% names(h))
        h$bs_pct <- fifelse(is.na(h$bs_pct) & !is.na(h$caco3_pct) & h$caco3_pct > 0,
                            100, h$bs_pct)
    }
    if ("esp_pct" %in% names(h) && all(c("na_cmol", "cec_cmol") %in% names(h)))
      h$esp_pct <- fifelse(is.na(h$esp_pct) & h$cec_cmol > 0,
                           100 * h$na_cmol / h$cec_cmol, h$esp_pct)
    p$horizons <- h
  }
  invisible(peds)
}
add_lab_salts(pan$nasis)
pan$lab <- lapply(pan$nasis, strip_morph)

# ---- SOLUS-only inputs (scenarios S, T, U) -----------------------------------
# SOLUS100 (Nauman et al. 2024) maps, at 0-200 cm: sand / silt / clay, SOC,
# pH 1:1 H2O, CEC7, ECEC, CaCO3, gypsum, EC, SAR, oven-dry bulk density and
# coarse-fragment volume (+ sand fractions and restriction depths, which the
# USDA order key does not read). Here the "map" is perfect: the pedon's own
# lab values for exactly those properties, nothing else (no colour, no base
# saturation, no bases, no oxalate, no designations unless stated).
SOLUS_COLS <- c("clay_pct", "silt_pct", "sand_pct", "oc_pct", "ph_h2o",
                "cec_cmol", "ecec_cmol", "caco3_pct", "caso4_pct", "ec_dS_m",
                "sar", "bulk_density_g_cm3", "coarse_fragments_pct")
SOLUS_SLICES <- c(0, 5, 15, 30, 60, 100, 150, 200)
# Scenario V adds to S two properties SOLUS does not map: NH4OAc base
# saturation (lab) and the moist and dry Munsell colour (NASIS).
BSCOL_COLS <- c("bs_pct", "munsell_hue_moist", "munsell_value_moist",
                "munsell_chroma_moist", "munsell_hue_dry", "munsell_value_dry",
                "munsell_chroma_dry")
# Scenario W adds to V the structure and consistence of NASIS (the mollic
# epipedon tests both).
STRUCT_COLS <- c("structure_type", "structure_grade", "structure_size",
                 "rupture_resistance", "consistence_moist")
# Scenario X adds to W the clay films of NASIS (argillic and kandic tests).
FILM_COLS <- c("clay_films_amount", "clay_films_strength", "clay_films_pct",
               "argillans", "argillans_pct")
# Scenario Y adds to X the exchangeable Na (lab; natric tests) and the lab
# horizon designations, read with designation inference as in U.
NA_COLS <- c("na_cmol", "esp_pct")
# Scenario Z adds to Y the slickensides (NASIS) and COLE (Vertisols), the
# ammonium oxalate Al, Fe and Si (andic and spodic tests) and the bases and
# the CEC and acidity at pH 8.2 (base saturation by sum of cations, Ultisols
# against Alfisols). The pH 8.2 CEC and acidity are lab data already added to
# every pedon by add_lab_salts(); to_solus() blanks them in S-Y because SOLUS
# does not map them, and Z keeps them.
Z_COLS <- c("slickensides", "cole_value", "al_ox_pct", "fe_ox_pct", "si_ox_pct",
            "ca_cmol", "mg_cmol", "k_cmol", "cec_ph82_cmol",
            "extractable_acidity_ph82_cmol")
# Scenario Z2 adds to Z the phosphate retention (New Zealand method) and the
# volcanic glass of the grain counts (lab), so that the andic tests can be
# decided from measurements. H reaches the Andisols through the NASIS
# diagnostic feature "andic soil properties", which no SOLUS scenario keeps.
ANDIC_COLS <- c("phosphate_retention_pct", "volcanic_glass_pct")
# Volcanic glass: glass, glass aggregates, glass-coated grains, glassy
# materials, palagonite and pumice, as % of the grains counted; the mean of
# the fractions counted (0.02-0.05, 0.05-0.1, 0.1-0.25 mm, ...) per layer.
# Diatoms, plant opal, sponge spicules and other grains are not glass.
GLASS_COLS <- c("BG_Basic_Glass_Count", "GA_Glass_Aggregates_Glass_Count",
                "GS_Glass_Glass_Count", "FG_Glass_Coated_Feldspar_Glass_Count",
                "GC_Glass_Coated_Grain_Glass_Count",
                "HG_Glass_Coated_Hornblende_Glass_Count",
                "OG_Glass_Coated_Opaques_Glass_Count",
                "QG_Glass_Coated_Quartz_Glass_Count",
                "GM_Glassy_Materials_Glass_Count", "PA_Palagonite_Glass_Count",
                "PM_Pumice_Glass_Count")
# Scenario Z3 adds to Z2 the pH in NaF (lab), which the andic test reads in
# place of bulk density where that is not measured, and fills the bulk
# density, where neither the 33 kPa nor the oven-dry value is recorded, with
# the field-moist one. The KSSL "bulk density for calculations" is not used:
# where the measured values are missing it holds default estimates.
NAF_COLS <- c("ph_naf")
# Scenario Z4 adds to Z3 the share of the fine earth in 0.02-2.0 mm (coarse
# silt + total sand, lab), which item 3a of the andic test and the vitrandic
# subgroups read; without it the test falls back on sand alone.
P002_COLS <- c("particles_002_2mm_pct")
# Scenario Z5 adds to Z4 the consistence recorded in NASIS: the dry rupture
# resistance (rupresblkdry), which the mollic epipedon test reads where the
# structure is massive, and the moist one (rupresblkmst). The soilKey NASIS
# loader reads neither, so the consistence of W to Z4 was empty. The dry
# colour is not added: the panel already holds every dry colour NASIS has.
CONS_COLS <- c("rupture_resistance", "consistence_moist")
# Scenario Z6 adds to Z5 the effervescence with HCl recorded in NASIS
# (effclass), which the key reads as no free carbonates where it is none,
# and fills the organic carbon, where neither Walkley-Black nor total carbon
# is measured, with the KSSL estimated organic carbon. There is no other
# source of organic carbon: NASIS records none.
EFF_COLS <- c("effervescence_class")
# Scenario Z7 fills the NH4OAc base saturation, where it is missing, with
# the base saturation by sum of cations (pH 8.2) when that is 50 % or more.
# The CEC at pH 8.2 is larger than at pH 7, so the sum value is a lower
# bound of the NH4OAc one: 50 % or more by sum means 50 % or more by NH4OAc,
# the mollic threshold. Below 50 % it settles nothing and is not used.
# Scenario Z8 estimates the dry Munsell value where NASIS records only the
# moist one: moist + 2 below a moist value of 4 and moist + 1 from 4 up, the
# median difference in the 39,120 horizons of the panel's upper 50 cm that
# record both (moist 2: dry 5 or less in 99 %; moist 3: 90 %; moist 4:
# 53 %; moist 5: 8 %; for moist 3 and chroma 3 or less the 90 % holds
# across sand and organic carbon classes). Hue and chroma are not estimated.
dry_from_moist <- function(vm) vm + ifelse(vm < 4, 2, 1)
# Scenario Z9 also estimates the dry chroma where only the moist one is
# recorded: equal to it, the median difference in the 61,627 horizons of
# the panel that record both (the same in 70 to 74 % for moist chromas 1 to
# 8), and 1 where the moist chroma is 0. The USDA key reads the dry chroma
# in the albic test, where the moist one is missing, and in the Aeric
# subgroups of some Aqualfs.
dry_chroma_from_moist <- function(cm) as.numeric(ifelse(cm == 0, 1, cm))
# Scenario Z10 takes the dry hue as the moist one where only that is
# recorded: the two agree in 92 % of the 61,874 horizons of the panel that
# record both (10YR 97 %, 2.5Y 92 %, 7.5YR 82 %, 5YR 81 %).
# Scenario Z11 adds the field texture class of NASIS (phtexture.texcl, the
# first listed for the horizon), which the key reads only where clay and
# sand are not measured. It does not use the field estimates of clay and sand
# in %, which, mixed with lab values in one profile, could fake clay increases.
# Scenario Z12 adds the field clay estimate (phorizon.claytotest) where the
# lab clay is missing: 1,685 horizons of 478 pedons. Where both exist (35,539
# horizons) the field estimate is off the lab value by 4.7 points on average,
# with no bias (+0.3) and r = 0.86.
TEX_COLS <- c("texture_class_usda")
EFF_MAP <- c("noneffervescent" = "none", "very slightly effervescent" = "very slight",
             "slightly effervescent" = "slight", "strongly effervescent" = "strong",
             "violently effervescent" = "very strong")
SQL_NASIS <- file.path(SK, "soil_data/KSSL/NASIS_Morphological_09142021.sqlite")
add_nasis_consistence <- function(ex) {
  con <- DBI::dbConnect(RSQLite::SQLite(), SQL_NASIS); on.exit(DBI::dbDisconnect(con))
  pk <- data.table(pedon_key = vapply(ex, `[[`, "", "id"))
  pk[, peiid := meta$peiid[match(pedon_key, as.character(meta$pedon_key))]]
  ph <- as.data.table(DBI::dbGetQuery(con, sprintf(
    "SELECT peiidref, hzdept, hzdepb, rupresblkdry AS dry, rupresblkmst AS mst,
            effclass AS eff, claytotest AS fclay,
            (SELECT t.texcl FROM phtexture t WHERE t.phiidref = phorizon.phiid
              ORDER BY t.seqnum LIMIT 1) AS tex
       FROM phorizon WHERE peiidref IN (%s)",
    paste(unique(na.omit(pk$peiid)), collapse = ","))))
  clean <- function(x) { x <- tolower(trimws(gsub("[*]", "", x)))
    x <- sub(" when dry$", "", x); x[!nzchar(x)] <- NA; x }
  ph[, `:=`(dry = clean(dry), mst = clean(mst),
            eff = unname(EFF_MAP[tolower(trimws(eff))]))]
  setkey(ph, peiidref)
  Map(function(e, pe) {
    h <- e$h; n <- nrow(h)
    h$rupture_resistance <- NA_character_; h$consistence_moist <- NA_character_
    h$effervescence_class <- NA_character_; h$texture_class_usda <- NA_character_
    h$clay_field_pct <- NA_real_
    if (is.na(pe)) { e$h <- h; return(e) }
    q <- ph[.(pe), nomatch = 0L]
    if (!nrow(q)) { e$h <- h; return(e) }
    for (j in seq_len(n)) {
      lt <- h$top_cm[j]; lb <- h$bottom_cm[j]
      if (is.na(lt) || is.na(lb)) next
      ov <- pmax(0, pmin(q$hzdepb, lb) - pmax(q$hzdept, lt))
      b <- which.max(ov)
      if (length(b) == 1L && ov[b] > 0) {
        h$rupture_resistance[j] <- q$dry[b]; h$consistence_moist[j] <- q$mst[b]
        h$effervescence_class[j] <- q$eff[b]
        h$texture_class_usda[j] <- if (is.na(q$tex[b]) || !nzchar(q$tex[b])) NA_character_ else q$tex[b]
        h$clay_field_pct[j] <- as.numeric(q$fclay[b])
      }
    }
    e$h <- h; e
  }, ex, pk$peiid)
}

add_solus_extra <- function(peds) {
  con <- DBI::dbConnect(RSQLite::SQLite(), GPKG); on.exit(DBI::dbDisconnect(con))
  keys <- vapply(peds, function(p) p$site$id, "")
  q <- sprintf("SELECT l.pedon_key, l.hzn_top, l.hzn_bot,
                       c.ecec_base_plus_aluminum AS ecec,
                       c.sodium_absorption_ratio AS sar,
                       c.sum_of_cations_cec_pH_8_2 AS cec82,
                       c.acidity_bacl2_tea_ph_8_2 AS acid,
                       c.new_zealand_phosphorus_retent AS pret,
                       c.ph_naf AS naf,
                       c.estimated_organic_carbon AS eoc,
                       c.base_sat_sum_of_cations_ph_8_2 AS bs82,
                       f.bulk_density_field_moist AS bfm,
                       f.silt_coarse AS siltc, f.sand_total AS sandt,
                       f.total_frag_wt_pct_gt_2_mm_ws AS frag
                  FROM lab_layer l
                  LEFT JOIN lab_chemical_properties c USING (layer_key)
                  LEFT JOIN lab_physical_properties f USING (layer_key)
                 WHERE l.pedon_key IN (%s)", paste(keys, collapse = ","))
  s <- as.data.table(DBI::dbGetQuery(con, q)); s[, pedon_key := as.character(pedon_key)]
  s <- unique(s, by = c("pedon_key", "hzn_top", "hzn_bot"))
  gl_any <- paste(sprintf("g.%s IS NOT NULL", GLASS_COLS), collapse = " OR ")
  gl_sum <- paste(sprintf("coalesce(g.%s, 0)", GLASS_COLS), collapse = " + ")
  qg <- sprintf("SELECT l.pedon_key, l.hzn_top, l.hzn_bot, avg(%s) AS glass
                   FROM lab_layer l JOIN lab_mineralogy_glass_count g USING (layer_key)
                  WHERE l.pedon_key IN (%s) AND (%s)
                  GROUP BY l.pedon_key, l.hzn_top, l.hzn_bot",
                gl_sum, paste(keys, collapse = ","), gl_any)
  sg <- as.data.table(DBI::dbGetQuery(con, qg)); sg[, pedon_key := as.character(pedon_key)]
  lapply(peds, function(p) {
    h <- data.table::copy(p$horizons); ss <- s[pedon_key == p$site$id]
    i <- match(paste(h$top_cm, h$bottom_cm), paste(ss$hzn_top, ss$hzn_bot))
    h$ecec_cmol <- as.numeric(ss$ecec[i])
    h$sar <- as.numeric(ss$sar[i])
    h$cec_ph82_cmol <- as.numeric(ss$cec82[i])
    h$extractable_acidity_ph82_cmol <- as.numeric(ss$acid[i])
    h$phosphate_retention_pct <- pmin(100, as.numeric(ss$pret[i]))
    h$ph_naf <- as.numeric(ss$naf[i])
    h$oc_estimated <- as.numeric(ss$eoc[i])
    h$bs_sum_cations <- as.numeric(ss$bs82[i])
    h$bd_field_moist <- as.numeric(ss$bfm[i])
    siltc <- as.numeric(ss$siltc[i]); siltc[siltc < 0] <- NA
    h$particles_002_2mm_pct <- pmin(100, siltc + as.numeric(ss$sandt[i]))
    gg <- sg[pedon_key == p$site$id]
    h$volcanic_glass_pct <- as.numeric(gg$glass[match(paste(h$top_cm, h$bottom_cm),
                                                      paste(gg$hzn_top, gg$hzn_bot))])
    # SOLUS fragvol is % by volume; the lab gives % by weight of the whole
    # soil (an approximation, larger than the volume for the same fragments).
    h$coarse_fragments_pct <- as.numeric(ss$frag[i])
    list(id = p$site$id, h = h)
  })
}

# Keep only SOLUS properties; optionally the lab designations; optionally
# resample to the SOLUS depth slices (depth-weighted means).
to_solus <- function(p, extra, keep_desg = FALSE, slices = FALSE, add_cols = NULL) {
  h <- extra$h
  keep <- c("top_cm", "bottom_cm", if (keep_desg) "designation", SOLUS_COLS, add_cols)
  h <- h[, intersect(keep, names(h)), with = FALSE]
  if (slices) {
    h <- h[!is.na(top_cm) & !is.na(bottom_cm) & bottom_cm > top_cm]
    zmax <- min(200, max(h$bottom_cm))
    br <- SOLUS_SLICES[SOLUS_SLICES < zmax]; br <- c(br, zmax)
    h <- rbindlist(lapply(seq_len(length(br) - 1L), function(k) {
      a <- br[k]; b <- br[k + 1L]
      w <- pmax(0, pmin(h$bottom_cm, b) - pmax(h$top_cm, a))
      vals <- lapply(SOLUS_COLS, function(cc) {
        v <- h[[cc]]; ok <- w > 0 & !is.na(v)
        if (sum(w[ok]) < 0.5 * (b - a)) NA_real_ else sum(v[ok] * w[ok]) / sum(w[ok])
      })
      names(vals) <- SOLUS_COLS
      as.data.table(c(list(top_cm = a, bottom_cm = b), vals))
    }))
  }
  st <- p$site
  site <- list(id = st$id, lat = st$lat, lon = st$lon, country = st$country,
               reference_usda = st$reference_usda,
               reference_usda_subgroup = st$reference_usda_subgroup,
               reference_usda_grtgroup = st$reference_usda_grtgroup,
               reference_usda_suborder = st$reference_usda_suborder,
               reference_source = st$reference_source)
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(h))
}

set_regimes <- function(p, smr, str) {
  if (!is.na(smr)) p$site$soil_moisture_regime <- smr
  if (!is.na(str)) p$site$soil_temperature_regime <- str
  p
}

run_one <- function(p, morph) {
  options(soilKey.morphological_inference = morph)
  r <- tryCatch(classify_usda(p, on_missing = "silent"), error = function(e) e)
  if (inherits(r, "error"))
    return(list(order = NA_character_, suborder = NA, gg = NA, sg = NA, err = conditionMessage(r),
                trace = NULL, prov = NA))
  tr <- r$trace$orders
  list(order    = r$rsg_or_order,
       suborder = r$trace$suborder_assigned$name %||% NA,
       gg       = r$trace$great_group_assigned$name %||% NA,
       sg       = r$name,
       err      = NA,
       trace    = lapply(tr, function(t) list(passed = t$passed, missing = t$missing)),
       prov     = paste(r$provisional_because, collapse = ";"))
}

attribute <- function(ref, res) {
  # Why is the order wrong? First-match key: compare key positions.
  if (is.na(res$order)) return(list(type = "error", detail = res$err))
  if (identical(ref, res$order)) return(list(type = "correct", detail = NA))
  ir <- match(ref, KEY_ORDER); ia <- match(res$order, KEY_ORDER)
  if (is.na(ir)) return(list(type = "ref_unknown", detail = ref))
  if (ia < ir) {
    return(list(type = paste0("preempted_by_", res$order), detail = NA))
  }
  t <- res$trace[[ORDER_CODE[[ref]]]]
  if (is.null(t)) return(list(type = "ref_not_tested", detail = NA))
  if (is.na(t$passed))
    return(list(type = "ref_undecided_missing",
                detail = paste(t$missing, collapse = ";")))
  list(type = "ref_failed_criteria", detail = NA)
}

scen <- list(
  A = list(src = "lab",   morph = FALSE, smr = FALSE, str = FALSE),
  B = list(src = "nasis", morph = FALSE, smr = FALSE, str = FALSE),
  C = list(src = "nasis", morph = TRUE,  smr = FALSE, str = FALSE),
  D = list(src = "nasis", morph = TRUE,  smr = FALSE, str = TRUE),
  E = list(src = "nasis", morph = TRUE,  smr = TRUE,  str = FALSE),
  F = list(src = "nasis", morph = TRUE,  smr = TRUE,  str = TRUE))

ids <- vapply(pan$nasis, function(p) p$site$id, character(1))
mm  <- meta[match(ids, meta$pedon_key)]
smr <- mapply(smr_from_label, mm$samp_taxorder, mm$samp_taxsuborder,
              mm$samp_taxgrtgroup, mm$samp_taxmoistscl)
strr <- mapply(str_from_label, mm$samp_taxtempregime, mm$samp_taxgrtgroup)

# G: regimes from climate alone (03_climate_regimes.R), no label information
f_clim <- file.path(out, "kssl_climate_regimes.csv")
if (file.exists(f_clim)) {
  clim <- fread(f_clim, colClasses = list(character = "pedon_key"))
  clim <- clim[match(ids, clim$pedon_key)]
  scen$G <- list(src = "nasis", morph = TRUE, smr = "clim", str = "clim")
  if ("smr_clim_hg" %in% names(clim))
    scen$H <- list(src = "nasis", morph = TRUE, smr = "clim_hg", str = "clim")
}
if (!is.null(scen$H)) {
  scen$S <- list(src = "solus",       morph = FALSE, smr = "clim_hg", str = "clim")
  scen$U <- list(src = "solus_desg",  morph = TRUE,  smr = "clim_hg", str = "clim")
  scen$T <- list(src = "solus_slice", morph = FALSE, smr = "clim_hg", str = "clim")
  scen$V <- list(src = "solus_bscol", morph = FALSE, smr = "clim_hg", str = "clim")
  scen$W <- list(src = "solus_bscol_struct", morph = FALSE, smr = "clim_hg", str = "clim")
  scen$X <- list(src = "solus_bscol_struct_films", morph = FALSE, smr = "clim_hg", str = "clim")
  scen$Y <- list(src = "solus_films_na_desg", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z <- list(src = "solus_z", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z2 <- list(src = "solus_z2", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z3 <- list(src = "solus_z3", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z4 <- list(src = "solus_z4", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z5 <- list(src = "solus_z5", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z6 <- list(src = "solus_z6", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z7 <- list(src = "solus_z7", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z8 <- list(src = "solus_z8", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z9 <- list(src = "solus_z9", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z10 <- list(src = "solus_z10", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z11 <- list(src = "solus_z11", morph = TRUE, smr = "clim_hg", str = "clim")
  scen$Z12 <- list(src = "solus_z12", morph = TRUE, smr = "clim_hg", str = "clim")
}
build_src <- function(name) {
  ex <- add_solus_extra(pan$nasis)
  if (name == "solus_z12")
    ex <- lapply(add_nasis_consistence(ex), function(e) {
      cl <- e$h$clay_pct %||% rep(NA_real_, nrow(e$h))
      e$h$clay_pct <- fifelse(is.na(cl), e$h$clay_field_pct, cl)
      e
    })
  if (name %in% c("solus_z5", "solus_z6", "solus_z7", "solus_z8", "solus_z9", "solus_z10", "solus_z11")) ex <- add_nasis_consistence(ex)
  if (name %in% c("solus_z10", "solus_z11", "solus_z12"))
    ex <- lapply(ex, function(e) {
      hm <- as.character(e$h$munsell_hue_moist %||% rep(NA_character_, nrow(e$h)))
      hd <- as.character(e$h$munsell_hue_dry %||% rep(NA_character_, nrow(e$h)))
      e$h$munsell_hue_dry <- fifelse((is.na(hd) | !nzchar(hd)) & !is.na(hm) & nzchar(hm), hm, hd)
      e
    })
  if (name %in% c("solus_z9", "solus_z10", "solus_z11", "solus_z12"))
    ex <- lapply(ex, function(e) {
      cm <- as.numeric(e$h$munsell_chroma_moist %||% rep(NA_real_, nrow(e$h)))
      cd <- as.numeric(e$h$munsell_chroma_dry %||% rep(NA_real_, nrow(e$h)))
      e$h$munsell_chroma_dry <- fifelse(is.na(cd) & !is.na(cm), dry_chroma_from_moist(cm), cd)
      e
    })
  if (name %in% c("solus_z8", "solus_z9", "solus_z10", "solus_z11", "solus_z12"))
    ex <- lapply(ex, function(e) {
      vm <- as.numeric(e$h$munsell_value_moist %||% rep(NA_real_, nrow(e$h)))
      vd <- as.numeric(e$h$munsell_value_dry %||% rep(NA_real_, nrow(e$h)))
      e$h$munsell_value_dry <- fifelse(is.na(vd) & !is.na(vm), pmin(10, dry_from_moist(vm)), vd)
      e
    })
  if (name %in% c("solus_z7", "solus_z8", "solus_z9", "solus_z10", "solus_z11", "solus_z12"))
    ex <- lapply(ex, function(e) {
      bs <- e$h$bs_pct %||% rep(NA_real_, nrow(e$h)); b82 <- e$h$bs_sum_cations
      e$h$bs_pct <- fifelse(is.na(bs) & !is.na(b82) & b82 >= 50, pmin(100, b82), bs)
      e
    })
  if (name %in% c("solus_z6", "solus_z7", "solus_z8", "solus_z9", "solus_z10", "solus_z11", "solus_z12"))
    ex <- lapply(ex, function(e) {
      oc <- e$h$oc_pct %||% rep(NA_real_, nrow(e$h))
      e$h$oc_pct <- fifelse(is.na(oc), e$h$oc_estimated, oc)
      e
    })
  if (name %in% c("solus_z3", "solus_z4", "solus_z5", "solus_z6", "solus_z7", "solus_z8", "solus_z9", "solus_z10", "solus_z11", "solus_z12"))
    ex <- lapply(ex, function(e) {
      bd <- e$h$bulk_density_g_cm3 %||% rep(NA_real_, nrow(e$h))
      e$h$bulk_density_g_cm3 <- fifelse(is.na(bd), e$h$bd_field_moist, bd)
      e
    })
  # to_solus() is the slow step (~90 ms a pedon); run it on the cores too
  parallel::mcmapply(function(p, e) to_solus(p, e, keep_desg = name %in% c("solus_desg", "solus_films_na_desg", "solus_z", "solus_z2", "solus_z3", "solus_z4", "solus_z5", "solus_z6", "solus_z7", "solus_z8", "solus_z9", "solus_z10", "solus_z11", "solus_z12"),
                              slices = name == "solus_slice",
                              add_cols = switch(name, solus_bscol = BSCOL_COLS,
                                solus_bscol_struct = c(BSCOL_COLS, STRUCT_COLS),
                                solus_bscol_struct_films = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS),
                                solus_films_na_desg = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS),
                                solus_z = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS),
                                solus_z2 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS),
                                solus_z3 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS),
                                solus_z4 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS, P002_COLS),
                                solus_z5 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS),
                                solus_z6 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                             EFF_COLS),
                                solus_z7 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                             EFF_COLS),
                                solus_z8 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                             EFF_COLS),
                                solus_z9 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                             ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                             EFF_COLS),
                                solus_z10 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                              ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                              EFF_COLS),
                                solus_z11 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                              ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                              EFF_COLS, TEX_COLS),
                                solus_z12 = c(BSCOL_COLS, STRUCT_COLS, FILM_COLS, NA_COLS, Z_COLS,
                                              ANDIC_COLS, NAF_COLS, P002_COLS, CONS_COLS,
                                              EFF_COLS, TEX_COLS))),
      pan$nasis, ex, SIMPLIFY = FALSE, mc.cores = cores)
}
pick_regime <- function(flag, oracle, climv, i) {
  if (isTRUE(flag)) oracle[i] else if (identical(flag, "clim")) climv[i] else
  if (identical(flag, "clim_hg")) clim$smr_clim_hg[i] else NA
}

if (!is.null(only)) scen <- scen[intersect(names(scen), only)]
tag <- if (is.null(only)) "" else paste0("_", paste(names(scen), collapse = ""))
rows <- list(); traces <- list()
for (sn in names(scen)) {
  s <- scen[[sn]]
  f_part <- file.path(out, paste0("kssl_scenarios_part_", sn, ".csv"))
  if (file.exists(f_part)) { message(sn, ": already done, skipped"); next }
  src <- if (!is.null(pan[[s$src]])) pan[[s$src]] else build_src(s$src)
  t0 <- Sys.time()
  res <- parallel::mclapply(seq_along(src), function(i) {
    p <- src[[i]]
    p <- set_regimes(p,
                     pick_regime(s$smr, smr,  if (exists("clim")) clim$smr_clim else NULL, i),
                     pick_regime(s$str, strr, if (exists("clim")) clim$str_clim else NULL, i))
    run_one(p, s$morph)
  }, mc.cores = cores)
  message(sn, ": ", format(Sys.time() - t0))
  ref <- vapply(src, function(p) p$site$reference_usda %||% NA_character_, character(1))
  at  <- Map(attribute, ref, res)
  rows[[sn]] <- data.table(
    scenario = sn, pedon_key = ids,
    ref_order = ref,
    ref_suborder = vapply(src, function(p) p$site$reference_usda_suborder %||% NA_character_, character(1)),
    ref_gg = vapply(src, function(p) p$site$reference_usda_grtgroup %||% NA_character_, character(1)),
    pred_order = vapply(res, `[[`, "", "order"),
    pred_suborder = vapply(res, function(r) as.character(r$suborder)[1], ""),
    pred_gg = vapply(res, function(r) as.character(r$gg)[1], ""),
    pred_sg = vapply(res, function(r) as.character(r$sg)[1], ""),
    provisional = vapply(res, function(r) as.character(r$prov)[1], ""),
    err_type = vapply(at, `[[`, "", "type"),
    err_detail = vapply(at, function(a) as.character(a$detail)[1], ""),
    smr_oracle = smr, str_oracle = strr,
    mlra = mm$mlra_key, state = mm$state_key,
    lat = vapply(src, function(p) p$site$lat, 0),
    lon = vapply(src, function(p) p$site$lon, 0))
  fwrite(rows[[sn]], f_part)   # checkpoint: a stopped run resumes here
  traces[[sn]] <- lapply(res, `[[`, "trace")
}
dt <- rbindlist(rows)
fwrite(dt, file.path(out, paste0("kssl_scenarios", tag, ".csv")))
saveRDS(traces, file.path(cache, paste0("kssl_traces", tag, ".rds")))
message("done: ", nrow(dt), " rows")
