# =============================================================================
# v0.9.521 (Hugo, 2026-12-15, sk_mksp) -- a provisional key of the
# Morphogenetic Soil Classification System of Slovakia: the 24 types of MKSP
# 2014 (Saksa and Fulajtar 2017, Table 1) keyed with the criteria of MKSP
# 2000 (Saly et al. 2000), the group derived from the type (items 1, 2). The
# readings are in inst/rules/sk_mksp/readings.yaml; the criteria and the
# notation in R/diagnostics-sk_mksp.R; the rule file in
# inst/rules/sk_mksp/key.yaml. The label reader of 0.9.508
# (translate_sk_mksp_label(), R/sk-mksp-labels.R) gives the WRB
# correspondence of the type the key assigns.
# =============================================================================


# v0.9.521 (Hugo, 2026-12-16, audit A12): the codes UZ, HZ and TZ are
# documented as result codes only (the label reader does not read them).

#' Classify a pedon in the Slovak MKSP (provisional key)
#'
#' Keys a pedon to the 24 soil types of the Morphogenetic Soil
#' Classification System of Slovakia in its edition in force (MKSP 2014,
#' Societas pedologica slovaca), and gives the group (one of 14) that the
#' type belongs to. Subtypes and varieties are not keyed.
#'
#' \strong{A provisional key.} The 2014 book is not in hand. As Hugo
#' Rodrigues decided on 2026-12-15, the key uses the class names of MKSP
#' 2014, as Saksa and Fulajtar (2017) list them, with the criteria of the
#' first edition (Saly et al. 2000): its diagnostic horizons (pp. 11-23) and
#' its type definitions (pp. 39-61). The three types new in 2014 have no
#' criterion in hand and are read by stand-ins: Umbrizem by an umbric Au over
#' 30 cm (Jurani 2011), Hortizem by the hortic horizon of WRB 2022, and
#' Technozem by the Technosols of WRB 2022 or a technogenic transported
#' material. Every result is provisional: the evidence grade is C at most,
#' and the warnings say so and carry the readings the result rests on.
#'
#' MKSP 2000 numbers its types but gives no first-match rule. The types are
#' tested in an explicit precedence, from the most specific to the most
#' general: Technozem, Antrozem, Hortizem, Kultizem, Organozem, Slanisko,
#' Slanec, Smonica, Ciernica, Andozem, Podzol, Pseudoglej, Litozem, Ranker,
#' Umbrizem, Glej, Cernozem, Luvizem, Hnedozem, Rendzina, Pararendzina,
#' Kambizem, Fluvizem, Regozem (reading sheet item 4). There is no residual
#' type: a profile that fits none gets none. Depths are counted from the
#' mineral surface. The readings are recorded in
#' \code{system.file("rules", "sk_mksp", "readings.yaml", package =
#' "soilKey")}.
#'
#' Horizons are read from data first and from the designation where the
#' data are not recorded. The MKSP notation (Bv, Bg marbled, Gr, Gro, Go,
#' Amc-caron, Akm, Adi, Ot, Oh ...) is read when \code{site$designation_system}
#' is \code{"mksp"} (or \code{"mksp2000"}, \code{"mksp2014"},
#' \code{"sk_mksp"}, \code{"sk"}, \code{"slovak"}) or a designation carries a
#' sign only the MKSP writes; otherwise designations are read as the FAO
#' Guidelines.
#'
#' Where a type is assigned, the warnings also give the WRB 2022 groups that
#' correspond to it. The correspondence is unofficial and has two steps:
#' Saksa and Fulajtar (2017) propose WRB 2015 names, and soilKey carries
#' these to WRB 2022 (\code{\link{translate_sk_mksp_label}}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("sk_mksp")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"sk_mksp"}, the type in \code{name}, the group in
#'   \code{rsg_or_order}, the group and the type in \code{levels} (levels
#'   \code{"groups"} and \code{"types"}; the codes of MKSP 2000, G01-G14 for
#'   the groups, UZ, HZ and TZ for the three new types, which have no
#'   printed code; these soilKey codes are result codes only, which
#'   \code{\link{translate_sk_mksp_label}} does not read back), the key
#'   trace and \code{provisional_because}.
#' @references Saly, R. et al. (2000). Morfogeneticky klasifikacny system
#'   pod Slovenska. Bazalna referencna taxonomia. VUPOP, Bratislava.
#'
#'   Saksa, M. and Fulajtar, E. (2017). Porovnanie Morfogenetickeho
#'   klasifikacneho systemu pod Slovenska (2014) a Svetovej referencnej bazy
#'   pre podne zdroje (2015). \emph{Vedecke prace VUPOP} 39: 53-73.
#'
#'   Societas pedologica slovaca (2014). Morfogeneticky klasifikacny system
#'   pod Slovenska. Bazalna referencna taxonomia. 2nd ed. NPPC-VUPOP,
#'   Bratislava.
#' @seealso \code{\link{make_sk_mksp_example}},
#'   \code{\link{translate_sk_mksp_label}}
#' @examples
#' res <- classify_sk_mksp(make_sk_mksp_example("kambizem"), on_missing = "silent")
#' res$name
#' res$levels
#' @export
classify_sk_mksp <- function(pedon, rules = NULL,
                             on_missing = c("warn", "silent", "error"),
                             gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  rules <- rules %||% load_rules("sk_mksp")
  res <- classify_hierarchical("sk_mksp", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)
  # v0.9.521 (Hugo, 2026-12-15, sk_mksp item 1): MKSP 2000 criteria under
  # the 2014 names, so every result is provisional and graded C at most
  g <- as.character(res$evidence_grade %||% NA)
  if (length(g) == 1L && !is.na(g) && g %in% c("A", "B")) res$evidence_grade <- "C"
  res$warnings <- c(res$warnings, paste(
    "Provisional: MKSP 2014 types keyed with the criteria of MKSP 2000 (the 2014 book was not in hand);",
    "Umbrizem, Hortizem and Technozem by soilKey's stand-ins; evidence grade C at most (items 1, 7-9)."))
  # v0.9.521 (Hugo, 2026-12-15, sk_mksp item 2): the group is derived from
  # the type, never decided without it
  lv <- res$levels
  if (is.data.frame(lv) && nrow(lv) && "types" %in% lv$level) {
    tcode <- lv$code[lv$level == "types"][1L]
    tt <- Find(function(t) identical(as.character(t$code), tcode), rules$types)
    gg <- Find(function(t) identical(as.character(t$code), as.character(tt$group %||% "")), rules$groups)
    if (!is.null(gg)) {
      row <- lv[1L, , drop = FALSE]
      row$level <- "groups"; row$code <- as.character(gg$code); row$name <- as.character(gg$name)
      if ("name_en" %in% names(row)) row$name_en <- as.character(gg$name_en %||% NA_character_)
      if ("name_native" %in% names(row)) row$name_native <- NA_character_
      res$levels <- rbind(row, lv)
      res$rsg_or_order <- as.character(gg$name)
    }
    # the WRB 2022 groups of the type, through the label reader of 0.9.508
    # v0.9.528 (Hugo, 2026-12-30, item 4): Saksa and Fulajtar (2017) propose
    # WRB 2015 names and the step to WRB 2022 is soilKey's; the warning
    # credited them with the WRB 2022 groups
    corr <- tryCatch(translate_sk_mksp_label(as.character(tt$name)), error = function(e) NULL)
    if (is.data.frame(corr) && nrow(corr) && !is.na(corr$wrb2022_rsg[1L]) && nzchar(corr$wrb2022_rsg[1L]))
      res$warnings <- c(res$warnings, sprintf(paste(
        "Correspondence: the WRB 2015 names Saksa and Fulajtar (2017, unofficial) propose for the %s lead to",
        "the WRB 2022 group(s) %s (step to 2022 by soilKey; see translate_sk_mksp_label())."),
        tt$name, corr$wrb2022_rsg[1L]))
  }
  if (inherits(pedon, "PedonRecord")) {
    x <- .mksp_analyse(pedon)$x
    if (!is.null(x$notation_why))
      res$warnings <- c(res$warnings, sprintf("Horizon notation: %s.", x$notation_why))
    # v0.9.522 (Hugo, 2026-12-16, thin mollic A): the reason the neighbouring
    # types are left undecided, in the warnings and in $ambiguities (the
    # notes of an undecided test do not reach the warnings otherwise)
    thin <- .mksp_analyse(pedon)$thin_am_note
    if (!is.null(thin)) {
      res$warnings <- c(res$warnings, paste0("Note: ", thin, "."))
      res$ambiguities <- lapply(res$ambiguities, function(a) {
        if (is.list(a) && identical(a$level, "types") && a$rsg_code %in% c("\u010cM", "RM", "HM", "LM", "KM") &&
            grepl("could not be evaluated", a$reason %||% "")) a$reason <- paste0("Indeterminate -- ", thin)
        a
      })
    }
  }
  notes <- .ie_trace_field(res$trace, "mksp_notes")
  if (length(notes)) res$warnings <- c(res$warnings, paste0("Note: ", unique(notes), "."))
  res
}


#' Example pedons for the Slovak soil types (MKSP)
#'
#' Small, plausible profiles written for the tests and examples, one per
#' soil type of MKSP 2014 (so at least one per group), with designations in
#' the MKSP notation and the properties the provisional key reads, modelled
#' on the type definitions and the typical horizon sequences of MKSP 2000.
#' They are not real profiles.
#'
#' @param type One of the 24 type names in ASCII and lower case:
#'   \code{"technozem"}, \code{"antrozem"}, \code{"hortizem"},
#'   \code{"kultizem"}, \code{"organozem"}, \code{"slanisko"},
#'   \code{"slanec"}, \code{"smonica"}, \code{"ciernica"}, \code{"andozem"},
#'   \code{"podzol"}, \code{"pseudoglej"}, \code{"litozem"},
#'   \code{"ranker"}, \code{"umbrizem"}, \code{"glej"}, \code{"cernozem"},
#'   \code{"luvizem"}, \code{"hnedozem"}, \code{"rendzina"},
#'   \code{"pararendzina"}, \code{"kambizem"}, \code{"fluvizem"},
#'   \code{"regozem"}.
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_sk_mksp_example("luvizem")
#' p$horizons[, c("designation", "top_cm", "bottom_cm", "clay_pct")]
#' @export
make_sk_mksp_example <- function(type = c("technozem", "antrozem", "hortizem", "kultizem",
                                          "organozem", "slanisko", "slanec", "smonica",
                                          "ciernica", "andozem", "podzol", "pseudoglej",
                                          "litozem", "ranker", "umbrizem", "glej", "cernozem",
                                          "luvizem", "hnedozem", "rendzina", "pararendzina",
                                          "kambizem", "fluvizem", "regozem")) {
  type <- match.arg(type)
  mk <- function(h, site = list()) {
    site <- c(list(id = paste0("sk_mksp-", type), country = "SK",
                   designation_system = "mksp"), site)
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    PedonRecord$new(site = site, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  col <- function(hue, val, chr) list(munsell_hue_moist = hue, munsell_value_moist = val,
                                      munsell_chroma_moist = chr)
  switch(type,
    # fly ash and rubble over a spoil heap (TZ)
    technozem = mk(c(list(
      designation = c("Adix", "C1", "C2"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 110),
      artefacts_pct = c(35, 50, 45), anthropic_material = "technological",
      clay_pct = c(15, 12, 10), oc_pct = c(1.5, 0.6, 0.4), bs_pct = 90),
      col("10YR", c(3, 4, 4), c(1, 1, 2))),
      list(parent_material = "fly ash and building rubble (at)")),
    # a reclaimed cover of transported loess loam (AN)
    antrozem = mk(c(list(
      designation = c("Adi", "C1", "C2"), top_cm = c(0, 15, 60), bottom_cm = c(15, 60, 110),
      anthropic_material = c("transported", "transported", NA), artefacts_pct = 0,
      clay_pct = c(22, 22, 20), oc_pct = c(1.2, 0.4, 0.2), bs_pct = 95, caco3_pct = c(2, 5, 12)),
      col("10YR", c(4, 5, 6), c(3, 3, 3))),
      list(parent_material = "loess")),
    # a garden soil with a deep hortic Ako (HZ)
    hortizem = mk(c(list(
      designation = c("Ako", "C"), top_cm = c(0, 55), bottom_cm = c(55, 100),
      clay_pct = c(20, 18), oc_pct = c(3.2, 0.3), bs_pct = c(95, 90), p_mehlich3_mg_kg = c(320, 40),
      worm_holes_pct = c(30, 5), artefacts_pct = 0),
      col("10YR", c(2.5, 5), c(2, 3))),
      list(parent_material = "loess", land_use = "garden")),
    # a vineyard soil trenched to 60 cm (KT)
    kultizem = mk(c(list(
      designation = c("Akm", "Cc"), top_cm = c(0, 60), bottom_cm = c(60, 110),
      clay_pct = c(24, 22), oc_pct = c(1.1, 0.2), bs_pct = 100, caco3_pct = c(3, 14), artefacts_pct = 0),
      col("10YR", c(4, 6), c(3, 3))),
      list(parent_material = "loess", deep_cultivation_kind = "repeated_trenching",
           mechanical_mixing_depth_cm = 60)),
    # a raised-bog peat (fibric Otf, 2000 p. 12) over a reduced gley (OM)
    # v0.9.521 (Hugo, 2026-12-16, audit A11): the Otf is a raised-bog peat,
    # not a fen peat (the folic Otl)
    organozem = mk(c(list(
      designation = c("Otf", "Otm", "Gr"), top_cm = c(0, 40, 90), bottom_cm = c(40, 90, 120),
      loi_pct = c(88, 80, NA), oc_pct = c(45, 40, 1.2), clay_pct = c(NA, NA, 30)),
      col(c("7.5YR", "10YR", "5GY"), c(2.5, 2, 5), c(2, 1, 1))),
      list(parent_material = "raised-bog peat (no)")),
    # a solonchak with a salic S (SK)
    slanisko = mk(c(list(
      designation = c("SAoc", "Sc", "CGo"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100),
      ec_dS_m = c(12, 22, 9), soluble_salts_pct = c(0.8, 1.6, 0.5), ph_saturation_extract = c(8.1, 8.2, 8.0),
      clay_pct = c(26, 28, 24), oc_pct = c(1.4, 0.5, 0.2), esp_pct = c(6, 10, 8), bs_pct = 100),
      col("10YR", c(4, 5, 6), c(2, 2, 3))),
      list(parent_material = "fluvial loam (nf)")),
    # a solonetz with a columnar Bn (SC)
    slanec = mk(c(list(
      designation = c("Aoe", "Bn", "C"), top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100),
      ec_dS_m = c(2, 3, 3), esp_pct = c(8, 28, 20), ph_h2o = c(7.6, 9.1, 8.8),
      soluble_salts_sodium_pct = c(NA, 0.5, 0.3), soluble_salts_chloride_pct = c(NA, 0.2, 0.2),
      clay_pct = c(24, 38, 30), oc_pct = c(1.6, 0.5, 0.2), bs_pct = 100,
      structure_type = c("granular", "columnar", "massive")),
      col("10YR", c(4, 4, 6), c(2, 2, 3))),
      list(parent_material = "loess loam")),
    # a smonica on swelling clay (SA)
    smonica = mk(c(list(
      designation = c("Amn1", "Amn2", "C"), top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 110),
      clay_pct = c(48, 52, 50), oc_pct = c(2.0, 1.3, 0.3), bs_pct = c(95, 98, 100),
      cracks_width_cm = c(1.5, 2, NA), slickensides = c("few", "common", "few"),
      structure_type = c("granular", "wedge-shaped", "massive")),
      col("10YR", c(2, 2.5, 4), c(1, 1, 2))),
      list(parent_material = "Neogene clay")),
    # a ciernica with Fe-Mn concretions over a gley (CA)
    ciernica = mk(c(list(
      designation = c("Am\u010d", "Go", "Gr"), top_cm = c(0, 40, 80), bottom_cm = c(40, 80, 120),
      clay_pct = c(28, 26, 25), oc_pct = c(2.5, 0.6, 0.3), bs_pct = c(95, 100, 100),
      fe_mn_nodules_pct = c(3, 5, 0), redoximorphic_features_pct = c(5, 40, 5),
      reduced_matrix_pct = c(0, 5, 95)),
      col(c("10YR", "10YR", "5GY"), c(2, 5, 5), c(1, 6, 1))),
      list(parent_material = "fluvial loam (nf)", landform = "floodplain")),
    # an andozem on andesite tuff (AM)
    andozem = mk(c(list(
      designation = c("Aa", "Bvn", "C"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 100),
      clay_pct = c(14, 16, 12), oc_pct = c(8, 3, 0.8), bs_pct = c(30, 25, 35),
      al_ox_pct = c(2.2, 2.8, 1.8), fe_ox_pct = c(1.4, 1.8, 1.0), bulk_density_g_cm3 = c(0.7, 0.75, 0.9),
      phosphate_retention_pct = c(88, 92, 86)),
      col("10YR", c(2, 3, 4), c(2, 3, 3))),
      list(parent_material = "andesite tuff (t)")),
    # a humus-iron podzol in sandstone (PZ)
    podzol = mk(c(list(
      designation = c("Au", "Ep", "Bsh", "Bs", "C"), top_cm = c(0, 8, 25, 35, 60),
      bottom_cm = c(8, 25, 35, 60, 100),
      clay_pct = c(6, 5, 8, 7, 5), oc_pct = c(5, 0.6, 2.5, 0.8, 0.2), bs_pct = c(15, 10, 12, 15, 20),
      fe_dcb_pct = c(0.3, 0.1, 1.5, 1.3, 0.4)),
      col(c("10YR", "10YR", "5YR", "7.5YR", "10YR"), c(2, 7, 3, 5, 6), c(1, 1, 3, 6, 4))),
      list(parent_material = "quartz sandstone")),
    # a pseudoglej with an En over a marbled Bg (PG)
    pseudoglej = mk(c(list(
      designation = c("Ao", "En", "Bg", "C"), top_cm = c(0, 20, 35, 90), bottom_cm = c(20, 35, 90, 120),
      clay_pct = c(18, 17, 30, 28), oc_pct = c(1.5, 0.3, 0.3, 0.2), bs_pct = c(60, 55, 70, 75),
      redoximorphic_features_pct = c(2, 15, 85, 20), mottle_morphology = c(NA, NA, "marbled", NA)),
      col("10YR", c(4, 6, 5, 5), c(2, 2, 4, 4))),
      list(parent_material = "loess loam")),
    # a litozem on granite (LI)
    litozem = mk(c(list(
      designation = c("Ao", "R"), top_cm = c(0, 8), bottom_cm = c(8, 30),
      clay_pct = c(10, NA), oc_pct = c(3, NA), coarse_fragments_pct = c(40, NA), bs_pct = c(40, NA)),
      col(c("10YR", NA), c(4, NA), c(2, NA))),
      list(parent_material = "granite (i)")),
    # an acid ranker on granite scree (RN)
    ranker = mk(c(list(
      designation = c("Au", "C", "R"), top_cm = c(0, 20, 45), bottom_cm = c(20, 45, 60),
      clay_pct = c(12, 10, NA), oc_pct = c(4, 1, NA), coarse_fragments_pct = c(35, 70, NA),
      bs_pct = c(20, 25, NA)),
      col(c("10YR", "10YR", NA), c(3, 5, NA), c(2, 3, NA))),
      list(parent_material = "granite (i)")),
    # an umbrizem with a thick Au over a Bv on gneiss (UZ)
    umbrizem = mk(c(list(
      designation = c("Au1", "Au2", "Bv", "C"), top_cm = c(0, 20, 40, 75), bottom_cm = c(20, 40, 75, 110),
      clay_pct = c(16, 17, 18, 14), oc_pct = c(5, 3, 0.8, 0.3), bs_pct = c(20, 25, 30, 35),
      coarse_fragments_pct = c(10, 10, 20, 40),
      structure_type = c("granular", "granular", "subangular blocky", "massive")),
      col("10YR", c(2, 3, 5, 6), c(2, 2, 6, 3))),
      list(parent_material = "gneiss (m)")),
    # a groundwater gley (GL)
    glej = mk(c(list(
      designation = c("Ao", "Gro", "Gr"), top_cm = c(0, 20, 45), bottom_cm = c(20, 45, 110),
      clay_pct = c(28, 30, 30), oc_pct = c(2.0, 0.6, 0.3), bs_pct = c(70, 80, 85),
      reduced_matrix_pct = c(0, 50, 95), redoximorphic_features_pct = c(5, 30, 5)),
      col(c("10YR", "2.5Y", "5GY"), c(4, 5, 5), c(2, 2, 1))),
      list(parent_material = "fluvial clay (nf)", landform = "floodplain", groundwater_depth_cm = 40)),
    # a modal chernozem on loess (CM)
    cernozem = mk(c(list(
      designation = c("Amc", "A/C", "Cc"), top_cm = c(0, 40, 60), bottom_cm = c(40, 60, 120),
      clay_pct = c(24, 23, 20), oc_pct = c(2.0, 1.0, 0.3), bs_pct = 100, caco3_pct = c(1, 6, 16),
      structure_type = c("granular", "granular", "massive")),
      col("10YR", c(2, 3, 6), c(2, 2, 3))),
      list(parent_material = "loess (ne2)")),
    # a luvizem with an El (LM)
    luvizem = mk(c(list(
      designation = c("Ao", "El", "Bt", "C"), top_cm = c(0, 25, 40, 90), bottom_cm = c(25, 40, 90, 130),
      clay_pct = c(16, 15, 30, 22), oc_pct = c(1.2, 0.3, 0.3, 0.1), bs_pct = c(60, 50, 65, 80),
      clay_films_amount = c("none", "none", "many", "none")),
      col("10YR", c(4, 6, 5, 6), c(3, 2, 4, 4))),
      list(parent_material = "loess loam")),
    # a hnedozem on loess (HM)
    hnedozem = mk(c(list(
      designation = c("Ao", "Bt", "Cc"), top_cm = c(0, 25, 80), bottom_cm = c(25, 80, 120),
      clay_pct = c(20, 28, 20), oc_pct = c(1.3, 0.4, 0.2), bs_pct = c(85, 90, 100), caco3_pct = c(0, 0, 15),
      clay_films_amount = c("none", "many", "none")),
      col("10YR", c(4, 5, 6), c(3, 4, 3))),
      list(parent_material = "loess (ne2)")),
    # a rendzina on limestone (RA)
    rendzina = mk(c(list(
      designation = c("Am", "Cc", "R"), top_cm = c(0, 25, 40), bottom_cm = c(25, 40, 60),
      clay_pct = c(30, 25, NA), oc_pct = c(5, 1.5, NA), caco3_pct = c(10, 80, NA),
      coarse_fragments_pct = c(20, 70, NA), bs_pct = c(100, 100, NA)),
      col(c("10YR", "10YR", NA), c(2, 4, NA), c(2, 3, NA))),
      list(parent_material = "limestone (sv)")),
    # a pararendzina on marl (PR)
    pararendzina = mk(c(list(
      designation = c("Ao", "Cc"), top_cm = c(0, 20), bottom_cm = c(20, 80),
      clay_pct = c(26, 24), oc_pct = c(2, 0.6), caco3_pct = c(8, 22),
      coarse_fragments_pct = c(15, 35), bs_pct = 100),
      col("10YR", c(4, 6), c(3, 3))),
      list(parent_material = "marl (sb)")),
    # a modal kambizem on gneiss (KM)
    kambizem = mk(c(list(
      designation = c("Ao", "Bv", "C"), top_cm = c(0, 8, 60), bottom_cm = c(8, 60, 100),
      clay_pct = c(15, 17, 14), oc_pct = c(4, 0.8, 0.3), bs_pct = c(35, 30, 40),
      coarse_fragments_pct = c(10, 20, 40),
      structure_type = c("granular", "subangular blocky", "massive")),
      col("10YR", c(3, 5, 6), c(2, 6, 3))),
      list(parent_material = "gneiss (m)")),
    # a floodplain soil (FM)
    fluvizem = mk(c(list(
      designation = c("Ao", "C1", "C2", "C3"), top_cm = c(0, 20, 50, 80), bottom_cm = c(20, 50, 80, 120),
      clay_pct = c(20, 16, 24, 12), oc_pct = c(1.5, 0.5, 0.8, 0.3), bs_pct = 85),
      col("10YR", c(4, 5, 4, 5), c(2, 3, 2, 3))),
      list(parent_material = "fluvial sediments (nf)", landform = "floodplain")),
    # a regozem on blown sand (RM)
    regozem = mk(c(list(
      designation = c("Ao", "C"), top_cm = c(0, 15), bottom_cm = c(15, 100),
      clay_pct = c(4, 3), sand_pct = c(90, 94), oc_pct = c(0.8, 0.1), bs_pct = c(60, 70)),
      col("10YR", c(4, 6), c(2, 4))),
      list(parent_material = "aeolian sand (ne1)"))
  )
}
