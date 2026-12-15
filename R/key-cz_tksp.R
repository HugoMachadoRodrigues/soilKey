# =============================================================================
# v0.9.517 (Hugo, 2026-12-14, cz_tksp) -- the Czech Taxonomic Soil
# Classification System (TKSP, Nemecek et al. 2011), keyed to the soil type:
# the 15 reference classes and the 26 types of the 2001 web list, built from
# the CZU teaching texts of 2020-2021 and the web list of 2001 (item 1 (b)).
# The readings are in inst/rules/cz_tksp/readings.yaml; the criteria in
# R/diagnostics-cz_tksp.R; the notation in R/designation-cz.R.
# =============================================================================


#' Classify a pedon in the Czech Taxonomic Soil Classification System (TKSP)
#'
#' Keys a pedon through the Czech Taxonomic Soil Classification System
#' (Taxonomicky klasifikacni system
#' pud Ceske republiky, 2nd ed., Nemecek et al.
#' 2011) down to the soil type: the 15 reference classes (Organosoly to
#' Regosoly) and their 26 types (Organozem to Regozem). Subtypes, varieties
#' and phases are not keyed.
#'
#' \strong{Built from teaching texts.} The 2011 book was not in hand. The
#' key is built from the CZU teaching texts (Zadorova and Penizek 2020,
#' Zaklady pudni klasifikace I and II; Penizek and Zadorova 2021,
#' Klasifikace pud: cvicebnice I) and the web list of the first edition
#' (2001); Andozem and Slanec follow the 2001 definitions. Every result is
#' provisional: the evidence grade is C at most, and a warning says so. The
#' key will be revised when the book arrives.
#'
#' The texts describe types and give no key. The types are tested in an
#' explicit precedence, from the most specific to the most general
#' (Organozem, Antropozem, Kultizem, Soloncak, Slanec, Glej,
#' Stagnoglej, Pseudoglej, Smonice, Podzol, Kryptopodzol,
#' Cernice, Cernozem, Sedozem, Luvizem,
#' Hnedozem, Andozem, Fluvizem, Koluvizem, Litozem, Rendzina,
#' Pararendzina, Ranker, Pelozem, Kambizem, Regozem). There is no residual
#' class: a profile that fits no type gets none. Depths are counted from the
#' mineral surface, and a horizon counts when it reaches below 25 cm. Where
#' the texts are silent or informal, the readings decided on 2026-12-09
#' apply, as recorded in \code{system.file("rules", "cz_tksp",
#' "readings.yaml", package = "soilKey")}.
#'
#' Horizons are read from data first and from the designation where the
#' data are not recorded. The TKSP notation (Bv, Bm, Ac, Aza, Gr, Gro, Cr as
#' rock debris, T as peat) is read when \code{site$designation_system} is
#' \code{"tksp"} (or \code{"tksp2011"}, \code{"cz"}, \code{"czech"}) or a
#' designation carries a sign only the TKSP writes (Ev, El, Ep, Bvs, Bth,
#' Aza, Gro and others); otherwise designations are read as the FAO
#' Guidelines.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("cz_tksp")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"cz_tksp"}, the type in \code{name} (the class where no type is
#'   decided), the class in \code{rsg_or_order}, the classes of each level
#'   in \code{levels} (codes as the texts print them: CE, LU, KA ...), the
#'   key trace and \code{provisional_because}.
#' @references Nemecek, J., Muhlhanselova, M., Macku, J., Vokoun, J.,
#'   Vavricek, D. and Novak, P. (2011). Taxonomicky klasifikacni system pud
#'   Ceske republiky. 2nd ed. CZU, Praha.
#'
#'   Zadorova, T. and Penizek, V. (2020). Zaklady pudni klasifikace I and
#'   II. Ceska zemedelska univerzita v Praze.
#'
#'   Penizek, V. and Zadorova, T. (2021). Klasifikace pud: cvicebnice I.
#'   Ceska zemedelska univerzita v Praze.
#' @seealso \code{\link{make_cz_tksp_example}}
#' @examples
#' res <- classify_cz_tksp(make_cz_tksp_example("cernozem"), on_missing = "silent")
#' res$name
#' @export
classify_cz_tksp <- function(pedon, rules = NULL,
                             on_missing = c("warn", "silent", "error"),
                             gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  rules <- rules %||% load_rules("cz_tksp")
  res <- classify_hierarchical("cz_tksp", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)
  # v0.9.517 (Hugo, 2026-12-14, cz_tksp item 1): built from the 2020 CZU
  # texts and the 2001 web list, so every result is graded C at most
  g <- as.character(res$evidence_grade %||% NA)
  if (length(g) == 1L && !is.na(g) && g %in% c("A", "B")) res$evidence_grade <- "C"
  res$warnings <- c(res$warnings, paste(
    "TKSP 2011 built from the 2020 CZU texts and the 2001 web list (the 2011 book was not in hand):",
    "provisional, evidence grade C at most (item 1)."))
  if (inherits(pedon, "PedonRecord")) {
    x <- .cz_analyse(pedon)$x
    if (!is.null(x$notation_why))
      res$warnings <- c(res$warnings, sprintf("Horizon notation: %s.", x$notation_why))
  }
  notes <- .ie_trace_field(res$trace, "tksp_notes")
  if (length(notes)) res$warnings <- c(res$warnings, paste0("Note: ", unique(notes), "."))
  res
}


#' Example pedons for the Czech soil types (TKSP)
#'
#' Small, plausible profiles written for the tests and examples, one per
#' soil type of the Czech Taxonomic Soil Classification System, with
#' designations in the TKSP notation and the properties the key reads,
#' modelled on the type descriptions of the CZU teaching texts. They are not
#' real profiles.
#'
#' @param type One of the 26 type names in ASCII and lower case:
#'   \code{"organozem"}, \code{"antropozem"}, \code{"kultizem"},
#'   \code{"soloncak"}, \code{"slanec"}, \code{"glej"}, \code{"stagnoglej"},
#'   \code{"pseudoglej"}, \code{"smonice"}, \code{"podzol"},
#'   \code{"kryptopodzol"}, \code{"cernice"}, \code{"cernozem"},
#'   \code{"sedozem"}, \code{"luvizem"}, \code{"hnedozem"}, \code{"andozem"},
#'   \code{"fluvizem"}, \code{"koluvizem"}, \code{"litozem"},
#'   \code{"rendzina"}, \code{"pararendzina"}, \code{"ranker"},
#'   \code{"pelozem"}, \code{"kambizem"}, \code{"regozem"}.
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_cz_tksp_example("luvizem")
#' p$horizons[, c("designation", "top_cm", "bottom_cm", "clay_pct")]
#' @export
make_cz_tksp_example <- function(type = c("organozem", "antropozem", "kultizem", "soloncak",
                                          "slanec", "glej", "stagnoglej", "pseudoglej",
                                          "smonice", "podzol", "kryptopodzol", "cernice",
                                          "cernozem", "sedozem", "luvizem", "hnedozem",
                                          "andozem", "fluvizem", "koluvizem", "litozem",
                                          "rendzina", "pararendzina", "ranker", "pelozem",
                                          "kambizem", "regozem")) {
  type <- match.arg(type)
  mk <- function(h, site = list()) {
    site <- c(list(id = paste0("cz_tksp-", type), country = "CZ",
                   designation_system = "tksp"), site)
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    PedonRecord$new(site = site, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  col <- function(hue, val, chr) list(munsell_hue_moist = hue, munsell_value_moist = val,
                                      munsell_chroma_moist = chr)
  switch(type,
    # a fen peat over 60 cm (OR)
    organozem = mk(c(list(
      designation = c("Tm", "Ts", "Gr"), top_cm = c(0, 40, 90), bottom_cm = c(40, 90, 120),
      oc_pct = c(40, 35, 1), clay_pct = c(NA, NA, 30)),
      col(c("7.5YR", "10YR", "5Y"), c(2.5, 2, 5), c(2, 1, 1))),
      list(parent_material = "fen peat")),
    # a reclaimed spoil heap with artefacts (AN)
    antropozem = mk(c(list(
      designation = c("Ap", "Z1", "Z2"), top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100),
      artefacts_pct = c(25, 40, 35), anthropic_material = "technological",
      clay_pct = c(20, 18, 15), oc_pct = c(1.5, 0.4, 0.2)),
      col("10YR", c(4, 4, 5), c(2, 3, 3))),
      list(parent_material = "mine spoil")),
    # a deep-trenched vineyard soil (KU)
    kultizem = mk(c(list(
      designation = c("Azp1", "Azp2", "C"), top_cm = c(0, 30, 60), bottom_cm = c(30, 60, 100),
      clay_pct = c(22, 22, 20), oc_pct = c(1.2, 0.9, 0.2), bs_pct = 95),
      col("10YR", c(4, 4, 6), c(3, 3, 4))),
      list(parent_material = "loess", deep_cultivation_kind = "repeated_trenching",
           mechanical_mixing_depth_cm = 60)),
    # a saline soil (SK)
    soloncak = mk(c(list(
      designation = c("Ahs", "Sz", "Ck"), top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100),
      ec_dS_m = c(12, 18, 10), clay_pct = c(25, 28, 22), oc_pct = c(1.5, 0.6, 0.2),
      esp_pct = c(6, 8, 7), bs_pct = 100),
      col("10YR", c(4, 5, 6), c(2, 3, 3))),
      list(parent_material = "alluvial clay")),
    # a sodic soil (SC)
    slanec = mk(c(list(
      designation = c("Ah", "Bn", "Ck"), top_cm = c(0, 15, 50), bottom_cm = c(15, 50, 100),
      ec_dS_m = c(2, 3, 3), esp_pct = c(8, 25, 20), clay_pct = c(25, 38, 30),
      oc_pct = c(1.8, 0.7, 0.2), structure_type = c("granular", "columnar", "massive"), bs_pct = 100),
      col("10YR", c(3, 4, 6), c(2, 2, 3))),
      list(parent_material = "loess")),
    # a groundwater gley (GL)
    glej = mk(c(list(
      designation = c("Ahg", "Gro", "Gr"), top_cm = c(0, 20, 50), bottom_cm = c(20, 50, 100),
      clay_pct = c(28, 30, 30), oc_pct = c(4, 0.8, 0.3), bs_pct = c(60, 70, 75),
      reduced_matrix_pct = c(10, 60, 95), redoximorphic_features_pct = c(10, 30, 5)),
      col(c("10YR", "5Y", "5GY"), c(3, 5, 5), c(1, 1, 1))),
      list(parent_material = "fluvial clay", groundwater_kind = "observed", groundwater_depth_cm = 40)),
    # a stagnoglej: G at the surface over a marbled Bm (SG)
    stagnoglej = mk(c(list(
      designation = c("Ahg", "Gro", "Bm", "C"), top_cm = c(0, 10, 30, 70), bottom_cm = c(10, 30, 70, 110),
      clay_pct = c(25, 26, 34, 30), oc_pct = c(5, 1.5, 0.4, 0.2), bs_pct = c(40, 45, 60, 70),
      reduced_matrix_pct = c(20, 70, 40, 0), redoximorphic_features_pct = c(15, 20, 40, 5),
      mottle_morphology = c(NA, NA, "marbled", NA)),
      col(c("10YR", "2.5Y", "10YR", "10YR"), c(3, 6, 5, 5), c(1, 1, 4, 4))),
      list(parent_material = "loess loam", groundwater_kind = "perched", groundwater_depth_cm = 10)),
    # a pseudoglej with a marbled Bm (PG)
    pseudoglej = mk(c(list(
      designation = c("Ap", "En", "Bm", "C"), top_cm = c(0, 25, 40, 90), bottom_cm = c(25, 40, 90, 120),
      clay_pct = c(20, 19, 30, 28), oc_pct = c(1.6, 0.5, 0.3, 0.2), bs_pct = c(60, 55, 70, 75),
      fe_mn_nodules_pct = c(0, 4, 2, 0),
      redoximorphic_features_pct = c(2, 15, 40, 10), mottle_morphology = c(NA, NA, "marbled", NA),
      redox_segregations_location = c(NA, NA, "within peds", NA)),
      col("10YR", c(4, 6, 5, 5), c(2, 2, 4, 4))),
      list(parent_material = "loess loam", groundwater_kind = "perched", groundwater_depth_cm = 30)),
    # a smonice on clay (SM)
    smonice = mk(c(list(
      designation = c("As1", "As2", "C"), top_cm = c(0, 30, 70), bottom_cm = c(30, 70, 110),
      clay_pct = c(52, 55, 50), oc_pct = c(2.2, 1.5, 0.4), bs_pct = c(95, 98, 100),
      slickensides = c("few", "many", "common"), cracks_width_cm = c(2, 2, NA),
      structure_type = c("granular", "prismatic", "massive")),
      col("10YR", c(2, 2.5, 4), c(1, 1, 2))),
      list(parent_material = "Tertiary clay")),
    # an iron-humus podzol in sandstone (PZ)
    podzol = mk(c(list(
      designation = c("Ah", "Ep", "Bhs", "Bs", "C"), top_cm = c(0, 5, 30, 42, 70),
      bottom_cm = c(5, 30, 42, 70, 100),
      clay_pct = c(6, 5, 8, 7, 5), oc_pct = c(6, 0.8, 3.1, 1.2, 0.2), bs_pct = c(15, 10, 12, 15, 20)),
      col(c("10YR", "10YR", "5YR", "7.5YR", "10YR"), c(2, 7, 3, 5, 6), c(1, 1, 2, 6, 4))),
      list(parent_material = "quartz sandstone")),
    # a kryptopodzol with a rusty Bvs (KP)
    kryptopodzol = mk(c(list(
      designation = c("Ah", "Bvs", "Bv", "C"), top_cm = c(0, 8, 40, 70), bottom_cm = c(8, 40, 70, 100),
      clay_pct = c(10, 12, 12, 10), oc_pct = c(8, 3, 1, 0.3), bs_pct = c(10, 12, 15, 20),
      bulk_density_g_cm3 = c(0.7, 0.85, 1.2, 1.4), structure_type = c("granular", "granular", "blocky", "massive")),
      col(c("10YR", "7.5YR", "10YR", "10YR"), c(2, 4, 5, 6), c(1, 6, 4, 3))),
      list(parent_material = "granite")),
    # a cernice with Fe-Mn nodules (CC)
    cernice = mk(c(list(
      designation = c("Ap", "Acn", "Ck"), top_cm = c(0, 25, 55), bottom_cm = c(25, 55, 100),
      clay_pct = c(30, 32, 28), oc_pct = c(2.5, 1.8, 0.4), bs_pct = c(95, 98, 100),
      fe_mn_nodules_pct = c(0, 5, 2), structure_type = c("crumb", "granular", "massive"), caco3_pct = c(0, 0, 15)),
      col("10YR", c(2, 2, 5), c(1, 1, 3))),
      list(parent_material = "fluvial loam")),
    # a modal chernozem on loess (CE)
    cernozem = mk(c(list(
      designation = c("Ap", "Ac", "Ck"), top_cm = c(0, 25, 55), bottom_cm = c(25, 55, 100),
      clay_pct = c(24, 24, 20), oc_pct = c(1.6, 1.2, 0.2), bs_pct = c(100, 100, 100),
      structure_type = c("crumb", "granular", "massive"), caco3_pct = c(0, 2, 18)),
      col("10YR", c(3, 3, 6), c(2, 2, 3))),
      list(parent_material = "loess")),
    # a greyzem: a grey melanic Ame over a Bth with humus coatings (SE)
    sedozem = mk(c(list(
      designation = c("Ame", "Bth", "Ck"), top_cm = c(0, 28, 75), bottom_cm = c(28, 75, 110),
      clay_pct = c(20, 28, 20), oc_pct = c(1.5, 0.6, 0.2), bs_pct = c(90, 95, 100),
      clay_films_amount = c("none", "common", "none"), humus_clay_films_pct = c(NA, 20, NA),
      structure_type = c("crumb", "blocky", "massive"), caco3_pct = c(0, 0, 15)),
      col("10YR", c(3, 4, 6), c(2, 3, 3))),
      list(parent_material = "loess")),
    # a luvisol with a bleached El (LU)
    luvizem = mk(c(list(
      designation = c("Ap", "El", "Bt", "C"), top_cm = c(0, 25, 45, 95), bottom_cm = c(25, 45, 95, 130),
      clay_pct = c(16, 14, 30, 22), oc_pct = c(1.5, 0.3, 0.3, 0.1), bs_pct = c(70, 60, 75, 85),
      clay_films_amount = c("none", "none", "many", "none"),
      structure_type = c("crumb", "platy", "prismatic", "massive")),
      col("10YR", c(4, 7, 5, 6), c(2, 2, 4, 4))),
      list(parent_material = "loess")),
    # a hnedozem on loess (HN)
    hnedozem = mk(c(list(
      designation = c("Ap", "Bt", "Ck"), top_cm = c(0, 30, 80), bottom_cm = c(30, 80, 110),
      clay_pct = c(20, 28, 20), oc_pct = c(1.4, 0.5, 0.2), bs_pct = c(90, 95, 100),
      clay_films_amount = c("none", "common", "none"),
      structure_type = c("crumb", "blocky", "massive"), caco3_pct = c(0, 0, 15)),
      col("10YR", c(4, 5, 6), c(3, 4, 3))),
      list(parent_material = "loess")),
    # an andosol on basalt tuff (AD)
    andozem = mk(c(list(
      designation = c("Ah", "Ba", "C"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 100),
      clay_pct = c(15, 18, 12), oc_pct = c(8, 4, 1), bs_pct = c(30, 30, 40),
      al_ox_pct = c(2.5, 3.0, 2.0), fe_ox_pct = c(1.5, 2.0, 1.2), bulk_density_g_cm3 = c(0.7, 0.75, 0.85),
      phosphate_retention_pct = c(90, 95, 88)),
      col("10YR", c(2, 3, 4), c(2, 3, 3))),
      list(parent_material = "volcanic tuff")),
    # a floodplain soil (FL)
    fluvizem = mk(c(list(
      designation = c("Ah", "C1", "C2", "C3"), top_cm = c(0, 25, 50, 80), bottom_cm = c(25, 50, 80, 120),
      clay_pct = c(22, 18, 25, 15), oc_pct = c(2.0, 0.6, 1.0, 0.4), bs_pct = 90),
      col("10YR", c(3, 4, 4, 5), c(2, 3, 2, 3))),
      list(parent_material = "fluvial sediments", landform = "floodplain")),
    # a colluvial soil at a footslope (KO)
    koluvizem = mk(c(list(
      designation = c("Ap", "Aza1", "Aza2", "fAc"), top_cm = c(0, 25, 55, 85), bottom_cm = c(25, 55, 85, 120),
      clay_pct = c(22, 22, 23, 24), oc_pct = c(1.0, 0.8, 1.2, 1.6), bs_pct = 100),
      col("10YR", c(4, 4, 3, 2), c(2, 2, 2, 1))),
      list(parent_material = "colluvial loess", landform_element = "footslope")),
    # a litozem on granite (LI)
    litozem = mk(c(list(
      designation = c("Ah", "R"), top_cm = c(0, 8), bottom_cm = c(8, 30),
      clay_pct = c(10, NA), oc_pct = c(6, NA), coarse_fragments_pct = c(40, NA)),
      col(c("10YR", NA), c(3, NA), c(2, NA))),
      list(parent_material = "granite")),
    # a rendzina on limestone (RZ)
    rendzina = mk(c(list(
      designation = c("Ah", "Cr", "R"), top_cm = c(0, 20, 40), bottom_cm = c(20, 40, 60),
      clay_pct = c(30, 25, NA), oc_pct = c(5, 1.5, NA), caco3_pct = c(10, 60, NA),
      coarse_fragments_pct = c(20, 70, NA), bs_pct = c(100, 100, NA)),
      col(c("10YR", "10YR", NA), c(2, 4, NA), c(2, 3, NA))),
      list(parent_material = "limestone")),
    # a pararendzina on opuka (PR)
    pararendzina = mk(c(list(
      designation = c("Ah", "Cr", "R"), top_cm = c(0, 20, 45), bottom_cm = c(20, 45, 60),
      clay_pct = c(25, 22, NA), oc_pct = c(3, 1, NA), caco3_pct = c(5, 20, NA),
      coarse_fragments_pct = c(20, 65, NA), bs_pct = c(100, 100, NA)),
      col(c("10YR", "10YR", NA), c(3, 5, NA), c(2, 3, NA))),
      list(parent_material = "opuka (calcareous siltstone)")),
    # an acid ranker on quartzite, unsaturated, with an umbric Au (RN; ZP I
    # p. 37)
    ranker = mk(c(list(
      designation = c("Au", "Cr", "R"), top_cm = c(0, 20, 40), bottom_cm = c(20, 40, 60),
      clay_pct = c(12, 10, NA), oc_pct = c(4, 1, NA), coarse_fragments_pct = c(55, 75, NA),
      bs_pct = c(18, 22, NA)),
      col(c("10YR", "10YR", NA), c(3, 5, NA), c(2, 3, NA))),
      list(parent_material = "quartzite")),
    # a pelozem on Tertiary clay (PE)
    pelozem = mk(c(list(
      designation = c("Ah", "Bp", "C"), top_cm = c(0, 20, 70), bottom_cm = c(20, 70, 110),
      clay_pct = c(40, 48, 45), oc_pct = c(2.2, 0.8, 0.3), bs_pct = c(80, 85, 90),
      pressure_faces = c("none", "many", "few"), clay_films_amount = "none",
      structure_type = c("granular", "prismatic", "massive")),
      col("10YR", c(3, 4, 5), c(2, 4, 3))),
      list(parent_material = "Tertiary clay")),
    # a modal kambizem on gneiss (KA)
    kambizem = mk(c(list(
      designation = c("Ah", "Bv", "C"), top_cm = c(0, 10, 60), bottom_cm = c(10, 60, 100),
      clay_pct = c(15, 17, 14), oc_pct = c(4, 1, 0.3), bs_pct = c(35, 30, 40),
      coarse_fragments_pct = c(10, 20, 40), clay_films_amount = "none",
      structure_type = c("granular", "blocky", "massive")),
      col("10YR", c(3, 5, 6), c(2, 6, 3))),
      list(parent_material = "gneiss")),
    # a regozem on blown sand (RG)
    regozem = mk(c(list(
      designation = c("Ah", "C"), top_cm = c(0, 15), bottom_cm = c(15, 100),
      clay_pct = c(4, 3), oc_pct = c(0.8, 0.1), bs_pct = c(60, 70),
      structure_type = c("single grain", "single grain")),
      col("10YR", c(4, 6), c(2, 4))),
      list(parent_material = "blown sand"))
  )
}
