# =============================================================================
# v0.9.504 (Hugo, 2026-12-09, nl_bodem) -- the Dutch soil classification (De
# Bakker and Schelling 1989, 2nd ed., chapter 6), keyed to the subgroup with
# its point code. The changes of the 2024 field handbook (WOt-technical
# report 273) are taken or refused as inst/rules/nlsc1989/readings.yaml
# records; the criteria are in R/diagnostics-nl.R.
# =============================================================================


#' Classify a pedon in the Dutch soil classification (De Bakker and Schelling 1989)
#'
#' Keys a pedon through the key of chapter 6 of De Bakker and Schelling
#' (1989), \emph{Systeem van bodemclassificatie voor Nederland}, 2nd ed.:
#' 5 orders (veen-, podzol-, brik-, eerd- and vaaggronden), 13 suborders,
#' 23 groups and 59 subgroups (the 58 of 1989 and the beekvaaggronden of the
#' 2024 field handbook). Each change of the 2024 key (WOt-technical report
#' 273, table 2.11) is taken or refused as recorded in
#' \code{system.file("rules", "nlsc1989", "readings.yaml", package =
#' "soilKey")}. Class names are the Dutch plurals, with an English gloss in
#' \code{levels$name_en}; \code{levels$point_code} gives the subgroup part
#' of the standard point code (e.g. \code{"5p"} for the poldervaaggronden);
#' the deposit prefix of a full point code (M, R ..., as in R5p) and its
#' other parts are deferred and not built.
#'
#' The key reads depths, the designations in the Dutch notation, moist
#' Munsell colour, clay, silt and sand (or \code{texture_class_nl}), organic
#' matter (\code{loi_pct}, else \code{oc_pct} x 1.724, or
#' \code{organic_matter_class_nl}), \code{ripening_class_nl}, rust mottles
#' (\code{redoximorphic_features_pct}, \code{mottles_present}), manganese
#' concretions (\code{manganiferous_nodules_pct}), iron coatings on the sand
#' grains (\code{iron_coatings_nl}), the humus form of the podzol B
#' (\code{podzol_b_humus_nl}), disturbed layers (\code{disturbed_layer}),
#' clay films and structure (brick layer), clay bands
#' (\code{lamellae_cumulative_cm}, \code{bands_area_pct}), plant remains
#' (\code{plant_residues_pct}), CaCO3 of the rock (\code{caco3_pct}) and the
#' origin of the layers (\code{layer_origin}, dune and drift sand).
#'
#' \strong{Horizon letters as evidence (grade C).} For this system only, as a
#' documented exception to soilKey's general rule (a missing colour leaves
#' a class undecided), the horizon letters of a boring stand in for colour
#' when it is not recorded (nl_bodem item 18), and for the ripening class
#' (item 15) and the humus form of the podzol B (item 19): a Bh or Bs below
#' 20 cm is a distinct podzol B, a g is rust, an Eg a grey E, a Bw a
#' vorstvaag, a C with i unripe; and, for the iron coatings on the sand
#' grains (item 17), y present and e absent. A measured value always beats
#' the letter. Whenever a decision of the key rests on such a letter, the
#' evidence grade is capped at C and a warning names the reading. A and B
#' horizons are read as ripe (the i marks unripe C horizons only): a note in
#' the warnings, without capping the grade.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param rules Optional pre-loaded rule set (\code{load_rules("nlsc1989")}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"nlsc1989"}, the deepest class decided in \code{name}, the order
#'   in \code{rsg_or_order}, the classes of each level in \code{levels}
#'   (with \code{name_en} and \code{point_code}), the key trace, and
#'   \code{provisional_because}. The name stops at the last class decided:
#'   the last class of each list is the negation of those before it, so an
#'   undecided criterion stops the name. \code{missing_data} carries an
#'   attribute \code{"by_class"}: for each undecided class, the attributes
#'   its test names as missing.
#' @references De Bakker, H. and Schelling, J. (1989). Systeem van
#'   bodemclassificatie voor Nederland. De hogere niveaus. 2nd ed. Pudoc,
#'   Wageningen. Assinck, F.B.T., Brouwer, F., De Groot, W.J.M. and
#'   Harkema, T.T.L. (2024). Handboek voor veldbodemkundig onderzoek.
#'   WOt-technical report 273. \doi{10.18174/683470}.
#' @seealso \code{\link{make_nlsc1989_example}},
#'   \code{\link{nlsc1989_correspondence}}, \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_nlsc1989(make_nlsc1989_example("vaag"), on_missing = "silent")
#' res$name
#' res$levels
#' @export
classify_nlsc1989 <- function(pedon, rules = NULL,
                              on_missing = c("warn", "silent", "error"),
                              gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  if (inherits(pedon, "PedonRecord")) pedon <- .cssc_prepare_pedon(pedon)
  rules <- rules %||% load_rules("nlsc1989")
  res <- classify_hierarchical("nlsc1989", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)

  # which attributes leave which class undecided (as for the New Zealand key)
  by_class <- list()
  for (lv in names(res$trace)) for (e in res$trace[[lv]]) {
    if (is.list(e) && length(e$passed) == 1L && is.na(e$passed) && !is.null(e$code)) {
      m <- e$missing %||% character(0)
      by_class[[paste0(lv, ":", e$code)]] <- m[!grepl("^diagnostic_", m)]
    }
  }
  attr(res$missing_data, "by_class") <- by_class

  # v0.9.512 (Hugo, 2026-12-11, item 11): "or not classified" holds only
  # when some completion of the undecided criteria leaves every order
  # failing. The vaaggronden are the complement among the mineral soils
  # (step 4b, 89 p. 102) and a peaty soil that is not veen is an eerdgrond
  # unless consolidated chalk lies within 40 cm (step 4a), so when the soil
  # is known not to be peaty (moerige_gronden FALSE), or to have no such
  # rock (krijt40 FALSE), one of the candidates holds and the name lists
  # them only.
  if (is.character(res$name) && length(res$name) == 1L && isTRUE(grepl(", or not classified]$", res$name))) {
    a <- .nl_analyse(pedon)
    if (isFALSE(a$moerige_gronden$value) || isFALSE(a$krijt40$value)) {
      pre <- sub(":.*$", "", res$name)
      cand <- sub(", or not classified]$", "", sub("^\\[Undecided in the [^:]*: ", "", res$name))
      cand <- sub(", ([^,]*)$", " or \\1", cand)
      res$name <- sprintf("%s: %s]", pre, cand)
    }
  }

  # v0.9.504 (Hugo, 2026-12-09, nl_bodem item 24): the point code of the
  # subgroup (24 pp. 63-75)
  lv <- res$levels
  if (is.data.frame(lv) && nrow(lv) > 0L) {
    pc <- .nl_point_codes(rules)
    lv$point_code <- unname(ifelse(lv$level == "subgroups", pc[lv$code], NA_character_))
    res$levels <- lv
  }

  # v0.9.504 (Hugo, 2026-12-09, nl_bodem items 15, 18, 19): a decision that
  # rests on a horizon letter read as colour, ripening or humus-form
  # evidence caps the grade at C, and the result says which
  lets <- .nl_trace_letters(res$trace)
  if (length(lets)) {
    g <- res$evidence_grade
    if (length(g) == 1L && !is.na(g) && g %in% c("A", "B")) res$evidence_grade <- "C"
    res$warnings <- c(res$warnings, paste0(
      "Horizon letters read as evidence (grade C, a documented exception for the Dutch key): ",
      paste(lets, collapse = "; "), "."))
  }
  # v0.9.504 (Hugo, 2026-12-09, nl_bodem item 15): A and B horizons read as
  # ripe are noted, without capping the grade
  ab <- grep("A and B horizons read as ripe", .nl_trace_letters(res$trace, "notes"), value = TRUE, fixed = TRUE)
  if (length(ab)) res$warnings <- c(res$warnings, paste0("Note: ", ab[1L], "."))
  if (inherits(pedon, "PedonRecord") &&
      all(is.na(pedon$horizons$designation %||% NA) | !nzchar(trimws(pedon$horizons$designation %||% "")))) {
    res$warnings <- c(res$warnings, paste(
      "No horizon designations: the Dutch key reads the A, E, B and C horizons from the notation",
      "(the A thickness, Bh and Bs, Bt, Cr ...), which are then undecided."))
  }
  res
}


# The point code of every subgroup, by its class number.
.nl_point_codes <- function(rules) {
  out <- character(0)
  for (lst in rules$subgroups) for (cl in lst) {
    if (!is.null(cl$point_code)) out[as.character(cl$code)] <- as.character(cl$point_code)
  }
  out
}

# The letter readings a decision of the key rests on: those of the classes
# assigned and of the classes rejected before them, following each block to
# the tests that decided it (an all_of that failed: the tests that failed;
# an any_of that passed: the tests that passed; a none_of the reverse).
.nl_trace_letters <- function(trace, field = "nl_letters") {
  walk <- function(results, passed, comb) {
    out <- character(0)
    for (r in results) {
      if (!is.list(r) || is.na(r$passed %||% NA)) next
      keep <- switch(comb,
        all_of  = if (isFALSE(passed)) isFALSE(r$passed) else TRUE,
        any_of  = if (isTRUE(passed)) isTRUE(r$passed) else TRUE,
        none_of = if (isFALSE(passed)) isTRUE(r$passed) else TRUE,
        TRUE)
      if (!keep) next
      if ((r$test_name %||% "") %in% c("all_of", "any_of", "none_of")) {
        out <- c(out, walk(r$evidence, r$passed, r$test_name))
      } else if (is.list(r$evidence)) {
        out <- c(out, r$evidence[[field]])
      }
    }
    out
  }
  lets <- character(0)
  for (lv in names(trace)) for (e in trace[[lv]]) {
    if (!is.list(e) || is.na(e$passed %||% NA)) next
    lets <- c(lets, walk(e$evidence, e$passed, "all_of"))
  }
  unique(as.character(unlist(lets)))
}


#' Correspondence of the Dutch subgroups with other codes
#'
#' The documented correspondence of the 59 subgroups of the Dutch soil
#' classification with the codes used elsewhere (nl_bodem item 24): the
#' point code of the subgroup (WOt-technical report 273, 2024, pp. 63-75),
#' the main units of the 1:50 000 soil map legend that name the subgroup
#' (sec. 4.3.1, pp. 97-110) and the WRB Reference Soil Groups of table
#' 2.12 (pp. 42-43). The map units also use criteria outside the key
#' (groundwater class, lime, texture, the amendments of the map), so a unit
#' is a hint, not an equivalence; the table is never used to classify.
#'
#' @return A data.frame with columns \code{subgroup} (class number),
#'   \code{name}, \code{point_code}, \code{map_units} and \code{wrb}.
#' @examples
#' head(nlsc1989_correspondence())
#' @export
nlsc1989_correspondence <- function() {
  f <- system.file("rules", "nlsc1989", "correspondence.yaml", package = "soilKey")
  y <- yaml::read_yaml(f)$correspondence
  rules <- load_rules("nlsc1989")
  nm <- character(0)
  for (lst in rules$subgroups) for (cl in lst) nm[as.character(cl$code)] <- as.character(cl$name)
  sg <- vapply(y, function(r) as.character(r$subgroup %||% ""), "")
  data.frame(
    subgroup   = sg,
    name       = unname(ifelse(nzchar(sg), nm[sg], NA_character_)),
    point_code = vapply(y, function(r) as.character(r$point_code %||% ""), ""),
    map_units  = vapply(y, function(r) as.character(r$map_units %||% ""), ""),
    wrb        = vapply(y, function(r) as.character(r$wrb %||% ""), ""),
    stringsAsFactors = FALSE)
}


#' Example pedons for the Dutch orders
#'
#' Small, plausible profiles written for the tests and examples, one per
#' order of the Dutch soil classification, with designations in the Dutch
#' notation and the properties the key reads, modelled on the class
#' descriptions of De Bakker and Schelling (1989): a koopveengrond (veen,
#' 1d), a haarpodzolgrond (podzol, 2z), a radebrikgrond in loess (brik, 3i),
#' a bruine enkeerdgrond (eerd, 4r) and a poldervaaggrond in marine clay
#' (vaag, 5p). Ten more show other subgroups: \code{"meer"} (1t),
#' \code{"moer"} (2n), \code{"veld"} (2r), \code{"beemd"} (3b),
#' \code{"tuin"} (4w), \code{"akker"} (4t), \code{"slik"} (5f),
#' \code{"duin"} (5t), \code{"vorst"} (5v, keyed by its Bw) and
#' \code{"ooi"} (5x). They are not real profiles.
#'
#' @param order One of the orders \code{"veen"}, \code{"podzol"},
#'   \code{"brik"}, \code{"eerd"}, \code{"vaag"}, or one of the subgroup
#'   examples \code{"meer"}, \code{"moer"}, \code{"veld"}, \code{"beemd"},
#'   \code{"tuin"}, \code{"akker"}, \code{"slik"}, \code{"duin"},
#'   \code{"vorst"}, \code{"ooi"}.
#' @return A \code{\link{PedonRecord}}.
#' @examples
#' p <- make_nlsc1989_example("podzol")
#' p$horizons[, c("designation", "top_cm", "bottom_cm")]
#' @export
make_nlsc1989_example <- function(order = c("veen", "podzol", "brik", "eerd", "vaag",
                                            "meer", "moer", "veld", "beemd", "tuin", "akker",
                                            "slik", "duin", "vorst", "ooi")) {
  order <- match.arg(order)
  site <- list(id = paste0("nlsc1989-", order), country = "NL")
  mk <- function(h) {
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    PedonRecord$new(site = site, horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  switch(order,
    # a peat soil with a clayey earthified topsoil under 50 cm (koop, 1d)
    veen = mk(list(
      designation = c("Ap", "Oh1", "Oh2"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 120),
      clay_pct = c(30, NA, NA), loi_pct = c(35, NA, NA),
      organic_matter_class_nl = c(NA, "veen", "veen"),
      munsell_hue_moist = c("10YR", "7.5YR", "5YR"), munsell_value_moist = c(2, 2.5, 2.5),
      munsell_chroma_moist = c(1, 2, 2), ripening_class_nl = c("gerijpt", "half gerijpt", "bijna ongerijpt"),
      plant_residues_pct = c(5, NA, NA))),
    # a xeropodzol with a thin A, iron coatings under the Bh (haar, 2z)
    podzol = mk(list(
      designation = c("Ah", "E", "Bh", "Bs", "C"), top_cm = c(0, 10, 22, 32, 55),
      bottom_cm = c(10, 22, 32, 55, 120), clay_pct = 2, silt_pct = c(8, 6, 7, 6, 4),
      oc_pct = c(3, 0.5, 2, 0.6, 0.1), munsell_hue_moist = c("10YR", "10YR", "7.5YR", "7.5YR", "10YR"),
      munsell_value_moist = c(2, 6, 3, 4, 6), munsell_chroma_moist = c(1, 1, 2, 4, 4),
      iron_coatings_nl = c(NA, FALSE, NA, TRUE, TRUE), podzol_b_humus_nl = c(NA, NA, "amorphous", NA, NA),
      redoximorphic_features_pct = 0)),
    # a xerobrick soil in loess, no rust (rade, 3i)
    brik = mk(list(
      designation = c("Ap", "E", "Bt1", "Bt2", "C"), top_cm = c(0, 25, 40, 70, 100),
      bottom_cm = c(25, 40, 70, 100, 150), clay_pct = c(14, 13, 22, 20, 14), silt_pct = c(72, 74, 66, 68, 72),
      sand_pct = c(14, 13, 12, 12, 14), oc_pct = c(1.2, 0.4, 0.3, 0.2, 0.1),
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "7.5YR", "10YR"), munsell_value_moist = c(4, 5, 4, 4, 5),
      munsell_chroma_moist = c(2, 4, 4, 4, 4), clay_films_amount = c(NA, NA, "common", "common", NA),
      structure_type = c("granular", "platy", "angular blocky", "subangular blocky", "massive"),
      redoximorphic_features_pct = 0, manganiferous_nodules_pct = 0)),
    # a thick, brown sandy plaggen soil (bruine enk, 4r)
    eerd = mk(list(
      designation = c("Ap", "Ah", "C"), top_cm = c(0, 30, 75), bottom_cm = c(30, 75, 120),
      clay_pct = c(3, 3, 2), silt_pct = c(10, 10, 5), oc_pct = c(2, 1.6, 0.1),
      munsell_hue_moist = c("10YR", "10YR", "10YR"), munsell_value_moist = c(4, 4, 6),
      munsell_chroma_moist = c(2, 2, 3), iron_coatings_nl = c(NA, NA, TRUE),
      redoximorphic_features_pct = 0)),
    # a ripe marine clay soil with rust in a grey matrix (polder, 5p)
    vaag = mk(list(
      designation = c("Ap", "Cg1", "Cg2", "Cr"), top_cm = c(0, 25, 60, 100),
      bottom_cm = c(25, 60, 100, 150), clay_pct = c(30, 32, 28, 26), silt_pct = c(45, 44, 46, 46),
      oc_pct = c(1.5, 0.5, 0.3, 0.3), munsell_hue_moist = c("10YR", "2.5Y", "5Y", "5Y"),
      munsell_value_moist = c(4, 5, 5, 4), munsell_chroma_moist = c(2, 1, 1, 1),
      redoximorphic_features_pct = c(2, 15, 10, 0),
      ripening_class_nl = c("gerijpt", "gerijpt", "gerijpt", "half gerijpt"))),
    # a peat soil under a sand cover (meer, 1t)
    meer = mk(list(
      designation = c("Ap", "2Oh", "3C"), top_cm = c(0, 25, 110), bottom_cm = c(25, 110, 130),
      clay_pct = c(3, NA, 3), silt_pct = c(12, NA, 15), oc_pct = c(2, NA, 0.3),
      organic_matter_class_nl = c(NA, "veen", NA), munsell_hue_moist = c("10YR", "7.5YR", "5Y"),
      munsell_value_moist = c(3, 2, 5.5), munsell_chroma_moist = c(1, 2, 1))),
    # a humus podzol under a peaty topsoil (moer, 2n)
    moer = mk(list(
      designation = c("Ah", "2Bh", "2C"), top_cm = c(0, 20, 35), bottom_cm = c(20, 35, 120),
      clay_pct = c(NA, 2, 2), silt_pct = c(NA, 8, 6), oc_pct = c(NA, 2.5, 0.1),
      organic_matter_class_nl = c("veen", NA, NA), munsell_hue_moist = c("5YR", "10YR", "10YR"),
      munsell_value_moist = c(2, 3, 6), munsell_chroma_moist = c(1, 2, 3),
      podzol_b_humus_nl = c(NA, "amorphous", NA), iron_coatings_nl = c(NA, NA, FALSE))),
    # a hydropodzol with a thin A and no iron under the Bh (veld, 2r)
    veld = mk(list(
      designation = c("Ap", "EB", "Bh", "C"), top_cm = c(0, 20, 30, 50), bottom_cm = c(20, 30, 50, 120),
      clay_pct = 2, silt_pct = c(10, 8, 8, 6), oc_pct = c(3, 1, 2, 0.1),
      munsell_hue_moist = c("7.5YR", "5YR", "7.5YR", "10YR"), munsell_value_moist = c(3, 5, 3, 6),
      munsell_chroma_moist = c(1, 2, 3, 3), podzol_b_humus_nl = c(NA, NA, "amorphous", NA),
      iron_coatings_nl = c(NA, NA, NA, FALSE))),
    # a hydrobrick soil with a sandy topsoil, rust and Mn in the E and Bt (beemd, 3b)
    beemd = mk(list(
      designation = c("Ap", "Eg", "Btg", "C"), top_cm = c(0, 25, 35, 80), bottom_cm = c(25, 35, 80, 120),
      clay_pct = c(6, 6, 16, 4), silt_pct = c(15, 15, 25, 10), oc_pct = c(1.5, 0.4, 0.3, 0.1),
      munsell_hue_moist = c("10YR", "2.5Y", "10YR", "2.5Y"), munsell_value_moist = c(3, 6, 5, 5),
      munsell_chroma_moist = c(2, 1, 4, 2), redoximorphic_features_pct = c(0, 5, 10, 2),
      manganiferous_nodules_pct = c(0, 2, 2, 0), clay_films_amount = c(NA, NA, "common", NA),
      structure_type = c("granular", "platy", "subangular blocky", "single grain"))),
    # a thick earthy topsoil in zavel (tuin, 4w)
    tuin = mk(list(
      designation = c("Ap", "Ah", "Cg"), top_cm = c(0, 30, 60), bottom_cm = c(30, 60, 120),
      clay_pct = c(12, 15, 20), silt_pct = c(40, 40, 45), oc_pct = c(1.5, 1.2, 0.3),
      munsell_hue_moist = c("2.5Y", "2.5Y", "2.5Y"), munsell_value_moist = c(4, 3, 6),
      munsell_chroma_moist = c(1, 1, 1), redoximorphic_features_pct = c(0, 0, 5),
      ripening_class_nl = "gerijpt")),
    # a xeroearth soil in sand with a moderately thick A (akker, 4t)
    akker = mk(list(
      designation = c("Ap", "Bw", "C"), top_cm = c(0, 35, 60), bottom_cm = c(35, 60, 120),
      clay_pct = 3, silt_pct = c(15, 10, 8), oc_pct = c(1.8, 0.3, 0.1),
      munsell_hue_moist = c("7.5YR", "10YR", "10YR"), munsell_value_moist = c(3, 5, 6),
      munsell_chroma_moist = c(1, 4, 3), iron_coatings_nl = c(NA, TRUE, TRUE),
      redoximorphic_features_pct = 0)),
    # an unripe tidal-flat soil (slik, 5f)
    slik = mk(list(
      designation = c("Cri1", "Cri2"), top_cm = c(0, 40), bottom_cm = c(40, 120),
      clay_pct = 30, silt_pct = 50, oc_pct = 1, munsell_hue_moist = "5GY",
      munsell_value_moist = 4, munsell_chroma_moist = 1,
      ripening_class_nl = c("bijna ongerijpt", "geheel ongerijpt"))),
    # a dune sand with a thin humous top (duin, 5t)
    duin = mk(list(
      designation = c("Ah", "C"), top_cm = c(0, 5), bottom_cm = c(5, 120),
      clay_pct = 1, silt_pct = 2, oc_pct = c(1.5, 0.2), munsell_hue_moist = "10YR",
      munsell_value_moist = c(4, 6), munsell_chroma_moist = c(2, 3),
      iron_coatings_nl = c(NA, TRUE), layer_origin = "dune sand", redoximorphic_features_pct = 0)),
    # a sand with a brown Bw (vorst, 5v; the Bw is read as the letter says)
    vorst = mk(list(
      designation = c("Ap", "Bw", "C"), top_cm = c(0, 25, 60), bottom_cm = c(25, 60, 120),
      clay_pct = 2, silt_pct = 10, oc_pct = c(1, 0.2, 0.1), munsell_hue_moist = c("10YR", "7.5YR", "10YR"),
      munsell_value_moist = c(5, 5, 6), munsell_chroma_moist = c(1, 6, 2),
      iron_coatings_nl = c(NA, TRUE, TRUE), redoximorphic_features_pct = 0)),
    # a ripe, well-drained river clay with a brown Bw (ooi, 5x)
    ooi = mk(list(
      designation = c("Ap", "Bw", "C"), top_cm = c(0, 25, 65), bottom_cm = c(25, 65, 120),
      clay_pct = c(20, 20, 18), silt_pct = 40, oc_pct = c(1.5, 0.5, 0.3),
      munsell_hue_moist = "10YR", munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(2, 3, 3),
      redoximorphic_features_pct = 0, ripening_class_nl = "gerijpt"))
  )
}
