# =============================================================================
# v0.9.384 -- the FAO-Unesco soil legend in soilKey: the user function
# classify_fao(pedon, edition), the registry id fao1988 (classify_fao1988(),
# a thin wrapper) and the key to the 28 major soil groupings of the Revised
# Legend (FAO 1988, World Soil Resources Report 60; the text of the ISRIC
# reprint of 1997, Technical Paper 20), chapter X, pp. 75-89. The soil units
# (0.9.385) are in inst/rules/fao1988/units/ and R/key-fao-units.R; the
# phases (0.9.386) and the Legend of 1974 (fao1974, from 0.9.389) follow in
# later parts.
#
# The gates read the 16 diagnostic horizons of 0.9.382
# (R/diagnostics-fao88-horizons.R) and the 27 diagnostic properties of
# 0.9.383 (R/diagnostics-fao88-properties.R); the predicates below combine
# them where a gate reads more than one diagnostic in one place (the organic
# layers of the Histosols, the plinthite under an albic E of the
# Plinthosols, the E over a slowly permeable horizon of the Planosols, the
# CEC and base saturation of the argic B ...). The criteria are paraphrased;
# no text of the book is shipped. The numbers are those of
# inst/rules/fao1988/thresholds.yaml, the readings those of
# inst/rules/fao1988/readings.yaml.
#
# Conventions: three values (a measurement not recorded leaves a criterion
# undecided, a field observation not recorded is absent); depths from the
# literal soil surface (Q9); the key read as printed, the definitions of
# chapter VI not added (Q6); no residual grouping after the Cambisols: a soil
# no gate takes is "[not classified]" in brackets, with the gates that
# failed (Q5).
# =============================================================================

# The 28 major soil groupings in key order, with the key's page.
.F88_GROUPINGS <- data.frame(stringsAsFactors = FALSE,
  code = c("HS", "AT", "LP", "VR", "FL", "SC", "GL", "AN", "AR", "RG", "PZ", "PT", "FR", "PL",
           "SN", "GR", "CH", "KS", "PH", "PD", "GY", "CL", "NT", "AL", "AC", "LV", "LX", "CM"),
  name = c("Histosols", "Anthrosols", "Leptosols", "Vertisols", "Fluvisols", "Solonchaks",
           "Gleysols", "Andosols", "Arenosols", "Regosols", "Podzols", "Plinthosols",
           "Ferralsols", "Planosols", "Solonetz", "Greyzems", "Chernozems", "Kastanozems",
           "Phaeozems", "Podzoluvisols", "Gypsisols", "Calcisols", "Nitisols", "Alisols",
           "Acrisols", "Luvisols", "Lixisols", "Cambisols"),
  page = c("75", "75", "76", "77", "77", "78", "78", "79", "80", "80", "81", "81", "82", "82",
           "83", "83", "84", "84", "84", "85", "85", "86", "86", "87", "87", "88", "88", "89"))


# --- the key-level predicates --------------------------------------------------------------

# The DiagnosticResult of a key-level predicate: `layers` in the context's
# depth order, mapped back to the rows of pedon$horizons. `stand_in` names
# the USDA or WRB readers that decided a 1988 horizon the predicate read
# (the spodic B, the fimic A), and lower_grade follows it, as
# .f74_key_result() does for 1974 (v0.9.438, the G1 gap of 1988: up to
# 0.9.437 both were always empty, so a gate resting on a stand-in only
# through a horizon it read inside was reported firm).
.f88_key_result <- function(x, id, value, page, layers = integer(0), missing = character(0),
                            flags = character(0), notes = character(0), evidence = list(),
                            stand_in = character(0)) {
  value <- if (length(value) == 1L) as.logical(value) else NA
  flags <- unique(as.character(flags[!is.na(flags) & nzchar(flags)]))
  if (x$n && all(is.na(x$top) | is.na(x$bot))) {
    value <- NA
    missing <- c("top_cm", "bottom_cm", missing)
  }
  layers <- sort(unique(as.integer(layers[!is.na(layers)])))
  stand_in <- unique(as.character(unlist(stand_in)))
  stand_in <- stand_in[!is.na(stand_in) & nzchar(stand_in)]
  DiagnosticResult$new(
    name = paste0(id, "_fao88"),
    passed = value,
    layers = x$idx[layers],
    evidence = c(evidence, list(edition = "1988", page = page, flags = flags,
                                stand_in = stand_in, lower_grade = length(stand_in) > 0L)),
    missing = if (is.na(value)) unique(as.character(missing)) else character(0),
    reference = sprintf("FAO (1988), Soil Map of the World, Revised Legend (ISRIC reprint 1997), ch. X, p. %s", page),
    notes = if (length(c(notes, flags))) paste(unique(c(notes, flags)), collapse = "; ") else NA_character_)
}

# Rows of a predicate's DiagnosticResult in the context's order.
.f88_ctx_rows <- function(x, r) {
  i <- match(r$layers %||% integer(0), x$idx)
  i[!is.na(i)]
}

# The per-layer answer of a property predicate (evidence$values, in the
# context's order).
.f88_values <- function(r, n) {
  v <- r$evidence$values
  if (is.data.frame(v) && nrow(v) == n) as.logical(v$value) else rep(NA, n)
}

# Organic layers (H or O): organic soil materials (p. 39; .f88_organic());
# where the carbon leaves that undecided, a layer designated H or O counts,
# flagged (soilKey's reading).
.f88_organic_layers <- function(x) {
  org <- .f88_organic(x)
  v <- org$value
  ho <- !is.na(x$master) & grepl("^(H|O)", x$master) & !x$rock
  use <- is.na(v) & ho
  v[use] <- TRUE
  list(value = v, flags = ifelse(use, "organic_layer_from_designation", NA_character_),
       missing = org$missing)
}

# Histosols (p. 75): an H or O horizon 40 cm or more thick (60 cm or more
# when mainly sphagnum or moss, sphagnum_fibres_pct 75 or more, or with a
# bulk density below 0.1), from the surface down or taken cumulatively within
# the upper 80 cm; thinner when it rests on rock, or on fragmental material
# (coarse_fragments_pct 90 or more, soilKey's number) with organic matter in
# its interstices: then every layer above it is organic (soilKey's reading,
# Hugo, 2026-11-09: more than 20 cm, the minimum of the histic H). A bulk
# density not measured is read as 0.1 or more, flagged.
histosols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "75"
  if (!x$n) return(.f88_key_result(x, "histosols_gate", FALSE, pg))
  ol <- .f88_organic_layers(x)
  org <- ol$value
  sph <- .f88_num(x, "sphagnum_fibres_pct"); bd <- .f88_num(x, "bulk_density_g_cm3")
  light <- (!is.na(sph) & sph >= 75) | (!is.na(bd) & bd < 0.1)
  cf <- .f88_num(x, "coarse_fragments_pct")
  th <- pmax(x$bot - x$top, 0); th[is.na(th)] <- 0
  test <- function(o) {
    need <- if (any(light & o)) 60 else 40
    # from the surface down
    first <- which(!is.na(x$top))[1L]
    run <- Filter(function(r) r$layers[1L] == first, .f88_run_list(x, o))
    a <- length(run) > 0L && run[[1L]]$thickness >= need
    # cumulative within 80 cm
    cum <- sum(pmax(pmin(x$bot, 80) - pmax(x$top, 0), 0)[o & !is.na(x$top) & !is.na(x$bot)])
    b <- cum >= need
    # thinner on rock or on fragmental material filled with organic matter
    base <- which(x$rock | (!is.na(cf) & cf >= 90 & o))[1L]
    # thinner on rock or fragmental material: more than 20 cm of organic
    # material, the minimum of the histic H (p. 25; Hugo, 2026-11-09)
    c <- !is.na(base) && base > 1L && isTRUE(x$top[base] > 0) && all(o[seq_len(base - 1L)]) &&
      sum(th[seq_len(base - 1L)]) > 20
    list(any = a || b || c, a = a, b = b, c = c, cum = cum, need = need)
  }
  sure <- test(org %in% TRUE)
  maybe <- test(!(org %in% FALSE))
  # A description that stops above 80 cm no longer leaves the cumulative path
  # open: an organic layer is a field observation, and none is described
  # below the deepest layer (Hugo, 2026-11-12; 0.9.405). Until 0.9.404 the
  # undescribed part of the upper 80 cm left the gate undecided.
  open <- FALSE
  value <- if (sure$any) TRUE else if (maybe$any || open) NA else FALSE
  lay <- which(org %in% TRUE)
  # a bulk density not measured is read as 0.1 or more (the 40 cm limit),
  # flagged where it matters: an organic run of 40 to 60 cm (Hugo, 2026-11-09)
  bd_flag <- isTRUE(value) && sure$need == 40 && !any(light[lay]) && any(is.na(bd[lay])) &&
    max(if (sure$a) sum(th[lay]) else 0, sure$cum) < 60
  .f88_key_result(x, "histosols_gate", value, pg,
                  layers = if (isTRUE(value)) lay else which(!(org %in% FALSE)),
                  missing = c(ol$missing, if (open) c("top_cm", "bottom_cm")),
                  flags = c(.f88_flags(ol$flags, lay), if (isTRUE(sure$c) && !sure$a && !sure$b) "organic_layers_on_rock_thinner",
                            if (bd_flag) "bulk_density_not_measured_read_0.1_or_more"),
                  evidence = list(organic_cm_within_80 = sure$cum, thickness_needed_cm = sure$need,
                                  from_surface = sure$a, cumulative = sure$b, on_rock = sure$c))
}

# Anthrosols (p. 75): a profound modification or burial of the original
# horizons by people. Read on the field record (soilKey's reading): a fimic
# A; anthropic layers (artefacts, anthropic material, a fill, midden or
# plaggen layer_origin; .f88_anthropic()) from the surface 50 cm or more
# thick, the thickness the units of the key use (ATc, ATu); or deep
# cultivation recorded at the site (deep_cultivation_kind, or
# mechanical_mixing_depth_cm of 50 or more). Not recorded: absent.
anthrosols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "75"
  if (!x$n) return(.f88_key_result(x, "anthrosols_gate", FALSE, pg))
  fim <- .f88_status(.f88_hz_fimic_a(x))
  an <- .f88_anthropic(x)
  first <- which(!is.na(x$top))[1L]
  run <- Filter(function(r) r$layers[1L] == first, .f88_run_list(x, an$value %in% TRUE))
  thick <- length(run) > 0L && run[[1L]]$thickness >= 50
  dk <- .f88_site(x, "deep_cultivation_kind")
  dk <- !is.na(dk) && nzchar(trimws(as.character(dk))) && !grepl("^(none|no)$", tolower(trimws(as.character(dk))))
  md <- suppressWarnings(as.numeric(.f88_site(x, "mechanical_mixing_depth_cm")))
  deep <- dk || (!is.na(md) && md >= 50)
  value <- .fao_or(fim, thick, deep)
  if (is.na(value)) value <- NA
  # the WRB stand-in of the fimic A counts when the fimic A alone decides
  # (the gate passes on it, or fails with it)
  fsi <- .f88_hz_fimic_a(x)$stand_in
  si <- if (isTRUE(value) && !thick && !deep) fsi else if (isFALSE(value)) fsi else character(0)
  .f88_key_result(x, "anthrosols_gate", value, pg, stand_in = si,
                  layers = if (thick) run[[1L]]$layers else integer(0),
                  missing = if (is.na(value)) .f88_hz_fimic_a(x)$missing %||% "p2o5_citric_mg_kg",
                  flags = c(if (thick) "anthropic_layers_50cm_from_surface",
                            if (deep) "deep_cultivation_recorded",
                            if (!any(an$recorded) && !deep) "anthropic_modification_not_recorded_absent"),
                  evidence = list(fimic_a = fim, anthropic_layers_50cm = thick, deep_cultivation = deep))
}

# Leptosols (p. 76): within 30 cm, continuous hard rock, highly calcareous
# material (CaCO3 equivalent above 40 %) or a continuous cemented layer; or
# less than 20 % fine earth over 75 cm. The highly calcareous material is a
# layer that is not an A, E, B, H or O (a C, or an undesignated layer below
# the first, flagged) starting within 30 cm (soilKey's reading: the
# material that limits the depth). The fine earth is 100 minus
# coarse_fragments_pct, not recorded read as none, flagged (a field
# observation), rock counting as no fine earth; a description that stops
# above 75 cm decides when the bounds do.
leptosols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "76"
  if (!x$n) return(.f88_key_result(x, "leptosols_gate", FALSE, pg))
  rock <- continuous_hard_rock_fao88(pedon, max_top_cm = 30)
  cc <- .f88_caco3(x)
  m <- x$master
  cmat <- !x$rock & !is.na(x$top) & x$top <= 30 &
    ((!is.na(m) & grepl("^C", m) & !grepl("^C/B", m)) | (is.na(m) & seq_len(x$n) > 1L))
  calc <- .f88_any(.f88_cmp(cc$value, ">", 40)[cmat])
  if (!any(cmat)) calc <- FALSE
  cem <- .f88_cemented(x)
  cemv <- cem$value & !x$rock & !is.na(x$top) & x$top <= 30
  cemented <- any(cemv)
  # fine earth over 0-75 cm
  cf <- .f88_num(x, "coarse_fragments_pct")
  cf_na <- is.na(cf) & !x$rock
  fe <- ifelse(x$rock, 0, 100 - ifelse(is.na(cf), 0, cf))
  ov <- pmax(pmin(x$bot, 75) - pmax(x$top, 0), 0); ov[is.na(ov)] <- 0
  rtop <- suppressWarnings(min(x$top[x$rock], na.rm = TRUE))
  described <- sum(ov[!x$rock]) + if (is.finite(rtop) && rtop < 75) 75 - rtop else 0
  lower <- sum((fe * ov)[!x$rock]) / 75
  upper <- lower + max(75 - described, 0) * 100 / 75
  fine <- if (upper < 20) TRUE else if (lower >= 20) FALSE else NA
  value <- .fao_or(rock$passed, calc, cemented, fine)
  lay <- c(.f88_ctx_rows(x, rock), which(cemv), if (isTRUE(calc)) which(cmat & .f88_cmp(cc$value, ">", 40) %in% TRUE))
  .f88_key_result(x, "leptosols_gate", value, pg, layers = lay,
                  missing = unique(c(rock$missing, if (is.na(calc)) "caco3_pct", if (is.na(fine)) c("top_cm", "bottom_cm"))),
                  flags = c(rock$evidence$flags, .f88_flags(cc$flags, which(cmat)),
                            if (any(cf_na & ov > 0)) "coarse_fragments_not_recorded_none",
                            if (any(cmat & is.na(m))) "undesignated_layer_read_as_material"),
                  evidence = list(rock = rock$passed, highly_calcareous = calc, cemented = cemented,
                                  fine_earth_pct_0_75 = c(lower = lower, upper = upper)))
}

# Vertisols (p. 77): after mixing the upper 18 cm, 30 % clay or more in all
# horizons to 50 cm at least (a soil on rock above 50 cm fails); cracks from
# the surface 1 cm wide or more to 50 cm (cracks_width_cm with
# cracks_depth_cm, or cracks recorded in a layer reaching 50 cm), waived on
# an irrigated site, flagged; and intersecting slickensides (any recorded,
# flagged slickensides_read_as_intersecting) or wedge-shaped or
# parallelepiped aggregates in a layer between 25 and 100 cm. Cracks,
# slickensides and structure are field observations: not recorded, absent.
vertisols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "77"
  if (!x$n) return(.f88_key_result(x, "vertisols_gate", FALSE, pg))
  clay <- .f88_num(x, "clay_pct")
  mix <- .fao_mixed(x$h, "clay_pct", 18)
  rtop <- suppressWarnings(min(x$top[x$rock], na.rm = TRUE))
  shallow <- is.finite(rtop) && rtop < 50
  below <- .fao_in_window(x$h, .f88_cmp(clay, ">=", 30), 18, 50, "throughout")
  c1 <- if (shallow) FALSE else .fao_and(.f88_cmp(mix$value, ">=", 30), below$value)
  # cracks
  cw <- .f88_num(x, "cracks_width_cm"); cdp <- .f88_num(x, "cracks_depth_cm")
  rec <- !is.na(cw) | !is.na(cdp)
  wide <- !is.na(cw) & cw >= 1
  # width and depth of the same record (layer): a crack 1 cm wide that
  # reaches 50 cm (its depth recorded, or recorded in a layer whose base is
  # at 50 cm or deeper)
  reach <- ifelse(!is.na(cdp), cdp >= 50, !is.na(x$bot) & x$bot >= 50)
  # undecided: a wide crack of a shallow layer without its depth, or a deep
  # crack without its width
  open <- (wide & is.na(cdp) & !reach) | (is.na(cw) & !is.na(cdp) & cdp >= 50)
  c2 <- if (any(wide & reach)) TRUE
        else if (!any(rec)) FALSE
        else if (any(open)) NA else FALSE
  irr <- isTRUE(.f88_site_lgl(x, "irrigated"))
  c2_flag <- character(0)
  if (!isTRUE(c2) && irr) { c2 <- TRUE; c2_flag <- "cracks_waived_irrigated" }
  if (!any(rec) && !irr) c2_flag <- "cracks_not_recorded_absent"
  # slickensides or wedge-shaped / parallelepiped aggregates, 25-100 cm
  sl <- .f88_values(slickensides_fao88(pedon), x$n)
  st <- .f88_chr(x, "structure_type")
  wedge <- !is.na(st) & grepl("wedge|parallelepiped|lenticular|cunei", st)
  win <- !is.na(x$top) & !is.na(x$bot) & x$top < 100 & x$bot > 25 & !x$rock
  c3 <- any((sl %in% TRUE | wedge) & win)
  value <- .fao_and(c1, c2, c3)
  .f88_key_result(x, "vertisols_gate", value, pg,
                  layers = which((sl %in% TRUE | wedge) & win),
                  missing = unique(c(mix$missing, below$missing, if (is.na(c2)) "cracks_depth_cm")),
                  flags = c(c2_flag, if (any(sl %in% TRUE & win)) "slickensides_read_as_intersecting"),
                  evidence = list(clay_mixed_18cm = mix$value, clay_30_to_50cm = c1, cracks = c2,
                                  slickensides_or_wedges = c3))
}

# "No diagnostic horizons other than ...": TRUE when none of the 16
# horizons of chapter IV outside `allowed` is present, NA when one of them
# is undecided, FALSE when one is present (buried horizons and those starting
# below 125 cm are not diagnostic, p. 42, as the horizon predicates read
# them). `allowed` holds horizon ids (.F88_HZ$id), "a_horizon" (any A:
# mollic, umbric, ochric or fimic), "argic_b_calcareous" (an argic B every
# layer of which is calcareous, the Calcisols) and "argic_b_permeated" (an
# argic B every layer of which is calcareous or gypsiferous, the Gypsisols;
# soilKey's reading of "permeated with gypsum or calcium carbonate").
only_horizons_fao88 <- function(pedon, allowed = character(0)) {
  x <- .f88_ctx(pedon)
  pg <- "42"
  allowed <- as.character(unlist(allowed))
  if ("a_horizon" %in% allowed) allowed <- c(allowed, "mollic_a", "umbric_a", "ochric_a", "fimic_a")
  cond <- intersect(allowed, c("argic_b_calcareous", "argic_b_permeated"))
  others <- setdiff(.F88_HZ$id, allowed)
  res <- lapply(others, function(id) get(paste0(id, "_fao88"), mode = "function")(pedon))
  names(res) <- others
  st <- vapply(res, function(r) { p <- r$passed; if (length(p) == 1L) as.logical(p) else NA }, NA)
  cond_flags <- character(0)
  if (length(cond) && "argic_b" %in% others) {
    r <- res$argic_b
    L <- .f88_ctx_rows(x, r)
    calc <- .f88_values(calcareous_fao88(pedon), x$n)
    ok <- if (cond[1L] == "argic_b_permeated") .f88_or(calc, .f88_values(gypsiferous_fao88(pedon), x$n)) else calc
    all_ok <- if (length(L)) .f88_all(ok[L]) else NA
    st[["argic_b"]] <- .fao_and(st[["argic_b"]], .f88_not(all_ok))
    cond_flags <- paste0("argic_b_allowed_when_", sub("argic_b_", "", cond[1L]))
  }
  present <- names(st)[st %in% TRUE]
  undecided <- names(st)[is.na(st)]
  value <- if (length(present)) FALSE else if (length(undecided)) NA else TRUE
  lay <- unlist(lapply(res[present], function(r) .f88_ctx_rows(x, r)))
  # v0.9.438: a horizon a USDA or WRB stand-in decided keeps its stand-in in
  # the gate's evidence, as only_horizons_fao74() does: when the gate
  # passes, any horizon found absent by a stand-in; when it fails, the
  # present horizons, if each of them rests on one
  si <- if (length(present)) do.call(.f74_si_any, unname(res[present]))
        else do.call(.f74_si, unname(res))
  .f88_key_result(x, "only_horizons", value, pg, layers = lay, stand_in = si,
                  missing = unique(unlist(lapply(res[undecided], function(r) r$missing))),
                  flags = cond_flags,
                  notes = c(if (length(present)) sprintf("other diagnostic horizons present: %s", paste(present, collapse = ", ")),
                            if (length(undecided)) sprintf("undecided: %s", paste(undecided, collapse = ", "))),
                  evidence = list(allowed = allowed, present = present, undecided = undecided))
}

# Coarser than sandy loam to `to_cm` at least (the Arenosols, p. 80; the
# coarse textured materials of the Gleysols, p. 78, read with the same test:
# Q10 and soilKey's reading): every mineral layer overlapping 0 to `to_cm`
# is coarser than sandy loam (.fao_coarser_than_sandy_loam()); H and O
# layers are not read; a soil on rock above `to_cm` fails.
coarse_texture_fao88 <- function(pedon, to_cm = 100) {
  x <- .f88_ctx(pedon)
  pg <- "80"
  if (!x$n) return(.f88_key_result(x, "coarse_texture", FALSE, pg))
  rtop <- suppressWarnings(min(x$top[x$rock], na.rm = TRUE))
  if (is.finite(rtop) && rtop < to_cm)
    return(.f88_key_result(x, "coarse_texture", FALSE, pg, notes = sprintf("rock above %s cm", to_cm)))
  org <- .f88_organic_layers(x)$value
  mineral <- !(org %in% TRUE) & !(!is.na(x$master) & grepl("^(H|O)", x$master))
  # the field texture class where clay and silt are not measured (v0.9.438,
  # C5 and R15 (a)), flagged texture_from_field_class
  w <- .fao_in_window(x$h, .fao_coarser_than_sandy_loam(x$h), 0, to_cm, "throughout", subset = mineral)
  wl <- .fao_window(x$h, 0, to_cm)$layers
  .f88_key_result(x, "coarse_texture", w$value, pg, layers = w$layers %||% integer(0),
                  missing = c(w$missing, if (is.na(w$value)) c("clay_pct", "silt_pct", "texture_class_usda")),
                  flags = c(w$flags, .f88_flags(.fao_texture_field_flags(x$h), wl[mineral[wl]])),
                  notes = w$note,
                  evidence = list(to_cm = to_cm))
}

# Less than `lt` % coarse fragments in all subhorizons within `to_cm` (the
# Arenosols, p. 80): coarse_fragments_pct not recorded is none, flagged (a
# field observation).
coarse_fragments_fao88 <- function(pedon, lt = 35, to_cm = 100) {
  x <- .f88_ctx(pedon)
  pg <- "80"
  if (!x$n) return(.f88_key_result(x, "coarse_fragments", FALSE, pg))
  cf <- .f88_num(x, "coarse_fragments_pct")
  sel <- !x$rock & !is.na(x$top) & x$top < to_cm
  bad <- which(sel & !is.na(cf) & cf >= lt)
  value <- !length(bad)
  .f88_key_result(x, "coarse_fragments", value, pg, layers = bad,
                  flags = if (any(sel & is.na(cf))) "coarse_fragments_not_recorded_none",
                  evidence = list(lt = lt, to_cm = to_cm))
}

# A mollic A whose moist chroma is `max` or less in every layer (or more
# than `gt` in any layer) from the top of the A (the mineral soil surface, as the
# mollic A of 0.9.382 measures it) to `depth` cm below it: the Greyzems,
# Chernozems and Kastanozems (pp. 83-84).
mollic_chroma_fao88 <- function(pedon, max = NULL, gt = NULL, depth = 15) {
  x <- .f88_ctx(pedon)
  pg <- "83-84"
  if (!x$n) return(.f88_key_result(x, "mollic_chroma", FALSE, pg))
  mo <- .f88_status(.f88_hz_dark_a(x, umbric = FALSE))
  a <- .f88_a_run(x)
  if (isFALSE(mo) || is.null(a))
    return(.f88_key_result(x, "mollic_chroma", FALSE, pg, notes = "no mollic A"))
  t0 <- x$top[a$first]
  cm <- .f88_colours(x)$cm
  ok <- if (!is.null(max)) .f88_cmp(cm, "<=", max) else .f88_cmp(cm, ">", gt)
  sel <- !x$rock & !is.na(x$top) & !is.na(x$bot) & x$bot > t0 & x$top < t0 + depth
  v <- ok[sel]
  # Chernozems (max): every layer of the upper 15 cm; Kastanozems (gt): any
  # layer, the exact complement (Hugo, 2026-11-09)
  ch <- if (!is.null(max)) {
    if (any(v %in% FALSE)) FALSE else if (length(v) && all(v %in% TRUE)) TRUE else NA
  } else {
    if (any(v %in% TRUE)) TRUE else if (length(v) && all(v %in% FALSE)) FALSE else NA
  }
  value <- .fao_and(mo, ch)
  .f88_key_result(x, "mollic_chroma", value, pg, layers = which(sel),
                  missing = c(if (is.na(ch)) "munsell_chroma_moist", if (is.na(mo)) .f88_hz_dark_a(x, FALSE)$missing),
                  evidence = list(mollic_a = mo, chroma = ch, max = max, gt = gt, depth = depth))
}

# Uncoated silt and sand grains on structural ped surfaces (the Greyzems,
# p. 83), in a layer starting within 125 cm (p. 42): bleached_ped_coatings
# as recorded; else uncoated_grains_pct above 0, flagged; else absent (a
# field observation).
uncoated_grains_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "83"
  if (!x$n) return(.f88_key_result(x, "uncoated_grains", FALSE, pg))
  b <- .f88_lgl(x, "bleached_ped_coatings")
  ug <- .f88_num(x, "uncoated_grains_pct")
  use <- is.na(b) & !is.na(ug)
  v <- ifelse(!is.na(b), b, ifelse(use, ug > 0, FALSE))
  v[x$rock] <- FALSE
  sel <- !is.na(x$top) & x$top <= 125
  hit <- which(v %in% TRUE & sel)
  .f88_key_result(x, "uncoated_grains", length(hit) > 0L, pg, layers = hit,
                  flags = c(if (any(use[hit])) "uncoated_grains_pct_for_bleached_coatings",
                            if (!length(hit) && all(is.na(b) & is.na(ug))) "bleached_ped_coatings_not_recorded_absent"))
}

# Base saturation (NH4OAc) of `min` % or more throughout `top`-`bottom` cm
# (the Phaeozems, "throughout the upper 125 cm", p. 84), every mineral layer
# read; H and O layers are not read, flagged where present (soilKey's
# reading); a description that stops above the base leaves it undecided.
base_saturation_fao88 <- function(pedon, min = 50, top = 0, bottom = 125) {
  x <- .f88_ctx(pedon)
  pg <- "84"
  if (!x$n) return(.f88_key_result(x, "base_saturation", FALSE, pg))
  bs <- .f88_bs(x)
  org <- !is.na(x$master) & grepl("^(H|O)", x$master)
  w <- .fao_in_window(x$h, .f88_cmp(bs$value, ">=", min), top, bottom, "throughout", subset = !org)
  sel <- w$layers %||% integer(0)
  .f88_key_result(x, "base_saturation", w$value, pg, layers = sel,
                  missing = c(w$missing, if (is.na(w$value)) "bs_pct"),
                  flags = c(w$flags, .f88_flags(bs$flags), if (any(org)) "organic_layers_not_read_for_base_saturation"),
                  notes = w$note, evidence = list(min = min, window = c(top, bottom)))
}

# Plinthosols (p. 81): a horizon 15 cm or more thick with 25 % plinthite or
# more (plinthite_fao88()) within 50 cm; or within 125 cm where it lies
# below an albic E, or below a layer with stagnic properties starting within
# 50 cm, or below a layer with gleyic or stagnic properties starting within
# 100 cm (ch. VI p. 60; Hugo, 2026-11-09). "Within" by the rule of
# 2026-11-09.
plinthosols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "81"
  if (!x$n) return(.f88_key_result(x, "plinthosols_gate", FALSE, pg))
  pl <- plinthite_fao88(pedon, min_pct = 25, min_thickness_cm = 15)
  pv <- .f88_values(pl, x$n)
  # plinthite is a field feature: none below the deepest layer described
  # (Hugo, 2026-11-12; 0.9.405)
  a <- .fao_within(x$h, pv, 50, field = TRUE)
  runs <- .f88_run_list(x, !(pv %in% FALSE))
  ae <- .f88_member(x, .f88_hz_albic_e(x)$units)
  sg <- .f88_stagnic_v(x)$value
  gv <- .f88_gleyic_v(x)$value
  deep <- rep(FALSE, x$n)
  for (r in runs) {
    above <- which(!is.na(x$bot) & x$bot <= r$top + 0.5)
    e_above <- .f88_any(ae[above])
    s_above <- .f88_any(sg[above[!is.na(x$top[above]) & x$top[above] <= 50]])
    # gleyic or stagnic properties in a horizon above the plinthite, within
    # 100 cm (ch. VI p. 60); the mottling of the plinthite itself does not
    # count (Hugo, 2026-11-09)
    w100 <- above[!is.na(x$top[above]) & x$top[above] <= 100]
    g_above <- .f88_any(.f88_or(gv[w100], sg[w100]))
    if (!length(above)) { e_above <- FALSE; s_above <- FALSE; g_above <- FALSE }
    if (!length(w100)) g_above <- FALSE
    cond <- .fao_or(e_above, s_above, g_above)
    deep[r$layers] <- .f88_and(pv[r$layers], cond)
  }
  b <- .fao_within(x$h, deep, 125, field = TRUE)
  value <- .fao_or(a$value, b$value)
  .f88_key_result(x, "plinthosols_gate", value, pg,
                  layers = c(a$layers, b$layers),
                  missing = unique(c(pl$missing, a$missing, b$missing)),
                  flags = c(pl$evidence$flags, a$flags, b$flags),
                  evidence = list(within_50 = a$value, within_125_under_e_stagnic_or_gleyic = b$value,
                                  gleyic_or_stagnic_above_within_100 = any(gv %in% TRUE)))
}

# Planosols (p. 82): an E horizon (a layer designated E, or an albic E)
# with stagnic properties in at least part of it, abruptly over a slowly
# permeable horizon within 125 cm. The slowly permeable horizon is the layer
# right below the E with an abrupt textural change (p. 34), or a fragipan
# (suffix x) under an abrupt or clear boundary, flagged, or a measured
# ksat_mm_h below 4 under such a boundary, flagged (default 14; the 4 mm/h
# is soilKey's number). The natric and spodic B are excluded in the key file.
planosols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "82"
  if (!x$n) return(.f88_key_result(x, "planosols_gate", FALSE, pg))
  ae <- .f88_member(x, .f88_hz_albic_e(x)$units)
  is_e <- (!is.na(x$master) & grepl("^E", x$master)) | (ae %in% TRUE)
  is_e[x$rock] <- FALSE
  sg <- .f88_stagnic_v(x)$value
  ab <- .f88_abrupt_v(x)$value
  sharp <- .fao_boundary_sharp(x$h)$value
  ks <- .f88_num(x, "ksat_mm_h")
  out <- FALSE; lay <- integer(0); flags <- character(0); miss <- character(0)
  sg_miss <- .f88_stagnic_v(x)$missing; ab_miss <- .f88_abrupt_v(x)$missing
  for (r in .f88_run_list(x, is_e)) {
    k <- max(r$layers) + 1L
    if (k > x$n || x$rock[k] || is.na(x$top[k]) || x$top[k] > 125) next
    stag <- .f88_any(sg[r$layers])
    frag <- !is.na(x$desg[k]) && grepl("^[A-Z]+(/[A-Z]+)?[a-z0-9]*x", x$desg[k]) && sharp[max(r$layers)]
    kslow <- !is.na(ks[k]) && ks[k] < 4 && sharp[max(r$layers)]
    slow <- .fao_or(ab[k], frag, kslow)
    s <- .fao_and(stag, slow)
    if (isTRUE(s)) {
      out <- TRUE; lay <- c(r$layers, k)
      flags <- c(if (frag && !isTRUE(ab[k])) "fragipan_from_designation", if (kslow && !isTRUE(ab[k])) "ksat_below_4mm_h")
      break
    }
    if (is.na(s)) {
      out <- if (isFALSE(out)) NA else out; lay <- c(lay, r$layers, k)
      # what would decide it: the readers left undecided
      if (is.na(stag)) miss <- c(miss, sg_miss)
      if (is.na(slow)) miss <- c(miss, ab_miss, if (is.na(sharp[max(r$layers)])) "boundary_distinctness")
    }
  }
  .f88_key_result(x, "planosols_gate", out, pg, layers = lay,
                  missing = unique(miss), flags = flags)
}

# Podzoluvisols (p. 85): an argic B whose upper boundary is irregular or
# broken from deep tonguing of the E into it (tonguing_fao88(), p. 41) or
# from iron nodules larger than 2 cm (nodule_size_max_cm) in its upper
# layer or the layer above, their enriched, redder exteriors taken as met,
# flagged (as for the ferric properties, 0.9.383). The boundary topography
# is not required besides (soilKey's reading).
podzoluvisols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "85"
  if (!x$n) return(.f88_key_result(x, "podzoluvisols_gate", FALSE, pg))
  ar <- argic_b_fao88(pedon)
  tg <- tonguing_fao88(pedon, kind = "albic")
  ns <- .f88_num(x, "nodule_size_max_cm")
  L <- .f88_ctx_rows(x, ar)
  nod <- FALSE
  if (length(L)) {
    i <- min(L)
    zone <- c(if (i > 1L) i - 1L, i)
    nod <- any(!is.na(ns[zone]) & ns[zone] > 2)
  }
  value <- .fao_and(ar$passed, .fao_or(tg$passed, nod))
  .f88_key_result(x, "podzoluvisols_gate", value, pg, layers = L,
                  missing = unique(c(ar$missing, tg$missing)),
                  flags = c(tg$evidence$flags, if (nod) "nodule_exteriors_taken_as_met"),
                  evidence = list(argic_b = ar$passed, tonguing = tg$passed, nodules_over_2cm = nod))
}

# Nitisols (p. 86): an argic B; a clay content that does not fall by more
# than 20 % (relative) from its maximum within 150 cm (default 13: no layer
# below the maximum and within 150 cm under 0.8 x the maximum); gradual to
# diffuse boundaries between the A and the B (the A-to-B transition only);
# nitic properties in some subhorizon within 125 cm. A boundary_distinctness
# not recorded leaves the boundaries undecided (v0.9.438, FAO audit E8 and
# R11 (a), Hugo 2026-11-24: a boundary not recorded stays undecided, his
# general rule; up to 0.9.437 it was absent, as the boundaries of
# 2026-11-09, and the Nitisols failed). Only this gate reads it so: the
# abrupt textural change and argic item 6 keep .fao_boundary_sharp().
nitisols_gate_fao88 <- function(pedon) {
  x <- .f88_ctx(pedon)
  pg <- "86"
  if (!x$n) return(.f88_key_result(x, "nitisols_gate", FALSE, pg))
  ar <- argic_b_fao88(pedon)
  L <- .f88_ctx_rows(x, ar)
  if (isFALSE(ar$passed) || !length(L))
    return(.f88_key_result(x, "nitisols_gate", if (is.na(ar$passed)) NA else FALSE, pg,
                           missing = ar$missing, notes = "no argic B"))
  clay <- .f88_num(x, "clay_pct")
  w <- !x$rock & !is.na(x$top) & x$top < 150 & seq_len(x$n) >= min(L)
  cw <- clay[w]
  idx <- which(w)
  dec <- if (anyNA(cw) || !length(cw)) NA else {
    k <- which.max(cw)
    !any(cw[k:length(cw)] < 0.8 * cw[k])
  }
  rtop <- suppressWarnings(min(x$top[x$rock], na.rm = TRUE))
  deepest <- suppressWarnings(max(x$bot[!x$rock], na.rm = TRUE))
  open <- !(is.finite(rtop) && rtop <= 150) && is.finite(deepest) && deepest < 150
  if (isTRUE(dec) && open) dec <- NA
  # the A-to-B transition only: the lower boundary of the last A (or AB)
  # layer, gradual or diffuse and with no abrupt textural change below it
  # (Hugo, 2026-11-09)
  bd <- .field_term(.fao_col(x$h, "boundary_distinctness", "character"))
  a <- .f88_a_run(x)
  zone <- if (is.null(a)) integer(0) else max(a$layers)
  nxt <- zone + 1L
  rec <- !is.na(bd[zone]) & nzchar(bd[zone])
  gd <- ifelse(rec, grepl("gradual|diffuse|difusa", bd[zone]), NA)
  atc <- if (length(zone) && nxt <= x$n) .f88_abrupt_v(x)$value[nxt] else FALSE
  bnd <- if (!length(zone)) FALSE else .fao_and(gd, .f88_not(atc))
  nit <- nitic_properties_fao88(pedon, max_top_cm = 125)
  value <- .fao_and(ar$passed, dec, bnd, nit$passed)
  .f88_key_result(x, "nitisols_gate", value, pg, layers = L,
                  missing = unique(c(ar$missing, if (is.na(dec)) c("clay_pct", "bottom_cm"),
                                     if (is.na(bnd)) "boundary_distinctness", nit$missing)),
                  flags = c(if (open) "description_ends_above_150cm"),
                  evidence = list(argic_b = ar$passed, clay_no_decrease_20pct = dec,
                                  gradual_boundaries = bnd, nitic = nit$passed))
}

# The layers of the argic B for "the B horizon" of the Alisols, Acrisols,
# Luvisols and Lixisols (pp. 87-88; plan section 4.2): the layers of the
# upper argic B (p. 42), starting within `to_cm`, sure ones first.
.f88_argic_layers <- function(x, to_cm = 125) {
  r <- .f88_hz_argic_natric(x, natric = FALSE)
  u <- Filter(function(u) !is.na(u$top) && u$top <= to_cm, r$units)
  if (!length(u)) return(integer(0))
  sure <- Filter(function(z) isTRUE(z$status), u)
  pick <- if (length(sure)) sure else u
  pick <- pick[[which.min(vapply(pick, function(z) z$top, 0))]]
  L <- pick$layers
  L[!is.na(x$top[L]) & x$top[L] <= to_cm]
}

# The CEC (NH4OAc) per kg clay of the argic B (AL, AC, LV, LX), per layer
# of the upper argic B starting within `to_cm` (ch. VI p. 52; Hugo,
# 2026-11-09): `min` or more in every layer, or below `lt` in at least one
# (exact complements).
argic_cec_clay_fao88 <- function(pedon, min = NULL, lt = NULL, to_cm = 125) {
  x <- .f88_ctx(pedon)
  pg <- "87-88"
  if (!x$n) return(.f88_key_result(x, "argic_cec_clay", FALSE, pg))
  L <- .f88_argic_layers(x, to_cm)
  if (!length(L)) return(.f88_key_result(x, "argic_cec_clay", FALSE, pg, notes = "no argic B"))
  cc <- .fao_cec_clay(x$h, "nh4oac", "clay")
  v <- round(cc$value[L], 6)
  # per layer (ch. VI p. 52; Hugo, 2026-11-09): `min` in every layer of the
  # argic B within 125 cm (AL, LV), below `lt` in at least one (AC, LX)
  value <- if (!is.null(min)) .f88_all(v >= min) else .f88_any(v < lt)
  mean_v <- if (anyNA(v)) NA_real_ else mean(v)
  .f88_key_result(x, "argic_cec_clay", value, pg, layers = L,
                  missing = if (is.na(value)) c("cec_cmol", "clay_pct"),
                  flags = .f88_flags(cc$flags, L),
                  evidence = list(cec_per_kg_clay = v, mean = mean_v, min = min, lt = lt))
}

# The base saturation (NH4OAc) of the argic B (AL, AC, LV, LX): below `lt`
# % in at least some part of it within `to_cm` (AL, AC), or `min` % or more
# throughout it to `to_cm` (LV, LX), on the layers of .f88_argic_layers().
argic_bs_fao88 <- function(pedon, lt = NULL, min = NULL, to_cm = 125) {
  x <- .f88_ctx(pedon)
  pg <- "87-88"
  if (!x$n) return(.f88_key_result(x, "argic_bs", FALSE, pg))
  L <- .f88_argic_layers(x, to_cm)
  if (!length(L)) return(.f88_key_result(x, "argic_bs", FALSE, pg, notes = "no argic B"))
  bs <- .f88_bs(x)
  v <- bs$value[L]
  value <- if (!is.null(lt)) .f88_any(.f88_cmp(v, "<", lt)) else .f88_all(.f88_cmp(v, ">=", min))
  .f88_key_result(x, "argic_bs", value, pg, layers = L,
                  missing = if (is.na(value)) "bs_pct",
                  flags = .f88_flags(bs$flags, L),
                  evidence = list(bs = v, lt = lt, min = min))
}


# The uppermost diagnostic B decides (p. 42; Hugo, 2026-11-09): of the
# argic, natric, cambic, spodic and ferralic B starting within 125 cm, the
# gate of a grouping defined by one of them passes only when that B is the
# uppermost one. FALSE when another B surely starts above it, NA when an
# undecided one does; TRUE when none does (the gate itself decides whether
# the B is present).
.F88_B_KINDS <- c("argic_b", "natric_b", "cambic_b", "spodic_b", "ferralic_b")
.f88_b_reader <- function(x, kind) {
  switch(kind,
         argic_b = .f88_hz_argic_natric(x, natric = FALSE),
         natric_b = .f88_hz_argic_natric(x, natric = TRUE),
         cambic_b = .f88_hz_cambic_b(x),
         spodic_b = .f88_hz_spodic_b(x),
         ferralic_b = .f88_hz_ferralic_b(x))
}
.f88_b_units <- function(x, kind) {
  Filter(function(u) !is.na(u$top) && u$top <= 125, .f88_b_reader(x, kind)$units)
}
# The stand-ins a B of `kind` rests on (in 1988 only the spodic B has them:
# spodic_horizon_usda(), then the WRB spodic()).
.f88_b_stand_in <- function(x, kind) {
  si <- as.character(unlist(.f88_b_reader(x, kind)$stand_in %||% character(0)))
  unique(si[!is.na(si) & nzchar(si)])
}
upper_b_fao88 <- function(pedon, kind = .F88_B_KINDS) {
  kind <- match.arg(kind)
  x <- .f88_ctx(pedon)
  pg <- "42"
  if (!x$n) return(.f88_key_result(x, "upper_b", FALSE, pg))
  mine <- .f88_b_units(x, kind)
  if (!length(mine)) return(.f88_key_result(x, "upper_b", TRUE, pg, notes = sprintf("no %s", kind)))
  tops <- function(u, sure) vapply(Filter(function(z) identical(isTRUE(z$status), sure), u), function(z) z$top, 0)
  ts <- tops(mine, TRUE)
  t0 <- if (length(ts)) min(ts) else min(vapply(mine, function(z) z$top, 0))
  above_sure <- character(0); above_und <- character(0)
  for (k in setdiff(.F88_B_KINDS, kind)) {
    u <- .f88_b_units(x, k)
    if (any(tops(u, TRUE) < t0)) above_sure <- c(above_sure, k)
    else if (any(tops(u, FALSE) < t0)) above_und <- c(above_und, k)
  }
  value <- if (length(above_sure)) FALSE else if (length(above_und)) NA else TRUE
  # v0.9.438: the stand-ins of the other B horizons read: when the B is the
  # uppermost, those of every other B (each found absent above it); when
  # another lies above it, those of the ones above, if each rests on one
  others <- setdiff(.F88_B_KINDS, kind)
  si_of <- lapply(others, function(k) .f88_b_stand_in(x, k)); names(si_of) <- others
  si <- if (isTRUE(value)) unlist(si_of, use.names = FALSE)
        else if (isFALSE(value) && all(lengths(si_of[above_sure]) > 0L)) unlist(si_of[above_sure], use.names = FALSE)
        else character(0)
  .f88_key_result(x, "upper_b", value, pg, stand_in = si,
                  missing = if (is.na(value)) "diagnostic_b_above",
                  notes = c(if (length(above_sure)) sprintf("%s lies above the %s and decides (p. 42)", paste(above_sure, collapse = ", "), kind),
                            if (length(above_und)) sprintf("undecided above the %s: %s", kind, paste(above_und, collapse = ", "))),
                  evidence = list(kind = kind, top_cm = t0, above = above_sure, above_undecided = above_und))
}

# Andic properties to 35 cm (the Andosols, p. 79): every layer from the top
# of the mineral soil to 35 cm below it, an O or H on top skipped, flagged
# (Hugo, 2026-11-09).
andic_to_35_fao88 <- function(pedon, depth = 35) {
  x <- .f88_ctx(pedon)
  pg <- "79"
  if (!x$n) return(.f88_key_result(x, "andic_to_35", FALSE, pg))
  org <- .f88_organic_layers(x)$value
  ho <- (!is.na(x$master) & grepl("^(H|O)", x$master)) | (org %in% TRUE)
  m <- which(!ho & !x$rock & !is.na(x$top))[1L]
  if (is.na(m)) return(.f88_key_result(x, "andic_to_35", FALSE, pg, notes = "no mineral soil"))
  m0 <- x$top[m]
  an <- andic_properties_fao88(pedon)
  v <- .f88_values(an, x$n)
  w <- .fao_in_window(x$h, v, m0, m0 + depth, "throughout", subset = !ho)
  .f88_key_result(x, "andic_to_35", w$value, pg, layers = w$layers %||% integer(0),
                  missing = c(w$missing, if (is.na(w$value)) an$missing),
                  flags = c(w$flags, an$evidence$flags, if (m0 > 0) "andic_depth_from_mineral_surface"),
                  evidence = list(mineral_top_cm = m0))
}


# --- the classifier -----------------------------------------------------------------------

#' Classify a pedon in the FAO-Unesco soil legend
#'
#' Keys a \code{\link{PedonRecord}} through the FAO-Unesco legend of the Soil
#' Map of the World. \strong{Experimental}: this release keys the 28 major
#' soil groupings of the Revised Legend (FAO 1988, World Soil Resources
#' Report 60; the text of the ISRIC reprint of 1997, Technical Paper 20),
#' chapter X, pp. 75-89, and their 153 soil units, in the key's order
#' (Histosols, Anthrosols,
#' Leptosols, Vertisols, Fluvisols, Solonchaks, Gleysols, Andosols,
#' Arenosols, Regosols, Podzols, Plinthosols, Ferralsols, Planosols,
#' Solonetz, Greyzems, Chernozems, Kastanozems, Phaeozems, Podzoluvisols,
#' Gypsisols, Calcisols, Nitisols, Alisols, Acrisols, Luvisols, Lixisols,
#' Cambisols), on the 16 diagnostic horizons and 27 diagnostic properties of
#' chapters IV and V read on the data. Under its grouping a soil keys to
#' the first soil unit whose gate passes, in the key's order; the last unit
#' of each grouping is the key's "Other ..." residual (Haplic, Eutric, and
#' the Terric Histosols and Urbic Anthrosols, whose descriptions are shown,
#' not tested). Since v0.9.386 the result also gives the 16 phases of
#' chapter VIII (pp. 67-71) and the texture and slope classes of the map
#' symbol (Appendix 2, p. 107) in \code{$phases}, beside the unit, which
#' they never change. Since v0.9.389, \code{edition = "1974"} keys the
#' Legend of 1974 (FAO-Unesco, Soil Map of the World, Vol. I, Unesco Paris),
#' pp. 43-53: its 26 major soil groups in the key's order (Histosols,
#' Lithosols, Vertisols, Fluvisols, Solonchaks, Gleysols, Andosols,
#' Arenosols, Regosols, Rankers, Rendzinas, Podzols, Ferralsols, Planosols,
#' Solonetz, Greyzems, Chernozems, Kastanozems, Phaeozems, Podzoluvisols,
#' Xerosols, Yermosols, Nitosols, Acrisols, Luvisols, Cambisols) and their
#' 106 soil units (the Lithosols, Rankers and Rendzinas are single units),
#' on the diagnostic horizons and properties of 1974 read on the data; its
#' registry id is \code{fao1974} (\code{\link{classify_fao1974}}). Since
#' v0.9.390 its result gives in \code{$phases} the 12 phases of 1974 (pp.
#' 5-7: stony, lithic, petric, petrocalcic, petrogypsic, petroferric,
#' phreatic, fragipan, duripan, saline, sodic, cerrado) and the texture and
#' slope classes of its map symbol (pp. 4-5), in the same form.
#'
#' The tests are three-valued: a measurement not recorded leaves its
#' criterion undecided, a field observation not recorded is absent. A
#' grouping or unit tested before the assigned one that the data leave
#' undecided makes the result provisional (\code{provisional_because},
#' \code{"major_groups:<code>"} or \code{"units:<code>"}: the candidates).
#' The key has no
#' residual grouping after the Cambisols: a soil that no gate takes is
#' \code{"[Not classified in the FAO-Unesco Revised Legend (1988)]"}, in
#' brackets because the name is soilKey's, with the gates that failed in the
#' warnings; when no gate passes but some are undecided, the name lists them
#' in brackets as the candidates. Depths are read from the soil surface, H
#' and O horizons included. The readings where the text is silent are in
#' \code{system.file("rules", "fao1988", "readings.yaml", package =
#' "soilKey")}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param edition \code{"1988"} (the Revised Legend, default) or
#'   \code{"1974"} (the Legend of 1974).
#' @param rules Optional pre-loaded rule set (\code{load_rules("fao1988")},
#'   or \code{load_rules("fao1974")} with \code{edition = "1974"}).
#' @param on_missing One of \code{"warn"} (default), \code{"silent"},
#'        \code{"error"}.
#' @param gapfill Opt-in within-pedon gap-fill, as in
#'        \code{\link{classify_usda}}.
#' @return A \code{\link{ClassificationResult}} with \code{system_id}
#'   \code{"fao1988"} (\code{"fao1974"} for the Legend of 1974);
#'   \code{name} holds the soil unit as printed ("Haplic
#'   Luvisols") and \code{rsg_or_order} the major soil grouping
#'   ("Luvisols"); \code{levels} has one row per level (\code{major_groups},
#'   \code{units}) with the code ("LV", "LVh"), name, page of the key and
#'   soilKey's Portuguese gloss (\code{name_pt}); the key trace of both
#'   levels and \code{provisional_because}; and \code{phases}, a
#'   \code{data.frame} with one row per phase and one per class of the map
#'   symbol (\code{kind} \code{"phase"}, \code{"texture_class"},
#'   \code{"slope_class"}), its \code{status} (\code{"present"},
#'   \code{"absent"}, \code{"undecided"}, or \code{"not shown"} for a
#'   unit the text excludes), \code{present} and \code{criterion}
#'   (\code{TRUE}, \code{FALSE}, \code{NA}), page, basis, flags and the
#'   attributes that would decide an undecided phase (\code{missing}).
#' @references FAO (1988). FAO/Unesco Soil Map of the World, Revised Legend,
#'   with corrections and updates. World Soil Resources Report 60, FAO,
#'   Rome. Reprinted with updates as Technical Paper 20, ISRIC, Wageningen,
#'   1997.
#' @seealso \code{\link{classify_fao1988}}, \code{\link{classify_fao1974}},
#'   \code{\link{make_fao_example}}, \code{\link{soilkey_systems}}.
#' @examples
#' res <- classify_fao(make_fao_example("LV"), on_missing = "silent")
#' res$name
#' res$rsg_or_order
#' res$levels
#' res$phases[res$phases$status != "absent", c("kind", "code", "name", "status")]
#' classify_fao(make_fao_example("Lc", edition = "1974"), edition = "1974",
#'              on_missing = "silent")$name
#' @export
classify_fao <- function(pedon, edition = c("1988", "1974"), rules = NULL,
                         on_missing = c("warn", "silent", "error"),
                         gapfill = FALSE) {
  edition <- .fao_edition(match.arg(as.character(edition)[1L], c("1988", "1974", "88", "74")))
  on_missing <- match.arg(on_missing)
  # gap-fill once, so that the key and the phases read the same pedon
  if (inherits(pedon, "PedonRecord")) pedon <- .classify_apply_gapfill(pedon, gapfill)
  # v0.9.389: the Legend of 1974 (pp. 43-53), its own registry id fao1974
  if (edition == "1974") {
    res <- .classify_fao1974_impl(pedon, rules = rules, on_missing = on_missing,
                                  gapfill = if (inherits(pedon, "PedonRecord")) FALSE else gapfill)
    # v0.9.390: the phases of 1974 and the classes of its map symbol (pp.
    # 4-7), beside the unit, which they never change (Q25)
    if (inherits(pedon, "PedonRecord")) res$phases <- .fao74_phases(pedon, res)
    return(res)
  }
  res <- .classify_fao1988_impl(pedon, rules = rules, on_missing = on_missing,
                                gapfill = if (inherits(pedon, "PedonRecord")) FALSE else gapfill)
  # v0.9.386: the phases and the classes of the map symbol, beside the unit
  # (ch. VIII, pp. 67-71; Appendix 2, p. 107); they never change it (Q25)
  if (inherits(pedon, "PedonRecord")) res$phases <- .fao88_phases(pedon, res)
  res
}

#' Classify a pedon in the FAO-Unesco Revised Legend (1988)
#'
#' The registry's classifier of \code{fao1988} (aliases \code{fao},
#' \code{fao88}, \code{revised_legend}): \code{classify_fao(pedon, edition =
#' "1988")}. See \code{\link{classify_fao}}.
#'
#' @inheritParams classify_fao
#' @return A \code{\link{ClassificationResult}}, as \code{\link{classify_fao}}.
#' @seealso \code{\link{classify_fao}}, \code{\link{make_fao_example}}.
#' @examples
#' classify_fao1988(make_fao_example("CM"), on_missing = "silent")$name
#' @export
classify_fao1988 <- function(pedon, rules = NULL,
                             on_missing = c("warn", "silent", "error"),
                             gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  classify_fao(pedon, edition = "1988", rules = rules, on_missing = on_missing, gapfill = gapfill)
}

#' Classify a pedon in the FAO-Unesco Legend of 1974
#'
#' The registry's classifier of \code{fao1974} (aliases \code{fao74},
#' \code{fao_unesco_1974}): \code{classify_fao(pedon, edition = "1974")}.
#' Experimental and opt-in. See \code{\link{classify_fao}}.
#'
#' @inheritParams classify_fao
#' @return A \code{\link{ClassificationResult}}, as \code{\link{classify_fao}},
#'   with \code{system_id} \code{"fao1974"}.
#' @references FAO-Unesco (1974). Soil Map of the World 1:5 000 000. Volume
#'   I, Legend. Unesco, Paris.
#' @seealso \code{\link{classify_fao}}, \code{\link{make_fao_example}}.
#' @examples
#' classify_fao1974(make_fao_example("L", edition = "1974"), on_missing = "silent")$name
#' @export
classify_fao1974 <- function(pedon, rules = NULL,
                             on_missing = c("warn", "silent", "error"),
                             gapfill = FALSE) {
  on_missing <- match.arg(on_missing)
  classify_fao(pedon, edition = "1974", rules = rules, on_missing = on_missing, gapfill = gapfill)
}

.FAO88_NOT_CLASSIFIED <- "[Not classified in the FAO-Unesco Revised Legend (1988)]"


# --- the evidence grade and the ambiguities of both editions ------------------------------
#
# v0.9.435 (Hugo's decision G1 (a) of the FAO audit, 2026-11-24): the rule
# of the USDA key since 0.9.415. A grouping (group) or unit tested before the
# one assigned whose result is NA joins $ambiguities with its level
# ("major_groups" or "units"); a name reached past such a test holds only if
# it fails, so it is inferred by elimination and its evidence grade falls
# from A or B to C. A name whose tests rest on a USDA or WRB reader standing
# in for an FAO criterion the data leave undecided (a result whose evidence
# names a stand_in, or carries lower_grade) has grade C at most too, as the
# readings of both legends say a stand-in is a lower grade. Up to 0.9.434
# the grade came from the provenance of the data alone (every FAO result
# was A) and only the undecided groupings with a missing attribute reached
# $ambiguities. No name changes.

.FAO_COMBINATORS <- c("all_of", "any_of", "none_of")

# The stand-ins a passed (or, nested under none_of, a failed) block of tests
# rests on. Of the results of a block `combinator` whose outcome is `passed`,
# those that decided it: every one of an all_of that passed or of a none_of
# that passed (each is needed, so a stand-in behind any of them counts), and
# of an any_of that passed (or an all_of / none_of that failed) the ones that
# alone would decide it, which count only when every one of them rests on a
# stand-in. Nested blocks are followed. Each stand-in as "<fn>()"; a result
# marked lower_grade without a name as "<test>() (lower grade)".
.fao_rests_on <- function(results, combinator, passed) {
  if (!is.list(results) || length(passed) != 1L || is.na(passed)) return(character(0))
  st <- vapply(results, function(r) {
    p <- if (is.list(r)) r$passed
    if (length(p) == 1L) as.logical(p) else NA
  }, NA)
  every <- (combinator %in% c("all_of", "none_of")) == passed
  keep <- if (every) rep(TRUE, length(st))
          else if (combinator == "any_of") st %in% TRUE
          else if (combinator == "all_of") st %in% FALSE
          else st %in% TRUE
  each <- lapply(results[keep], function(r) {
    if (!is.list(r)) return(character(0))
    tn <- as.character(r$test_name %||% "")[1L]
    if (tn %in% .FAO_COMBINATORS) return(.fao_rests_on(r$evidence, tn, r$passed))
    ev <- r$evidence
    if (!is.list(ev)) return(character(0))
    si <- as.character(unlist(ev$stand_in %||% character(0)))
    si <- si[!is.na(si) & nzchar(si)]
    if (length(si)) paste0(si, "()")
    else if (isTRUE(ev$lower_grade)) sprintf("%s() (lower grade)", tn)
    else character(0)
  })
  if (!every && any(lengths(each) == 0L)) return(character(0))
  unique(unlist(each, use.names = FALSE)) %||% character(0)
}

# The ambiguities, grade and warnings of an FAO result (either edition), from
# its trace: see the note above. `rules` the edition's rule set.
.fao_grade <- function(res, rules, edition) {
  lv <- res$levels
  named <- is.data.frame(lv) && nrow(lv) > 0L
  g <- if (named) lv$code[lv$level == "major_groups"][1L] else NA_character_
  u <- if (named) lv$code[lv$level == "units"][1L] else NA_character_
  traces <- list(major_groups = res$trace$major_groups, units = res$trace$units)
  assigned <- list(major_groups = if (!is.na(g)) g, units = if (!is.na(u)) u)
  und <- .usda_undecided_by_level(traces, assigned)
  # v0.9.499 (Hugo, 2026-12-09, item 8): the engine's entry for a level that
  # stops with no class and nothing undecided is kept
  res$ambiguities <- c(und$ambiguities, .hier_stop_ambiguities(res))
  if (is.na(g)) {
    # v0.9.441 (G1, the follow-up of the FAO audit): no major soil group(ing)
    # passed. With candidates left undecided the result is no firm answer
    # either way (one of them, or not classified, by what the missing data
    # would show), so its grade is C at most, as for a name reached past an
    # undecided test; up to 0.9.440 it kept the grade of the data (A). Every
    # gate failed ("not classified", nothing undecided): the key decided
    # every gate on the data, so the grade of the data stands, as it does
    # for a USDA or WRB name reached with no test left undecided.
    cand <- und$by_level$major_groups %||% character(0)
    if (length(cand)) {
      grade <- res$evidence_grade
      if (!is.na(grade) && grade %in% c("A", "B")) grade <- "C"
      res$evidence_grade <- grade
      res$warnings <- c(res$warnings, sprintf(paste0(
        "The evidence grade is at most C: no gate passed and %d were left ",
        "undecided (%s), so the soil keys to one of them or is not classified, ",
        "which the data do not decide. See $ambiguities and $missing_data."),
        length(cand), paste(cand, collapse = ", ")))
    }
    return(res)
  }
  # the stand-ins the assigned grouping and unit rest on
  rests <- function(level, code, taxa) {
    e <- traces[[level]][[code]]
    if (!is.list(e) || !isTRUE(e$passed)) return(character(0))
    t <- Find(function(z) identical(as.character(z$code), code), taxa %||% list())
    comb <- intersect(names(t$tests %||% list()), .FAO_COMBINATORS)[1L]
    if (is.na(comb)) return(character(0))
    .fao_rests_on(e$evidence, comb, TRUE)
  }
  si <- unique(c(rests("major_groups", g, rules$major_groups),
                 if (!is.na(u)) rests("units", u, rules$units[[g]])))
  grade <- res$evidence_grade
  warnings <- res$warnings[!grepl("^Provisional: [0-9]+ class|^The name was reached past [0-9]+ undecided class", res$warnings)]
  if (length(und$before_assigned)) {
    if (!is.na(grade) && grade %in% c("A", "B")) grade <- "C"
    warnings <- c(warnings, sprintf(paste0(
      "The name was reached past %d undecided test(s) (%s): it holds only if ",
      "they fail, so it is inferred by elimination and the evidence grade ",
      "is at most C. See $ambiguities and $missing_data."),
      length(und$before_assigned), paste(und$before_assigned, collapse = ", ")))
  }
  if (length(si)) {
    if (!is.na(grade) && grade %in% c("A", "B")) grade <- "C"
    warnings <- c(warnings, sprintf(paste0(
      "The name rests on a reader of another system standing in for a criterion ",
      "the %s legend leaves undecided on these data (%s): a stand-in is a lower ",
      "grade, so the evidence grade is at most C. See $trace."),
      edition, paste(si, collapse = ", ")))
  }
  res$evidence_grade <- grade
  res$warnings <- warnings
  res
}

.classify_fao1988_impl <- function(pedon, rules = NULL, on_missing = "warn", gapfill = FALSE) {
  rules <- rules %||% load_rules("fao1988")
  res <- classify_hierarchical("fao1988", pedon, rules = rules,
                               on_missing = on_missing, gapfill = gapfill)
  # v0.9.435: undecided tests at both levels in $ambiguities, and the grade
  # of a name reached past them or resting on a stand-in (.fao_grade())
  res <- .fao_grade(res, rules, "1988")
  lv <- res$levels
  tr <- res$trace$major_groups %||% list()
  if (is.data.frame(lv) && nrow(lv)) {
    # the units (v0.9.385) are listed under the code of their grouping
    ent <- lapply(seq_len(nrow(lv)), function(i) {
      lst <- rules[[lv$level[i]]]
      if (i > 1L) lst <- lst[[lv$code[i - 1L]]]
      Find(function(z) identical(as.character(z$code), lv$code[i]), lst)
    })
    lv$name_pt <- vapply(ent, function(e) as.character(e$name_pt %||% NA_character_), "")
    lv$page <- vapply(ent, function(e) as.character(e$page %||% NA_character_), "")
    res$levels <- lv
    return(res)
  }
  # nothing passed: no residual grouping in the key (Q5)
  st <- vapply(tr, function(e) { p <- e$passed; if (length(p) == 1L) as.logical(p) else NA }, NA)
  und <- names(st)[is.na(st)]
  nm <- .F88_GROUPINGS$name[match(und, .F88_GROUPINGS$code)]
  # drop the engine's generic warning; ours says it in the key's terms
  res$warnings <- res$warnings[!grepl("^No class of the major_groups key passed|^Provisional: [0-9]+ class", res$warnings)]
  if (length(und)) {
    res$name <- sprintf("[Undecided in the FAO-Unesco Revised Legend (1988): %s, or not classified]",
                        paste(sprintf("%s %s", und, nm), collapse = ", "))
    res$warnings <- c(res$warnings, sprintf(paste(
      "No major soil grouping passed; the data leave %s undecided (the candidates).",
      "The key has no residual grouping after the Cambisols (Hugo's decision Q5): if they all fail,",
      "the soil is not classified in the 1988 legend."), paste(und, collapse = ", ")))
  } else {
    res$name <- .FAO88_NOT_CLASSIFIED
    res$warnings <- c(res$warnings, sprintf(paste(
      "Not classified: none of the %d gates of the 1988 key passed (%s), and the key has no",
      "residual grouping after the Cambisols (Hugo's decision Q5); see $trace for the test that",
      "failed in each gate."), length(st), paste(names(st), collapse = ", ")))
  }
  res
}


# --- examples ------------------------------------------------------------------------------

#' Example pedons for the FAO-Unesco legend
#'
#' Small synthetic profiles written for the tests and examples, one per
#' major soil grouping and one per soil unit of the Revised Legend (FAO
#' 1988), built from the key's numbers (no profile of the book is copied).
#' A grouping's example keys to its own grouping without an undecided gate
#' before it; a unit's example (built on its grouping's) keys to its own
#' unit without an undecided grouping or unit before it. With
#' \code{near_miss = TRUE}, the same profile with one printed number of its
#' gate crossed (a Luvisol with a base saturation of 45 \% in its lower B, a
#' Histosol with 35 cm of peat, a Lithic Leptosol with its rock at 11 cm),
#' which keys elsewhere; a unit whose gate has no printed number has no near
#' miss. They are not real profiles.
#'
#' @param code The code of a major soil grouping of 1988 ("HS", "AT", "LP",
#'   "VR", "FL", "SC", "GL", "AN", "AR", "RG", "PZ", "PT", "FR", "PL", "SN",
#'   "GR", "CH", "KS", "PH", "PD", "GY", "CL", "NT", "AL", "AC", "LV", "LX",
#'   "CM"), or of one of its 153 soil units ("HSi", "LVx", "CMe" ...); with
#'   \code{edition = "1974"}, of a major soil group of 1974 ("O", "I", "V",
#'   "J", "Z", "G", "T", "Q", "R", "U", "E", "P", "F", "W", "S", "M", "C",
#'   "K", "H", "D", "X", "Y", "N", "A", "L", "B") or of one of its 106 soil
#'   units ("Ox", "Lc", "Be" ...).
#' @param edition \code{"1988"} (default) or \code{"1974"} (since v0.9.389).
#' @param near_miss \code{TRUE} for the near miss of the grouping.
#' @return A \code{\link{PedonRecord}}.
#' @seealso \code{\link{classify_fao}}.
#' @examples
#' p <- make_fao_example("PH")
#' p$horizons[, c("designation", "top_cm", "bottom_cm", "bs_pct")]
#' classify_fao(make_fao_example("LVx"), on_missing = "silent")$name
#' classify_fao(make_fao_example("Fx", edition = "1974"), edition = "1974",
#'              on_missing = "silent")$name
#' @export
make_fao_example <- function(code = "HS", edition = c("1988", "1974"), near_miss = FALSE) {
  code <- as.character(code)[1L]
  edition <- .fao_edition(match.arg(as.character(edition)[1L], c("1988", "1974")))
  if (edition == "1974") return(.fao74_make_example(code, isTRUE(near_miss)))
  if (code %in% .F88_GROUPINGS$code) return(.fao88_example(code, isTRUE(near_miss)))
  if (!code %in% .f88_unit_codes())
    rlang::abort(sprintf(paste("'%s' is not a code of the FAO-Unesco Revised Legend (1988): use a major",
                               "soil grouping (\"LV\") or a soil unit (\"LVx\")."), code))
  if (isTRUE(near_miss) && !code %in% .F88_UNIT_NEAR_MISS)
    rlang::abort(sprintf("The soil unit %s has no printed number in its gate, so no near miss.", code))
  .fao88_unit_example(code, isTRUE(near_miss))
}

# The registry's example function for the app (make_<id>_example).
make_fao1988_example <- function(code, near_miss = FALSE) {
  make_fao_example(code, "1988", near_miss)
}
make_fao1974_example <- function(code, near_miss = FALSE) {
  make_fao_example(code, "1974", near_miss)
}

.fao88_example <- function(code, nm) {
  site <- list(id = paste0("fao1988-", code, if (nm) "-near-miss"), country = "XX",
               designation_system = "fao2006", drainage_class = "well drained",
               parent_material = "granite")
  # what the earlier gates read, so that they are decided: no salts, no
  # gypsum, no carbonate, no coarse fragments, a full base status, no
  # spodic chemistry
  base <- list(ec_dS_m = 0.4, caso4_pct = 0, caco3_pct = 0, coarse_fragments_pct = 0,
               fe_pyro_pct = 0.05, al_pyro_pct = 0.05, fe_dcb_pct = 1.5, al_dcb_pct = 0.3,
               al_ox_pct = 0.1, fe_ox_pct = 0.2, munsell_hue_moist = "10YR",
               structure_grade = "moderate", structure_type = "subangular blocky",
               boundary_distinctness = "clear", ph_h2o = 6.5, na_cmol = 0.1)
  mk <- function(h, s = list()) {
    h <- utils::modifyList(base, h)
    n <- max(lengths(h))
    h <- lapply(h, function(v) if (length(v) == 1L) rep(v, n) else v)
    PedonRecord$new(site = utils::modifyList(site, s), horizons = ensure_horizon_schema(
      data.table::as.data.table(data.frame(h, stringsAsFactors = FALSE))))
  }
  # a loamy soil with an argic B, set per grouping
  argic <- function(cec, bs, bs_low = bs, extra = list()) {
    utils::modifyList(list(
      designation = c("A", "E", "Bt1", "Bt2", "BC"), top_cm = c(0, 15, 35, 70, 110),
      bottom_cm = c(15, 35, 70, 110, 160),
      clay_pct = c(15, 14, 32, 34, 28), silt_pct = c(35, 36, 30, 28, 30), sand_pct = c(50, 50, 38, 38, 42),
      oc_pct = c(1.2, 0.5, 0.4, 0.3, 0.2), cec_cmol = c(8, 6, cec * 0.32, cec * 0.34, cec * 0.28),
      bs_pct = c(bs, bs, bs, bs_low, bs_low), clay_films_amount = c(NA, NA, "common", "common", "few"),
      munsell_value_moist = c(4, 5, 4, 4, 5), munsell_chroma_moist = c(3, 3, 4, 4, 4),
      munsell_value_dry = c(6, 7, 6, 6, 6), munsell_chroma_dry = c(3, 3, 4, 4, 4),
      ph_h2o = if (bs < 50) 5.0 else 6.5), extra)
  }
  switch(code,
    HS = mk(list(
      designation = c("H1", "H2", "Cg"), top_cm = c(0, 25, if (nm) 35 else 45),
      bottom_cm = c(25, if (nm) 35 else 45, 130),
      oc_pct = c(35, 30, 1), clay_pct = c(NA, NA, 30), silt_pct = c(NA, NA, 40), sand_pct = c(NA, NA, 30),
      bulk_density_g_cm3 = c(0.2, 0.25, 1.4), bs_pct = c(40, 40, 60), cec_cmol = c(80, 70, 15),
      munsell_hue_moist = c("10YR", "10YR", "5GY"), munsell_value_moist = c(2, 2, 5),
      munsell_chroma_moist = c(1, 1, 1), ph_h2o = c(4.5, 4.6, 6.0),
      structure_grade = c(NA, NA, "structureless"), structure_type = c(NA, NA, "massive")),
      s = list(drainage_class = "very poorly drained")),
    AT = mk(list(
      designation = c("A", "C", "2Bw", "2C"), top_cm = c(0, 25, if (nm) 45 else 60, 100),
      bottom_cm = c(25, if (nm) 45 else 60, 100, 140),
      layer_origin = c("urban fill", "urban fill", NA, NA), artefacts_pct = c(25, 30, 0, 0),
      clay_pct = c(18, 18, 22, 20), silt_pct = c(40, 40, 40, 40), sand_pct = c(42, 42, 38, 40),
      oc_pct = c(1.5, 0.6, 0.4, 0.2), cec_cmol = c(12, 10, 10, 9), bs_pct = c(80, 80, 75, 75),
      munsell_value_moist = c(4, 4, 4, 5), munsell_chroma_moist = c(2, 2, 5, 4),
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "10YR"),
      structure_grade = c("weak", "structureless", "moderate", "structureless"),
      structure_type = c("granular", "massive", "subangular blocky", "massive"))),
    LP = mk(list(
      designation = c("A", "C", "R"), top_cm = c(0, 15, if (nm) 32 else 28),
      bottom_cm = c(15, if (nm) 32 else 28, 60),
      clay_pct = c(18, 16, NA), silt_pct = c(40, 40, NA), sand_pct = c(42, 44, NA),
      oc_pct = c(1.5, 0.4, NA), cec_cmol = c(12, 9, NA), bs_pct = c(80, 85, NA),
      munsell_value_moist = c(4, 5, NA), munsell_chroma_moist = c(3, 4, NA),
      structure_grade = c("weak", "structureless", NA), structure_type = c("granular", "massive", NA))),
    VR = mk(list(
      designation = c("A", "Bss1", "Bss2", "C"), top_cm = c(0, 20, 60, 110), bottom_cm = c(20, 60, 110, 150),
      clay_pct = c(if (nm) 27 else 45, 50, 52, 48), silt_pct = c(30, 28, 28, 30),
      sand_pct = c(if (nm) 43 else 25, 22, 20, 22),
      oc_pct = c(1.4, 0.8, 0.5, 0.3), cec_cmol = c(40, 42, 44, 40), bs_pct = c(90, 92, 95, 95),
      slickensides = c(NA, "many", "common", NA), cracks_width_cm = c(2, 1.5, NA, NA),
      cracks_depth_cm = c(70, 70, NA, NA), ph_h2o = 7.0,
      munsell_value_moist = c(3, 3, 4, 5), munsell_chroma_moist = c(2, 2, 2, 3),
      structure_grade = c("strong", "strong", "moderate", "weak"),
      structure_type = c("granular", "wedge-shaped", "angular blocky", "massive"))),
    FL = mk(list(
      designation = c("A", "C1", "C2", "C3", "C4"), top_cm = c(0, 15, 40, 70, 100),
      bottom_cm = c(15, 40, 70, 100, 140),
      clay_pct = c(20, 12, 25, 10, 22), silt_pct = c(50, 30, 50, 25, 50), sand_pct = c(30, 58, 25, 65, 28),
      oc_pct = c(1.5, 0.3, if (nm) 0.3 else 0.9, 0.15, if (nm) 0.1 else 0.6),
      stratification_pattern = if (nm) NA else c(NA, "stratified", "stratified", "stratified", "stratified"),
      cec_cmol = c(14, 8, 16, 6, 14), bs_pct = c(85, 85, 90, 90, 90),
      munsell_value_moist = c(4, 5, 4, 5, 4), munsell_chroma_moist = c(3, 4, 3, 4, 3),
      structure_grade = c("weak", "structureless", "structureless", "structureless", "structureless"),
      structure_type = c("granular", "massive", "massive", "single grain", "massive")),
      s = list(parent_material = "alluvium")),
    SC = mk(list(
      designation = c("Az", "Bw", "C"), top_cm = c(0, 20, 60), bottom_cm = c(20, 60, 130),
      ec_dS_m = c(if (nm) 14 else 20, 12, 8), clay_pct = c(22, 24, 20), silt_pct = c(45, 45, 45),
      sand_pct = c(33, 31, 35), oc_pct = c(0.8, 0.4, 0.2), cec_cmol = c(15, 16, 14),
      bs_pct = c(100, 100, 100), ph_h2o = c(8.0, 8.0, 8.1),
      munsell_value_moist = c(5, 5, 6), munsell_chroma_moist = c(3, 5, 4),
      munsell_hue_moist = c("10YR", "7.5YR", "10YR"),
      structure_grade = c("weak", "moderate", "structureless"),
      structure_type = c("platy", "subangular blocky", "massive"))),
    GL = mk(list(
      designation = c("A", "Bw", "Cg"), top_cm = c(0, 20, if (nm) 55 else 45),
      bottom_cm = c(20, if (nm) 55 else 45, 130),
      clay_pct = c(25, 28, 30), silt_pct = c(45, 42, 40), sand_pct = c(30, 30, 30),
      oc_pct = c(1.5, 0.5, 0.3), cec_cmol = c(18, 18, 19), bs_pct = c(70, 70, 75),
      munsell_hue_moist = c("10YR", "7.5YR", "5GY"), munsell_value_moist = c(4, 4, 5),
      munsell_chroma_moist = c(2, 5, 1),
      structure_grade = c("weak", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"))),
    AN = mk(list(
      designation = c("A", "Bw", "C"), top_cm = c(0, 25, if (nm) 30 else 60),
      bottom_cm = c(25, if (nm) 30 else 60, 130),
      clay_pct = c(15, 14, 10), silt_pct = c(45, 45, 40), sand_pct = c(40, 41, 50),
      oc_pct = c(6, 2, 0.5), al_ox_pct = c(3, 3, if (nm) 0.3 else 2.5),
      fe_ox_pct = c(1.5, 1.5, if (nm) 0.2 else 1.2), bulk_density_g_cm3 = c(0.7, 0.75, if (nm) 1.2 else 0.8),
      phosphate_retention_pct = c(92, 90, if (nm) 20 else 88), volcanic_glass_pct = c(10, 10, if (nm) 2 else 10), cec_cmol = c(30, 25, 15), bs_pct = c(30, 25, 25),
      ph_h2o = 5.5, munsell_value_moist = c(2, 3, 4), munsell_chroma_moist = c(2, 3, 4),
      munsell_value_dry = c(3, 4, 5), munsell_chroma_dry = c(2, 3, 4),
      structure_grade = c("moderate", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive")),
      s = list(parent_material = "volcanic ash")),
    AR = mk(list(
      designation = c("A", "C1", "C2"), top_cm = c(0, 20, 80), bottom_cm = c(20, 80, 150),
      clay_pct = c(4, 3, if (nm) 12 else 3), silt_pct = c(6, 5, if (nm) 18 else 4),
      sand_pct = c(90, 92, if (nm) 70 else 93),
      oc_pct = c(0.6, 0.2, 0.1), cec_cmol = c(3, 2, 2), bs_pct = c(60, 60, 60),
      munsell_value_moist = c(4, 5, 6), munsell_chroma_moist = c(3, 4, 4),
      structure_grade = c("weak", "structureless", "structureless"),
      structure_type = c("granular", "single grain", "single grain"))),
    RG = mk(list(
      designation = c("A", "C1", "C2"), top_cm = c(0, 15, 60), bottom_cm = c(15, 60, 130),
      clay_pct = c(18, 18, 17), silt_pct = c(40, 40, 40), sand_pct = c(42, 42, 43),
      oc_pct = c(0.9, 0.3, 0.2), cec_cmol = c(10, 9, 9), bs_pct = c(80, 85, 85),
      caco3_pct = c(0, 3, 4), carbonate_soft_pct = c(0, if (nm) 6 else 1, if (nm) 6 else 1),
      ph_h2o = c(7.0, 7.8, 8.0),
      munsell_value_moist = c(4, 5, 5), munsell_chroma_moist = c(3, 4, 4),
      structure_grade = c("weak", "structureless", "structureless"),
      structure_type = c("granular", "massive", "massive"))),
    PZ = mk(list(
      designation = c("A", "E", "Bhs", "Bs", "C"), top_cm = c(0, 10, 30, 45, 80),
      bottom_cm = c(10, 30, 45, 80, 130),
      clay_pct = c(4, 3, 6, 5, 3), silt_pct = c(8, 7, 8, 8, 5), sand_pct = c(88, 90, 86, 87, 92),
      oc_pct = c(2, 0.4, 2.5, 1.0, 0.2), fe_pyro_pct = c(0.05, 0.02, 0.8, 0.6, 0.05),
      al_pyro_pct = c(0.05, 0.02, 0.8, 0.6, 0.05), fe_dcb_pct = c(0.2, 0.1, 1.0, 0.8, 0.2),
      al_dcb_pct = c(0.1, 0.05, 0.8, 0.6, 0.1),
      cec_ph82_cmol = c(8, 1, if (nm) 0.2 else 6, if (nm) 0.15 else 3, 0.5),
      cec_cmol = c(6, 1, 5, 3, 0.5), bs_pct = c(20, 15, 10, 15, 20), ph_h2o = c(4.2, 4.3, 4.5, 4.8, 5.0),
      munsell_hue_moist = c("10YR", "10YR", "5YR", "7.5YR", "10YR"),
      munsell_value_moist = c(3, 6, 3, 4, 6), munsell_chroma_moist = c(1, 2, 3, 6, 4),
      munsell_value_dry = c(4, 7, 4, 5, 7), munsell_chroma_dry = c(1, 2, 3, 6, 4),
      structure_grade = c("weak", "structureless", "weak", "weak", "structureless"),
      structure_type = c("granular", "single grain", "subangular blocky", "subangular blocky", "single grain"))),
    PT = mk(list(
      designation = c("A", "Bv1", "Bv2", "C"), top_cm = c(0, 20, 50, 100), bottom_cm = c(20, 50, 100, 150),
      clay_pct = c(25, 35, 38, 35), silt_pct = c(25, 20, 18, 20), sand_pct = c(50, 45, 44, 45),
      oc_pct = c(1.5, 0.5, 0.3, 0.2), plinthite_pct = c(0, if (nm) 20 else 35, if (nm) 20 else 40, 10),
      cec_cmol = c(6, 6, 6, 5), bs_pct = c(30, 25, 20, 20), ph_h2o = 5.0,
      munsell_hue_moist = c("10YR", "2.5YR", "2.5YR", "5YR"), munsell_value_moist = c(4, 5, 5, 5),
      munsell_chroma_moist = c(3, 6, 6, 6), mottle_colors = c(NA, "10R 4/8", "10R 4/8", NA),
      redoximorphic_features_pct = c(0, 35, 40, 10),
      structure_grade = c("weak", "weak", "structureless", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive", "massive"))),
    FR = mk(list(
      designation = c("A", "Bo1", "Bo2", "Bo3"), top_cm = c(0, 20, 60, 110), bottom_cm = c(20, 60, 110, 180),
      clay_pct = c(45, 55, 58, 58), silt_pct = c(8, 7, 6, 6), sand_pct = c(47, 38, 36, 36),
      oc_pct = c(2, 0.8, 0.5, 0.3), cec_cmol = c(8, if (nm) 9.6 else 6, if (nm) 10 else 5.5, if (nm) 10 else 5),
      bs_pct = c(20, 15, 12, 10), exch_acidity_kcl_cmol = c(1, if (nm) 2 else 0.8, if (nm) 2 else 0.6, if (nm) 2 else 0.5),
      ca_cmol = c(1, if (nm) 4 else 0.5, if (nm) 4 else 0.4, if (nm) 4 else 0.3),
      mg_cmol = c(0.4, if (nm) 1.5 else 0.3, if (nm) 1.5 else 0.2, if (nm) 1.5 else 0.2), k_cmol = c(0.1, 0.1, 0.1, 0.1),
      na_cmol = c(0.02, 0.02, 0.02, 0.02),
      weatherable_minerals_pct = 1, water_dispersible_clay_pct = c(20, 2, 1, 1), rock_structure_pct = 0,
      ph_h2o = 4.8, munsell_hue_moist = c("5YR", "2.5YR", "2.5YR", "2.5YR"),
      munsell_value_moist = c(3, 3, 3, 3), munsell_chroma_moist = c(3, 6, 6, 6),
      boundary_distinctness = c("clear", "diffuse", "diffuse", NA),
      structure_grade = c("moderate", "weak", "weak", "weak"),
      structure_type = c("granular", "granular", "granular", "granular"))),
    PL = mk(list(
      designation = c("A", "Eg", "Btg", "C"), top_cm = c(0, 15, 40, 90), bottom_cm = c(15, 40, 90, 140),
      clay_pct = c(15, 12, if (nm) 22 else 40, 30), silt_pct = c(40, 40, 30, 35), sand_pct = c(45, 48, if (nm) 48 else 30, 35),
      oc_pct = c(1.2, 0.4, 0.4, 0.2), cec_cmol = c(8, 5, if (nm) 7 else 14, 10), bs_pct = c(60, 55, 70, 75),
      munsell_hue_moist = c("10YR", "10YR", "10YR", "10YR"), munsell_value_moist = c(4, 6, 5, 5),
      munsell_chroma_moist = c(2, 1, 2, 3), munsell_value_dry = c(5, 7, 6, 6), munsell_chroma_dry = c(2, 1, 2, 3),
      mottle_colors = c(NA, "7.5YR 5/6", "7.5YR 5/8", NA), redoximorphic_features_pct = c(0, 10, 15, 0),
      clay_films_amount = c(NA, NA, "common", NA), rh_value = c(NA, 17, NA, NA),
      boundary_distinctness = c("clear", "abrupt", "gradual", NA),
      structure_grade = c("weak", "weak", "strong", "structureless"),
      structure_type = c("granular", "platy", "prismatic", "massive"))),
    SN = mk(list(
      designation = c("A", "E", "Btn", "BCn", "C"), top_cm = c(0, 10, 20, 60, 100),
      bottom_cm = c(10, 20, 60, 100, 140),
      clay_pct = c(15, 13, 35, 30, 25), silt_pct = c(40, 42, 35, 38, 40), sand_pct = c(45, 45, 30, 32, 35),
      oc_pct = c(1.5, 0.6, 0.6, 0.3, 0.2), cec_cmol = c(10, 8, 20, 18, 15), bs_pct = c(80, 85, 100, 100, 100),
      esp_pct = c(3, 5, if (nm) 14 else 25, if (nm) 12 else 20, 15), ph_h2o = c(7.0, 7.5, 8.8, 9.0, 8.8),
      clay_films_amount = c(NA, NA, "common", "few", NA),
      munsell_value_moist = c(4, 5, 4, 5, 5), munsell_chroma_moist = c(2, 2, 3, 3, 4),
      structure_grade = c("weak", "weak", "strong", "moderate", "structureless"),
      structure_type = c("granular", "platy", "columnar", "prismatic", "massive"))),
    GR = mk(list(
      designation = c("Ah1", "Ah2", "Bt", "BC", "C"), top_cm = c(0, 15, 35, 80, 110),
      bottom_cm = c(15, 35, 80, 110, 150),
      clay_pct = c(20, 21, 32, 28, 24), silt_pct = c(55, 55, 48, 50, 52), sand_pct = c(25, 24, 20, 22, 24),
      oc_pct = c(3.5, 2, 0.6, 0.4, 0.2), cec_cmol = c(30, 26, 26, 22, 18), bs_pct = c(75, 70, 70, 75, 80),
      bleached_ped_coatings = c(FALSE, TRUE, TRUE, FALSE, FALSE), clay_films_amount = c(NA, NA, "common", "few", NA),
      munsell_value_moist = c(2, 3, 4, 4, 5), munsell_chroma_moist = c(if (nm) 3 else 1, if (nm) 3 else 2, 3, 3, 4),
      munsell_value_dry = c(4, 5, 6, 6, 6), munsell_chroma_dry = c(2, 2, 3, 3, 4), ph_h2o = 6.2,
      structure_grade = c("strong", "moderate", "moderate", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "subangular blocky", "massive"))),
    CH = mk(list(
      designation = c("Ah1", "Ah2", "Bk", "Ck"), top_cm = c(0, 25, 50, 90), bottom_cm = c(25, 50, 90, 150),
      clay_pct = c(25, 25, 24, 22), silt_pct = c(55, 55, 56, 58), sand_pct = c(20, 20, 20, 20),
      oc_pct = c(3, 1.8, 0.6, 0.3), cec_cmol = c(35, 30, 24, 20), bs_pct = c(95, 98, 100, 100),
      caco3_pct = c(0, 1, 22, 12), ph_h2o = c(7.0, 7.3, 8.0, 8.2),
      munsell_value_moist = c(2, 3, 5, 6), munsell_chroma_moist = c(if (nm) 3 else 1, if (nm) 3 else 2, 3, 3),
      munsell_value_dry = c(4, 5, 7, 7), munsell_chroma_dry = c(2, 2, 3, 3),
      structure_grade = c("strong", "moderate", "weak", "structureless"),
      structure_type = c("granular", "granular", "subangular blocky", "massive"))),
    KS = mk(list(
      designation = c("Ah1", "Ah2", "Bk", "Ck"), top_cm = c(0, 20, 40, 90), bottom_cm = c(20, 40, 90, 150),
      clay_pct = c(22, 22, 22, 20), silt_pct = c(50, 50, 52, 54), sand_pct = c(28, 28, 26, 26),
      oc_pct = c(1.8, 1.0, 0.4, 0.2), cec_cmol = c(25, 22, 18, 15), bs_pct = c(95, 98, 100, 100),
      caco3_pct = c(0, 1, if (nm) 14 else 20, if (nm) 10 else 12), ph_h2o = c(7.2, 7.5, 8.1, 8.3),
      munsell_value_moist = c(3, 3, 5, 6), munsell_chroma_moist = c(3, 3, 3, 4),
      munsell_value_dry = c(5, 5, 7, 7), munsell_chroma_dry = c(3, 3, 3, 4),
      structure_grade = c("moderate", "moderate", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "massive"))),
    PH = mk(list(
      designation = c("Ah1", "Ah2", "Bw", "C"), top_cm = c(0, 20, 40, 90), bottom_cm = c(20, 40, 90, 140),
      clay_pct = c(24, 25, 27, 25), silt_pct = c(45, 45, 43, 45), sand_pct = c(31, 30, 30, 30),
      oc_pct = c(3, 1.8, 0.5, 0.2), cec_cmol = c(28, 25, 20, 17),
      bs_pct = c(70, 65, 60, if (nm) 45 else 60), ph_h2o = 6.0,
      munsell_hue_moist = c("10YR", "10YR", "7.5YR", "10YR"),
      munsell_value_moist = c(2, 3, 4, 5), munsell_chroma_moist = c(2, 2, 5, 4),
      munsell_value_dry = c(4, 5, 6, 6), munsell_chroma_dry = c(2, 2, 5, 4),
      structure_grade = c("strong", "moderate", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "subangular blocky", "massive"))),
    PD = mk(argic(30, 60, extra = list(
      tongue_vol_pct = c(NA, NA, if (nm) 14 else 25, NA, NA), tongue_width_mm = c(NA, NA, 30, NA, NA),
      tongue_depth_cm = c(NA, NA, 30, NA, NA)))),
    GY = mk(list(
      designation = c("A", "By", "C"), top_cm = c(0, 20, 70), bottom_cm = c(20, 70, 130),
      clay_pct = c(18, 15, 14), silt_pct = c(40, 40, 40), sand_pct = c(42, 45, 46),
      oc_pct = c(0.8, 0.3, 0.1), caso4_pct = c(2, if (nm) 4 else 25, if (nm) 2 else 8),
      ec_dS_m = c(2.5, 3, 3), cec_cmol = c(10, 8, 8), bs_pct = c(100, 100, 100), ph_h2o = c(7.5, 7.6, 7.6),
      caco3_pct = c(3, 3, 3),
      munsell_value_moist = c(5, 6, 6), munsell_chroma_moist = c(3, 3, 3),
      structure_grade = c("weak", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"))),
    CL = mk(list(
      designation = c("A", "Bk", "Ck"), top_cm = c(0, 20, 70), bottom_cm = c(20, 70, 130),
      clay_pct = c(20, 20, 18), silt_pct = c(45, 45, 45), sand_pct = c(35, 35, 37),
      oc_pct = c(0.9, 0.4, 0.2), caco3_pct = c(5, if (nm) 14 else 25, if (nm) 12 else 15),
      cec_cmol = c(14, 12, 10), bs_pct = c(100, 100, 100), ph_h2o = c(8.0, 8.2, 8.3),
      munsell_value_moist = c(5, 6, 6), munsell_chroma_moist = c(3, 3, 3),
      structure_grade = c("weak", "weak", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive"))),
    NT = mk(list(
      designation = c("A", "AB", "Bt1", "Bt2", "Bt3"), top_cm = c(0, 15, 30, 70, 120),
      bottom_cm = c(15, 30, 70, 120, 170),
      clay_pct = c(40, 48, 60, 62, if (nm) 45 else 58), silt_pct = c(20, 18, 15, 14, 16),
      sand_pct = c(40, 34, 25, 24, if (nm) 39 else 26),
      oc_pct = c(2, 1.2, 0.6, 0.4, 0.2), cec_cmol = c(12, 12, 12, 12, 11), bs_pct = c(40, 35, 30, 30, 30),
      fe_dcb_pct = 9, fe_ox_pct = c(0.8, 0.7, 0.6, 0.5, 0.4), ph_h2o = 5.2,
      clay_films_amount = c(NA, NA, "many", "many", "common"), pressure_faces = c(NA, NA, "many", "many", "common"),
      boundary_distinctness = c("gradual", "gradual", "diffuse", "diffuse", NA),
      munsell_hue_moist = c("2.5YR", "2.5YR", "10R", "10R", "10R"),
      munsell_value_moist = c(3, 3, 3, 3, 3), munsell_chroma_moist = c(4, 4, 6, 6, 6),
      structure_grade = c("moderate", "strong", "strong", "strong", "moderate"),
      structure_type = c("granular", "angular blocky", "polyhedral", "polyhedral", "polyhedral"))),
    AL = mk(argic(if (nm) 22 else 30, 30)),
    AC = mk(argic(16, if (nm) 55 else 30)),
    LV = mk(argic(30, 60, bs_low = if (nm) 45 else 60)),
    LX = mk(argic(if (nm) 25 else 16, 60)),
    CM = mk(list(
      designation = c("A", "Bw", "C"), top_cm = c(0, 20, if (nm) 34 else 60),
      bottom_cm = c(20, if (nm) 34 else 60, 130),
      clay_pct = c(20, 22, 20), silt_pct = c(40, 40, 40), sand_pct = c(40, 38, 40),
      oc_pct = c(1.2, 0.5, 0.2), cec_cmol = c(12, 12, 11), bs_pct = c(70, 70, 75),
      munsell_hue_moist = c("10YR", "7.5YR", "10YR"),
      munsell_value_moist = c(4, 4, 5), munsell_chroma_moist = c(3, 6, 4),
      structure_grade = c("weak", "moderate", "structureless"),
      structure_type = c("granular", "subangular blocky", "massive")))
  )
}
