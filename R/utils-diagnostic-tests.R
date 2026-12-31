# ================================================================
# Diagnostic sub-tests
#
# These primitives are the atoms of WRB and SiBCS diagnostic functions.
# Each sub-test:
#   - takes a horizons data.table (the canonical schema)
#   - optionally takes candidate_layers to restrict its scope
#   - returns a list with: passed, layers, missing, details, notes
#
# Sub-tests never throw on NA. They return passed = NA when the inputs
# they need are absent for all candidate layers, and report the missing
# attribute names. The diagnostic-level functions (argic, ferralic,
# mollic) aggregate these results and emit DiagnosticResult objects.
# ================================================================


# ---------------------------------------------------------------- helpers ----
#' Internal helper: .subtest_result

#' @noRd
.subtest_result <- function(passed,
                             layers  = integer(0),
                             missing = character(0),
                             details = NULL,
                             notes   = NA_character_,
                             undecided = integer(0)) {
  list(
    passed  = passed,
    layers  = as.integer(layers),
    missing = unique(as.character(missing)),
    details = details,
    notes   = notes,
    undecided = sort(unique(as.integer(undecided)))
  )
}

# v0.9.486: the layers a subtest could not decide for want of data. A
# horizon whose thickness (or other whole-horizon criterion) can be reached
# only with them is undecided, not absent. `undecided` is empty for subtests
# that do not record it yet.
.subtest_possible <- function(t) {
  sort(unique(c(as.integer(t$layers), as.integer(t$undecided))))
}

# v0.9.486: a minimum thickness asked of the layers that meet the other
# criteria, in three values. TRUE when the layers that pass reach it; NA when
# only the layers that pass together with those left undecided reach it
# (missing names the data that would decide them); FALSE otherwise.
.test_minimum_thickness_3v <- function(h, min_cm, strict, possible,
                                       adjoining = TRUE,
                                       missing = character(0)) {
  s <- test_minimum_thickness(h, min_cm = min_cm, candidate_layers = strict,
                              adjoining = adjoining)
  if (isTRUE(s$passed)) return(s)
  # Hard rock (an R or Cr layer) is never part of a horizon: a value left
  # unmeasured there does not make the horizon undecided.
  d <- if ("designation" %in% names(h)) as.character(h$designation) else character(0)
  rock <- which(!is.na(d) & grepl("^[0-9]*(R|Cr)($|[^a-z])", d))
  possible <- setdiff(possible, rock)
  extra <- setdiff(possible, strict)
  if (length(extra) == 0L) return(s)
  p <- test_minimum_thickness(h, min_cm = min_cm, candidate_layers = possible,
                              adjoining = adjoining)
  if (!isTRUE(p$passed)) return(s)
  .subtest_result(passed = NA, layers = integer(0),
                  missing = c(s$missing, missing),
                  details = list(decided = s$details, with_undecided = p$details),
                  undecided = intersect(p$layers, extra))
}
#' Internal helper: .candidate_layers

#' @noRd
.candidate_layers <- function(h, candidate_layers = NULL) {
  if (is.null(candidate_layers)) seq_len(nrow(h))
  else as.integer(candidate_layers)
}

#' Texture predicate: "sandy loam or finer"
#'
#' WRB 2022 (Annex 1) and the USDA texture triangle agree on
#' \code{silt + 2 * clay >= 30} as the boundary between loamy sand and
#' sandy loam. Returns \code{TRUE}/\code{FALSE}/\code{NA}.
#'
#' @param sand,silt,clay Numeric percentages.
#' @noRd
is_sandy_loam_or_finer <- function(sand, silt, clay) {
  # v0.9.494: the limit (silt + 2 clay >= 30) needs no sand, and is met by
  # 15 % clay or 30 % silt alone; a missing silt is 100 - sand - clay. Until
  # now any fraction not recorded left the texture undecided.
  if (!is.na(clay) && clay >= 15) return(TRUE)
  if (!is.na(silt) && silt >= 30) return(TRUE)
  if (is.na(silt) && !is.na(sand) && !is.na(clay))
    silt <- max(0, 100 - sand - clay)
  if (is.na(silt) || is.na(clay)) return(NA)
  silt + 2 * clay >= 30
}

#' Texture predicate: "loamy sand or finer"
#'
#' WRB 2022 Table 8.39 (Annex 1, p. 182): a sand has
#' \code{silt + 1.5 * clay < 15}, so a loamy sand or finer has
#' \code{silt + 1.5 * clay >= 15}. Returns \code{TRUE}/\code{FALSE}/\code{NA}.
#'
#' @noRd
is_loamy_sand_or_finer <- function(sand, silt, clay) {
  # v0.9.499 (Hugo, 2026-12-09, item 3): the limit of Table 8.39 (p. 182) is
  # silt + 1.5 clay >= 15; it was silt + 2 clay >= 15. As for the sandy loam,
  # 10 % clay or 15 % silt meet it alone, and a missing silt is
  # 100 - sand - clay.
  if (!is.na(clay) && clay >= 10) return(TRUE)
  if (!is.na(silt) && silt >= 15) return(TRUE)
  if (is.na(silt) && !is.na(sand) && !is.na(clay))
    silt <- max(0, 100 - sand - clay)
  if (is.na(silt) || is.na(clay)) return(NA)
  silt + 1.5 * clay >= 15
}

# v0.9.416: the texture class of the fine earth as the field records it
# (texture_class_usda), in the USDA class names that the FAO (2006)
# guidelines adopt. Codes and words are both read; the FAO codes CS, LCS and
# CSL are the USDA COS, LCOS and COSL, and HC (heavy clay) is a clay. S is the
# FAO "sand, unspecified" and US the unsorted sand: a sand of no known grade.
.TEXTURE_CLASS_WORDS <- c(
  "sand" = "S", "coarse sand" = "COS", "medium sand" = "MS", "fine sand" = "FS",
  "very fine sand" = "VFS", "unsorted sand" = "US", "sand unsorted" = "US",
  "loamy sand" = "LS", "loamy coarse sand" = "LCOS", "loamy fine sand" = "LFS",
  "loamy very fine sand" = "LVFS", "sandy loam" = "SL", "coarse sandy loam" = "COSL",
  "fine sandy loam" = "FSL", "very fine sandy loam" = "VFSL", "loam" = "L",
  "silt loam" = "SIL", "silt" = "SI", "sandy clay loam" = "SCL", "clay loam" = "CL",
  "silty clay loam" = "SICL", "sandy clay" = "SC", "silty clay" = "SIC",
  "clay" = "C", "heavy clay" = "C")
.TEXTURE_CLASS_CODES <- c("S", "COS", "MS", "FS", "VFS", "US", "LS", "LCOS", "LFS",
                          "LVFS", "SL", "COSL", "FSL", "VFSL", "L", "SIL", "SI",
                          "SCL", "CL", "SICL", "SC", "SIC", "C")
.texture_class_norm <- function(x) {
  x <- as.character(x)
  w <- gsub("[^a-z ]", " ", tolower(x))
  w <- gsub("\\s+", " ", trimws(w))
  out <- unname(.TEXTURE_CLASS_WORDS[w])
  code <- toupper(gsub("[^A-Za-z]", "", x))
  alias <- unname(c(CS = "COS", LCS = "LCOS", CSL = "COSL", HC = "C")[code])
  code <- ifelse(is.na(alias), code, alias)
  fill <- is.na(out) & code %in% .TEXTURE_CLASS_CODES
  out[fill] <- code[fill]
  out
}

#' Texture class readings of a field texture class
#'
#' Reads a texture class of the fine earth (\code{texture_class_usda}: USDA
#' class names or FAO 2006 codes) into the comparisons the keys make, each
#' \code{TRUE}, \code{FALSE} or \code{NA} (class not recorded or not
#' recognised, or a sand of no known grade where the grade decides):
#' \describe{
#'   \item{\code{sandy_loam_or_finer}}{neither a sand nor a loamy sand (WRB
#'     cambic and ferralic horizons).}
#'   \item{\code{loamy_sand_or_finer}}{not a sand (WRB argic and natric
#'     horizons, criterion 1).}
#'   \item{\code{vfs_or_finer}}{very fine sand, loamy very fine sand or finer
#'     (KST 13th ed., cambic horizon, p. 22).}
#'   \item{\code{lfs_or_coarser}}{loamy fine sand or coarser (KST 13th ed.,
#'     Psamments, p. 165): the sands and loamy sands other than very fine
#'     sand and loamy very fine sand.}
#' }
#' The keys read it only where clay and sand are not measured.
#' @param x Character vector of texture classes.
#' @return A data frame with one row per element of \code{x}.
#' @noRd
.texture_class_reading <- function(x) {
  k <- .texture_class_norm(x)
  sandy <- c("S", "COS", "MS", "FS", "VFS", "US", "LS", "LCOS", "LFS", "LVFS")
  coarse_grade <- c("COS", "MS", "FS", "LS", "LCOS", "LFS")
  no_grade <- c("S", "US")
  slf <- ifelse(is.na(k), NA, !k %in% sandy)
  # v0.9.499 (Hugo, 2026-12-09, item 1): loamy sand or finer, the texture of
  # the WRB argic horizon (criterion 1, p. 36): any class but the sands.
  lsf <- ifelse(is.na(k), NA, !k %in% c("S", "COS", "MS", "FS", "VFS", "US"))
  vfs <- ifelse(is.na(k) | k %in% no_grade, NA, !k %in% coarse_grade)
  lfs <- ifelse(is.na(k) | k %in% no_grade, NA, k %in% coarse_grade)
  data.frame(class = k, sandy_loam_or_finer = slf, vfs_or_finer = vfs,
             lfs_or_coarser = lfs, loamy_sand_or_finer = lsf,
             stringsAsFactors = FALSE)
}

# The field texture class of layer i, read only where clay and sand are not
# measured (v0.9.416): NULL otherwise, or when no class is recorded.
.field_texture_fallback <- function(h, i) {
  tc <- h[["texture_class_usda"]]
  if (is.null(tc) || is.na(tc[i])) return(NULL)
  if (!is.na(h$clay_pct[i]) || !is.na(h$sand_pct[i])) return(NULL)
  r <- .texture_class_reading(tc[i])
  if (is.na(r$class)) NULL else r
}

#' CEC per kg clay (cmol_c)
#'
#' \code{cec_cmol * 100 / clay_pct}. Returns \code{NA} when either input is
#' missing or \code{clay_pct <= 0}.
#'
#' @noRd
cec_per_clay <- function(cec_cmol, clay_pct) {
  if (is.na(cec_cmol) || is.na(clay_pct) || clay_pct <= 0) return(NA_real_)
  cec_cmol * 100 / clay_pct
}

#' Effective CEC from sum of bases plus exchangeable Al
#'
#' If any of \code{ca_cmol}, \code{mg_cmol}, \code{k_cmol}, \code{na_cmol},
#' \code{al_cmol} are missing, returns \code{NA}.
#'
#' @noRd
compute_ecec <- function(ca, mg, k, na, al) {
  parts <- c(ca, mg, k, na, al)
  if (any(is.na(parts))) return(NA_real_)
  sum(parts)
}

#' ECEC per kg clay (cmol_c)
#'
#' @noRd
ecec_per_clay <- function(ecec_cmol, clay_pct) {
  if (is.na(ecec_cmol) || is.na(clay_pct) || clay_pct <= 0) return(NA_real_)
  ecec_cmol * 100 / clay_pct
}


# =========================================================== argic sub-tests ====

#' Test the argic / argillic clay-increase criterion
#'
#' Tests every horizon in the profile against the clay-increase rules
#' of either WRB 2022 (default, \code{system = "wrb2022"}) or USDA Soil
#' Taxonomy 13th edition (\code{system = "usda"}). The two systems
#' use the SAME structural rule (three brackets keyed on overlying
#' eluvial clay percent) but DIFFERENT thresholds:
#'
#' \tabular{lll}{
#'   \strong{Eluvial clay} \tab \strong{WRB 2022 argic} \tab \strong{KST 13ed argillic} \cr
#'   \code{< 15\%}     \tab \code{>= +6 pp absolute}    \tab \code{>= +3 pp absolute} \cr
#'   \code{15-X\%}     \tab \code{>= 1.4x ratio} (X=50) \tab \code{>= 1.2x ratio} (X=40) \cr
#'   \code{>= X\%}     \tab \code{>= +20 pp absolute}   \tab \code{>= +8 pp absolute}
#' }
#'
#' KST 13ed thresholds are taken from Chapter 3, "Argillic horizon"
#' (p. 4); WRB 2022 thresholds from Chapter 3.1.3, "Argic horizon"
#' (p. 36). v0.9.26 introduces the per-system switch -- earlier
#' versions used WRB thresholds for both systems, which under-detected
#' the argillic horizon in KSSL profiles where clay increase is in
#' the 1.2-1.4 ratio band or +3 to +6 pp absolute band.
#'
#' Returns the indices of horizons that satisfy as argic candidates.
#'
#' @param h Horizons data.table (canonical schema).
#' @param system One of \code{"wrb2022"} (default) or \code{"usda"}.
#'        Selects the threshold set.
#' @param max_transition_cm v0.9.310. \code{NULL} (default): a layer is
#'        compared with any coarser layer above it. A number (15 for the WRB
#'        2022 argic): criterion 2.a.iii, "if the coarser-textured layer does
#'        not directly overlie the argic horizon, the transitional horizon
#'        between [them] has a thickness of <= 15 cm" (WRB 2022 Ch 3.1.3,
#'        p. 36). A layer is then compared only with the layers above it whose
#'        intervening layers add up to no more than this thickness, leaving out
#'        the layers already accepted and those whose designation has the
#'        suffix t (Bt, 2Btg): they are part of the argic horizon.
#' @param exclude v0.9.310. Logical, one per layer: layers that cannot be part
#'        of the horizon (the WRB argic is a subsurface horizon). They are still
#'        read as coarser-textured or transitional layers.
#' @param lithic_data v0.9.317. With \code{lithic_aware}, also read a lithic
#'        discontinuity from the data (WRB 2022 Ch 3.2.7, p. 76-77, criteria
#'        2.a.iv and 6; \code{.wrb_lithic_discontinuity_above()}): a layer is
#'        not compared with a coarser layer above such a discontinuity
#'        (criterion 2.a.i, p. 36).
#' @param plough_layer v0.9.317. Criterion 2.a.ii (p. 36): "if the
#'        coarser-textured layer directly overlies the argic horizon, its
#'        lowermost sublayer does not form part of a plough layer". A layer
#'        whose nearest layer above, outside the argic horizon, is a plough
#'        layer (Ap) is not compared at all: that Ap is either the coarser
#'        layer directly above or its lowermost sublayer, not a transitional
#'        horizon.
#' @param site v0.9.395. The site of the profile, for the notation declared
#'        in \code{site$designation_system} (\code{.desg_master()}).
#' @return Sub-test result list.
#' @references IUSS Working Group WRB (2022), Chapter 3.1.3, Argic
#'   horizon, criteria 2.a.iii-vi (p. 36); Soil Survey Staff (2022),
#'   Keys to Soil Taxonomy 13th ed., Chapter 3, Argillic horizon (p. 4).
#' @noRd
test_clay_increase_argic <- function(h, system = c("wrb2022", "usda"),
                                     lithic_aware = FALSE,
                                     max_transition_cm = NULL,
                                     exclude = NULL,
                                     lithic_data = FALSE,
                                     plough_layer = FALSE,
                                     site = NULL) {
  system <- match.arg(system)
  # v0.9.220: with lithic_aware = TRUE (the WRB argic), a layer is not compared
  # with a coarser layer of another material (WRB 2022 Ch 3.1.3, criterion
  # 2.a.i: "the coarser-textured layer is not separated from the argic horizon
  # by a lithic discontinuity"), read from the designations' material numbers
  # (Ap over 2Bt). A layer without a designation is compared as before.
  mat <- if (lithic_aware) .desg_material_number(h$designation %||% rep(NA_character_, nrow(h)))
         else rep(NA_integer_, nrow(h))
  if (nrow(h) < 2L) {
    return(.subtest_result(
      passed = FALSE,
      notes  = "Fewer than 2 horizons -- clay increase test inapplicable"
    ))
  }

  candidates <- integer(0)
  details    <- list()
  missing    <- character(0)
  if (is.null(exclude)) exclude <- rep(FALSE, nrow(h))
  # v0.9.310: criterion 2.a.iii. A layer whose designation has the suffix t is
  # part of the argic horizon, not a transitional horizon (Hugo's reading).
  t_desg <- grepl("^[0-9]*[A-Z]+[a-z]*t",
                  as.character(h$designation %||% rep(NA_character_, nrow(h))))
  thick  <- pmax(h$bottom_cm - h$top_cm, 0)
  # v0.9.317: criterion 2.a.i from the data (3.2.7) and criterion 2.a.ii.
  ld <- if (lithic_aware && isTRUE(lithic_data)) .wrb_lithic_discontinuity_above(h)
        else list(at = rep(FALSE, nrow(h)), criterion = rep(NA_character_, nrow(h)))
  plough <- if (isTRUE(plough_layer)) .wrb_plough_layer(h, site = site) else rep(FALSE, nrow(h))

  # v0.9.23: KST 13ed Ch 3 (argillic horizon, p 4) and WRB 2022
  # Ch 3.1.3 (argic horizon, p 36) define the clay-increase test
  # as a comparison of the (illuvial) candidate horizon against the
  # OVERLYING ELUVIAL horizon, NOT against the immediate predecessor.
  # The canonical eluvial reference is the lowest-clay layer
  # ANYWHERE above the candidate (typically the E or A) -- NOT the
  # adjacent layer. The pre-v0.9.23 implementation only compared
  # i vs i-1, which missed gradual clay increases through a thick A
  # / E / Bw / Bt sequence (FEBR Hapludalfs were the obvious fail
  # mode: clay goes 13 -> 15 -> 21 -> 27 -> 31, no two adjacent
  # layers triggered, but the A-to-Bt jump 13 -> 31 is canonical).
  # We now also try a "min-above" reference and a "adjacent" check;
  # if EITHER triggers the candidate is accepted.

  # v0.9.493: a layer whose comparison the data cannot settle (its own clay,
  # or the clay of a layer above that could be the coarser layer, not
  # recorded) leaves the test undecided instead of failed.
  undecided <- integer(0)
  rock <- grepl("^[0-9]*R", as.character(h$designation %||% rep(NA_character_, nrow(h))))
  # organic layers (O, H, or >= 20 % organic carbon) are no coarser-textured
  # layer: a clay not recorded there leaves nothing open
  oc <- h$oc_pct %||% rep(NA_real_, nrow(h))
  organic <- (!is.na(oc) & oc >= 20) |
             grepl("^[OH]", .desg_master(as.character(h$designation %||%
                                                        rep(NA_character_, nrow(h))),
                                          site = site))
  for (i in seq.int(2L, nrow(h))) {
    here <- h$clay_pct[i]
    if (isTRUE(exclude[i]) || rock[i]) next
    if (is.na(here)) {
      missing <- c(missing, "clay_pct")
      undecided <- c(undecided, i)
      next
    }
    above_idx_set <- seq.int(1L, i - 1L)
    if (!is.na(mat[i]))
      above_idx_set <- above_idx_set[is.na(mat[above_idx_set]) |
                                       mat[above_idx_set] == mat[i]]
    # v0.9.317: WRB 2022 Ch 3.1.3 criterion 2.a.i, "not separated from the argic
    # horizon by a lithic discontinuity", with the discontinuity read from the
    # data of each pair of layers in between (Ch 3.2.7, p. 76-77).
    if (any(ld$at[seq_len(i)]) && length(above_idx_set))
      above_idx_set <- above_idx_set[vapply(above_idx_set, function(j)
        !any(ld$at[seq.int(j + 1L, i)]), logical(1))]
    # v0.9.317: criterion 2.a.ii. The nearest layer above that is not part of
    # the argic horizon (accepted layers and t layers are) is a plough layer:
    # it is the coarser-textured layer directly above, or its lowermost
    # sublayer, so the clay increase does not make this layer argic.
    if (any(plough[seq_len(i - 1L)])) {
      outside <- setdiff(seq_len(i - 1L), union(candidates, which(t_desg)))
      if (length(outside) && plough[max(outside)]) {
        details[[as.character(i)]] <- list(here_idx = i, here_clay = here,
          rule = sprintf("plough layer directly above (idx=%d): criterion 2.a.ii",
                         max(outside)),
          passed = FALSE)
        next
      }
    }
    if (!is.null(max_transition_cm) && length(above_idx_set)) {
      in_argic <- union(candidates, which(t_desg))
      gap <- vapply(above_idx_set, function(j) {
        btw <- setdiff(seq_len(i - 1L)[seq_len(i - 1L) > j], in_argic)
        sum(thick[btw], na.rm = TRUE)
      }, numeric(1))
      above_idx_set <- above_idx_set[gap <= max_transition_cm]
    }
    if (!length(above_idx_set)) next
    above_clays   <- h$clay_pct[above_idx_set]
    has_clay      <- !is.na(above_clays)
    if (!any(has_clay)) {
      if (!all(organic[above_idx_set])) {
        missing <- c(missing, "clay_pct")
        undecided <- c(undecided, i)
      }
      next
    }
    # Reference 1: minimum clay above (canonical KST 13ed eluvial-
    # illuvial comparison).
    above_min     <- min(above_clays, na.rm = TRUE)
    above_min_idx <- above_idx_set[has_clay][which.min(above_clays[has_clay])]
    # Reference 2: immediate predecessor (back-compat with WRB
    # adjacent-layer interpretation when a thick eluvial is absent).
    above_adj     <- if ((i - 1L) %in% above_idx_set) h$clay_pct[i - 1L] else NA_real_

    eval_rule <- function(above) {
      if (is.na(above)) return(list(passed = FALSE, rule = "NA above"))
      # Per-system thresholds. WRB 2022 (4th ed Ch 3.1.3 p 36) is
      # stricter; KST 13ed (Ch 3 p 4) is looser by design (USDA
      # argillic includes more profiles than WRB argic).
      if (system == "usda") {
        rule_label <- if (above < 15)      "<15%: +3pp absolute"
                      else if (above < 40) "15 to <40%: ratio >= 1.2"
                      else                 ">=40%: +8pp absolute"
        passed_rule <- if (above < 15)      here - above >= 3
                       else if (above < 40) here / above >= 1.2
                       else                 here - above >= 8
      } else {
        rule_label <- if (above < 15)      "<15%: +6pp absolute"
                      else if (above < 50) "15 to <50%: ratio >= 1.4"
                      else                 ">=50%: +20pp absolute"
        passed_rule <- if (above < 15)      here - above >= 6
                       else if (above < 50) here / above >= 1.4
                       else                 here - above >= 20
      }
      list(passed = passed_rule, rule = rule_label)
    }
    chk_min <- eval_rule(above_min)
    chk_adj <- eval_rule(above_adj)
    rule_passed <- isTRUE(chk_min$passed) || isTRUE(chk_adj$passed)
    rule_label  <- if (isTRUE(chk_min$passed)) sprintf("min-above (idx=%d, clay=%.1f): %s",
                                                          above_min_idx, above_min,
                                                          chk_min$rule)
                   else if (isTRUE(chk_adj$passed)) sprintf("adjacent (idx=%d, clay=%.1f): %s",
                                                              i - 1L, above_adj,
                                                              chk_adj$rule)
                   else sprintf("no rule passed (min=%.1f, adj=%.1f)",
                                  above_min, above_adj %||% NA_real_)

    details[[as.character(i)]] <- list(
      above_min_idx  = above_min_idx,
      above_min_clay = above_min,
      above_adj_clay = above_adj,
      here_idx       = i,
      here_clay      = here,
      rule           = rule_label,
      passed         = rule_passed
    )

    if (rule_passed) candidates <- c(candidates, i)
    else if (!all(has_clay[!organic[above_idx_set]])) {
      # a layer above without clay could be the coarser layer
      missing <- c(missing, "clay_pct")
      undecided <- c(undecided, i)
    }
  }

  passed <- if (length(candidates) > 0L) TRUE
            else if (length(undecided) > 0L) NA
            else FALSE

  out <- .subtest_result(
    passed  = passed,
    layers  = candidates,
    missing = unique(missing),
    details = details
  )
  out$undecided_layers <- undecided
  if (any(ld$at))
    out$lithic_discontinuities <- data.frame(above_layer = which(ld$at),
                                             criterion = ld$criterion[ld$at],
                                             stringsAsFactors = FALSE)
  out
}


#' SiBCS B textural relacao-textural (item h)
#'
#' Implements the verbatim Embrapa (2018) SiBCS Cap 2 p.56 item (h): the
#' total-clay B/A textural ratio, keyed on the A-horizon clay content, computed
#' over the footnote-4 control section. This is the SiBCS-specific PROPORTIONAL
#' clay-increase test, distinct from (and mostly a subset of) the WRB
#' \code{\link{argic}} absolute-increase rule -- it differs only for very sandy
#' A horizons (clay < ~7.5\%), where the ratio test is a smaller absolute jump
#' than argic's +6 pp.
#'
#' Control section (footnote 4): A clay = arithmetic mean of the A
#' horizons; B clay = arithmetic mean of the B horizons (excluding BC)
#' within a window from the top of B equal to 30 cm if the A is < 15 cm thick,
#' or twice the A thickness if the A is \\>= 15 cm thick. Thresholds:
#' ratio \\> 1.50 if A clay \\> 400 g/kg; \\> 1.70 if 150-400 g/kg; \\> 1.80 if
#' \\< 150 g/kg.
#'
#' @param h A horizons \code{data.table} (\code{\link{ensure_horizon_schema}}).
#' @param site v0.9.395. The site of the profile, for the notation declared
#'   in \code{site$designation_system} (\code{.desg_master()}).
#' @return A subtest result list (\code{passed}, \code{layers}, \code{missing},
#'   \code{details}).
#' @noRd
test_ratio_textural_sibcs <- function(h, site = NULL) {
  # v0.9.241: the designations are read by .desg_master() ("IIBt", "(B)21"),
  # and BC is the transitional horizon, not any "c" after a "B" ("Btc").
  desig <- .desg_master(h$designation, site = site)
  has_d <- !is.na(desig)
  a_idx <- which(has_d & grepl("^A", desig))
  b_idx <- which(has_d & grepl("^B", desig) & !grepl("^B/?C", desig))
  if (length(a_idx) == 0L || length(b_idx) == 0L) {
    return(.subtest_result(passed = FALSE,
                           notes = "no A or B horizon for relacao textural"))
  }
  a_thk  <- h$bottom_cm[a_idx] - h$top_cm[a_idx]
  a_clay <- h$clay_pct[a_idx]
  if (all(is.na(a_clay))) return(.subtest_result(passed = FALSE, missing = "clay_pct"))
  # v0.9.241: footnote 4 asks for the "media aritmetica do teor de argila
  # total do horizonte B (excluido o BC)" over the "media de argila total de
  # A"; the means were weighted by the thickness of the sub-horizons.
  a_mean <- mean(a_clay, na.rm = TRUE)
  a_thick_total <- sum(a_thk, na.rm = TRUE)
  # B control section per footnote 4.
  b_top  <- min(h$top_cm[b_idx], na.rm = TRUE)
  window <- if (is.finite(a_thick_total) && a_thick_total >= 15) 2 * a_thick_total else 30
  b_ctrl <- b_idx[!is.na(h$top_cm[b_idx]) & h$top_cm[b_idx] < b_top + window]
  if (length(b_ctrl) == 0L) b_ctrl <- b_idx
  b_clay <- h$clay_pct[b_ctrl]
  if (all(is.na(b_clay))) return(.subtest_result(passed = FALSE, missing = "clay_pct"))
  b_mean <- mean(b_clay, na.rm = TRUE)
  if (is.na(a_mean) || is.na(b_mean) || a_mean <= 0) {
    return(.subtest_result(passed = FALSE, missing = "clay_pct"))
  }
  ratio <- b_mean / a_mean
  thr <- if (a_mean > 40) 1.50 else if (a_mean >= 15) 1.70 else 1.80
  # v0.9.529 (Hugo, 2026-12-31): a ratio exactly on its limit is read as on
  # it (30.6 / 18 is 1.7, not over 1.7); see .LIMIT_EPS
  passed <- .limit_gt(ratio, thr)
  .subtest_result(
    passed = passed,
    layers = if (passed) b_ctrl else integer(0),
    details = list(a_mean_clay = a_mean, b_mean_clay = b_mean, ratio = ratio,
                    threshold = thr, a_thickness_cm = a_thick_total,
                    control_window_cm = window)
  )
}

#' Test minimum horizon thickness
#'
#' For each candidate layer, checks \code{bottom_cm - top_cm >= min_cm}.
#' Used by argic (default 7.5), ferralic (30), mollic (20), and others.
#'
#' With \code{adjoining = TRUE} (v0.9.241) the thickness is that of the
#' horizon: the candidate layers that adjoin (the top of one at the bottom of
#' the one above, or above it) are taken together, and all the layers of a
#' group that reaches \code{min_cm} pass. A diagnostic horizon is described
#' in sub-horizons (B1, B21, B22), and its minimum thickness is asked of the
#' horizon. Used by the SiBCS B latossolico.
#'
#' @param h Horizons data.table.
#' @param min_cm Minimum thickness in cm.
#' @param candidate_layers Integer vector of horizon indices to test.
#'                         If NULL, all layers are tested.
#' @param adjoining \code{FALSE} (default): each layer on its own.
#'   \code{TRUE}: adjoining candidate layers taken together.
#' @noRd
test_minimum_thickness <- function(h, min_cm = 7.5, candidate_layers = NULL,
                                     adjoining = FALSE) {
  cl <- .candidate_layers(h, candidate_layers)
  if (length(cl) == 0L) {
    return(.subtest_result(passed = FALSE, layers = integer(0)))
  }
  if (isTRUE(adjoining)) {
    known <- cl[!is.na(h$top_cm[cl]) & !is.na(h$bottom_cm[cl])]
    missing <- if (length(known) < length(cl)) c("top_cm", "bottom_cm")
               else character(0)
    known <- known[order(h$top_cm[known])]
    passing <- integer(0); details <- list()
    if (length(known) > 0L) {
      group <- cumsum(c(TRUE, h$top_cm[known][-1L] >
                                h$bottom_cm[known][-length(known)]))
      for (g in unique(group)) {
        m <- known[group == g]
        thick <- max(h$bottom_cm[m]) - min(h$top_cm[m])
        ok <- thick >= min_cm
        details[[length(details) + 1L]] <- list(
          layers = m, top = min(h$top_cm[m]), bottom = max(h$bottom_cm[m]),
          thickness = thick, threshold = min_cm, passed = ok)
        if (ok) passing <- c(passing, m)
      }
    }
    passed <- if (length(passing) > 0L) TRUE
              else if (length(details) == 0L && length(missing) > 0L) NA
              else FALSE
    return(.subtest_result(passed = passed, layers = sort(passing),
                           missing = missing, details = details))
  }

  passing <- integer(0)
  missing <- character(0)
  details <- list()

  for (i in cl) {
    top    <- h$top_cm[i]
    bottom <- h$bottom_cm[i]
    if (is.na(top) || is.na(bottom)) {
      missing <- c(missing, "top_cm", "bottom_cm")
      next
    }
    thick  <- bottom - top
    ok     <- thick >= min_cm
    details[[as.character(i)]] <- list(
      idx = i, top = top, bottom = bottom,
      thickness = thick, threshold = min_cm, passed = ok
    )
    if (ok) passing <- c(passing, i)
  }

  passed <- if (length(passing) > 0L) TRUE
            else if (length(details) == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = missing,
    details = details
  )
}

#' Test sandy-loam-or-finer texture (used by argic, ferralic)
#'
#' @param h Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_texture_argic <- function(h, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  if (length(cl) == 0L) {
    return(.subtest_result(passed = FALSE, layers = integer(0)))
  }

  passing <- integer(0)
  missing <- character(0)
  details <- list()
  undecided <- integer(0)

  for (i in cl) {
    s <- is_sandy_loam_or_finer(h$sand_pct[i], h$silt_pct[i], h$clay_pct[i])
    # v0.9.416: with neither clay nor sand measured, the field texture class
    ft <- .field_texture_fallback(h, i)
    if (!is.null(ft)) s <- ft$sandy_loam_or_finer
    details[[as.character(i)]] <- list(
      idx = i, sand = h$sand_pct[i], silt = h$silt_pct[i],
      clay = h$clay_pct[i], result = s
    )
    if (!is.null(ft)) details[[as.character(i)]]$texture_class_usda <- ft$class
    if (is.na(s)) {
      missing <- c(missing, c("sand_pct", "silt_pct", "clay_pct")[
        is.na(c(h$sand_pct[i], h$silt_pct[i], h$clay_pct[i]))])
      undecided <- c(undecided, i)
    } else if (s) {
      passing <- c(passing, i)
    }
  }

  evaluated <- sum(!vapply(details, function(d) is.na(d$result), logical(1)))
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = missing,
    details = details,
    undecided = undecided
  )
}

#' Test loamy-sand-or-finer texture (the WRB 2022 argic horizon)
#'
#' WRB 2022 Ch 3.1.3, criterion 1 (p. 36): "a texture class of loamy sand or
#' finer", the classes of Table 8.39 (p. 182). Read with
#' \code{is_loamy_sand_or_finer()}, or the field texture class where neither
#' clay nor sand is measured.
#' @param h Horizons table.
#' @param candidate_layers Layers to test (all when \code{NULL}).
#' @noRd
test_texture_loamy_sand_or_finer <- function(h, candidate_layers = NULL) {
  # v0.9.499 (Hugo, 2026-12-09, item 1): the WRB argic horizon asks a loamy
  # sand or finer (criterion 1, p. 36); test_texture_argic() asks a sandy loam
  # or finer, which the cambic and ferralic horizons and the other systems
  # keep.
  cl <- .candidate_layers(h, candidate_layers)
  if (length(cl) == 0L) {
    return(.subtest_result(passed = FALSE, layers = integer(0)))
  }
  passing <- integer(0); missing <- character(0); undecided <- integer(0)
  details <- list()
  for (i in cl) {
    s <- is_loamy_sand_or_finer(h$sand_pct[i], h$silt_pct[i], h$clay_pct[i])
    ft <- .field_texture_fallback(h, i)
    if (!is.null(ft)) s <- ft$loamy_sand_or_finer
    details[[as.character(i)]] <- list(
      idx = i, sand = h$sand_pct[i], silt = h$silt_pct[i],
      clay = h$clay_pct[i], result = s)
    if (!is.null(ft)) details[[as.character(i)]]$texture_class_usda <- ft$class
    if (is.na(s)) {
      missing <- c(missing, c("sand_pct", "silt_pct", "clay_pct")[
        is.na(c(h$sand_pct[i], h$silt_pct[i], h$clay_pct[i]))])
      undecided <- c(undecided, i)
    } else if (s) {
      passing <- c(passing, i)
    }
  }
  evaluated <- sum(!vapply(details, function(d) is.na(d$result), logical(1)))
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, missing = missing,
                  details = details, undecided = undecided)
}

# ========================================================= ferralic sub-tests ====

#' Test CEC (1M NH4OAc, pH 7) per kg clay below a threshold
#'
#' Default threshold is 16 cmol_c/kg clay (WRB 2022 ferralic horizon).
#'
#' @section v0.9.212 strict limit:
#' WRB 2022 and SiBCS write these limits as strictly below: "< 16 cmolc kg-1
#' clay" (ferralic, Ch 3.1.10), "< 24" (cohesic, sideralic properties, the
#' Acrisol and Lixisol argic), "menor que 17" (B latossolico, SiBCS Cap 2).
#' The test used to accept a value equal to the limit, so a horizon at
#' exactly 16 was ferralic, and one at exactly 24 was both below 24 (Acrisol,
#' Lixisol) and at or above 24 (Alisol, Luvisol). It is now strict;
#' \code{inclusive = TRUE} gives "or less", which USDA's oxic horizon uses
#' ("16 cmol(+) or less per kg clay", KST 13 Ch 3). Values are compared
#' after rounding to 9 decimals, so floating-point noise in cec * 100 / clay
#' does not move a value across the limit.
#'
#' @section v0.9.69 ECEC fallback (opt-in):
#' Brazilian / SOTERLAC / BDsolos profiles often record the exchange
#' complex as separate Ca, Mg, K, Na, Al cmol values without an
#' explicit "Valor T" CEC column, so \code{cec_cmol} is \code{NA} for
#' the entire profile. With
#' \code{options(soilKey.ferralic_ecec_fallback = TRUE)} the test
#' falls back to the ECEC sum
#' (\code{ca_cmol + mg_cmol + k_cmol + na_cmol + al_cmol}) on layers
#' where \code{cec_cmol} is missing but the components are present.
#' Default is \code{FALSE} (canonical WRB behaviour preserved).
#'
#' Note: ECEC is typically smaller than CEC at acidic pH because it
#' omits H+; using ECEC against the same threshold is therefore
#' conservative (MORE permissive) -- it should not produce false
#' positives, only recover Latossolos that lacked Valor T.
#'
#' @section v0.9.86 engine="aqp" auto-enables the ECEC fallback:
#' \code{soilKey.diagnostic_engine = "aqp"} now auto-enables the
#' v0.9.69 ECEC fallback (the user can still suppress it explicitly
#' by setting \code{soilKey.ferralic_ecec_fallback = FALSE}). The
#' rationale: the aqp engine is the "data-quality-aware" mode,
#' designed for field-described datasets like BDsolos / Redape
#' where Valor T is rarely recorded. Bundling these two opt-ins
#' lifts BDsolos RJ Latossolo recall from 14.9\\% (canonical) to
#' 28.1\\% with no further configuration.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_cmol_per_kg_clay Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @param inclusive \code{FALSE} (default): pass below the limit (WRB,
#'   SiBCS). \code{TRUE}: pass at the limit too (USDA "or less").
#' @noRd
test_cec_per_clay <- function(h, max_cmol_per_kg_clay = 16,
                                candidate_layers = NULL, inclusive = FALSE) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0)
  missing <- character(0)
  details <- list()
  undecided <- integer(0)
  # v0.9.86: engine="aqp" auto-enables the ECEC fallback unless the
  # user explicitly opts out via soilKey.ferralic_ecec_fallback = FALSE.
  ecec_fallback_opt <- getOption("soilKey.ferralic_ecec_fallback", NULL)
  engine_opt        <- getOption("soilKey.diagnostic_engine", "soilkey")
  ecec_fallback <- if (!is.null(ecec_fallback_opt)) {
    isTRUE(ecec_fallback_opt)
  } else {
    identical(engine_opt, "aqp")
  }

  for (i in cl) {
    cec_used <- h$cec_cmol[i]
    cec_source <- "cec_cmol"
    # v0.9.69: ECEC fallback when CEC missing
    if (is.na(cec_used) && ecec_fallback) {
      ecec <- compute_ecec(
        ca = if (!is.null(h$ca_cmol)) h$ca_cmol[i] else NA_real_,
        mg = if (!is.null(h$mg_cmol)) h$mg_cmol[i] else NA_real_,
        k  = if (!is.null(h$k_cmol))  h$k_cmol[i]  else NA_real_,
        na = if (!is.null(h$na_cmol)) h$na_cmol[i] else NA_real_,
        al = if (!is.null(h$al_cmol)) h$al_cmol[i] else NA_real_
      )
      if (!is.na(ecec)) {
        cec_used <- ecec
        cec_source <- "ecec_fallback"
      }
    }
    cpc <- cec_per_clay(cec_used, h$clay_pct[i])
    details[[as.character(i)]] <- list(
      idx = i, cec_cmol = cec_used, clay_pct = h$clay_pct[i],
      cec_per_clay = cpc, threshold = max_cmol_per_kg_clay,
      inclusive = isTRUE(inclusive), cec_source = cec_source
    )
    if (is.na(cpc)) {
      if (is.na(cec_used))           missing <- c(missing, "cec_cmol")
      if (is.na(h$clay_pct[i]))      missing <- c(missing, "clay_pct")
      undecided <- c(undecided, i)
      next
    }
    v  <- round(cpc, 9)
    ok <- if (inclusive) v <= max_cmol_per_kg_clay else v < max_cmol_per_kg_clay
    details[[as.character(i)]]$passed <- ok
    if (ok) passing <- c(passing, i)
  }

  evaluated <- sum(vapply(details, function(d) !is.null(d$passed), logical(1)))
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = missing,
    details = details,
    undecided = undecided
  )
}

#' Test effective CEC (sum of bases + Al) per kg clay <= threshold
#'
#' Default threshold is 12 cmol_c/kg clay (WRB 2022 ferralic horizon). If
#' \code{ecec_cmol} is missing, computes ECEC from \code{ca_cmol +
#' mg_cmol + k_cmol + na_cmol + al_cmol} when those are available.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_cmol_per_kg_clay Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_ecec_per_clay <- function(h, max_cmol_per_kg_clay = 12,
                                 candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0)
  missing <- character(0)
  details <- list()

  for (i in cl) {
    ecec <- h$ecec_cmol[i]
    if (is.na(ecec)) {
      ecec <- compute_ecec(h$ca_cmol[i], h$mg_cmol[i],
                            h$k_cmol[i], h$na_cmol[i], h$al_cmol[i])
    }
    epc <- ecec_per_clay(ecec, h$clay_pct[i])
    details[[as.character(i)]] <- list(
      idx = i, ecec_cmol = ecec, clay_pct = h$clay_pct[i],
      ecec_per_clay = epc, threshold = max_cmol_per_kg_clay
    )
    if (is.na(epc)) {
      if (is.na(ecec)) {
        missing <- c(missing, "ecec_cmol or ca_cmol+mg_cmol+k_cmol+na_cmol+al_cmol")
      }
      if (is.na(h$clay_pct[i])) missing <- c(missing, "clay_pct")
      next
    }
    details[[as.character(i)]]$passed <- epc <= max_cmol_per_kg_clay
    if (epc <= max_cmol_per_kg_clay) passing <- c(passing, i)
  }

  evaluated <- sum(vapply(details, function(d) !is.null(d$passed), logical(1)))
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = missing,
    details = details
  )
}

#' Ferralic minimum thickness >= 30 cm (WRB 2022)
#'
#' Wraps \code{test_minimum_thickness}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_cm Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_ferralic_thickness <- function(h, min_cm = 30, candidate_layers = NULL) {
  test_minimum_thickness(h, min_cm = min_cm,
                          candidate_layers = candidate_layers)
}

#' Ferralic texture: sandy loam or finer (same predicate as argic)
#'
#' @section v0.9.70 morphological fallback (opt-in):
#' Many BDsolos / SOTERLAC profiles do not record \code{clay_pct},
#' \code{silt_pct}, \code{sand_pct} on the deep B horizon -- only on
#' the topsoil. The strict texture test then returns \code{NA}, and
#' \code{ferralic()} cascades to NA, blocking Latossolos detection.
#'
#' With \code{options(soilKey.ferralic_texture_morphological_fallback = TRUE)}
#' \code{test_ferralic_texture()} accepts a layer as ferralic-textured
#' when the canonical numeric test is NA \emph{and} the layer
#' satisfies \emph{both}:
#'   \enumerate{
#'     \item designation matches \code{Bw|Bo|Boi} (deeply weathered
#'           B-horizon morphology), and
#'     \item \code{top_cm > 20} (subsoil, not topsoil).
#'   }
#' This is a conservative morphological inference: a Bw / Bo
#' designation in a subsoil context strongly implies tropical
#' deep-weathering, which in turn implies sandy-loam-or-finer
#' texture in 95\\%+ of Brazilian Latossolos. Default is
#' \code{FALSE} (canonical WRB behaviour preserved).
#'
#' @param h Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @param tropical Single logical (or `NA`) from \code{\link{.pedon_is_tropical}}.
#'   v0.9.188: the Bw/Bo-implies-ferralic-texture inference is only valid in a
#'   tropical regime; it is suppressed unless `tropical` is `TRUE`, so a
#'   temperate data-poor Bw is no longer read as a deeply-weathered subsoil.
#' @noRd
test_ferralic_texture <- function(h, candidate_layers = NULL, tropical = NA) {
  res <- test_texture_argic(h, candidate_layers = candidate_layers)
  if (!is.na(res$passed)) return(res)
  # v0.9.89: engine="aqp" auto-enables the texture-morphological
  # fallback (same tri-state precedence as v0.9.86 ECEC fallback).
  # The user can still suppress it via explicit
  # `soilKey.ferralic_texture_morphological_fallback = FALSE`.
  morph_fallback_opt <- getOption(
    "soilKey.ferralic_texture_morphological_fallback", NULL)
  engine_opt <- getOption("soilKey.diagnostic_engine", "soilkey")
  morph_fallback <- if (!is.null(morph_fallback_opt)) {
    isTRUE(morph_fallback_opt)
  } else {
    identical(engine_opt, "aqp")
  }
  if (!morph_fallback) return(res)
  # v0.9.188: region-aware gate. A Bw/Bo subsoil implies ferralic texture in a
  # tropical regime, but designates the temperate cambic horizon elsewhere. We
  # therefore suppress this fallback only when the pedon is KNOWN to be temperate
  # (`tropical` is FALSE); a tropical (TRUE) or unknown (NA) region leaves the
  # fallback in place. In the default engine = "soilkey" path this gate is never
  # reached (the block above returns first), so the region logic that drives the
  # benchmarks lives in the designation-inference path, not here.
  if (isFALSE(tropical)) return(res)
  cl <- .candidate_layers(h, candidate_layers)
  if (length(cl) == 0L) return(res)
  desig <- if (!is.null(h$designation)) as.character(h$designation)
            else rep(NA_character_, length(cl))
  topcm <- if (!is.null(h$top_cm)) h$top_cm else rep(NA_real_, length(cl))
  morph_ok <- !is.na(desig[cl]) & grepl("^Bw|^Bo|^Boi", desig[cl]) &
                !is.na(topcm[cl]) & topcm[cl] > 20
  passing <- cl[morph_ok]
  if (length(passing) == 0L) return(res)
  .subtest_result(
    passed  = TRUE,
    layers  = passing,
    missing = res$missing,
    details = list(source = "morphological_fallback",
                     note   = "v0.9.70: texture NA but Bw/Bo subsoil designation accepted")
  )
}


# =========================================================== mollic sub-tests ====

#' Mollic Munsell color test (WRB 2022)
#'
#' Moist value <= 3 AND moist chroma <= 3 AND dry value <= 5. If
#' \code{munsell_value_dry} is missing, uses the conservative substitute
#' \code{munsell_value_moist + 1}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_value_moist Numeric threshold or option (see Details).
#' @param max_chroma_moist Numeric threshold or option (see Details).
#' @param max_value_dry Numeric threshold or option (see Details).
#' @param candidate_layers Optional restriction.
#' @param allow_oc_inference If \code{TRUE} (default), accept OC \\>=
#'        1.5 \% in a surface A horizon as evidence of dark colour
#'        when both moist and dry Munsell are missing.
#' @noRd
test_mollic_color <- function(h,
                                max_value_moist  = 3,
                                max_chroma_moist = 3,
                                max_value_dry    = 5,
                                candidate_layers = NULL,
                                allow_oc_inference = TRUE) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0)
  missing <- character(0)
  undecided <- integer(0)
  details <- list()

  for (i in cl) {
    vm <- h$munsell_value_moist[i]
    cm <- h$munsell_chroma_moist[i]
    vd <- h$munsell_value_dry[i]
    oc <- h$oc_pct[i]

    has_moist <- !is.na(vm) && !is.na(cm)
    has_dry   <- !is.na(vd)

    # Path 1 (canonical): full moist Munsell.
    if (has_moist) {
      moist_ok <- vm <= max_value_moist && cm <= max_chroma_moist
      dry_ok   <- if (has_dry) vd <= max_value_dry
                  else         (vm + 1) <= max_value_dry
      details[[as.character(i)]] <- list(
        idx = i, source = "moist_munsell",
        value_moist  = vm, chroma_moist = cm, value_dry = vd,
        moist_ok = moist_ok, dry_ok = dry_ok,
        passed = moist_ok && dry_ok
      )
      if (moist_ok && dry_ok) passing <- c(passing, i)
      next
    }

    # Path 2 (v0.9.18): only dry Munsell available -- use the dry
    # value test. Empirical correspondence: a value moist ~ value
    # dry - 1, so a horizon with value_dry <= max_value_dry that
    # also reports chroma_moist (or chroma_dry) <= max_chroma_moist
    # qualifies. When chroma is also missing we accept on the dry
    # value alone, because moisture darkens chroma too.
    if (has_dry) {
      # v0.9.309: a moist value, where recorded, is tested too
      dry_ok <- vd <= max_value_dry && (is.na(vm) || vm <= max_value_moist)
      cd <- if ("munsell_chroma_dry" %in% names(h)) h$munsell_chroma_dry[i]
            else NA_real_
      chroma_evidence <- if (!is.na(cm)) cm
                          else if (!is.na(cd)) cd
                          else NA_real_
      chroma_ok <- is.na(chroma_evidence) || chroma_evidence <= max_chroma_moist
      details[[as.character(i)]] <- list(
        idx = i, source = "dry_munsell_only",
        value_dry = vd, chroma_evidence = chroma_evidence,
        dry_ok = dry_ok, chroma_ok = chroma_ok,
        passed = dry_ok && chroma_ok
      )
      if (dry_ok && chroma_ok) passing <- c(passing, i)
      next
    }

    # Path 3 (v0.9.18): no Munsell at all -- infer dark colour from
    # high OC. Empirical convention: oc_pct >= 1.5 in a surface A
    # horizon implies value moist <= 3 in nearly all tropical /
    # temperate Mollic / Umbric / Chernozemic / Phaeozem profiles
    # (Embrapa Manual de Metodos 2017; KST 13ed Ch 3 commentary on
    # mollic indicator profile descriptions). The fallback only
    # fires when allow_oc_inference is TRUE (default) AND OC is
    # measured; when OC is also missing we record the field as
    # missing and the layer remains unevaluated.
    # v0.9.309: a moist value recorded above the limit fails whatever the
    # chroma (WRB 2022 3.1.20 crit 3, p. 52); the OC inference is for layers
    # with no colour recorded.
    if (!is.na(vm) && vm > max_value_moist) {
      details[[as.character(i)]] <- list(
        idx = i, source = "moist_value_only", value_moist = vm,
        passed = FALSE)
      next
    }

    if (allow_oc_inference && !is.na(oc) && oc >= 1.5) {
      details[[as.character(i)]] <- list(
        idx = i, source = "oc_inferred",
        oc_pct = oc, threshold = 1.5,
        passed = TRUE
      )
      passing <- c(passing, i)
      next
    }

    # v0.9.309: moist value recorded, chroma not: the dry chroma stands in as
    # in Path 2; with no chroma at all the layer is undecided (it used to
    # fail, as the test looked for the column, not its value).
    cd <- if ("munsell_chroma_dry" %in% names(h)) h$munsell_chroma_dry[i]
          else NA_real_
    if (!is.na(vm) && !is.na(cd)) {
      ok <- cd <= max_chroma_moist && (vm + 1) <= max_value_dry
      details[[as.character(i)]] <- list(
        idx = i, source = "moist_value_dry_chroma",
        value_moist = vm, chroma_dry = cd, passed = ok)
      if (ok) passing <- c(passing, i)
      next
    }

    if (is.na(vm) && is.na(vd)) {
      missing <- c(missing, "munsell_value_moist", "munsell_value_dry")
    }
    if (is.na(cm) && is.na(cd)) {
      missing <- c(missing, "munsell_chroma_moist")
    }
    if (allow_oc_inference && is.na(oc)) missing <- c(missing, "oc_pct")
    undecided <- c(undecided, i)
  }

  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = unique(missing),
    details = details,
    undecided = undecided
  )
}

#' Mollic organic-carbon test (WRB 2022, default >= 0.6\%)
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_mollic_organic_carbon <- function(h, min_pct = 0.6,
                                         candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0)
  missing <- character(0)
  undecided <- integer(0)
  details <- list()

  for (i in cl) {
    oc <- h$oc_pct[i]
    if (is.na(oc)) {
      missing <- c(missing, "oc_pct")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, oc_pct = oc, threshold = min_pct, passed = oc >= min_pct
    )
    if (oc >= min_pct) passing <- c(passing, i)
  }

  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = missing,
    details = details,
    undecided = undecided
  )
}

#' Mollic base-saturation test (NH4OAc, pH 7, default >= 50\%)
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @param allow_inference If \code{TRUE} (default), fall back to
#'        sum-of-cations / CEC arithmetic OR \code{al_sat_pct < 20}
#'        OR \code{ph_h2o >= 5.8} when \code{bs_pct} is missing.
#' @noRd
test_mollic_base_saturation <- function(h, min_pct = 50,
                                          candidate_layers = NULL,
                                          allow_inference = TRUE) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0)
  missing <- character(0)
  details <- list()

  for (i in cl) {
    bs <- h$bs_pct[i]

    # Path 1: measured BS.
    if (!is.na(bs)) {
      details[[as.character(i)]] <- list(
        idx = i, source = "measured", bs_pct = bs,
        threshold = min_pct, passed = bs >= min_pct
      )
      if (bs >= min_pct) passing <- c(passing, i)
      next
    }

    if (!isTRUE(allow_inference)) {
      missing <- c(missing, "bs_pct")
      next
    }

    # Path 2 (v0.9.18): derive from sum-of-bases / CEC when both
    # available. BS_calc = (Ca + Mg + K + Na) / CEC * 100. This is
    # exactly the canonical USDA / SiBCS BS formula, just computed
    # internally when bs_pct itself is missing.
    cations <- sum(c(h$ca_cmol[i], h$mg_cmol[i],
                       h$k_cmol[i], h$na_cmol[i]),
                     na.rm = TRUE)
    have_cations <- sum(!is.na(c(h$ca_cmol[i], h$mg_cmol[i],
                                    h$k_cmol[i], h$na_cmol[i]))) >= 2L
    cec <- h$cec_cmol[i]
    if (have_cations && !is.na(cec) && cec > 0) {
      bs_calc <- cations / cec * 100
      details[[as.character(i)]] <- list(
        idx = i, source = "computed_from_cations",
        bs_pct = bs_calc, threshold = min_pct,
        passed = bs_calc >= min_pct
      )
      if (bs_calc >= min_pct) passing <- c(passing, i)
      next
    }

    # Path 3 (v0.9.18): infer BS-high from low Al saturation OR
    # high pH. Mollic / Phaeozem / Chernozem profiles in the FEBR
    # archive routinely report neither bs_pct nor bases but show
    # pH(H2O) >= 5.8 (the empirical threshold above which BS
    # exceeds 50 in essentially all temperate / tropical soils).
    # al_sat_pct < 30 is the equivalent low-Al criterion.
    al_sat <- h$al_sat_pct[i]
    if (!is.na(al_sat) && al_sat < 20) {
      details[[as.character(i)]] <- list(
        idx = i, source = "al_sat_below_20",
        al_sat_pct = al_sat, passed = TRUE
      )
      passing <- c(passing, i)
      next
    }
    ph <- h$ph_h2o[i]
    if (!is.na(ph) && ph >= 5.8) {
      details[[as.character(i)]] <- list(
        idx = i, source = "ph_above_5.8",
        ph_h2o = ph, passed = TRUE
      )
      passing <- c(passing, i)
      next
    }

    # No evidence at all.
    missing <- c(missing, "bs_pct")
  }

  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE

  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = unique(missing),
    details = details
  )
}

#' Mollic thickness test (default >= 20 cm in v0.1)
#'
#' WRB 2022 has more nuanced thickness criteria depending on whether the
#' soil overlies continuous rock at <75 cm, but the simple absolute
#' threshold is the predominant case for non-shallow soils. Cumulative
#' thickness across multiple contiguous mollic-qualifying horizons is a
#' v0.2 refinement.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_cm Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_mollic_thickness <- function(h, min_cm = 20, candidate_layers = NULL) {
  test_minimum_thickness(h, min_cm = min_cm,
                          candidate_layers = candidate_layers)
}

#' Mollic structure test
#'
#' \code{system = "usda"} (default, the USDA mollic epipedon): excludes
#' horizons that are simultaneously massive AND very hard when dry. v0.1
#' implementation reads \code{structure_grade} and \code{consistence_moist}
#' as text and looks for the keyword pair.
#'
#' \code{system = "wrb2022"} (v0.9.317, the WRB mollic and umbric horizons):
#' criterion 1 of WRB 2022 Ch 3.1.20 (p. 52) and 3.1.39 (p. 69), "single or
#' in combination, in >= 50\% (by volume): a. soil aggregate structure with an
#' average aggregate size of <= 10 cm; or b. cloddy structure or other
#' structural elements created by agricultural practices", read layer by layer
#' (\code{.wrb_aggregate_structure_le_10cm()}) and weighted by thickness over
#' the candidate layers, which pass or fail together. A structure that is not
#' described leaves it undecided.
#'
#' @param h Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @param system \code{"usda"} or \code{"wrb2022"}.
#' @noRd
test_mollic_structure <- function(h, candidate_layers = NULL,
                                  system = c("usda", "wrb2022")) {
  system <- match.arg(system)
  if (system == "wrb2022") return(.wrb_mollic_structure(h, candidate_layers))
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0)
  missing <- character(0)
  details <- list()

  for (i in cl) {
    sg <- h$structure_grade[i]
    cm <- h$consistence_moist[i]

    if (is.na(sg)) {
      missing <- c(missing, "structure_grade")
      passing <- c(passing, i) # default-pass if structure not described
      details[[as.character(i)]] <- list(
        idx = i, default_pass = TRUE
      )
      next
    }

    is_massive   <- grepl("massive", sg, ignore.case = TRUE)
    is_very_hard <- !is.na(cm) && grepl("very hard", cm, ignore.case = TRUE)
    ok           <- !(is_massive && is_very_hard)

    details[[as.character(i)]] <- list(
      idx = i, structure_grade = sg, consistence_moist = cm,
      is_massive = is_massive, is_very_hard = is_very_hard,
      passed = ok
    )
    if (ok) passing <- c(passing, i)
  }

  passed <- if (length(passing) > 0L) TRUE else FALSE
  .subtest_result(
    passed  = passed,
    layers  = passing,
    missing = missing,
    details = details
  )
}


# ============================================================== v0.2 sub-tests ====

#' Test for CaCO3 concentration above threshold (per layer)
#'
#' Default 15\% (calcic horizon, WRB 2022 Chapter 3). Used by
#' \code{\link{calcic}}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_caco3_concentration <- function(h, min_pct = 15,
                                       candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$caco3_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "caco3_pct")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, caco3_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test secondary-carbonate enrichment for a calcic horizon
#'
#' The verbatim calcic-horizon criterion in all three systems requires, beyond
#' the absolute CaCO3 threshold, an ENRICHMENT signature distinguishing a
#' pedogenic calcic horizon from inherited calcareous parent material:
#' \itemize{
#'   \item WRB 2022 (3.1.4, crit 2b): CaCO3-equiv \\>= 5\% (absolute) higher than
#'         an underlying layer, with no lithic discontinuity between them
#'         (OR protocalcic properties -- a morphological alternative);
#'   \item USDA KST: 5\% (absolute) more than an underlying horizon
#'         (OR 5\% by-volume identifiable secondary carbonates);
#'   \item SiBCS Cap 2 p.71: \\>= 50 g/kg more than the subjacent layer.
#' }
#' The morphological OR-alternatives (protocalcic / by-volume secondary
#' carbonates) are not measurable from the schema, so this test encodes only the
#' measurable +5\% (absolute) enrichment vs an underlying layer, REFINE-WHEN-
#' PRESENT: a candidate layer passes unless it can be DISPROVEN -- i.e. it passes
#' when (a) it is the deepest measured layer, or (b) an underlying layer is
#' highly calcareous (\\>= \code{substrate_pct}, the marble/marl substrate
#' exemption), or (c) it has \\>= \code{min_delta_pct} more CaCO3 than the
#' minimum among the underlying measured layers. Only a candidate whose CaCO3
#' fails to exceed every deeper measured layer by \code{min_delta_pct} (uniform
#' calcareous profile, no substrate exemption) is dropped.
#'
#' @param h A horizons \code{data.table}.
#' @param candidate_layers Integer indices already meeting the absolute test.
#' @param min_delta_pct Required absolute CaCO3 increase vs an underlying layer
#'   (default 5, i.e. 50 g/kg).
#' @param substrate_pct Highly-calcareous substrate exemption (default 40).
#' @return A subtest result list (\code{passed}, \code{layers}, \code{details}).
#' @noRd
test_caco3_enrichment <- function(h, candidate_layers,
                                    min_delta_pct = 5, substrate_pct = 40) {
  cl <- candidate_layers
  # No candidate layers (e.g. CaCO3 absent / below threshold): return NA so the
  # aggregate preserves the prior "insufficient data" semantics rather than
  # forcing a FALSE.
  if (length(cl) == 0L) return(.subtest_result(passed = NA))
  ord  <- order(h$top_cm, na.last = NA)
  rank <- match(seq_len(nrow(h)), ord)        # depth rank (NA for NA-top rows)
  passing <- integer(0); details <- list()
  for (i in cl) {
    if (is.na(rank[i])) { passing <- c(passing, i); next }    # cannot order -> keep
    deeper <- which(!is.na(rank) & rank > rank[i] & !is.na(h$caco3_pct))
    if (length(deeper) == 0L) {
      # No underlying measured layer to exceed: WRB crit 2b is inapplicable and
      # only the (unmeasured) protocalcic alternative could qualify it -> drop.
      ok <- FALSE; why <- "no underlying measured layer"
    } else if (any(h$caco3_pct[deeper] >= substrate_pct)) {
      ok <- TRUE; why <- "over highly-calcareous substrate"
    } else {
      ok <- (h$caco3_pct[i] - min(h$caco3_pct[deeper])) >= min_delta_pct
      why <- sprintf("delta=%.1f vs min-deeper=%.1f",
                       h$caco3_pct[i] - min(h$caco3_pct[deeper]),
                       min(h$caco3_pct[deeper]))
    }
    details[[as.character(i)]] <- list(idx = i, passed = ok, reason = why)
    if (ok) passing <- c(passing, i)
  }
  .subtest_result(passed = length(passing) > 0L, layers = passing,
                   details = details)
}


#' Test for CaSO4 (gypsum) concentration above threshold (per layer)
#'
#' Default 5\% (gypsic horizon, WRB 2022 Chapter 3). Used by
#' \code{\link{gypsic}}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_caso4_concentration <- function(h, min_pct = 5,
                                       candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$caso4_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "caso4_pct")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, caso4_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test for plinthite concentration above threshold (per layer)
#'
#' Default 15\% by volume (plinthic horizon, WRB 2022 Chapter 3). Used
#' by \code{\link{plinthic}}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_plinthite_concentration <- function(h, min_pct = 15,
                                           candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$plinthite_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "plinthite_pct")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, plinthite_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  # v0.9.312: a layer where plinthite is not recorded leaves the test
  # undecided (NA), even when other layers record none.
  passed <- if (length(passing) > 0L) TRUE
            else if (length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test the spodic Al/Fe oxalate criterion: (al_ox + 0.5*fe_ox) >= threshold
#'
#' Default 0.5\% (WRB 2022 Chapter 3, Spodic horizon). Used by
#' \code{\link{spodic}}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_spodic_aluminum_iron <- function(h, min_pct = 0.5,
                                        candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    al_ox <- h$al_ox_pct[i]
    fe_ox <- h$fe_ox_pct[i]
    if (is.na(al_ox) || is.na(fe_ox)) {
      if (is.na(al_ox)) missing <- c(missing, "al_ox_pct")
      if (is.na(fe_ox)) missing <- c(missing, "fe_ox_pct")
      next
    }
    val <- al_ox + fe_ox / 2
    details[[as.character(i)]] <- list(
      idx = i, al_ox = al_ox, fe_ox = fe_ox,
      al_plus_half_fe = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that ph_h2o is at or below a threshold
#'
#' Default 5.9 (Spodic horizon supplementary criterion, WRB 2022).
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_ph Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_ph_below <- function(h, max_ph = 5.9, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$ph_h2o[i]
    if (is.na(val)) {
      missing <- c(missing, "ph_h2o")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, ph_h2o = val,
      threshold = max_ph, passed = val <= max_ph
    )
    if (val <= max_ph) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Gleyic Munsell hue patterns (WRB 2022, Ch 3.2.6 gleyic properties)
#'
#' Hues of the reductimorphic colours of WRB 2022 3.2.6 criterion 1.a
#' (p. 75): N, 10Y, GY, G, BG, B or PB (every step of those hue families,
#' 2.5GY to 10GY and so on; since v0.9.312, before only the 5 and 10 steps).
#' Criterion 1.b, a hue of 2.5Y or 5Y with a chroma of 2 or less, is
#' \code{.GLEYIC_HUE_1B_REGEX} with \code{.reductimorphic_colour()}. Used by
#' the redox reading of \code{gleyic_properties} and by
#' \code{test_gleyic_features}.
#'
#' @keywords internal
.GLEYIC_HUE_REGEX <- paste0(
  "^(",
  "N|N\\s*[0-9]|",                       # neutral (achromatic)
  "10Y|[0-9.]*GY|[0-9.]*G|",             # yellow-green / green
  "[0-9.]*BG|[0-9.]*B|[0-9.]*PB",        # blue-green / blue / purple-blue
  ")(\\s|$)"
)


#' Test for gleyic redoximorphic features within top 50 cm
#'
#' Two evidence paths (any qualifies):
#' \enumerate{
#'   \item \strong{Mottle percent} (primary): explicit
#'         \code{redoximorphic_features_pct} >= \code{min_redox_pct}
#'         (default 5\\%) within \code{max_top_cm} (default 50). This
#'         is the v0.2 path.
#'   \item \strong{Gleyic Munsell hue} (v0.9.61, secondary): the
#'         horizon Munsell hue matches gleyic patterns (N / 5GY / 10G /
#'         5BG / 10B etc.) AND chroma <= 2. Used when mottle percent
#'         is not reported. Common in BDsolos exports where
#'         surveyors fill matiz/valor/croma but leave mottle quantity
#'         empty.
#' }
#' Either path qualifies. If neither is determinable for any candidate
#' layer (mottle pct AND hue both NA), returns NA. If both are
#' determinable but neither passes, returns FALSE.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_top_cm Numeric threshold or option (see Details).
#' @param min_redox_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @param max_chroma Numeric threshold; gleyic-hue path requires
#'        \code{munsell_chroma_moist <= max_chroma} (default 2).
#' @noRd
test_gleyic_features <- function(h, max_top_cm = 50, min_redox_pct = 5,
                                   candidate_layers = NULL,
                                   max_chroma = 2) {
  cl <- .candidate_layers(h, candidate_layers)
  cl <- cl[!is.na(h$top_cm[cl]) & h$top_cm[cl] <= max_top_cm]
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    redox_val <- h$redoximorphic_features_pct[i]
    hue       <- h$munsell_hue_moist[i]
    chroma    <- h$munsell_chroma_moist[i]
    redox_known <- !is.na(redox_val)
    hue_known   <- !is.na(hue) && !is.na(chroma)
    if (!redox_known && !hue_known) {
      # Append only the fields that are actually NA on this layer, so
      # the user can see whether redox / hue / chroma are the missing
      # piece. Per Copilot review v0.9.65: prior code flagged only
      # redox + hue, hiding the case "hue present but chroma missing".
      if (!redox_known)
        missing <- c(missing, "redoximorphic_features_pct")
      if (is.na(hue))
        missing <- c(missing, "munsell_hue_moist")
      if (is.na(chroma))
        missing <- c(missing, "munsell_chroma_moist")
      next
    }
    redox_pass <- redox_known && redox_val >= min_redox_pct
    hue_pass   <- hue_known &&
                    grepl(.GLEYIC_HUE_REGEX, trimws(hue), perl = TRUE) &&
                    chroma <= max_chroma
    layer_pass <- isTRUE(redox_pass) || isTRUE(hue_pass)
    details[[as.character(i)]] <- list(
      idx = i,
      redoximorphic_features_pct = redox_val,
      munsell_hue_moist = hue,
      munsell_chroma_moist = chroma,
      threshold = min_redox_pct, max_chroma = max_chroma,
      top_cm = h$top_cm[i],
      redox_pass = isTRUE(redox_pass),
      hue_pass = isTRUE(hue_pass),
      passed = layer_pass
    )
    if (layer_pass) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that clay_pct is at or above a threshold
#'
#' Default 30\% (vertic features minimum, WRB 2022 Chapter 3).
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_clay_above <- function(h, min_pct = 30, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$clay_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "clay_pct")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, clay_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details,
                   undecided = undecided)
}


#' Test for slickensides at or above a presence level
#'
#' Default accepted levels are \code{c("common", "many", "continuous")}
#' (vertic features, WRB 2022). The \code{slickensides} column accepts
#' \code{c("absent", "few", "common", "many", "continuous")}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param levels Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_slickensides_present <- function(h,
                                        levels = c("common", "many",
                                                    "continuous"),
                                        candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$slickensides[i]
    if (is.na(val)) {
      missing <- c(missing, "slickensides")
      next
    }
    # v0.9.232: the amount is read in either language ("Comum", "Abundante"
    # of the Brazilian field sheets), a range by its lower end.
    ok <- .amount_at_least(val, levels)
    details[[as.character(i)]] <- list(
      idx = i, slickensides = val,
      accepted_levels = levels, passed = ok
    )
    if (ok) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test for electrical conductivity above threshold (per layer)
#'
#' Default 15 dS/m (salic horizon, WRB 2022 Ch 3.1.20). The WRB salic
#' horizon also accepts an alkaline alternate: EC \\>= 8 dS/m if
#' pH(H2O) \\>= 8.5. Pass \code{alkaline_min_dS_m = 8} and
#' \code{alkaline_min_pH = 8.5} to enable that path -- a layer is then
#' \"qualifying\" if it satisfies the primary OR the alkaline gate. The
#' \code{path} field in each \code{details} entry records which gate
#' carried the layer.
#'
#' @param h Horizons table.
#' @param min_dS_m Primary EC threshold (default 15).
#' @param alkaline_min_dS_m Optional alkaline-path EC threshold
#'        (default \code{NA}: alkaline path disabled).
#' @param alkaline_min_pH Required pH(H2O) for the alkaline path
#'        (default 8.5; only used when \code{alkaline_min_dS_m} is set).
#' @param candidate_layers Optional layer index restriction.
#' @noRd
test_ec_concentration <- function(h, min_dS_m = 15,
                                    alkaline_min_dS_m = NA_real_,
                                    alkaline_min_pH   = 8.5,
                                    candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  alkaline_enabled <- !is.na(alkaline_min_dS_m)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$ec_dS_m[i]
    if (is.na(val)) {
      # v0.9.308: an upper bound of the paste EC (ec_max_dS_m, e.g. from a
      # 1:2.5 extract) rules the layer out when it is below the threshold that
      # applies (the alkaline one when the pH is high or unknown).
      mx <- if ("ec_max_dS_m" %in% names(h)) h$ec_max_dS_m[i] else NA_real_
      ph <- if ("ph_h2o" %in% names(h)) h$ph_h2o[i] else NA_real_
      lim <- if (alkaline_enabled && (is.na(ph) || ph >= alkaline_min_pH)) alkaline_min_dS_m else min_dS_m
      if (is.finite(mx) && mx < lim) {
        details[[as.character(i)]] <- list(
          idx = i, ec_dS_m = NA_real_, ec_max_dS_m = mx, ph_h2o = ph,
          threshold = min_dS_m, alkaline_threshold = alkaline_min_dS_m,
          alkaline_min_pH = alkaline_min_pH, path = "upper bound", passed = FALSE)
        next
      }
      missing <- c(missing, "ec_dS_m")
      undecided <- c(undecided, i)
      next
    }
    primary_ok <- val >= min_dS_m
    alk_ok <- FALSE
    pH_val <- NA_real_
    if (alkaline_enabled) {
      pH_val <- if ("ph_h2o" %in% names(h)) h$ph_h2o[i] else NA_real_
      if (!is.na(pH_val)) {
        alk_ok <- val >= alkaline_min_dS_m && pH_val >= alkaline_min_pH
      }
    }
    layer_pass <- primary_ok || alk_ok
    path <- if (primary_ok) "primary" else if (alk_ok) "alkaline" else "none"
    details[[as.character(i)]] <- list(
      idx = i, ec_dS_m = val, ph_h2o = pH_val,
      threshold = min_dS_m,
      alkaline_threshold = alkaline_min_dS_m,
      alkaline_min_pH = alkaline_min_pH,
      path = path, passed = layer_pass
    )
    if (layer_pass) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test the salic horizon EC * thickness product (WRB 2022)
#'
#' Tests whether each candidate layer's product
#' \code{ec_dS_m * (bottom_cm - top_cm)} reaches the canonical WRB 2022
#' threshold (Ch 3.1.20, p. 49):
#' \itemize{
#'   \item \code{>= 450} dS/m * cm for the primary path (EC \\>= 15);
#'   \item \code{>= 240} dS/m * cm for the alkaline path
#'         (EC \\>= 8 with pH(H2O) \\>= 8.5).
#' }
#' The path used per layer is taken from a prior
#' \code{test_ec_concentration} result (its \code{details[[i]]\\$path}
#' field). When no prior is supplied, every candidate is treated as
#' "primary" and the 450 threshold is applied uniformly.
#'
#' @param h Horizons table.
#' @param min_product Primary product threshold (default 450).
#' @param alkaline_min_product Alkaline-path product threshold
#'        (default 240).
#' @param ec_path_lookup Optional named list (keys = layer index as
#'        character) returning either "primary" or "alkaline" per layer
#'        -- typically built by passing
#'        \code{test_ec_concentration(...)\\$details}.
#' @param candidate_layers Layer index restriction (typically the layers
#'        that already passed the primary EC gate).
#' @noRd
test_salic_product <- function(h, min_product = 450,
                                alkaline_min_product = 240,
                                ec_path_lookup = NULL,
                                candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    ec <- h$ec_dS_m[i]
    top <- h$top_cm[i]
    bot <- h$bottom_cm[i]
    if (is.na(ec)) { missing <- c(missing, "ec_dS_m"); next }
    if (is.na(top) || is.na(bot)) {
      missing <- c(missing, "top_cm", "bottom_cm"); next
    }
    thk <- bot - top
    prod <- ec * thk
    path <- if (!is.null(ec_path_lookup) &&
                  !is.null(ec_path_lookup[[as.character(i)]])) {
              ec_path_lookup[[as.character(i)]]$path %||% "primary"
            } else "primary"
    threshold <- if (identical(path, "alkaline")) alkaline_min_product
                 else min_product
    layer_pass <- prod >= threshold
    details[[as.character(i)]] <- list(
      idx = i, ec_dS_m = ec, thickness_cm = thk,
      product = prod, path = path,
      threshold = threshold, passed = layer_pass
    )
    if (layer_pass) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ============================================================ v0.2c sub-tests ====

#' Compute aluminium saturation (\%) from exchangeable bases and Al
#'
#' Returns \code{al_cmol / (ca + mg + k + na + al) * 100}, or NA if any
#' input is missing or the sum (ECEC) is non-positive.
#'
#' @noRd
compute_al_saturation <- function(ca, mg, k, na, al) {
  parts <- c(ca, mg, k, na, al)
  if (any(is.na(parts))) return(NA_real_)
  ecec <- sum(parts)
  if (ecec <= 0) return(NA_real_)
  al / ecec * 100
}


#' Test that CEC per kg clay is at or above a threshold
#'
#' Default 24 cmol_c/kg clay -- WRB 2022 boundary that distinguishes
#' "low-activity-clay" RSGs (Acrisols, Lixisols) from "high-activity-
#' clay" RSGs (Alisols, Luvisols).
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_cmol_per_kg_clay Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_cec_per_clay_above <- function(h, min_cmol_per_kg_clay = 24,
                                       candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    cpc <- cec_per_clay(h$cec_cmol[i], h$clay_pct[i])
    details[[as.character(i)]] <- list(
      idx = i, cec_cmol = h$cec_cmol[i], clay_pct = h$clay_pct[i],
      cec_per_clay = cpc, threshold = min_cmol_per_kg_clay
    )
    if (is.na(cpc)) {
      if (is.na(h$cec_cmol[i]))  missing <- c(missing, "cec_cmol")
      if (is.na(h$clay_pct[i]))  missing <- c(missing, "clay_pct")
      next
    }
    ok <- round(cpc, 9) >= min_cmol_per_kg_clay
    details[[as.character(i)]]$passed <- ok
    if (ok) passing <- c(passing, i)
  }
  evaluated <- sum(vapply(details, function(d) !is.null(d$passed), logical(1)))
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that base saturation is at or above a threshold
#'
#' Default 50\% (Lixisol / Luvisol RSG criterion). Reads
#' \code{bs_pct} directly.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_bs_above <- function(h, min_pct = 50, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$bs_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "bs_pct")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, bs_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that base saturation is below a threshold
#'
#' Default 50\% (Acrisol RSG criterion). Reads \code{bs_pct}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_bs_below <- function(h, max_pct = 50, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$bs_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "bs_pct")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, bs_pct = val,
      threshold = max_pct, passed = val < max_pct
    )
    if (val < max_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test that aluminium saturation is at or above a threshold
#'
#' Default 50\% (Alisol RSG criterion). Uses \code{al_sat_pct} when
#' reported; otherwise falls back to
#' \code{al_cmol / (ca+mg+k+na+al)_cmol * 100}.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_al_saturation_above <- function(h, min_pct = 50,
                                       candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$al_sat_pct[i]
    if (is.na(val)) {
      val <- compute_al_saturation(h$ca_cmol[i], h$mg_cmol[i],
                                     h$k_cmol[i], h$na_cmol[i],
                                     h$al_cmol[i])
    }
    if (is.na(val)) {
      missing <- c(missing, "al_sat_pct (or ca+mg+k+na+al_cmol)")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, al_sat_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that aluminium saturation is below a threshold
#'
#' Default 50\% (Luvisol RSG criterion). Uses \code{al_sat_pct} when
#' reported; otherwise falls back to computation from exchangeable
#' bases and Al.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_al_saturation_below <- function(h, max_pct = 50,
                                       candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$al_sat_pct[i]
    if (is.na(val)) {
      val <- compute_al_saturation(h$ca_cmol[i], h$mg_cmol[i],
                                     h$k_cmol[i], h$na_cmol[i],
                                     h$al_cmol[i])
    }
    if (is.na(val)) {
      missing <- c(missing, "al_sat_pct (or ca+mg+k+na+al_cmol)")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, al_sat_pct = val,
      threshold = max_pct, passed = val < max_pct
    )
    if (val < max_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ============================================================ v0.2d sub-tests ====

#' Test for any layer with caco3_pct above a (low) threshold
#'
#' Default threshold is 0.01\% -- effectively "any measurable secondary
#' carbonate". Used to distinguish Phaeozems (no carbonates within 100
#' cm) from Chernozems and Kastanozems.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_carbonates_present <- function(h, min_pct = 0.01,
                                      candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$caco3_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "caco3_pct")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, caco3_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test for chroma <= 2 (moist) within the upper part of the profile
#'
#' Default upper boundary is 20 cm (Chernozem criterion: dark colour in
#' the upper 20 cm of the mollic horizon).
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_top_cm Numeric threshold or option (see Details).
#' @param max_chroma Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_chernic_color <- function(h, max_top_cm = 20, max_chroma = 2,
                                  candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  cl <- cl[!is.na(h$top_cm[cl]) & h$top_cm[cl] < max_top_cm]
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$munsell_chroma_moist[i]
    if (is.na(val)) {
      missing <- c(missing, "munsell_chroma_moist")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, top_cm = h$top_cm[i], chroma_moist = val,
      threshold = max_chroma, passed = val <= max_chroma
    )
    if (val <= max_chroma) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# ============================================================ v0.3a sub-tests ====

#' Test that organic carbon is at or above a threshold
#'
#' Default 20\% (organic material, WRB 2022 Ch 3.3.13; it was 12 until
#' v0.9.312). Every caller passes its own threshold.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_oc_above <- function(h, min_pct = 20, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$oc_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "oc_pct")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, oc_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test that a candidate layer starts at or above a top_cm threshold
#'
#' Used to require surface contact (default top_cm <= 0, i.e., layer
#' must reach the surface) or near-surface presence.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_top_cm Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_top_at_or_above <- function(h, max_top_cm = 0,
                                    candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$top_cm[i]
    if (is.na(val)) {
      missing <- c(missing, "top_cm")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, top_cm = val,
      threshold = max_top_cm, passed = val <= max_top_cm
    )
    if (val <= max_top_cm) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that a horizon designation matches a regex pattern
#'
#' Useful for diagnostics that key on field-described features
#' (e.g., glossic tongues for retic, R / Cr for leptic, "f" suffix
#' for cryic / frozen, hortic / irragric / plaggic / pretic / terric
#' for anthric).
#'
#' @param pattern A regex, case-insensitive unless \code{ignore_case = FALSE}.
#' @param h Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_designation_pattern <- function(h, pattern,
                                       candidate_layers = NULL,
                                       ignore_case = TRUE) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$designation[i]
    if (is.na(val)) {
      missing <- c(missing, "designation")
      next
    }
    ok <- grepl(pattern, val, ignore.case = ignore_case)
    details[[as.character(i)]] <- list(
      idx = i, designation = val,
      pattern = pattern, passed = ok
    )
    if (ok) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


# v0.9.314: test_coarse_texture_throughout() (every layer above 100 cm
# coarser than sandy loam) gave way to test_arenosol_texture(), the weighted
# average of WRB 2022 Ch 4 (R/utils-wrb-weak-v09314.R).


#' Test the andic Al/Fe oxalate criterion: (al_ox + 0.5*fe_ox) >= 2.0\%
#'
#' Distinct from spodic (which uses 0.5\%); the andic threshold is
#' four times higher per WRB 2022 Chapter 3.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_andic_alfe <- function(h, min_pct = 2.0, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    al_ox <- h$al_ox_pct[i]; fe_ox <- h$fe_ox_pct[i]
    if (is.na(al_ox) || is.na(fe_ox)) {
      if (is.na(al_ox)) missing <- c(missing, "al_ox_pct")
      if (is.na(fe_ox)) missing <- c(missing, "fe_ox_pct")
      next
    }
    val <- al_ox + fe_ox / 2
    details[[as.character(i)]] <- list(
      idx = i, al_ox = al_ox, fe_ox = fe_ox,
      al_plus_half_fe = val, threshold = min_pct,
      passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test that bulk density is at or below a threshold
#'
#' Default 0.9 g/cm^3 (andic property, WRB 2022).
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_g_cm3 Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_bulk_density_below <- function(h, max_g_cm3 = 0.9,
                                       candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  undecided <- integer(0)
  for (i in cl) {
    val <- h$bulk_density_g_cm3[i]
    if (is.na(val)) {
      missing <- c(missing, "bulk_density_g_cm3")
      undecided <- c(undecided, i)
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, bulk_density_g_cm3 = val,
      threshold = max_g_cm3, passed = val <= max_g_cm3
    )
    if (val <= max_g_cm3) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing, undecided = undecided,
                   missing = missing, details = details)
}


#' Test that artefacts reach a threshold as a weighted average in the upper depth
#'
#' WRB 2022 keys Technosols on artefacts of \strong{>= 20 \% by volume, as a
#' weighted average, in the upper 100 cm} (Chapter 5, Technosols). Up to
#' v0.9.189 this was implemented as "any single layer >= 20 \%", which is a
#' different -- and more permissive -- criterion: a thin 5 cm lens of pure
#' rubble over clean soil satisfied it, although its weighted average over the
#' upper 100 cm is only about 5 \%. v0.9.190 computes the thickness-weighted
#' average the standard actually asks for.
#'
#' Missing values are handled by interval reasoning rather than by guessing.
#' The unmeasured thickness is bounded below by 0 \% and above by 100 \%
#' artefacts, giving the lowest and highest averages still compatible with the
#' data. The test returns \code{TRUE} when even the lowest possible average
#' reaches the threshold, \code{FALSE} when even the highest cannot, and
#' \code{NA} (data needed) only when the gap genuinely straddles the threshold.
#'
#' @param h Horizon table.
#' @param min_pct Threshold in percent by volume (default 20).
#' @param max_top_cm Bottom of the evaluation window in cm (default 100).
#' @param candidate_layers Optional restriction of the layers considered.
#' @noRd
test_artefacts_concentration <- function(h, min_pct = 20, max_top_cm = 100,
                                            candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  top <- suppressWarnings(as.numeric(h$top_cm))
  bot <- suppressWarnings(as.numeric(h$bottom_cm))
  # Thickness of each layer that falls inside the 0..max_top_cm window.
  overlap <- rep(0, length(top))
  ok_geom <- !is.na(top) & !is.na(bot) & bot > top
  overlap[ok_geom] <- pmax(0, pmin(bot[ok_geom], max_top_cm) - pmax(top[ok_geom], 0))
  cl <- cl[overlap[cl] > 0]

  known_sum <- 0; t_known <- 0; t_unknown <- 0
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- suppressWarnings(as.numeric(h$artefacts_pct[i]))
    if (is.na(val)) {
      t_unknown <- t_unknown + overlap[i]
      missing <- c(missing, "artefacts_pct")
      next
    }
    known_sum <- known_sum + val * overlap[i]
    t_known   <- t_known + overlap[i]
    if (val >= min_pct) passing <- c(passing, i)   # layers driving the average
    details[[as.character(i)]] <- list(
      idx = i, artefacts_pct = val, thickness_cm = overlap[i]
    )
  }
  t_total <- t_known + t_unknown
  if (t_total <= 0) {
    # No described material inside the window: nothing to average.
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "artefacts_pct", details = details))
  }
  lower <- known_sum / t_total                        # unmeasured assumed 0 %
  upper <- (known_sum + 100 * t_unknown) / t_total    # unmeasured assumed 100 %
  passed <- if (lower >= min_pct) TRUE
            else if (upper < min_pct) FALSE
            else NA
  details$summary <- list(
    weighted_mean_pct = if (t_known > 0) known_sum / t_total else NA_real_,
    lower_bound_pct = lower, upper_bound_pct = upper,
    window_cm = c(0, max_top_cm), thickness_evaluated_cm = t_known,
    thickness_unmeasured_cm = t_unknown, threshold = min_pct
  )
  .subtest_result(passed = passed,
                   layers  = if (isTRUE(passed)) passing else integer(0),
                   missing = if (is.na(passed)) unique(missing) else character(0),
                   details = details)
}


#' Test that duripan_pct >= threshold (Si-cemented nodules)
#'
#' Default 10\% per WRB 2022 Ch 3.1.7 (Duric horizon, p. 41).
#' v0.3.1 reduced default from 15\% to 10\% to match the canonical text.
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_duripan_concentration <- function(h, min_pct = 10,
                                          candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$duripan_pct[i]
    if (is.na(val)) {
      missing <- c(missing, "duripan_pct")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, duripan_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test for fluvic stratification: irregular OC pattern + texture
#' variability across consecutive horizons
#'
#' v0.3 simplified: returns TRUE when (a) at least 3 layers within the
#' upper 100 cm exist, AND (b) clay_pct varies by >= 8 percentage
#' points across consecutive layers (indicating depositional
#' alternation), AND (c) OC does not decrease monotonically with depth.
#'
#' With \code{either = TRUE} (v0.9.452, the SiBCS carater fluvico, audit
#' B10) the two signs are joined as the text joins them, "camadas
#' estratificadas [...] e/ou distribuicao irregular [...] do carbono
#' organico" (Cap 1, pp. 35-36), three-valued: one of them is enough, and a
#' sign that cannot be told (clay or carbon not recorded) leaves the test
#' undecided only when the other does not hold.
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_top_cm Numeric threshold or option (see Details).
#' @param min_clay_swing Numeric threshold or option (see Details).
#' @param either Join the two signs by "or" (TRUE) or "and" (FALSE).
#' @noRd
test_fluvic_stratification <- function(h, max_top_cm = 100,
                                          min_clay_swing = 8,
                                          either = FALSE) {
  cl <- which(!is.na(h$top_cm) & h$top_cm < max_top_cm)
  if (length(cl) < 3L) {
    return(.subtest_result(
      passed = FALSE, layers = integer(0),
      notes = sprintf("Need >= 3 layers within top %g cm; have %d",
                       max_top_cm, length(cl))
    ))
  }

  clays <- h$clay_pct[cl]
  ocs   <- h$oc_pct[cl]

  if (any(is.na(clays)) && !isTRUE(either)) {
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "clay_pct"))
  }

  # Stratification (fluvic) = ERRATIC clay with depth -- a depositional
  # peak/valley, NOT a monotonic pedogenic trend (e.g. an A->Bt clay increase is
  # NOT stratification). Require an interior layer where the clay swing reverses
  # direction, both adjacent swings >= min_clay_swing. The old
  # `any(swings >= min_clay_swing)` fired on any single clay change, so under an
  # OR it wrongly made every textural-B soil fluvic (v0.9.135).
  swings <- abs(diff(clays))
  d <- diff(clays)
  texture_alternates <- FALSE
  if (length(d) >= 2L && !anyNA(clays)) {
    for (i in seq_len(length(d) - 1L)) {
      if (abs(d[i]) >= min_clay_swing && abs(d[i + 1]) >= min_clay_swing &&
            sign(d[i]) != 0 && sign(d[i + 1]) != 0 &&
            sign(d[i]) != sign(d[i + 1])) {
        texture_alternates <- TRUE; break
      }
    }
  }

  # "Irregular decrease of OC with depth" (fluvic) = a GENUINE erratic reversal,
  # not pedogenic noise: a deeper layer whose OC exceeds an overlying layer by
  # >= 0.2% absolute AND >= 1.25x relative (e.g. a buried organic-rich layer /
  # sedimentary stratification). The old `any(diff > 0.1)` proxy fired on any
  # tiny bump, which over-fired once OR-ed with texture (v0.9.135).
  oc_irregular <- if (any(is.na(ocs))) NA else {
    shallower <- ocs[-length(ocs)]; deeper <- ocs[-1]
    rev <- deeper >= shallower + 0.2 & deeper >= 1.25 * shallower
    # Exclude OC increases INTO a spodic illuvial horizon (Bh/Bs/Bhs): that is
    # podzolization (pedogenic), not fluvic sedimentation -- the SiBCS criterion
    # requires the irregular OC to be "nao relacionada a processos
    # pedogeneticos". Without this, every Espodossolo's E->Bh OC jump would read
    # as fluvic.
    desig_deeper <- h$designation[cl][-1]
    spodic_illuv <- !is.na(desig_deeper) & grepl("B[a-z]*[hs]", desig_deeper)
    any(rev & !spodic_illuv)
  }

  if (isTRUE(either)) {
    tex <- if (anyNA(clays)) NA else texture_alternates
    passed <- .usda_or3(tex, oc_irregular)
    return(.subtest_result(
      passed  = passed,
      layers  = if (isTRUE(passed)) cl else integer(0),
      missing = if (is.na(passed))
        c(if (is.na(tex)) "clay_pct", if (is.na(oc_irregular)) "oc_pct")
        else character(0),
      details = list(texture_swings = swings, texture_alternates = tex,
                     oc_irregular = oc_irregular)
    ))
  }

  if (is.na(oc_irregular)) {
    # We can still flag based on texture alone, but mark missing
    if (texture_alternates) {
      return(.subtest_result(passed = TRUE, layers = cl,
                              missing = "oc_pct",
                              notes = "Stratification by texture; OC pattern unverified"))
    } else {
      return(.subtest_result(passed = FALSE, layers = integer(0),
                              missing = "oc_pct"))
    }
  }

  # SiBCS (carater fluvico, Cap 1 p35) and WRB fluvic material are verbatim an
  # OR (stratified texture AND/OR irregular OC). Kept as AND for now: with the
  # OR, an erratic-OC-only Chernozem keys as a Neossolo Fluvico because the
  # package's SiBCS key reaches the Neossolos branch before the stronger orders
  # for it -- a key-ordering issue to fix before the OR is safe. The tightened
  # proxies (reversal-based texture; erratic, non-spodic OC) below still improve
  # accuracy under AND (fewer false-fluvic Argissolos).
  passed <- texture_alternates && oc_irregular
  .subtest_result(
    passed  = passed,
    layers  = if (passed) cl else integer(0),
    details = list(
      texture_swings   = swings,
      texture_alternates = texture_alternates,
      oc_diffs         = diff(ocs),
      oc_irregular     = oc_irregular
    )
  )
}


# ============================================================ v0.3b sub-tests ====

#' Compute exchangeable sodium percentage (ESP)
#'
#' \code{na_cmol / cec_cmol * 100}, returning NA on missing/zero CEC.
#'
#' @noRd
compute_esp <- function(na_cmol, cec_cmol) {
  if (is.na(na_cmol) || is.na(cec_cmol) || cec_cmol <= 0) return(NA_real_)
  na_cmol / cec_cmol * 100
}


#' Test exchangeable sodium percentage above threshold
#'
#' Default 15\% (natric horizon, WRB 2022 Chapter 3).
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_esp_above <- function(h, min_pct = 15, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- compute_esp(h$na_cmol[i], h$cec_cmol[i])
    if (is.na(val)) {
      if (is.na(h$na_cmol[i]))  missing <- c(missing, "na_cmol")
      if (is.na(h$cec_cmol[i])) missing <- c(missing, "cec_cmol")
      next
    }
    details[[as.character(i)]] <- list(
      idx = i, na_cmol = h$na_cmol[i], cec_cmol = h$cec_cmol[i],
      esp_pct = val, threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test for high free-iron content (\code{fe_dcb_pct} >= threshold)
#'
#' Default 4\% (an indicator of strong red colour and Fe-richness; used
#' as a v0.3 simplified marker for nitic horizon's typical Fe content).
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_pct Numeric threshold or option (see Details).
#' @param candidate_layers Numeric threshold or option (see Details).
#' @noRd
test_fe_dcb_above <- function(h, min_pct = 4, candidate_layers = NULL) {
  cl <- .candidate_layers(h, candidate_layers)
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in cl) {
    val <- h$fe_dcb_pct[i]
    if (is.na(val)) { missing <- c(missing, "fe_dcb_pct"); next }
    details[[as.character(i)]] <- list(
      idx = i, fe_dcb_pct = val,
      threshold = min_pct, passed = val >= min_pct
    )
    if (val >= min_pct) passing <- c(passing, i)
  }
  evaluated <- length(details)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test for an abrupt textural change between adjacent horizons
#'
#' WRB 2022 planic criterion: clay content of the underlying horizon is
#' at least double that of the overlying horizon, with the transition
#' occurring within 7.5 cm vertical distance. v0.3 implements the
#' clay-doubling test plus an optional \code{boundary_distinctness}
#' check (must be \code{"abrupt"} or \code{"very abrupt"} on the upper
#' horizon).
#'
#' @param h Numeric threshold or option (see Details).
#' @param min_ratio Numeric threshold or option (see Details).
#' @param require_abrupt_boundary Numeric threshold or option (see Details).
#' @noRd
test_abrupt_textural_change <- function(h, min_ratio = 2.0,
                                          require_abrupt_boundary = TRUE) {
  if (nrow(h) < 2L) {
    return(.subtest_result(
      passed = FALSE, layers = integer(0),
      notes = "Fewer than 2 horizons -- abrupt textural change inapplicable"
    ))
  }
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in seq.int(2L, nrow(h))) {
    above <- h$clay_pct[i - 1L]; here <- h$clay_pct[i]
    if (is.na(above) || is.na(here)) {
      missing <- c(missing, "clay_pct")
      next
    }
    if (above <= 0) next
    ratio <- here / above
    boundary_ok <- if (!require_abrupt_boundary) TRUE
                    else if (is.na(h$boundary_distinctness[i - 1L])) FALSE
                    else grepl("abrupt", h$boundary_distinctness[i - 1L],
                                  ignore.case = TRUE)
    if (require_abrupt_boundary && is.na(h$boundary_distinctness[i - 1L])) {
      missing <- c(missing, "boundary_distinctness")
    }
    ok <- isTRUE(ratio >= min_ratio) && isTRUE(boundary_ok)
    details[[as.character(i)]] <- list(
      above_idx = i - 1L, here_idx = i,
      above_clay = above, here_clay = here, ratio = ratio,
      boundary = h$boundary_distinctness[i - 1L],
      boundary_ok = boundary_ok, passed = ok
    )
    if (ok) passing <- c(passing, i)
  }
  any_evaluable <- length(details) > 0L
  passed <- if (length(passing) > 0L) TRUE
            else if (!any_evaluable && length(missing) > 0L) NA
            else FALSE
  .subtest_result(passed = passed, layers = passing,
                   missing = missing, details = details)
}


#' Test for stagnic redox features (perched water signature)
#'
#' Distinct from gleyic (groundwater): stagnic = redoximorphic features
#' in some layer within the upper \code{max_top_cm} (default 100) AND
#' redox in deeper layers DROPS substantially (decay to < third of the
#' shallow value). The decay condition is what separates perched water
#' (sits above an impermeable layer; deeper soil is not saturated)
#' from groundwater-driven gleying (saturation continues with depth).
#'
#' @param h Numeric threshold or option (see Details).
#' @param max_top_cm Numeric threshold or option (see Details).
#' @param min_redox_pct Numeric threshold or option (see Details).
#' @param decay_factor Numeric threshold or option (see Details).
#' @noRd
test_stagnic_pattern <- function(h, max_top_cm = 100, min_redox_pct = 5,
                                    decay_factor = 3) {
  cl <- which(!is.na(h$top_cm) & h$top_cm <= max_top_cm)
  if (length(cl) < 2L) {
    return(.subtest_result(passed = FALSE, layers = integer(0)))
  }
  redox <- h$redoximorphic_features_pct
  if (all(is.na(redox))) {
    return(.subtest_result(passed = NA, layers = integer(0),
                            missing = "redoximorphic_features_pct"))
  }

  # For every candidate layer with redox >= threshold, check whether
  # ALL deeper layers fall below redox / decay_factor (i.e., the redox
  # decays substantially with depth -> perched-water signature).
  passing <- integer(0)
  details <- list()
  for (i in cl) {
    r_i <- redox[i]
    if (is.na(r_i) || r_i < min_redox_pct) next
    deeper <- which(!is.na(h$top_cm) & h$top_cm >= h$bottom_cm[i])
    if (length(deeper) == 0L) next
    deeper_redox <- redox[deeper]
    if (all(is.na(deeper_redox))) next
    deeper_max <- max(deeper_redox, na.rm = TRUE)
    decays <- deeper_max < r_i / decay_factor
    details[[as.character(i)]] <- list(
      shallow_idx = i, shallow_redox = r_i,
      deeper_max = deeper_max, decay_factor = decay_factor,
      passed = decays
    )
    if (decays) passing <- c(passing, i)
  }

  .subtest_result(
    passed  = length(passing) > 0L,
    layers  = passing,
    details = details
  )
}


# ============================================================== aggregation ====

#' Aggregate sub-test results into a passed/missing summary
#'
#' Used by every diagnostic-level function. \code{layers_passing} is the
#' intersection of \code{layers} across the listed sub-tests; \code{passed}
#' is \code{TRUE} if that intersection is non-empty, \code{NA} if no test
#' could be evaluated and missing attributes were reported, and
#' \code{FALSE} otherwise.
#'
#' @noRd
aggregate_subtests <- function(tests, layer_tests = NULL,
                                  exclusions = character(0)) {
  if (is.null(layer_tests)) layer_tests <- names(tests)
  layer_tests <- setdiff(layer_tests, exclusions)

  layer_lists <- lapply(tests[layer_tests], function(t) {
    if (is.null(t$layers)) integer(0) else t$layers
  })
  layers_passing <- if (length(layer_lists) == 0L) {
    integer(0)
  } else {
    Reduce(intersect, layer_lists)
  }

  excluded_failed <- vapply(exclusions, function(e) {
    isFALSE(tests[[e]]$passed)
  }, logical(1))
  if (any(excluded_failed)) {
    layers_passing <- integer(0)
  }

  missing <- unique(unlist(lapply(tests, function(t) t$missing)))
  if (is.null(missing)) missing <- character(0)

  any_test_na <- any(vapply(tests, function(t) is.na(t$passed), logical(1)))

  # v0.9.486: layers left undecided by a subtest count as possible ones.
  # When no layer passes every subtest but some layer could, once its
  # missing values are known, the horizon is undecided, not absent.
  possible_any <- FALSE
  if (length(layers_passing) == 0L && length(layer_lists) > 0L &&
      !any(excluded_failed)) {
    possible_lists <- lapply(tests[layer_tests], .subtest_possible)
    possible_any <- length(Reduce(intersect, possible_lists)) > 0L
  }

  passed <- if (length(layers_passing) > 0L) {
    TRUE
  } else if (any_test_na && length(missing) > 0L) {
    NA
  } else if (possible_any) {
    NA
  } else {
    FALSE
  }

  list(passed = passed, layers = layers_passing, missing = missing)
}
