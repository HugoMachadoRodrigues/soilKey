# =============================================================================
# v0.9.99 -- per-attribute evidence grade.
#
# The global compute_evidence_grade() collapses a whole pedon to a single
# A/B/C/D/E letter. For the photo-only pipeline (and for the provenance-
# weighted uncertainty MC in v0.9.100) we need the grade resolved per
# (horizon, attribute) cell, so that a profile mixing measured texture,
# spectra-predicted CEC and SoilGrids-inferred pH can be reasoned about
# attribute by attribute.
# =============================================================================


# Map a provenance source code to an evidence-grade letter.
# A = measured, B = predicted_spectra, C = extracted_vlm,
# D = inferred_prior, E = user_assumed.
#
# v0.9.476: the letters follow the authority order of PedonRecord
# (provenance_authority()), so the value that wins a cell never carries a
# worse grade than the one it displaced. Up to v0.9.475 inferred_prior was C
# and extracted_vlm D while the authority order ran the other way: a value
# read from the profile's own description replaced a value inferred from
# other soils, and the grade went down from C to D. The order is by how
# directly a value observes the horizon it is recorded for: measured on it
# (A); predicted from its own spectrum by a calibrated model (B); read from
# its own description, laboratory sheet or photograph by a vision-language
# model (C); estimated from somewhere else -- neighbouring horizons of the
# profile, other soils, a map, a class default (D); assumed (E). How precise
# a value is travels separately, in the confidence of its provenance row.
.source_to_grade <- function(source) {
  map <- c(measured          = "A",
           predicted_spectra = "B",
           extracted_vlm     = "C",
           inferred_prior    = "D",
           user_assumed      = "E")
  out <- unname(map[source])
  out[is.na(out)] <- "E"
  out
}


# A model reading graded C must be one the model itself vouches for. The
# extraction prompts tie confidence 0.5 to the conditions of a reliable
# reading (for a photograph: a Munsell card or calibrated colour reference
# in frame, even light, a clean face; inst/prompts/extract_munsell_from_photo.md),
# so a reading below 0.5 is, by the model's own account, an estimate, and it
# is graded D with the other estimates (v0.9.476). A transcription from a
# description or laboratory sheet keeps C (the 124 values read from the field
# description of the book Keying Soils with R came back at 0.80 to 0.97); a colour guessed from a photograph without a card (at most about
# 0.4) gets D, the grade photographs had before.
.VLM_RELIABLE_CONFIDENCE <- 0.5

.provenance_grade <- function(source, confidence = NULL) {
  g <- .source_to_grade(source)
  if (!is.null(confidence)) {
    conf <- suppressWarnings(as.numeric(confidence))
    low  <- source %in% "extracted_vlm" & !is.na(conf) &
      conf < .VLM_RELIABLE_CONFIDENCE
    g[low] <- "D"
  }
  g
}


# The provenance row that holds the value of each (horizon, attribute) cell:
# the last row recorded for the cell. PedonRecord$add_measurement() appends a
# row only when it writes the value -- a weaker source that it refuses leaves
# no row -- so the last row is the one whose value the cell holds, whether a
# stronger source replaced a weaker one or `overwrite = TRUE` put a weaker
# source over a stronger one. A replaced row no longer describes the value and
# does not count towards the grade (v0.9.476). v0.9.476 took the most
# authoritative row instead, which kept the grade of a measured profile whose
# values had been replaced by predictions (overwrite = TRUE) at A; v0.9.477
# takes the last.
.provenance_winners <- function(prov) {
  prov <- as.data.frame(prov, stringsAsFactors = FALSE)
  if (nrow(prov) == 0L) return(prov)
  key <- paste(prov$horizon_idx, prov$attribute, sep = "\r")
  prov[!duplicated(key, fromLast = TRUE), , drop = FALSE]
}


#' Per-attribute provenance-aware evidence grade
#'
#' Resolves the evidence grade of every \code{(horizon, attribute)} cell
#' that carries a provenance entry. Where a cell has more than one entry
#' (a value re-sourced over the profile's lifetime) the last entry counts:
#' it is the one whose value the cell holds, because
#' \code{PedonRecord$add_measurement()} records an entry only when it writes
#' the value.
#'
#' Grades: \code{A} measured, \code{B} predicted from spectra, \code{C}
#' extracted by a vision-language model from the profile's own description
#' or photograph with confidence 0.5 or more, \code{D} estimated from
#' somewhere else (neighbouring horizons, other soils, a spatial prior, a
#' class default) or read by a model with confidence below 0.5, \code{E}
#' user-assumed. Up to v0.9.475
#' C and D were the other way round, against the authority order.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{data.table} with columns \code{horizon_idx},
#'         \code{attribute} and \code{grade}, sorted by horizon then
#'         attribute. A pedon with no provenance entries yields a
#'         zero-row table.
#' @seealso \code{\link{classify_from_photos}}, the global
#'          evidence grade reported on every \code{\link{ClassificationResult}}.
#' @examples
#' p <- make_ferralsol_canonical()
#' compute_per_attribute_evidence_grade(p)   # all-measured -> all grade A
#' @export
compute_per_attribute_evidence_grade <- function(pedon) {
  if (!inherits(pedon, "PedonRecord")) {
    rlang::abort("`pedon` must be a PedonRecord")
  }
  empty <- data.table::data.table(
    horizon_idx = integer(0),
    attribute   = character(0),
    grade       = character(0)
  )
  prov <- pedon$provenance
  if (is.null(prov) || nrow(prov) == 0L) return(empty)

  win <- .provenance_winners(prov)
  out <- data.table::data.table(
    horizon_idx = as.integer(win$horizon_idx),
    attribute   = as.character(win$attribute),
    grade       = .provenance_grade(win$source, win$confidence)
  )
  data.table::setorder(out, horizon_idx, attribute)
  out[]
}
