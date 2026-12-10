# v0.9.500 (Hugo, 2026-12-09): the benchmark functions skip the profiles that
# have no horizons and count them apart (n_no_horizons). Every classify_*()
# refuses such a profile (.classify_require_horizons(), error class
# soilKey_no_horizons), so a benchmark that looped over them counted the
# refusals as classification errors: 31 of the 974 ISIS profiles, which carry
# no layers or only a sample row. The classifiers keep their error.

# TRUE when the pedon has at least one horizon row.
.pedon_has_horizons <- function(p) {
  h <- tryCatch(p$horizons, error = function(e) NULL)
  !is.null(h) && NROW(h) > 0L
}

# The pedons with horizons, the number left out and their identifiers.
# `pedons` is a list of PedonRecords (other elements are kept, as the
# benchmark's own reader decides what they are).
.benchmark_drop_no_horizons <- function(pedons) {
  if (!length(pedons))
    return(list(pedons = pedons, n_no_horizons = 0L, ids = character(0)))
  is_pr <- vapply(pedons, function(p) inherits(p, "PedonRecord"), NA)
  keep <- !is_pr | vapply(pedons, .pedon_has_horizons, NA)
  ids <- vapply(pedons[!keep], function(p)
    as.character(tryCatch(p$site$id, error = function(e) NULL) %||% NA), "")
  list(pedons = pedons[keep], n_no_horizons = sum(!keep), ids = unname(ids))
}

# The line a verbose benchmark prints about them.
.benchmark_no_horizons_note <- function(tag, n) {
  if (n > 0L)
    sprintf("[%s] %d profile(s) without horizons skipped (n_no_horizons)", tag, n)
  else character(0)
}
