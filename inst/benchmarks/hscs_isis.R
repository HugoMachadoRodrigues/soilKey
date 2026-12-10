# =============================================================================
# soilKey -- offline benchmark of the Hungarian diagnostic soil classification
# (HSCS 2024; Micheli et al. 2024, second approximation) on the ISIS reference
# profiles from Hungary (v0.9.495, Hugo's decision of 2026-12-08, audit C7).
#
# ISRIC's ISIS holds 20 profiles from Hungary (HU001-HU020) labelled in the
# Hungarian genetic classification (the older system the HSCS replaces). Their
# genetic unit is mapped to the HSCS type by the correlation the text gives in
# its section 9 (pp. 38-46), with the alternatives it allows where a genetic
# unit splits (a rendzina on hard rock within 25 cm is a Kozethatasu talaj,
# one on deeper or softer rock a Barnafold, Karbonat talaj or Foldeskopar;
# an eroded chernozem rich in carbonate a Karbonat talaj). The mapping is
# soilKey's reading of section 9, written below with the page of each row.
#
# OFFLINE. This script downloads nothing and queries no service. It reads a
# cache of raw ISIS profiles (the list of profiles as the ISIS GraphQL server
# returns them, saved with saveRDS), from, in this order:
#   1. the first argument;
#   2. the environment variable SOILKEY_ISIS_CACHE;
#   3. file.path(tools::R_user_dir("soilKey", "cache"), "isis", "profiles.rds").
# It stops if none exists. ISIS data are ISRIC's (educational and
# non-commercial use, source acknowledged: isis_citation()); they are not
# shipped with soilKey.
#
# Usage:
#   Rscript hscs_isis.R [cache.rds] [report.csv]
# From R:
#   source(system.file("benchmarks", "hscs_isis.R", package = "soilKey"))
#   b <- hscs_isis_benchmark(cache = "profiles.rds")
#
# Scoring: the type soilKey assigns against the mapped type (strict) and
# against the mapped type or one of its alternatives (with the alternatives).
# A type is provisional when a type keyed before it could not be decided
# (most Hungarian ISIS profiles have an EC but no soluble salts, which the
# Szoloncsak talajok read, so that type is undecided in most of them).
# =============================================================================

# The genetic unit of each profile (Hungarian genetic classification, as the
# ISIS label gives it) and its HSCS type by section 9 of the text; `alt`, the
# other types section 9 allows for that unit.
.hscs_isis_map <- data.frame(
  id = sprintf("HU%03d", 1:20),
  unit = c("karbonatos futohomok", "fekete rendzina", "agyagbemosodasos barna erdotalaj",
           "pangovizes barna erdotalaj", "barnafold", "rozsdabarna erdotalaj (homokon)",
           "csernozjom barna erdotalaj", "meszlepedekes csernozjom", "alfoldi meszlepedekes csernozjom",
           "reti csernozjom", "szodas szoloncsak", "szoloncsak-szolonyec", "reti szolonyec",
           "reti szolonyec", "sztyeppesedo reti szolonyec", "szolonyeces reti talaj", "reti talaj",
           "lapi talaj", "lapi talaj", "karbonatos ontestalaj"),
  expected = c("HOM", "KOZ", "AGY", "AGY", "BAR", "HOM", "BAR", "MEZ", "MEZ", "MEZ", "SZK", "SZN",
               "SZN", "SZN", "SZN", "RET", "RET", "LAP", "LAP", "HOR"),
  alt = c("", "BAR;KAR;FOL", "", "", "", "BAR;AGY", "AGY", "KAR", "KAR", "KAR", "", "SZK", "", "",
          "", "DUZ;SZN", "DUZ", "", "", "DUZ"),
  page = c("45", "40", "44", "44", "45", "44-45", "44-45", "43", "43", "43", "41", "40-41", "40",
           "40", "40", "41-42", "41-42", "38", "38", "46"),
  stringsAsFactors = FALSE)

hscs_isis_cache <- function(cache = NULL) {
  cands <- c(cache, Sys.getenv("SOILKEY_ISIS_CACHE", ""),
             file.path(tools::R_user_dir("soilKey", "cache"), "isis", "profiles.rds"))
  cands <- path.expand(cands[!is.na(cands) & nzchar(cands)])
  hit <- cands[file.exists(cands)]
  if (!length(hit))
    stop("No ISIS cache found (tried: ", paste(cands, collapse = ", "), "). ",
         "Give the path of the saved ISIS profiles as the first argument or in ",
         "SOILKEY_ISIS_CACHE; this script downloads nothing.", call. = FALSE)
  hit[1]
}

hscs_isis_benchmark <- function(cache = NULL, out = NULL, verbose = TRUE) {
  if (!"soilKey" %in% loadedNamespaces() &&
      !suppressPackageStartupMessages(requireNamespace("soilKey", quietly = TRUE)))
    stop("This script needs the soilKey package (0.9.495 or later); install it first.", call. = FALSE)
  raw <- readRDS(hscs_isis_cache(cache))
  hu <- Filter(function(p) identical(p$countryCode, "HU"), raw)
  codes <- vapply(hu, function(p) as.character(p$profileCode %||% NA), "")
  rules <- soilKey::load_rules("hscs2024")
  map <- .hscs_isis_map
  rows <- lapply(seq_len(nrow(map)), function(i) {
    id <- map$id[i]
    j <- match(id, codes)
    if (verbose) message(sprintf("[%d/%d] %s", i, nrow(map), id))
    # v0.9.500 (Hugo, 2026-12-09): a profile with no horizons is counted
    # apart (no_horizons), not as an error; the scores do not change
    p <- if (is.na(j)) NULL else
      tryCatch(soilKey::isis_profile_to_pedon(hu[[j]]), error = function(e) NULL)
    nh <- !is.null(p) && (is.null(p$horizons) || !nrow(p$horizons))
    r <- if (is.null(p) || nh) NULL else tryCatch(
      suppressWarnings(soilKey::classify_hscs2024(p, rules = rules, on_missing = "silent")),
      error = function(e) NULL)
    got <- if (is.null(r)) NA_character_ else r$levels$code[r$levels$level == "types"][1]
    alt <- strsplit(map$alt[i], ";")[[1]]
    data.frame(id = id, unit = map$unit[i], expected = map$expected[i], alternatives = map$alt[i],
               page = map$page[i], got = got,
               strict = !is.na(got) && got == map$expected[i],
               with_alternatives = !is.na(got) && got %in% c(map$expected[i], alt),
               provisional_because = if (is.null(r)) NA_character_
                                     else paste(r$provisional_because, collapse = "; "),
               name = if (is.null(r)) NA_character_ else r$name,
               no_horizons = nh, error = !is.na(j) && is.null(r) && !nh,
               stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  cat(sprintf("HSCS type agreement on ISIS Hungary: strict %d/%d, with the alternatives of section 9 %d/%d; provisional %d\n",
              sum(d$strict), nrow(d), sum(d$with_alternatives), nrow(d),
              sum(!is.na(d$provisional_because) & nzchar(d$provisional_because))))
  cat(sprintf("Profiles with no horizons, not classified: %d. Classification errors: %d.\n",
              sum(d$no_horizons), sum(d$error)))
  if (!is.null(out)) utils::write.csv(d, out, row.names = FALSE)
  invisible(d)
}

if (sys.nframe() == 0L && !interactive()) {
  a <- commandArgs(TRUE)
  b <- hscs_isis_benchmark(cache = if (length(a) >= 1) a[1] else NULL,
                           out = if (length(a) >= 2) a[2] else NULL, verbose = FALSE)
  print(b[, c("id", "expected", "alternatives", "got", "strict", "with_alternatives")], row.names = FALSE)
}
