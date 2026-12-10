# =============================================================================
# soilKey -- offline benchmark of the Japanese keys (SCSJ 2017 and CSCJ 2011)
# on the ISIS reference profiles from Japan (v0.9.495; Hugo, 2026-12-08,
# audit C7).
#
# ISRIC's ISIS holds four profiles from Japan (JP001-JP004). Their local
# classification gives the old Japanese name (the Classification of
# Cultivated Soils in Japan: Ando soils, Brown Lowland soils, with the paddy
# and gleyed variants), not an SCSJ or CSCJ class. The old names are scored
# at the great group they map to in each key: Ando to Andosols, Lowland to
# the Fluvic soils (SCSJ) or the Lowland soils (CSCJ), and so on
# (.jp_isis_map below); a name the map does not cover is not scored. Four
# profiles say little: this is a check on the loader and the keys, not an
# estimate of agreement.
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
#   Rscript jp_isis.R [cache.rds] [report.md]
# From R:
#   source(system.file("benchmarks", "jp_isis.R", package = "soilKey"))
#   b <- jp_isis_benchmark(cache = "profiles.rds", out = "report.md")
# =============================================================================

# Old Japanese names (regular expression, case ignored) and the great group
# each maps to in the SCSJ 2017 and in the CSCJ 2011. Tried in order.
.jp_isis_map <- data.frame(
  pattern = c("man-?made|reclaimed|artificial", "peat|muck", "podzol", "ando",
              "dark red", "lowland|alluvial", "red|yellow", "pseudogley|gley",
              "brown forest", "regosol|lithosol|sand dune"),
  scsj2017 = c("A", "B", "D", "C", NA, "E", "F", "G", "I", "J"),
  cscj2011 = c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J"),
  stringsAsFactors = FALSE)

.jp_isis_target <- function(label, system) {
  if (is.na(label)) return(NA_character_)
  for (i in seq_len(nrow(.jp_isis_map)))
    if (grepl(.jp_isis_map$pattern[i], label, ignore.case = TRUE)) return(.jp_isis_map[[system]][i])
  NA_character_
}

jp_isis_cache <- function(cache = NULL) {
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

jp_isis_benchmark <- function(cache = NULL, out = NULL, verbose = TRUE) {
  if (!"soilKey" %in% loadedNamespaces() &&
      !suppressPackageStartupMessages(requireNamespace("soilKey", quietly = TRUE)))
    stop("This script needs the soilKey package (0.9.495 or later); install it first.", call. = FALSE)
  path <- jp_isis_cache(cache)
  raw <- readRDS(path)
  jp <- Filter(function(p) identical(p$countryCode, "JP"), raw)
  if (!length(jp)) stop("The cache holds no ISIS profile from Japan.", call. = FALSE)
  jp <- jp[order(vapply(jp, function(p) as.character(p$profileCode %||% ""), ""))]
  codes <- vapply(jp, function(p) as.character(p$profileCode %||% NA), "")
  lab <- vapply(jp, function(p) {
    v <- unlist(lapply(p$localClassifications, function(z) z$classificationName))
    if (length(v)) paste(v, collapse = " | ") else NA_character_
  }, "")
  one <- function(i, system) {
    p <- tryCatch(soilKey::isis_profile_to_pedon(jp[[i]]), error = function(e) NULL)
    fn <- if (system == "scsj2017") soilKey::classify_scsj2017 else soilKey::classify_cscj2011
    # v0.9.500 (Hugo, 2026-12-09): a profile with no horizons is counted
    # apart (no_horizons), not as an error; the scores do not change
    nh <- !is.null(p) && (is.null(p$horizons) || !nrow(p$horizons))
    r <- if (is.null(p) || nh) NULL else
      tryCatch(suppressWarnings(fn(p, on_missing = "silent")), error = function(e) NULL)
    lv <- if (!is.null(r) && is.data.frame(r$levels)) r$levels else NULL
    gg <- if (!is.null(lv) && nrow(lv)) lv$code[1L] else NA_character_
    target <- .jp_isis_target(lab[i], system)
    data.frame(system = system, profile = codes[i], label = lab[i], target = target,
               great_group = gg, name = if (is.null(r)) NA_character_ else as.character(r$name %||% NA),
               provisional = !is.null(r) && length(r$provisional_because) > 0L,
               grade = if (is.null(r)) NA_character_ else as.character(r$evidence_grade %||% NA),
               agree = if (is.na(target)) NA else !is.na(gg) && gg == target,
               no_horizons = nh, error = is.null(r) && !nh,
               stringsAsFactors = FALSE)
  }
  d <- do.call(rbind, lapply(c("scsj2017", "cscj2011"), function(s) do.call(rbind, lapply(seq_along(jp), one, system = s))))
  score <- do.call(rbind, lapply(split(d, d$system), function(z) {
    s <- !is.na(z$agree)
    data.frame(system = z$system[1L], profiles = nrow(z), scored = sum(s), agree = sum(z$agree[s]),
               provisional = sum(z$provisional), stringsAsFactors = FALSE)
  }))
  res <- list(profiles = d, score = score,
              n_no_horizons = tapply(d$no_horizons, d$system, sum),
              n_error = tapply(d$error, d$system, sum),
              version = as.character(utils::packageVersion("soilKey")),
              cache = basename(path))
  md <- .jp_isis_report(res)
  if (!is.null(out)) {
    writeLines(md, out, useBytes = TRUE)
    if (verbose) message("Report written to ", out)
  } else if (verbose) {
    cat(md, sep = "\n")
  }
  invisible(res)
}

.jp_isis_report <- function(res) {
  d <- res$profiles; sc <- res$score
  yn <- function(x) ifelse(is.na(x), "not scored", ifelse(x, "yes", "no"))
  lines <- c(sprintf("# SCSJ 2017 and CSCJ 2011 on the ISIS profiles from Japan (soilKey %s)", res$version), "",
             sprintf("Offline run on the cache `%s`. Old Japanese names scored at the great group they map to.", res$cache), "",
             "| System | Profiles | Scored | Great group agrees | Provisional |", "|---|--:|--:|--:|--:|")
  for (i in seq_len(nrow(sc)))
    lines <- c(lines, sprintf("| %s | %d | %d | %d | %d |", sc$system[i], sc$profiles[i], sc$scored[i],
                              sc$agree[i], sc$provisional[i]))
  for (sy in names(res$n_no_horizons))
    lines <- c(lines, "", sprintf("%s: profiles with no horizons, not classified: %d. Classification errors: %d.",
                                  sy, res$n_no_horizons[[sy]], res$n_error[[sy]]))
  lines <- c(lines, "", "| System | Profile | Label | Target | soilKey | Agrees | Provisional |",
             "|---|---|---|---|---|---|---|")
  for (i in seq_len(nrow(d)))
    lines <- c(lines, sprintf("| %s | %s | %s | %s | %s | %s | %s |", d$system[i], d$profile[i],
                              ifelse(is.na(d$label[i]), "(none)", d$label[i]),
                              ifelse(is.na(d$target[i]), "", d$target[i]),
                              ifelse(is.na(d$name[i]), "(none)", d$name[i]), yn(d$agree[i]),
                              ifelse(d$provisional[i], "yes", "no")))
  c(lines, "", "Source: ISRIC World Soil Reference Collection (ISIS); see `soilKey::isis_citation()`.")
}

if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

if (sys.nframe() == 0L && !interactive()) {
  a <- commandArgs(trailingOnly = TRUE)
  jp_isis_benchmark(cache = if (length(a) >= 1L) a[1] else NULL,
                    out = if (length(a) >= 2L) a[2] else NULL)
}
