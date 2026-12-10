# =============================================================================
# v0.9.278 -- NatSoil, the national soil site database of CSIRO (Australia),
# read through its public API, and a benchmark of classify_asc3() against the
# orders the surveyors gave. The data are licensed per site (most under
# CC BY 4.0); they are not shipped with soilKey. fetch_natsoil() saves the
# API's JSON to a folder of the user's choice, load_natsoil_pedons() turns
# it into PedonRecords, and benchmark_natsoil() compares the orders.
# =============================================================================

.NATSOIL_API <- "https://soils.csiro.au/data/natsoil-api/sites"

# Exchangeable cations: the extraction methods of NatSoil (Rayment and
# Lyons 2011), in order of preference; "15_NR" is a method not recorded.
.NATSOIL_BASE_METHODS <- c("15A1", "15A2", "15A3", "15B1", "15B2", "15D1", "15D2", "15D3",
                           "15E1", "15F1", "15C1", "15_NR")

# Laboratory codes read for each attribute, in order of preference (codes
# are matched whatever their case). The units are already soilKey's: %, and
# meq/100g, which is cmol(+)/kg. "_NR" codes are methods not recorded.
.NATSOIL_LAB <- list(
  clay_pct   = list(codes = c("P10_CF_C", "P10_PB_C", "P10A1_C", "P10_I_C", "P10_HYD_C", "2Z2_C",
                              "P10_S_2", "P10_NR_C")),
  ph_h2o     = list(codes = c("4A1", "4_NR")),
  ph_cacl2   = list(codes = c("4B1", "4B2")),
  na_cmol    = list(codes = paste0(.NATSOIL_BASE_METHODS, "_NA")),
  ca_cmol    = list(codes = paste0(.NATSOIL_BASE_METHODS, "_CA")),
  mg_cmol    = list(codes = paste0(.NATSOIL_BASE_METHODS, "_MG")),
  k_cmol     = list(codes = paste0(.NATSOIL_BASE_METHODS, "_K")),
  cec_cmol   = list(codes = c("15A2_CEC", "15A1_CEC", "15B1_CEC", "15B2_CEC", "15D1_CEC", "15D2_CEC",
                              "15D3_CEC", "15I1", "15I3", "15C1_CEC", "15F3", "15_NR_CEC")),
  ecec_cmol  = list(codes = c("15J1", "15J1_ECEC", "15J_H", "15_NR")),
  esp_pct    = list(codes = c("15N1", "15_NR_ESP")),
  oc_pct     = list(codes = c("6B2", "6B3", "6_DC", "6A1", "6Z")),
  fe_dcb_pct = list(codes = c("13C1_FE", "13_C_FE", "13C_C_FE")),
  caco3_pct  = list(codes = c("19A1", "19B1", "19_COL", "19B_NR")),
  ec_1to5_dS_m = list(codes = c("3A1", "3_NR")),
  # v0.9.495 (Hugo, 2026-12-08, audit C11): total gypsum (Rayment and Lyons
  # 2011, method 11A1; NatSoil gives it in %), for the gypsum tests
  caso4_pct  = list(codes = c("11A1"))
)

# A value below the detection limit ("<x") is read as x / 2 unless x lies
# above a limit the keys read for that attribute, where the value is unknown.
.NATSOIL_CENSOR_LIMIT <- c(caco3_pct = 0.5, na_cmol = 0.18, esp_pct = 6, fe_dcb_pct = 5,
                           oc_pct = 12, clay_pct = 10)

#' Download NatSoil sites and profiles (CSIRO)
#'
#' Reads NatSoil, the national soil site database of CSIRO, through its
#' public API and saves the JSON it returns in \code{dir}: first every
#' public site (pages of \code{page_size} sites, without horizons, in
#' \code{dir/sites}), then, for each site whose licence allows external use
#' (and, by default, that carries an order of the Australian Soil
#' Classification), its horizons, samples and laboratory results (one file
#' per site in \code{dir/profiles}). Files already in \code{dir} are not
#' downloaded again, so an interrupted run can be resumed. The data are
#' licensed per site, most under CC BY 4.0; cite them as each site's
#' \code{citation} field says (kept in \code{site$citation} by
#' \code{\link{load_natsoil_pedons}}).
#'
#' The whole site pass is about 150 requests and the profile pass one request
#' per site (about 9,800 with an ASC order), with a pause between them.
#'
#' @param dir Folder for the downloaded files (created when missing).
#' @param classified_only Download profiles only for sites with an ASC order.
#' @param max_sites Maximum number of profiles to download in this call.
#' @param page_size Sites per page in the site pass.
#' @param pause Seconds to wait between requests.
#' @param verbose Print progress.
#' @return Invisibly, a data frame of the sites selected for the profile
#'   pass: \code{agency_code}, \code{proj_code}, \code{s_id}, the ASC order
#'   given (\code{asc_order}), \code{file} and whether it is on disk
#'   (\code{fetched}).
#' @references CSIRO. CSIRO National Soil Site Database (NatSoil).
#'   https://doi.org/10.25919/sg5w-ny87
#' @seealso \code{\link{load_natsoil_pedons}}, \code{\link{benchmark_natsoil}}.
#' @examples
#' \dontrun{
#' fetch_natsoil("natsoil")
#' peds <- load_natsoil_pedons("natsoil")
#' benchmark_natsoil(peds)
#' }
#' @export
fetch_natsoil <- function(dir, classified_only = TRUE, max_sites = Inf, page_size = 200L,
                          pause = 0.3, verbose = TRUE) {
  if (!requireNamespace("httr", quietly = TRUE) || !requireNamespace("jsonlite", quietly = TRUE))
    stop("fetch_natsoil() needs the 'httr' and 'jsonlite' packages.", call. = FALSE)
  sdir <- file.path(dir, "sites"); pdir <- file.path(dir, "profiles")
  dir.create(sdir, recursive = TRUE, showWarnings = FALSE)
  dir.create(pdir, recursive = TRUE, showWarnings = FALSE)
  # site pass, page by page, until an empty page
  page <- 1L
  repeat {
    f <- file.path(sdir, sprintf("page_s%d_%05d.json.gz", as.integer(page_size), page))
    if (!file.exists(f)) {
      body <- .natsoil_get(list(page_num = page, page_size = page_size, horizons = "false"))
      .natsoil_write(body, f)
      Sys.sleep(pause)
    }
    n <- length(.natsoil_read_json(f))
    if (verbose) message(sprintf("NatSoil site pass: page %d, %d sites", page, n))
    if (n == 0L) break
    page <- page + 1L
  }
  sites <- .natsoil_site_list(sdir, classified_only, page_size)
  sites$file <- file.path(pdir, .natsoil_safe(sites$agency_code), .natsoil_safe(sites$proj_code),
                          paste0(.natsoil_safe(sites$s_id), ".json.gz"))
  todo <- which(!file.exists(sites$file))
  if (is.finite(max_sites)) todo <- utils::head(todo, max_sites)
  if (verbose) message(sprintf("NatSoil profile pass: %d sites selected, %d to download",
                               nrow(sites), length(todo)))
  for (k in seq_along(todo)) {
    i <- todo[k]
    body <- tryCatch(.natsoil_get(list(agency_code = sites$agency_code[i], proj_code = sites$proj_code[i],
                                       s_id = sites$s_id[i], horizons = "true", samples = "true",
                                       labResults = "true")),
                     error = function(e) { if (verbose) message("  ", conditionMessage(e)); NULL })
    if (!is.null(body)) {
      dir.create(dirname(sites$file[i]), recursive = TRUE, showWarnings = FALSE)
      .natsoil_write(body, sites$file[i])
    }
    if (verbose && k %% 200L == 0L) message(sprintf("  %d of %d", k, length(todo)))
    Sys.sleep(pause)
  }
  sites$fetched <- file.exists(sites$file)
  invisible(sites)
}

# One request to the NatSoil API, with retries; returns the body as text.
.natsoil_get <- function(query, tries = 4L, timeout = 240) {
  ua <- httr::user_agent("soilKey (R package; https://github.com/HugoMachadoRodrigues/soilKey)")
  last <- NULL
  for (attempt in seq_len(tries)) {
    r <- tryCatch(httr::GET(.NATSOIL_API, query = query, httr::timeout(timeout), ua),
                  error = function(e) e)
    if (!inherits(r, "error") && httr::status_code(r) == 200L)
      return(httr::content(r, as = "text", encoding = "UTF-8"))
    last <- if (inherits(r, "error")) conditionMessage(r) else paste("HTTP", httr::status_code(r))
    Sys.sleep(5 * attempt)
  }
  stop(sprintf("NatSoil API request failed (%s): %s", last,
               paste(names(query), unlist(query), sep = "=", collapse = "&")), call. = FALSE)
}

# Written to a temporary file and renamed, so that an interrupted write
# leaves no truncated file behind.
.natsoil_write <- function(text, file) {
  tmp <- paste0(file, ".part")
  con <- gzfile(tmp, "w", encoding = "UTF-8")
  writeLines(text, con, useBytes = TRUE)
  close(con)
  file.rename(tmp, file)
}

.natsoil_read_json <- function(file) {
  txt <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

.natsoil_safe <- function(x) gsub("[^A-Za-z0-9._-]", "_", as.character(x))

# A field of a JSON record, NA when missing or null.
.ns <- function(x, k) {
  v <- x[[k]]
  if (is.null(v) || length(v) == 0L) NA else v
}

# Is the site licensed for external use (a Creative Commons licence)?
.natsoil_licensed <- function(s) {
  grepl("creativecommons\\.org/licenses", as.character(.ns(s, "usage_license")), ignore.case = TRUE)
}

# The first observation of a site that carries an ASC order (or the first
# observation, when none does and classified = FALSE).
.natsoil_observation <- function(s, classified = TRUE) {
  obs <- s$z_observations %||% list()
  has <- vapply(obs, function(o) nzchar(trimws(as.character(.ns(o, "o_asc_ord") %|NA|% ""))), NA)
  if (any(has)) return(obs[[which(has)[1L]]])
  if (!classified && length(obs)) return(obs[[1L]])
  NULL
}

`%|NA|%` <- function(a, b) if (length(a) == 0L || is.na(a)) b else a

# The licensed sites of the site pages (of one page size), with their ASC
# order.
.natsoil_site_list <- function(sdir, classified_only = TRUE, page_size = 200L) {
  rows <- list()
  pat <- sprintf("^page_s%d_[0-9]+\\.json(\\.gz)?$", as.integer(page_size))
  for (f in sort(list.files(sdir, pattern = pat, full.names = TRUE))) {
    for (s in .natsoil_read_json(f)) {
      if (!.natsoil_licensed(s)) next
      o <- .natsoil_observation(s, classified = classified_only)
      if (classified_only && is.null(o)) next
      rows[[length(rows) + 1L]] <- data.frame(
        agency_code = as.character(.ns(s, "agency_code")), proj_code = as.character(.ns(s, "proj_code")),
        s_id = as.character(.ns(s, "s_id")),
        asc_order = if (is.null(o)) NA_character_ else trimws(as.character(.ns(o, "o_asc_ord"))),
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(data.frame(agency_code = character(0), proj_code = character(0),
                                       s_id = character(0), asc_order = character(0)))
  unique(do.call(rbind, rows))
}

#' Read NatSoil profiles as pedons
#'
#' Turns the profile files saved by \code{\link{fetch_natsoil}} (or any JSON
#' of the NatSoil API with horizons, samples and laboratory results) into
#' \code{\link{PedonRecord}} objects for \code{\link{classify_asc3}} and the
#' other keys. Sites whose licence does not allow external use are left out.
#'
#' The horizons keep their designation in the Australian notation (lithologic
#' prefix, master, subdivision and suffixes), depths in cm, the field texture
#' grade, boundary distinctness and shape, the grade and type of the first structure
#' (lenticular when any structure is), the moist and the dry matrix colours
#' (a colour with no moisture status is read as moist),
#' slickensides, crack width, coarse fragments (abundance classes at their
#' middle, added up to at most 100 \%; unknown when a record has no
#' abundance), calcareous segregations (a record with only its nature is a
#' template and is not read; one with a form or size but no abundance counts
#' as very few, 1 \%), cementation of pans, effervescence, plasticity type and
#' the moisture when described.
#'
#' Laboratory results are matched to the horizons by depth: a sample counts
#' for the horizon it is filed under where they overlap, and for another one
#' when it lies mostly within it, weighed by the overlap (a sample with no
#' usable depth counts for the horizon it is filed under). Codes are matched
#' whatever their case, the "not recorded" methods included. A value below
#' the detection limit, written "<x", is read as half the limit, unless the
#' limit lies above a limit the keys read for that property (0.5 \% CaCO3,
#' 0.18 cmol/kg Na, an ESP of 6, 5 \% free Fe, 12 \% organic C, 10 \% clay),
#' where the value is unknown and the next method is tried. pH in water is
#' the lab 1:5 value (method 4A1, or a pH whose method is not recorded, often
#' the field pH itself); the field pH is used only where the lab has no pH
#' at all. Organic C is the measured value, or an uncorrected Walkley-Black
#' value times 1.3; half the loss on ignition only in peat (an O or P
#' horizon, or a peat field texture). Exchangeable bases and CEC are read
#' whatever the extraction method; a laboratory ESP is kept as
#' \code{esp_pct}. Free iron is read only from dithionite extractions; most
#' profiles have none, which leaves the Ferrosols undecided.
#'
#' The site keeps the surveyors' classification
#' (\code{reference_asc_order}, \code{reference_asc_suborder},
#' \code{reference_asc_great_group}, \code{reference_asc_subgroup}, the
#' confidence \code{reference_asc_confidence}), the drainage class, the
#' landform pattern and element (\code{landform}, \code{landform_element}),
#' the surface condition, the microrelief, coordinates (GDA94), the licence
#' and the citation. Mottles (not biological or mechanical mixing, nor
#' substrate inclusions) give \code{redoximorphic_features_pct} (abundance
#' classes at their middle, added up) and \code{mottle_contrast} (the
#' strongest, faint when distinct and prominent ones are 10 \% or less on
#' their own and faint ones make up the rest); calcareous segregations and
#' calcrete fragments give \code{carbonate_soft_pct} (soft segregations, root
#' linings, tubules, veins and crystals) and \code{carbonate_hard_pct}
#' (nodules, concretions, fragments and laminae, and calcrete coarse
#' fragments), kept only where what is recorded leaves the amount within one
#' carbonate class of the ASC glossary (a segregation of unknown form may be
#' soft or hard, a fragment of unknown lithology calcrete; coarse fragments
#' not recorded count as none; segregations not recorded leave the soft
#' amount unknown, and the hard one unless calcrete alone exceeds 50 \%).
#' Ferruginous and bauxite nodules give \code{ferric_nodules_pct} and
#' \code{bauxitic_nodules_pct}; since 0.9.285 manganiferous nodules give
#' \code{manganiferous_nodules_pct}, and gypseous and saline segregations
#' \code{gypsum_visible_pct} and \code{halite_visible_pct}. Only what is
#' recorded counts (a segregation of unrecorded nature or form is not one of
#' them); the amount is NA when no segregation is recorded, and NaN when the
#' recorded classes leave it on either side of 20 \% (50 \% for halite),
#' which the key reads as undecided. Abundance classes of several
#' records are added as ranges (each class strictly between its limits).
#' Laboratory EC of a 1:5 extract gives \code{ec_1to5_dS_m}, and since
#' 0.9.495 total gypsum (method 11A1) \code{caso4_pct}; the soil
#' strength gives \code{strength_dry} or \code{strength_moist} by the moisture
#' of its record; the size class of the first structure gives
#' \code{ped_size_max_mm}. Since 0.9.292, for the families: \code{gravel_pct}
#' (the coarse fragments of a gravel size class, 2-60 mm, or of no size
#' recorded; NaN, unknown, when such a record has no abundance),
#' \code{water_repellence}, and at the site the coarse fragments of the
#' ground surface (\code{surface_coarse_fragments_pct}, all sizes, and
#' \code{surface_gravel_pct}; NA when none is recorded, NaN when a record has
#' no abundance) and the surveyors' family codes by position
#' (\code{reference_asc_family}, \code{"B;E;M;O;V"}).
#'
#' @param path A folder (searched recursively for \code{.json} and
#'   \code{.json.gz} files) or a vector of files.
#' @param classified_only Keep only sites with an ASC order.
#' @param max_n Optional maximum number of files read (a random sample;
#'   a profile file of \code{\link{fetch_natsoil}} holds one site).
#' @param seed Optional seed for that sample.
#' @param verbose Print a summary.
#' @return A named list of \code{\link{PedonRecord}} objects (names are
#'   \code{agency_project_site}).
#' @references CSIRO. CSIRO National Soil Site Database (NatSoil).
#'   https://doi.org/10.25919/sg5w-ny87
#' @seealso \code{\link{fetch_natsoil}}, \code{\link{benchmark_natsoil}}.
#' @export
load_natsoil_pedons <- function(path, classified_only = TRUE, max_n = NULL, seed = NULL,
                                verbose = TRUE) {
  if (!requireNamespace("jsonlite", quietly = TRUE))
    stop("load_natsoil_pedons() needs the 'jsonlite' package.", call. = FALSE)
  files <- if (length(path) == 1L && dir.exists(path)) {
    list.files(file.path(path, if (dir.exists(file.path(path, "profiles"))) "profiles" else ""),
               pattern = "\\.json(\\.gz)?$", recursive = TRUE, full.names = TRUE)
  } else path
  # the site pages of fetch_natsoil() hold no horizons
  pages <- grepl("(^|[/\\\\])page_s?[0-9_]+\\.json(\\.gz)?$", files)
  if (any(pages) && verbose)
    message(sprintf("NatSoil: %d site page files skipped (they hold no horizons; read the profile files)",
                    sum(pages)))
  files <- files[!pages]
  if (!is.null(max_n) && length(files) > max_n) {
    if (!is.null(seed)) set.seed(seed)
    files <- sample(files, max_n)
  }
  out <- list(); bad <- 0L; skipped <- 0L; failed <- 0L
  for (f in files) {
    recs <- tryCatch(.natsoil_read_json(f), error = function(e) NULL)
    if (is.null(recs)) { bad <- bad + 1L; next }
    if (!is.null(names(recs))) recs <- list(recs)
    for (s in recs) {
      p <- tryCatch(.natsoil_site_to_pedon(s, classified_only), error = function(e) e)
      if (inherits(p, "error")) { failed <- failed + 1L; next }
      if (is.null(p)) { skipped <- skipped + 1L; next }
      out[[p$site$id]] <- p
    }
  }
  if (verbose) message(sprintf(paste("NatSoil: %d pedons from %d files (%d sites left out: no licence,",
                                     "no ASC order or no horizons; %d failed; %d unreadable files)"),
                               length(out), length(files), skipped, failed, bad))
  out
}

# NatSoil code tables (Australian Soil and Land Survey Field Handbook).
.NATSOIL_CODES <- list(
  boundary = c(A = "abrupt", C = "clear", D = "diffuse", G = "gradual", S = "sharp"),
  shape = c(B = "broken", I = "irregular", S = "smooth", T = "tongued", W = "wavy"),
  grade = c(G = "structureless", V = "structureless", W = "weak", M = "moderate", S = "strong"),
  grade_type = c(G = "single-grain", V = "massive"),
  ped_type = c(AB = "angular blocky", CA = "cast", CO = "columnar", GR = "granular", LE = "lenticular",
               PL = "platy", PO = "polyhedral", PR = "prismatic", SB = "subangular blocky"),
  effervescence = c(N = "none", S = "slight", M = "moderate", H = "strong", V = "very strong"),
  drainage = c("1" = "very poorly drained", "2" = "poorly drained", "3" = "imperfectly drained",
               "4" = "moderately well drained", "5" = "well drained", "6" = "rapidly drained"),
  cf_mid = c("0" = 0, "1" = 1, "2" = 6, "3" = 15, "4" = 35, "5" = 70, "6" = 95),
  repellence = c(N = "non-repellent", R = "repellent", S = "strongly repellent"),
  seg_mid = c("0" = 0, "1" = 1, "2" = 6, "3" = 15, "4" = 35, "5" = 60),
  mott_mid = c("0" = 0, "1" = 1, "2" = 6, "3" = 15, "4" = 35),
  cementation = c("0" = NA, "1" = "weakly", "2" = "moderately", "3" = "strongly", "4" = "indurated"),
  crack_cm = c("1" = 0.2, "2" = 0.5, "3" = 1, "4" = 2, "5" = 5),
  cutan_abun = c("0" = "absent", "1" = "few", "2" = "common", "3" = "many"),
  water = c(D = "dry", T = "moderately moist", M = "moist", W = "wet"),
  plasticity = c(N = "none", U = "subplastic", T = "strongly subplastic", S = "superplastic"),
  strength = c("0" = "loose", "1" = "very weak", "2" = "weak", "3" = "firm", "4" = "very firm", "5" = "strong",
               "6" = "very strong", "7" = "rigid"),
  ped_size_max = c("1" = 2, "2" = 5, "3" = 10, "4" = 20, "5" = 50, "6" = 100, "7" = 200, "8" = 500, "9" = Inf),
  pan_type = c(A = "alcrete", C = "organic pan", D = "duripan", E = "ferricrete", F = "fragipan", I = "thin ironpan",
               K = "calcrete", L = "silcrete", M = "manganiferous pan", N = "densipan", O = "other pan",
               R = "red-brown hardpan", T = "ortstein", V = "cultivation pan", Z = "none"),
  landform_pattern = c(ALF = "alluvial fan", ALP = "alluvial plain", ANA = "anastomatic plain",
    BAD = "badlands", BAR = "bar plain", BEA = "beach ridge plain", CAL = "caldera", CHE = "chenier plain",
    COR = "coral reef", COV = "covered plain", DEL = "delta", DUN = "dunefield", ESC = "escarpment",
    FLO = "flood plain", HIL = "hills", KAR = "karst", LAC = "lacustrine plain", LAV = "lava plain",
    LON = "longitudinal dunefield", LOW = "low hills", MAD = "made land", MAR = "marine plain",
    MEA = "meander plain", MET = "meteor crater", MOU = "mountains", PAR = "parabolic dunefield",
    PED = "pediment", PEP = "pediplain", PLA = "plain", PLT = "plateau", PLY = "playa plain",
    PNP = "peneplain", RIS = "rises", SAN = "sand plain", SHF = "sheet-flood fan",
    STA = "stagnant alluvial plain", TEL = "terraced land (alluvial)", TER = "terrace (alluvial)",
    TID = "tidal flat", VOL = "volcano"),
  landform_element = c(ALC = "alcove", BAN = "bank", BAR = "bar", BEA = "beach", BEN = "bench", BER = "berm",
    BKP = "backplain", BOU = "blow out", BRI = "beach ridge", BRK = "breakaway", CBE = "channel bench",
    CFS = "cliff-foot slope", CIR = "cirque", CLI = "cliff", CON = "cone", COS = "cut-over surface",
    CRA = "crater", CUT = "cutface", DAM = "dam", DBA = "deflation basin", DDE = "drainage depression",
    DOC = "collapse doline", DOL = "doline", DUB = "barchan dune", DUC = "dunecrest",
    DUF = "linear or longitudinal (seif) dune", DUH = "hummocky (weakly oriented) dune", DUN = "dune",
    DUP = "parabolic dune", DUS = "duneslope", EMB = "embankment", EST = "estuary", FAN = "fan",
    FIL = "fill-top", FLD = "flood-out", FOO = "footslope", FOR = "foredune", GUL = "gully",
    HCR = "hillcrest", HSL = "hillslope", ITF = "intertidal flat", LAG = "lagoon", LAK = "lake",
    LDS = "landslide", LEV = "levee", LUN = "lunette", MAA = "maar", MOU = "mound", OXB = "ox-bow",
    PED = "pediment", PIT = "pit", PLA = "plain", PLY = "playa", PST = "prior stream", REC = "risecrest",
    REF = "reef flat", RER = "residual rise", RES = "riseslope", RFL = "rock flat", RPL = "rock platform",
    SCA = "scarp", SCD = "scald", SCR = "scroll", SFS = "scarp-foot slope", SRP = "scroll plain",
    STB = "stream bed", STC = "stream channel", STF = "supratidal flat", SUS = "summit surface",
    SWL = "swale", SWP = "swamp", TAL = "talus", TDC = "tidal creek", TDF = "tidal flat",
    TEF = "terrace flat", TEP = "terrace plain", TOR = "tor", TRE = "trench", TUM = "tumulus",
    VLF = "valley flat")
)

.natsoil_map <- function(v, table) {
  v <- as.character(v)
  if (length(v) != 1L || is.na(v) || !v %in% names(.NATSOIL_CODES[[table]])) return(NA_character_)
  unname(.NATSOIL_CODES[[table]][[v]])
}

# The samples of an observation: their depths (metres), the horizon they
# are filed under, and their results by code (upper case), with the limit of
# any "<x" value.
.natsoil_samples <- function(hz) {
  num <- function(v) suppressWarnings(as.numeric(v))
  out <- list()
  for (k in seq_along(hz)) for (smp in hz[[k]]$z_samples %||% list()) {
    vals <- list(); lim <- list()
    for (r in smp$z_lab_results %||% list()) {
      code <- toupper(as.character(.ns(r, "labm_code"))); v <- num(.ns(r, "labr_value"))
      if (is.na(code) || is.na(v)) next
      if (identical(trimws(as.character(.ns(r, "labr_value_prefix") %|NA|% "")), "<")) {
        lim[[code]] <- max(lim[[code]] %||% -Inf, v); v <- v / 2
      }
      vals[[code]] <- c(vals[[code]], v)
    }
    out[[length(out) + 1L]] <- list(top = num(.ns(smp, "samp_upper_depth")), bot = num(.ns(smp, "samp_lower_depth")),
                                    link = k, vals = lapply(vals, mean), lim = lim)
  }
  out
}

# The laboratory results of horizon k. A sample counts for the horizon it is
# filed under where they overlap, and for another horizon when it lies
# mostly (half or more of its depth) within it; it is weighed by the
# overlap. A sample with no usable depth (none, a point, or reversed) counts
# for the horizon it is filed under, weighed by that horizon's thickness;
# when the horizon has no depth, every sample filed under it counts alike.
# Returns the weighted mean of each code and the largest "<x" limit that
# entered it.
.natsoil_lab <- function(samples, k, top, bot) {
  vals <- list(); lim <- list()
  h_ok <- !is.na(top) && !is.na(bot) && bot > top
  for (smp in samples) {
    s_ok <- !is.na(smp$top) && !is.na(smp$bot) && smp$bot > smp$top
    w <- if (!h_ok || !s_ok) {
      if (smp$link == k) (if (h_ok) bot - top else 1) else 0
    } else {
      ov <- max(0, min(bot, smp$bot) - max(top, smp$top))
      if (smp$link == k || ov >= 0.5 * (smp$bot - smp$top)) ov else 0
    }
    if (w <= 0) next
    for (code in names(smp$vals)) {
      vals[[code]] <- rbind(vals[[code]], c(smp$vals[[code]], w))
      if (!is.null(smp$lim[[code]])) lim[[code]] <- max(lim[[code]] %||% -Inf, smp$lim[[code]])
    }
  }
  list(value = vapply(vals, function(m) sum(m[, 1] * m[, 2]) / sum(m[, 2]), 0), lim = lim)
}

# The first code of `codes` with a usable result, times `factor`; a result
# below a detection limit that, times `factor`, lies above the limit the keys
# read for `attr` is not usable (the next code is tried).
.natsoil_first <- function(lab, codes, attr = NULL, factor = 1) {
  cap <- if (is.null(attr)) NA else .NATSOIL_CENSOR_LIMIT[attr]
  for (code in toupper(codes)[toupper(codes) %in% names(lab$value)]) {
    if (!is.na(cap) && !is.null(lab$lim[[code]]) && lab$lim[[code]] * factor > cap) next
    return(unname(lab$value[[code]]) * factor)
  }
  NA_real_
}

.natsoil_horizon <- function(h, lab) {
  get <- function(attr) .natsoil_first(lab, .NATSOIL_LAB[[attr]]$codes, attr)
  st <- h$z_structures %||% list()
  st1 <- if (length(st)) st[[1L]] else list()
  grade_code <- .ns(st1, "str_ped_grade")
  stype <- .natsoil_map(grade_code, "grade_type")
  if (is.na(stype)) stype <- .natsoil_map(.ns(st1, "str_ped_type"), "ped_type")
  if (any(vapply(st, function(z) identical(.ns(z, "str_ped_type"), "LE"), NA))) stype <- "lenticular"
  # colours: the moist ones to the moist columns, the dry ones to the dry
  cols <- h$z_colours %||% list()
  pick <- function(stat) { z <- Filter(function(z) identical(.ns(z, "col_moisture_stat"), stat), cols)
                           if (length(z)) z[[1L]] else list() }
  cm <- pick("M"); cd <- pick("D")
  # a colour with no moisture status is read as moist (the standard
  # condition of the Field Handbook) when no moist colour is recorded
  if (!length(cm)) cm <- { z <- Filter(function(z) is.na(.ns(z, "col_moisture_stat")), cols)
                           if (length(z)) z[[1L]] else list() }
  # slickensides (cutan type K) at their abundance (few when not given, none
  # when given as 0); other cutans recorded and no slickensides: absent
  cut <- h$z_cutans %||% list()
  slk <- vapply(cut, function(z) identical(.ns(z, "cutan_type"), "K"), NA)
  slick <- if (any(slk)) (.natsoil_map(.ns(cut[[which(slk)[1L]]], "cutan_abun"), "cutan_abun") %|NA|% "few")
           else if (length(cut)) "absent" else NA_character_
  cracks <- h$z_cracks %||% list()
  cw <- suppressWarnings(max(vapply(cracks, function(z) {
    k <- as.character(.ns(z, "crack_width")); if (!is.na(k) && k %in% names(.NATSOIL_CODES$crack_cm)) .NATSOIL_CODES$crack_cm[[k]] else NA_real_
  }, 0), na.rm = TRUE))
  if (!is.finite(cw)) cw <- NA_real_
  # coarse fragments: the abundance classes at their middle, added up and
  # capped at 100 %; a record with no abundance leaves the total unknown
  cfs <- h$z_coarse_frags %||% list()
  cf_each <- vapply(cfs, function(z) {
    k <- as.character(.ns(z, "cf_abun")); if (!is.na(k) && k %in% names(.NATSOIL_CODES$cf_mid)) .NATSOIL_CODES$cf_mid[[k]] else NA_real_
  }, 0)
  cf <- if (!length(cfs) || anyNA(cf_each)) NA_real_ else min(100, sum(cf_each))
  # gravel (2-60 mm, the ASC family): the records of a gravel size class, or
  # of no size recorded (larger fragments are recorded by their size); NaN
  # (unknown) when a gravel record has no abundance
  cf_size <- vapply(cfs, function(z) as.character(.ns(z, "cf_size")), "")
  grav <- is.na(cf_size) | cf_size %in% c("1", "2", "3")
  gravel <- if (!length(cfs)) NA_real_ else if (anyNA(cf_each[grav])) NaN else min(100, sum(cf_each[grav]))
  # calcareous segregations: a record with only its nature (no abundance,
  # form or size) is a template, not an observation; one with a form or size
  # but no abundance is read as very few (1 %)
  segs <- Filter(function(z) !is.na(.ns(z, "seg_abun")) || !is.na(.ns(z, "seg_form")) || !is.na(.ns(z, "seg_size")),
                 h$z_segregations %||% list())
  kseg <- Filter(function(z) identical(.ns(z, "seg_nature"), "K"), segs)
  seg_amt <- function(z) { k <- as.character(.ns(z, "seg_abun"))
    if (!is.na(k) && k %in% names(.NATSOIL_CODES$seg_mid)) .NATSOIL_CODES$seg_mid[[k]] else 1 }
  seg_k <- if (length(kseg)) max(vapply(kseg, seg_amt, 0)) else if (length(segs)) 0 else NA_real_
  # soft and hard carbonate (ASC carbonate classes): soft segregations, root
  # linings, tubules, veins and crystals are soft; nodules, concretions,
  # fragments and laminae are hard, with calcrete coarse fragments. A
  # calcareous segregation of unknown form may be either, a coarse fragment
  # of unknown lithology may be calcrete: the amount is kept when what is
  # recorded leaves it within one carbonate class of the glossary (soft below
  # 2, 2 to 20, above 20 %; hard below 20, 20 to 50, above 50 %), at the
  # middle of what is possible, and is unknown otherwise. Coarse fragments
  # not recorded are read as none (as for the Arenosols); segregations not
  # recorded leave the segregations unknown.
  # Each abundance class is read as lying strictly between its limits (a
  # value on a class limit could be put in either class), and the amounts of
  # several records are added as ranges.
  eps <- 1e-6
  open_iv <- function(lo, hi) if (hi > lo) c(lo + if (lo > 0) eps else 0, hi - eps) else c(lo, hi)
  seg_iv <- function(z) {
    k <- as.character(.ns(z, "seg_abun"))
    b <- list("0" = c(0, 0), "1" = c(0, 2), "2" = c(2, 10), "3" = c(10, 20), "4" = c(20, 50), "5" = c(50, 100))
    v <- if (!is.na(k) && k %in% names(b)) b[[k]] else c(0, 2)        # no abundance: very few
    open_iv(v[1L], v[2L])
  }
  cf_iv <- function(z) {
    k <- as.character(.ns(z, "cf_abun"))
    b <- list("0" = c(0, 0), "1" = c(0, 2), "2" = c(2, 10), "3" = c(10, 20), "4" = c(20, 50), "5" = c(50, 90),
              "6" = c(90, 100))
    if (!is.na(k) && k %in% names(b)) open_iv(b[[k]][1L], b[[k]][2L]) else c(0, 100)
  }
  iv_sum <- function(ivs, keep) if (!any(keep)) c(0, 0) else
    c(sum(vapply(ivs[keep], `[`, 0, 1L)), sum(vapply(ivs[keep], `[`, 0, 2L)))
  forms <- vapply(kseg, function(z) as.character(.ns(z, "seg_form")), "")
  kiv <- lapply(kseg, seg_iv)
  # a segregation of unrecorded or unidentified nature may be calcareous
  useg <- Filter(function(z) { v <- as.character(.ns(z, "seg_nature")); is.na(v) || v %in% c("U", "O") }, segs)
  uforms <- vapply(useg, function(z) as.character(.ns(z, "seg_form")), "")
  uiv <- lapply(useg, seg_iv)
  civ <- lapply(cfs, cf_iv)
  lith <- vapply(cfs, function(z) as.character(.ns(z, "cf_lith")), "")
  soft_k <- iv_sum(kiv, forms %in% c("S", "R", "T", "V", "X"))
  hard_k <- iv_sum(kiv, forms %in% c("N", "C", "F", "L"))
  unk_k <- iv_sum(kiv, is.na(forms))
  kc <- iv_sum(civ, lith %in% "KC"); kc_unk <- iv_sum(civ, is.na(lith))
  in_class <- function(lo, hi, cuts) {
    if (is.na(lo) || is.na(hi)) return(NA_real_)
    lo <- min(100, lo); hi <- min(100, hi)
    if (lo == hi) return(lo)
    bin <- function(v) if (v < cuts[1L]) 1L else if (v <= cuts[2L]) 2L else 3L
    if (bin(lo) == bin(hi)) round((lo + hi) / 2, 3) else NA_real_
  }
  seg_known <- length(segs) > 0L
  u_soft <- iv_sum(uiv, !(uforms %in% c("N", "C", "F", "L")))[2L]
  u_hard <- iv_sum(uiv, !(uforms %in% c("S", "R", "T", "V", "X")))[2L]
  carb_soft <- if (seg_known) in_class(soft_k[1L], soft_k[2L] + unk_k[2L] + u_soft, c(2, 20)) else NA_real_
  carb_hard <- if (seg_known) in_class(hard_k[1L] + kc[1L], hard_k[2L] + unk_k[2L] + u_hard + kc[2L] + kc_unk[2L], c(20, 50))
               else in_class(kc[1L], 100, c(20, 50))
  # nodules and concretions recorded as ferruginous or ferromanganiferous
  # (ferric horizon), aluminous (bauxitic) or manganiferous (manganic), more
  # than 20 %; gypseous segregations (visible gypsum, gypsic horizon, more
  # than 20 %) and saline ones (halite, Halic, more than 50 %). Only what is
  # recorded counts: a segregation whose nature or form is not recorded is
  # not one of them (not recorded is read as absent). NA when no segregation
  # is recorded at all; NaN when the recorded classes leave the amount on
  # either side of the limit (unknown: the key reads it as undecided)
  nat <- vapply(segs, function(e) as.character(.ns(e, "seg_nature")), "")
  sform <- vapply(segs, function(e) as.character(.ns(e, "seg_form")), "")
  siv <- lapply(segs, seg_iv)
  amount <- function(keep, cut) {
    if (!seg_known) return(NA_real_)
    iv <- iv_sum(siv, keep); lo <- min(100, iv[1L]); hi <- min(100, iv[2L])
    if (lo == hi) lo else if (lo > cut || hi <= cut) round((lo + hi) / 2, 3) else NaN
  }
  nodule <- sform %in% c("N", "C")
  fe_nod <- amount(nat %in% c("F", "N") & nodule, 20); bx_nod <- amount(nat %in% "A" & nodule, 20)
  mn_nod <- amount(nat %in% "M" & nodule, 20)
  gyp_vis <- amount(nat %in% "Y", 20); salt_vis <- amount(nat %in% "Z", 50)
  # soil strength by the moisture of its record (dry; moderately moist or
  # moist), and the size of the most common peds of the first structure
  strg <- h$z_strengths %||% list()
  strength_at <- function(stats) {
    z <- Filter(function(e) as.character(.ns(e, "strg_moisture_stat")) %in% stats, strg)
    if (length(z)) .natsoil_map(.ns(z[[1L]], "strg_class"), "strength") else NA_character_
  }
  ped_size <- { k <- as.character(.ns(st1, "str_ped_size"))
    if (!is.na(k) && k %in% names(.NATSOIL_CODES$ped_size_max)) .NATSOIL_CODES$ped_size_max[[k]] else NA_real_ }
  # mottles (type M, or of unrecorded type; biological or mechanical mixing
  # and substrate inclusions are not mottles): abundance classes at their
  # middle, added up. Their contrast is the strongest recorded, read as the
  # ASC's mottled horizon reads it (more than 10 % distinct or prominent
  # mottles): faint when the distinct and prominent ones are 10 % or less on
  # their own and faint ones make up the rest, and unknown when mottles of
  # unrecorded contrast could change that.
  mots <- Filter(function(z) !(as.character(.ns(z, "mott_type")) %in% c("X", "Y", "Z")), h$z_mottles %||% list())
  a <- vapply(mots, function(z) { k <- as.character(.ns(z, "mott_abun"))
    if (!is.na(k) && k %in% names(.NATSOIL_CODES$mott_mid)) .NATSOIL_CODES$mott_mid[[k]] else NA_real_ }, 0)
  ctr <- vapply(mots, function(z) as.character(.ns(z, "mott_contrast")), "")
  mot_pct <- if (!length(mots) || anyNA(a)) NA_real_ else min(100, sum(a))
  strongest <- if (any(ctr %in% "P")) "prominent" else if (any(ctr %in% "D")) "distinct" else NA_character_
  dp <- ctr %in% c("D", "P"); fnt <- ctr %in% "F"
  mot_contrast <- if (!length(mots)) NA_character_
    else if (anyNA(a)) { if (!is.na(strongest)) strongest else if (all(fnt)) "faint" else NA_character_ }
    else if (sum(a[dp]) > 10) strongest
    else if (sum(a[dp]) + sum(a[!dp & !fnt]) > 10) NA_character_
    else if (sum(a) > 10) "faint"
    else if (!is.na(strongest)) strongest else if (all(fnt)) "faint" else NA_character_
  pans <- h$z_pans %||% list()
  # the kinds of pan recorded in the horizon ("none" when recorded absent)
  pkinds <- unique(stats::na.omit(vapply(pans, function(z) .natsoil_map(.ns(z, "pan_type"), "pan_type"), "")))
  pan_kind <- if (!length(pkinds)) NA_character_ else if (all(pkinds == "none")) "none"
              else paste(setdiff(pkinds, "none"), collapse = "; ")
  cem <- if (length(pans)) {
    lv <- suppressWarnings(max(vapply(pans, function(z) suppressWarnings(as.integer(.ns(z, "pan_cementation"))), 0L), na.rm = TRUE))
    if (is.finite(lv)) .natsoil_map(lv, "cementation") else NA_character_
  } else NA_character_
  # pH: the lab value in water; the field pH only where the lab has no pH
  ph <- get("ph_h2o"); ph_ca <- get("ph_cacl2")
  if (is.na(ph) && is.na(ph_ca)) {
    phs <- h$z_phs %||% list()
    if (length(phs)) ph <- suppressWarnings(as.numeric(.ns(phs[[1L]], "ph_value")))
  }
  tex <- .ns(h, "h_texture"); q <- .ns(h, "h_texture_qual")
  master <- toupper(as.character(.ns(h, "h_desig_master") %|NA|% ""))
  # organic C: measured, or uncorrected Walkley-Black x 1.3; half the loss
  # on ignition only in peat (elsewhere it carries water and carbonate)
  oc <- get("oc_pct")
  if (is.na(oc)) oc <- .natsoil_first(lab, "6A1_UC", "oc_pct", factor = 1.3)
  peat <- master %in% c("O", "P") || identical(.asc_texture(tex)$grade, "peat")
  if (is.na(oc) && peat) oc <- .natsoil_first(lab, "2_LOI", "oc_pct", factor = 0.5)
  fe <- get("fe_dcb_pct")
  if (is.na(fe)) fe <- .natsoil_first(lab, "13C1_FE203", "fe_dcb_pct", factor = 0.6994)
  top <- suppressWarnings(as.numeric(.ns(h, "h_depth_upper"))); bot <- suppressWarnings(as.numeric(.ns(h, "h_depth_lower")))
  num <- function(z, k) suppressWarnings(as.numeric(.ns(z, k)))
  data.frame(
    designation = {
      d <- paste0(.ns(h, "h_desig_num_pref") %|NA|% "", .ns(h, "h_desig_master") %|NA|% "",
                  .ns(h, "h_desig_subdiv") %|NA|% "", .ns(h, "h_desig_suffix") %|NA|% "")
      if (nzchar(d)) d else NA_character_
    },
    top_cm = round(100 * top, 4), bottom_cm = round(100 * bot, 4),     # metres to cm
    field_texture = if (is.na(tex)) NA_character_ else paste0(tex, if (!is.na(q) && q %in% c("+", "-")) q else ""),
    boundary_distinctness = .natsoil_map(.ns(h, "h_bound_distinct"), "boundary"),
    boundary_topography = .natsoil_map(.ns(h, "h_bound_shape"), "shape"),
    structure_grade = .natsoil_map(grade_code, "grade"), structure_type = stype,
    munsell_hue_moist = as.character(.ns(cm, "col_hue")), munsell_value_moist = num(cm, "col_value"),
    munsell_chroma_moist = num(cm, "col_chroma"),
    munsell_hue_dry = as.character(.ns(cd, "col_hue")), munsell_value_dry = num(cd, "col_value"),
    munsell_chroma_dry = num(cd, "col_chroma"),
    effervescence_class = .natsoil_map(.ns(h, "h_carbonate_eff"), "effervescence"),
    slickensides = slick, cracks_width_cm = cw, coarse_fragments_pct = cf, gravel_pct = gravel,
    water_repellence = .natsoil_map(.ns(h, "h_water_repellence"), "repellence"),
    secondary_carbonates_pct = seg_k, carbonate_soft_pct = carb_soft, carbonate_hard_pct = carb_hard,
    redoximorphic_features_pct = mot_pct, mottle_contrast = mot_contrast, cementation_class = cem,
    ferric_nodules_pct = fe_nod, bauxitic_nodules_pct = bx_nod, manganiferous_nodules_pct = mn_nod,
    gypsum_visible_pct = gyp_vis, halite_visible_pct = salt_vis, pan_type = pan_kind,
    strength_dry = strength_at("D"), strength_moist = strength_at(c("T", "M")), ped_size_max_mm = ped_size,
    subplasticity = .natsoil_map(.ns(h, "h_plasticity_type"), "plasticity"),
    soil_water_status = .natsoil_map(.ns(h, "h_soil_water_stat"), "water"),
    clay_pct = get("clay_pct"), ph_h2o = ph, ph_cacl2 = ph_ca,
    na_cmol = get("na_cmol"), ca_cmol = get("ca_cmol"), mg_cmol = get("mg_cmol"), k_cmol = get("k_cmol"),
    cec_cmol = get("cec_cmol"), ecec_cmol = get("ecec_cmol"), esp_pct = get("esp_pct"),
    fe_dcb_pct = fe, oc_pct = oc, caco3_pct = get("caco3_pct"), ec_1to5_dS_m = get("ec_1to5_dS_m"),
    caso4_pct = get("caso4_pct"),
    stringsAsFactors = FALSE)
}

.natsoil_site_to_pedon <- function(s, classified_only = TRUE) {
  if (!.natsoil_licensed(s)) return(NULL)
  o <- .natsoil_observation(s, classified = classified_only)
  if (is.null(o)) return(NULL)
  hz <- o$z_horizons %||% list()
  if (!length(hz)) return(NULL)
  samples <- .natsoil_samples(hz)
  h <- do.call(rbind, lapply(seq_along(hz), function(k) {
    top <- suppressWarnings(as.numeric(.ns(hz[[k]], "h_depth_upper")))
    bot <- suppressWarnings(as.numeric(.ns(hz[[k]], "h_depth_lower")))
    .natsoil_horizon(hz[[k]], .natsoil_lab(samples, k, top, bot))
  }))
  txt <- function(z, key, field) {
    v <- vapply(z, function(e) tolower(as.character(.ns(e, key))), "")
    v <- v[!is.na(v) & nzchar(v)]
    if (length(v)) paste(v, collapse = "; ") else NA_character_
  }
  code <- function(k) { v <- trimws(as.character(.ns(o, k))); if (is.na(v) || !nzchar(v)) NA_character_ else v }
  # coarse fragments on the ground surface (all sizes, and gravel: a gravel
  # size class or no size recorded), as in the horizons
  scf <- o$z_surface_coarse_frags %||% list()
  scf_each <- vapply(scf, function(z) {
    k <- as.character(.ns(z, "scf_abun")); if (!is.na(k) && k %in% names(.NATSOIL_CODES$cf_mid)) .NATSOIL_CODES$cf_mid[[k]] else NA_real_
  }, 0)
  scf_size <- vapply(scf, function(z) as.character(.ns(z, "scf_size")), "")
  # no record: not recorded (NA); a record with no abundance: unknown (NaN)
  sgrav <- is.na(scf_size) | scf_size %in% c("1", "2", "3")
  surface_cf <- if (!length(scf)) NA_real_ else if (anyNA(scf_each)) NaN else min(100, sum(scf_each))
  surface_gravel <- if (!length(scf)) NA_real_ else if (anyNA(scf_each[sgrav])) NaN else min(100, sum(scf_each[sgrav]))
  # the surveyors' family codes, by position ("B;E;M;O;V")
  fam <- vapply(1:5, function(k) { v <- code(paste0("o_asc_fam", k)); if (is.na(v)) "" else v }, "")
  lat <- suppressWarnings(as.numeric(.ns(o, "o_latitude_GDA94") %|NA|% .ns(o, "o_latitude")))
  lon <- suppressWarnings(as.numeric(.ns(o, "o_longitude_GDA94") %|NA|% .ns(o, "o_longitude")))
  site <- list(
    id = paste(.ns(s, "agency_code"), .ns(s, "proj_code"), .ns(s, "s_id"), sep = "_"),
    lat = lat, lon = lon, crs = "EPSG:4283", country = "AU", designation_system = "asc",
    date = as.character(.ns(o, "o_date_desc")),
    drainage_class = .natsoil_map(.ns(o, "o_drainage"), "drainage"),
    landform = .natsoil_map(.ns(s, "s_patt_type"), "landform_pattern"),
    landform_element = .natsoil_map(.ns(s, "s_elem_type"), "landform_element"),
    surface_condition = txt(o$z_surf_conditions %||% list(), "scon_stat_desc"),
    microrelief_form = txt(o$z_micro_reliefs %||% list(), "mr_type_desc"),
    reference_asc_order = code("o_asc_ord"), reference_asc_suborder = code("o_asc_subord"),
    reference_asc_great_group = code("o_asc_gg"), reference_asc_subgroup = code("o_asc_subg"),
    reference_asc_confidence = code("o_asc_conf"),
    reference_asc_family = if (all(!nzchar(fam))) NA_character_ else paste(fam, collapse = ";"),
    surface_coarse_fragments_pct = surface_cf, surface_gravel_pct = surface_gravel,
    licence = as.character(.ns(s, "usage_license")), citation = as.character(.ns(s, "citation")),
    source = "NatSoil (CSIRO)")
  PedonRecord$new(site = site, horizons = ensure_horizon_schema(data.table::as.data.table(h)))
}

# Suborder agreement, over the pedons whose surveyed suborder is one the key
# lists for their surveyed order: the order and the suborder must both agree;
# a pedon is decided when nothing before its order or its suborder was left
# undecided. Also over those whose order agrees.
.natsoil_suborder_summary <- function(res) {
  subs <- load_rules("asc3")$suborders %||% list()
  valid <- vapply(seq_len(nrow(res)), function(i) {
    codes <- vapply(subs[[res$reference[i]]] %||% list(), function(t) as.character(t$code), "")
    !is.na(res$reference_suborder[i]) && res$reference_suborder[i] %in% codes
  }, NA)
  r <- res[valid, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  r$agree_sub <- r$agree & !is.na(r$predicted_suborder) & r$predicted_suborder == r$reference_suborder
  r$decided_sub <- r$decided & !is.na(r$provisional_suborder) & !nzchar(r$provisional_suborder)
  pct <- function(x) if (length(x)) 100 * mean(x) else NA_real_
  g <- r$agree
  key <- paste(r$reference, r$reference_suborder)
  list(n = nrow(r), accuracy = pct(r$agree_sub), decided = sum(r$decided_sub),
       decided_accuracy = pct(r$agree_sub[r$decided_sub]),
       order_agrees = sum(g), accuracy_given_order = pct(r$agree_sub[g]),
       decided_given_order = sum(r$decided_sub & g), decided_accuracy_given_order = pct(r$agree_sub[r$decided_sub & g]),
       recall = vapply(split(r$agree_sub, key), pct, 0),
       confusion_given_order = table(survey = key[g], soilKey = paste(r$predicted[g], r$predicted_suborder[g])))
}

# Great group agreement, over the pedons whose surveyed great group is one
# the key lists under their surveyed order and suborder: order, suborder and
# great group must all agree; decided when nothing before them was left
# undecided. Also over those whose order and suborder agree.
# The subgroups, over the pedons whose survey gives a subgroup of the key
# (the list under its order, suborder and great group), and over those whose
# order, suborder and great group agree (since 0.9.286).
.natsoil_subgroup_summary <- function(res) {
  rules <- load_rules("asc3"); sgs <- rules$subgroups %||% list(); ggs <- rules$great_groups %||% list()
  if (is.null(res$reference_subgroup) || !length(sgs)) return(NULL)
  # the survey's great group must be one of the key under its order and
  # suborder, and its subgroup one of the list under that great group
  key2 <- paste(res$reference, res$reference_suborder, sep = "-")
  no_gg <- vapply(key2, function(k) is.null(ggs[[k]]) && !is.null(sgs[[k]]), NA, USE.NAMES = FALSE)
  valid <- vapply(seq_len(nrow(res)), function(i) {
    if (no_gg[i]) {
      # a suborder with no great groups: its own list
      codes <- vapply(sgs[[key2[i]]], function(t) as.character(t$code), "")
      return(!is.na(res$reference_subgroup[i]) && res$reference_subgroup[i] %in% codes)
    }
    gg_codes <- vapply(ggs[[key2[i]]] %||% list(), function(t) as.character(t$code), "")
    if (is.na(res$reference_great_group[i]) || !(res$reference_great_group[i] %in% gg_codes)) return(FALSE)
    path <- c(res$reference[i], res$reference_suborder[i], res$reference_great_group[i])
    lst <- .level_list(sgs, path, res$reference_great_group[i])
    codes <- vapply(lst %||% list(), function(t) as.character(t$code), "")
    # a list taken from another order (the Rudosolic and Tenosolic Hydrosols,
    # since 0.9.291): a code of any of that order's lists
    from <- rules$subgroups_from[[paste(path, collapse = "-")]]
    from <- if (is.list(from)) from$class else from
    if (!length(codes) && length(from) == 1L) {
      codes <- unique(unlist(lapply(sgs[startsWith(names(sgs), paste0(from, "-"))],
                                    function(l) vapply(l, function(t) as.character(t$code), ""))))
    }
    !is.na(res$reference_subgroup[i]) && res$reference_subgroup[i] %in% codes
  }, NA)
  r <- res[valid, , drop = FALSE]; r_no_gg <- no_gg[valid]
  if (!nrow(r)) return(NULL)
  eq <- function(a, b) !is.na(a) & !is.na(b) & a == b
  gg_ok <- r$agree %in% TRUE & eq(r$predicted_suborder, r$reference_suborder) &
           (eq(r$predicted_great_group, r$reference_great_group) | (r_no_gg & is.na(r$predicted_great_group)))
  r$agree_sg <- gg_ok & eq(r$predicted_subgroup, r$reference_subgroup)
  r$decided_sg <- r$decided %in% TRUE & !is.na(r$provisional_suborder) & !nzchar(r$provisional_suborder) &
                  (r_no_gg | (!is.na(r$provisional_great_group) & !nzchar(r$provisional_great_group))) &
                  !is.na(r$provisional_subgroup) & !nzchar(r$provisional_subgroup)
  pct <- function(x) if (length(x)) 100 * mean(x) else NA_real_
  list(n = nrow(r), accuracy = pct(r$agree_sg), decided = sum(r$decided_sg),
       decided_accuracy = pct(r$agree_sg[r$decided_sg]),
       great_group_agrees = sum(gg_ok), accuracy_given_great_group = pct(r$agree_sg[gg_ok]),
       decided_given_great_group = sum(r$decided_sg & gg_ok),
       decided_accuracy_given_great_group = pct(r$agree_sg[r$decided_sg & gg_ok]))
}

.natsoil_great_group_summary <- function(res) {
  ggs <- load_rules("asc3")$great_groups %||% list()
  if (is.null(res$reference_great_group)) return(NULL)
  valid <- vapply(seq_len(nrow(res)), function(i) {
    codes <- vapply(ggs[[paste(res$reference[i], res$reference_suborder[i], sep = "-")]] %||% list(),
                    function(t) as.character(t$code), "")
    !is.na(res$reference_great_group[i]) && res$reference_great_group[i] %in% codes
  }, NA)
  r <- res[valid, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  sub_ok <- r$agree & !is.na(r$predicted_suborder) & r$predicted_suborder == r$reference_suborder
  r$agree_gg <- sub_ok & !is.na(r$predicted_great_group) & r$predicted_great_group == r$reference_great_group
  r$decided_gg <- r$decided & !is.na(r$provisional_suborder) & !nzchar(r$provisional_suborder) &
                  !is.na(r$provisional_great_group) & !nzchar(r$provisional_great_group)
  pct <- function(x) if (length(x)) 100 * mean(x) else NA_real_
  key <- paste(r$reference, r$reference_suborder, r$reference_great_group)
  list(n = nrow(r), accuracy = pct(r$agree_gg), decided = sum(r$decided_gg),
       decided_accuracy = pct(r$agree_gg[r$decided_gg]),
       suborder_agrees = sum(sub_ok), accuracy_given_suborder = pct(r$agree_gg[sub_ok]),
       decided_given_suborder = sum(r$decided_gg & sub_ok),
       decided_accuracy_given_suborder = pct(r$agree_gg[r$decided_gg & sub_ok]),
       recall = vapply(split(r$agree_gg, key), pct, 0),
       confusion_given_suborder = table(survey = key[sub_ok],
                                        soilKey = paste(r$predicted[sub_ok], r$predicted_suborder[sub_ok],
                                                        r$predicted_great_group[sub_ok])))
}

# The ASC order codes and names.
.ASC_ORDER_CODES <- c(AN = "Anthroposol", OR = "Organosol", PO = "Podosol", VE = "Vertosol",
                      HY = "Hydrosol", KU = "Kurosol", SO = "Sodosol", CH = "Chromosol",
                      CA = "Calcarosol", FE = "Ferrosol", DE = "Dermosol", KA = "Kandosol",
                      RE = "Arenosol", RU = "Rudosol", TE = "Tenosol")

#' Benchmark the Australian order key on NatSoil
#'
#' Classifies NatSoil pedons with \code{\link{classify_asc3}} and compares
#' the order with the one the surveyors gave (\code{site$reference_asc_order}).
#' A pedon is decided when no order before the assigned one was left
#' undecided for missing data; the agreement is given for all pedons and for
#' the decided ones. Most surveys predate the 3rd edition's Arenosols (2021),
#' whose soils earlier editions placed in the Tenosols and Rudosols: the
#' \emph{edition} figures count an Arenosol given to a surveyed Tenosol or
#' Rudosol as agreement, unless the label is of the 3rd edition (the edition
#' a SALI report cites, or a description dated 2022 or later; since
#' 0.9.495).
#'
#' @param pedons A list of \code{\link{PedonRecord}} from
#'   \code{\link{load_natsoil_pedons}}.
#' @param cores Number of processes (\code{parallel::mclapply}; always 1
#'   on Windows).
#' @param verbose Print a summary.
#' @return A list: \code{n}; \code{accuracy} and \code{accuracy_edition};
#'   \code{decided} (count), \code{decided_accuracy} and
#'   \code{decided_accuracy_edition}; \code{by_confidence} (a data frame by
#'   the surveyors' confidence, 1 = all necessary analytical data); \code{recall}
#'   by surveyed order; \code{confusion} (rows the survey, columns soilKey);
#'   \code{first_undecided} (the first order left undecided, among
#'   provisional pedons); \code{suborders}, the same for the suborders where
#'   the key has them (overall, and over the pedons whose order agrees);
#'   \code{great_groups}, the same for the great groups (overall, and over the
#'   pedons whose order and suborder agree); \code{subgroups}, the same for
#'   the subgroups (over the pedons whose order, suborder and great group
#'   agree); \code{families} (with \code{family = TRUE}), each family
#'   criterion against the surveyors' family codes (\code{site$reference_asc_family}),
#'   over the pedons whose order (and, for the Hydrosols, suborder) agrees;
#'   and \code{results}, one row per pedon.
#' @param family Also derive the families (\code{classify_asc3(include_family
#'   = TRUE)}) and compare them (since 0.9.292).
#' @seealso \code{\link{load_natsoil_pedons}}, \code{\link{classify_asc3}}.
#' @export
benchmark_natsoil <- function(pedons, cores = 1L, verbose = TRUE, family = FALSE) {
  one <- function(p) {
    ref <- toupper(as.character(p$site$reference_asc_order %||% NA))
    r <- tryCatch(classify_asc3(p, on_missing = "silent", include_family = family), error = function(e) NULL)
    # v0.9.499 (Hugo, 2026-12-09, item 8 follow-up): a level that stops
    # ("<level>:none") is a final name, so it counts as decided
    if (!is.null(r)) r$provisional_because <- .hier_undecided(r$provisional_because)
    pred <- if (is.null(r)) NA_character_ else (r$levels$code[r$levels$level == "orders"][1L] %|NA|% NA_character_)
    prov <- if (is.null(r)) NA_character_
            else paste(sub("^orders:", "", grep("^orders:", r$provisional_because, value = TRUE)), collapse = ",")
    sub_pred <- if (is.null(r)) NA_character_ else (r$levels$code[r$levels$level == "suborders"][1L] %|NA|% NA_character_)
    sub_prov <- if (is.null(r)) NA_character_
                else paste(sub("^suborders:", "", grep("^suborders:", r$provisional_because, value = TRUE)), collapse = ",")
    gg_pred <- if (is.null(r)) NA_character_ else (r$levels$code[r$levels$level == "great_groups"][1L] %|NA|% NA_character_)
    gg_prov <- if (is.null(r)) NA_character_
               else paste(sub("^great_groups:", "", grep("^great_groups:", r$provisional_because, value = TRUE)), collapse = ",")
    sg_pred <- if (is.null(r)) NA_character_ else (r$levels$code[r$levels$level == "subgroups"][1L] %|NA|% NA_character_)
    sg_prov <- if (is.null(r)) NA_character_
               else paste(sub("^subgroups:", "", grep("^subgroups:", r$provisional_because, value = TRUE)), collapse = ",")
    fam <- if (!family) NULL else {
      f <- if (is.null(r)) list() else r$trace$family %||% list()
      list(reference_family = as.character(p$site$reference_asc_family %||% NA),
           predicted_family = if (length(f)) paste(names(f), vapply(f, function(a) a$evidence$code, ""),
                                                   sep = "=", collapse = ";") else NA_character_)
    }
    row <- data.frame(id = p$site$id, reference = ref, predicted = pred, provisional = prov,
               reference_suborder = toupper(as.character(p$site$reference_asc_suborder %||% NA)),
               predicted_suborder = sub_pred, provisional_suborder = sub_prov,
               reference_great_group = toupper(as.character(p$site$reference_asc_great_group %||% NA)),
               predicted_great_group = gg_pred, provisional_great_group = gg_prov,
               reference_subgroup = toupper(as.character(p$site$reference_asc_subgroup %||% NA)),
               predicted_subgroup = sg_pred, provisional_subgroup = sg_prov,
               confidence = as.character(p$site$reference_asc_confidence %||% NA),
               third_edition_label = .asc_label_third_edition(p$site), stringsAsFactors = FALSE)
    if (!is.null(fam)) row <- cbind(row, as.data.frame(fam, stringsAsFactors = FALSE))
    row
  }
  cores <- if (.Platform$OS.type == "windows") 1L else max(1L, as.integer(cores))
  # v0.9.500 (Hugo, 2026-12-09): profiles without horizons are skipped and
  # counted in n_no_horizons (R/benchmark-no-horizons.R).
  nh <- .benchmark_drop_no_horizons(pedons); pedons <- nh$pedons
  rows <- if (cores > 1L) parallel::mclapply(pedons, one, mc.cores = cores) else lapply(pedons, one)
  res <- do.call(rbind, rows)
  res <- res[res$reference %in% names(.ASC_ORDER_CODES), , drop = FALSE]
  # a suborder with no great groups (Hypergypsic, Lutic, Stratic Rudosols):
  # the survey gives its subgroup in the great-group column (since 0.9.289)
  rules <- load_rules("asc3")
  no_gg <- vapply(seq_len(nrow(res)), function(i) {
    key <- paste(res$reference[i], res$reference_suborder[i], sep = "-")
    is.null(rules$great_groups[[key]]) && !is.null(rules$subgroups[[key]])
  }, NA)
  in_list <- vapply(seq_len(nrow(res)), function(i) {
    if (!no_gg[i] || is.na(res$reference_great_group[i])) return(FALSE)
    lst <- rules$subgroups[[paste(res$reference[i], res$reference_suborder[i], sep = "-")]]
    res$reference_great_group[i] %in% vapply(lst, function(t) as.character(t$code), "")
  }, NA)
  # the great-group column holds a code of the suborder's subgroup list (the
  # subgroup column then empty, "ZZ" for not available, or a code of no list)
  mv <- in_list
  res$reference_subgroup[mv] <- res$reference_great_group[mv]; res$reference_great_group[mv] <- NA
  res$decided <- !is.na(res$provisional) & !nzchar(res$provisional)
  res$agree <- !is.na(res$predicted) & res$predicted == res$reference
  # v0.9.495 (Hugo, 2026-12-08, audit C4): the Arenosol credit only for
  # labels that may predate the 3rd edition (2021), which introduced the
  # Arenosols; a 3rd-edition label (the edition a SALI report cites, or a
  # NatSoil description dated 2022 or later) gets none
  res$agree_edition <- res$agree | (res$predicted %in% "RE" & res$reference %in% c("TE", "RU") &
                                    !(res$third_edition_label %in% TRUE))
  pct <- function(x) if (length(x)) 100 * mean(x) else NA_real_
  conf <- sort(unique(res$confidence[!is.na(res$confidence)]))
  by_conf <- do.call(rbind, lapply(conf, function(k) {
    s <- res$confidence %in% k
    data.frame(confidence = k, n = sum(s), accuracy = pct(res$agree[s]), decided = sum(s & res$decided),
               decided_accuracy = pct(res$agree[s & res$decided]),
               decided_accuracy_edition = pct(res$agree_edition[s & res$decided]))
  }))
  lev <- names(.ASC_ORDER_CODES)
  out <- list(
    n = nrow(res), n_no_horizons = nh$n_no_horizons,
    accuracy = pct(res$agree), accuracy_edition = pct(res$agree_edition),
    decided = sum(res$decided), decided_accuracy = pct(res$agree[res$decided]),
    decided_accuracy_edition = pct(res$agree_edition[res$decided]),
    by_confidence = by_conf,
    recall = vapply(lev[lev %in% res$reference], function(k) pct(res$agree[res$reference == k]), 0),
    confusion = table(survey = factor(res$reference, lev), soilKey = factor(res$predicted, lev)),
    first_undecided = sort(table(sub(",.*$", "", res$provisional[!res$decided & !is.na(res$provisional)])),
                           decreasing = TRUE),
    suborders = .natsoil_suborder_summary(res),
    great_groups = .natsoil_great_group_summary(res),
    subgroups = .natsoil_subgroup_summary(res),
    families = if (family) .natsoil_family_summary(res) else NULL,
    results = res)
  if (verbose) {
    message(sprintf(paste("NatSoil, ASC orders: %d pedons, agreement %.1f %% (%.1f %% counting the",
                          "Arenosols as Tenosols or Rudosols); %d decided, %.1f %% (%.1f %%)"),
                    out$n, out$accuracy, out$accuracy_edition, out$decided,
                    out$decided_accuracy, out$decided_accuracy_edition))
    if (nh$n_no_horizons) message(.benchmark_no_horizons_note("natsoil", nh$n_no_horizons))
  }
  out
}

# v0.9.495 (Hugo, 2026-12-08, audit C4): is the surveyors' label one of the
# 3rd edition (2021), which introduced the Arenosols? TRUE when the edition
# the report cites is the 3rd (SALI, site$sali_asc_edition) or, with no
# edition recorded (NatSoil), when the profile was described in 2022 or
# later (site$date); FALSE for an older edition or an earlier date; NA when
# neither is known.
.asc_label_third_edition <- function(site) {
  ed <- as.character(site$sali_asc_edition %||% NA)[1L]
  if (!is.na(ed) && nzchar(ed)) return(grepl("^3rd", ed))
  d <- trimws(as.character(site$date %||% NA)[1L])
  # NatSoil writes the date as DDMMYYYY; an ISO date (YYYY-MM-DD) is read too
  yr <- if (is.na(d)) NA_integer_
        else if (grepl("^[0-9]{8}$", d)) suppressWarnings(as.integer(substr(d, 5L, 8L)))
        else if (grepl("^(19|20)[0-9]{2}([^0-9]|$)", d)) as.integer(substr(d, 1L, 4L))
        else if (grepl("[^0-9](19|20)[0-9]{2}$", d)) as.integer(substr(d, nchar(d) - 3L, nchar(d)))
        else NA_integer_
  if (is.na(yr)) return(NA)
  yr >= 2022L
}

# The families (since 0.9.292): each criterion against the surveyors' codes,
# over the pedons whose order agrees (and, for the Hydrosols, the suborder: it
# decides which criteria apply). The surveys write the codes in the book's
# order, but not always the same set (older Rudosol families carry a
# thickness and two textures). A record with no code beyond the order's
# number of criteria is read by position (a blank or "-" is a criterion not
# given); a longer one by kind: each criterion takes the next code, after
# the one the previous criterion took, that is a class of its kind (a
# thickness A-D, gravel E-I, a texture J-O ...). Water repellence and the Organosols'
# altered materials (recorded only when present) are left out. Decided when
# soilKey's code is not YY.
.natsoil_family_summary <- function(res) {
  if (is.null(res$predicted_family)) return(NULL)
  fr <- .asc_family_rules()
  keep <- which(res$agree & !is.na(res$reference_family))
  rows <- list()
  for (i in keep) {
    o <- res$reference[i]
    if (o == "HY" && !identical(res$predicted_suborder[i], res$reference_suborder[i])) next
    crit <- Filter(function(cr) !cr$kind %in% c("repellence", "alteration"),
                   .asc_family_criteria(o, res$predicted_suborder[i]) %||% list())
    if (!length(crit)) next
    ref <- trimws(strsplit(res$reference_family[i], ";", fixed = TRUE)[[1L]])
    pf <- if (is.na(res$predicted_family[i])) character(0) else strsplit(res$predicted_family[i], ";", fixed = TRUE)[[1L]]
    pred <- stats::setNames(sub("^[^=]*=", "", pf), sub("=.*$", "", pf))
    # a record that keeps one slot per criterion (blanks and "-" included) is
    # read by position; a longer one (an older layout) by the kinds of its codes
    last <- max(c(0L, which(nzchar(ref) & ref != "-")))
    positional <- last <= length(crit)
    pos <- 0L
    for (k in seq_along(crit)) {
      cr <- crit[[k]]
      valid <- vapply(fr$classes[[cr$kind]], function(z) z$code, "")
      if (positional) {
        if (k > length(ref) || !ref[k] %in% valid) next
        pos <- k
      } else {
        hit <- which(seq_along(ref) > pos & ref %in% valid)
        if (!length(hit)) next
        pos <- hit[1L]
      }
      rows[[length(rows) + 1L]] <- data.frame(id = res$id[i], order = o, criterion = cr$id, reference = ref[pos],
                                              predicted = if (cr$id %in% names(pred)) pred[[cr$id]] else NA_character_,
                                              stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(NULL)
  d <- do.call(rbind, rows)
  d$decided <- !is.na(d$predicted) & d$predicted != "YY"
  d$agree <- !is.na(d$predicted) & d$predicted == d$reference
  pct <- function(x) if (length(x)) 100 * mean(x) else NA_real_
  by <- do.call(rbind, lapply(unique(d$criterion), function(k) {
    s <- d$criterion == k
    data.frame(criterion = k, n = sum(s), agreement = pct(d$agree[s]), decided = sum(s & d$decided),
               decided_agreement = pct(d$agree[s & d$decided]), stringsAsFactors = FALSE)
  }))
  list(by_criterion = by, pairs = d)
}
