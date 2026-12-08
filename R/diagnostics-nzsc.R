# =============================================================================
# v0.9.293 -- diagnostics of the New Zealand Soil Classification, 4th edition
# (Manaaki Whenua 2026; Quarto source of 7 October 2026), for the key to soil
# orders and the definitions it reads (chapter "Diagnostic horizons and other
# differentiae"). Three-valued: TRUE, FALSE or NA (undecided).
#
# The NZSC reads horizon notations and field tests that international data
# rarely carry: P retention, the reactive-aluminium (NaF) test, Childs' test,
# sensitivity, fluidity, unconfined strength, failure, stickiness, packing.
# Each diagnostic reads the measured property when recorded and the
# surveyor's notation otherwise (a Bw is a weathered-B horizon, a g or r a
# reductimorphic horizon, a Bh or Bs a podzolic-B horizon, a Bo an oxidic
# horizon). Depths are from the mineral soil surface (the top of the first
# mineral horizon, below any L or O horizons) unless the key says the soil
# surface. Choices where the text is silent are in
# inst/rules/nzsc4/readings.yaml. Names carry the _nzsc suffix.
# =============================================================================

.NZSC_REF <- "Manaaki Whenua (2026). New Zealand Soil Classification, 4th ed."

.nzsc_result <- function(name, passed, layers = integer(0), evidence = list(),
                         missing = character(0), where = "", notes = NA_character_) {
  DiagnosticResult$new(name = name, passed = passed, layers = as.integer(layers),
                       evidence = evidence, missing = unique(missing),
                       reference = sprintf("%s %s", .NZSC_REF, where), notes = notes)
}

# ---- field classes ------------------------------------------------------------

# Ordered classes of the field tests, from text (New Zealand vocabulary; the
# Australian strength classes strong, very strong and rigid read as hard and
# stronger). NA when the value is not one of them.
.nzsc_class_index <- function(v, kind) {
  v <- tolower(trimws(gsub("[_-]", " ", as.character(v))))
  tab <- switch(kind,
    strength = c("loose" = 0, "very weak" = 1, "weak" = 2, "slightly firm" = 3, "firm" = 4,
                 "very firm" = 5, "hard" = 6, "strong" = 6, "very hard" = 7, "very strong" = 7,
                 "rigid" = 8, "extremely hard" = 8),
    stickiness = c("non sticky" = 0, "nonsticky" = 0, "not sticky" = 0, "slightly sticky" = 1,
                   "moderately sticky" = 2, "sticky" = 2, "very sticky" = 3),
    naf = c("n" = 0, "none" = 0, "no reaction" = 0, "nil" = 0, "l" = 1, "slight" = 1,
            "slight reaction" = 1, "weak" = 1, "m" = 2, "moderate" = 2, "moderate reaction" = 2,
            "h" = 3, "strong" = 3, "strong reaction" = 3),
    fluidity = c("non fluid" = 0, "nonfluid" = 0, "not fluid" = 0, "slightly fluid" = 1,
                 "moderately fluid" = 2, "very fluid" = 3),
    sensitivity = c("insensitive" = 0, "not sensitive" = 0, "slightly sensitive" = 1,
                    "moderately sensitive" = 2, "sensitive" = 3, "strongly sensitive" = 4,
                    "very sensitive" = 4))
  out <- unname(tab[v])
  out[is.na(v)] <- NA
  out
}

# Texture class of a horizon, as a USDA-style class name, from a New Zealand
# or Australian field texture, else from lab sand, silt and clay; and its
# texture group: sandy (sand, loamy sand), clayey (35 % clay or more), loamy
# (between). NA when neither is recorded.
.nzsc_texture <- function(h) {
  n <- nrow(h)
  ft <- tolower(trimws(as.character(h$field_texture %||% rep(NA_character_, n))))
  word <- rep(NA_character_, n)
  pat <- c("silty clay loam" = "silty clay loam", "sandy clay loam" = "sandy clay loam",
           "clay loam" = "clay loam", "silty clay" = "silty clay", "sandy clay" = "sandy clay",
           "loamy sand" = "loamy sand", "sandy loam" = "sandy loam", "silt loam" = "silt loam",
           "^(fine |medium |coarse )?sand$" = "sand", "^silt$" = "silt", "^loam$" = "loam",
           "^clay$" = "clay", "peat" = "peat")
  for (k in names(pat)) word[is.na(word) & grepl(k, ft)] <- pat[[k]]
  # Australian field texture codes, by their grade
  au <- .asc_texture(h$field_texture %||% rep(NA_character_, n))$grade
  au_map <- c(S = "sand", LS = "loamy sand", CS = "loamy sand", SL = "sandy loam", L = "loam",
              ZL = "silt loam", SCL = "sandy clay loam", CLS = "clay loam", CL = "clay loam",
              ZCL = "silty clay loam", LC = "clay", LMC = "clay", MC = "clay", MHC = "clay",
              HC = "clay", C = "clay", peat = "peat")
  word[is.na(word) & !is.na(au)] <- unname(au_map[au[is.na(word) & !is.na(au)]])
  clay <- h$clay_pct; silt <- h$silt_pct
  lab_sandy <- ifelse(is.na(silt) | is.na(clay), NA, silt + 2 * clay < 30)
  group <- ifelse(!is.na(clay) & clay >= 35, "clayey",
           ifelse(!is.na(word) & word %in% c("clay", "silty clay", "sandy clay"), "clayey",
           ifelse(!is.na(word) & word %in% c("sand", "loamy sand"), "sandy",
           ifelse(!is.na(word) & word != "peat", "loamy",
           ifelse(lab_sandy %in% TRUE, "sandy", ifelse(lab_sandy %in% FALSE & !is.na(clay), "loamy", NA_character_))))))
  list(class = word, group = group, fine_loamy_sand_or_finer =
         ifelse(!is.na(word), !(word %in% c("sand") | grepl("coarse|medium", ft) & word %in% "loamy sand"),
                ifelse(is.na(silt) | is.na(clay), NA, ifelse(silt + 2 * clay >= 30, TRUE,
                       ifelse(silt + 1.5 * clay < 15, FALSE, NA)))))
}

# ---- the profile as the NZSC reads it -----------------------------------------

# Coarse rock fragments (% by volume) as the NZSC key reads them.
# v0.9.495 (Hugo, 2026-12-08, audit A5, C7): fragments not recorded are
# none everywhere (a field observation recorded when met; until 0.9.494 the
# Ultic and Granular gates read them as none but the vitric material and the
# Melanic Soils as undecided). They stay undecided where the description
# shows fragments of unknown amount: a stony, gravelly or bouldery texture
# word (coarse_fragments_noted, written by read_nsd_pedons()), a recorded
# gravel share, or a recorded weathering of the fragments.
.nzsc_coarse_fragments <- function(h) {
  n <- nrow(h)
  cf <- h$coarse_fragments_pct
  gr <- h$gravel_pct %||% rep(NA_real_, n)
  noted <- tolower(trimws(as.character(h$coarse_fragments_noted %||% rep(NA_character_, n))))
  noted <- !is.na(noted) & grepl("ston|grav|bould|cobbl|rubb|shingl", noted)
  ws <- trimws(as.character(h$weathering_stage %||% rep(NA_character_, n)))
  wf <- h$weathered_fragments_pct %||% rep(NA_real_, n)
  shown <- noted | (!is.na(ws) & nzchar(ws)) | !is.na(wf)
  ifelse(!is.na(cf), cf, ifelse(!is.na(gr) & gr > 0, NA_real_, ifelse(shown, NA_real_, 0)))
}

# v0.9.495 (Hugo, 2026-12-08, audit A6): the weathering of the coarse rock
# fragments, read by the order key (Ultic 2(c), Melanic 4(a), Granular 1(b),
# pp. 42-45) as the LOBG subgroup reads it: weathering_stage (very highly or
# completely weathered, saprolite) and weathered_fragments_pct (the share
# that breaks easily by hammer or spade). Until 0.9.494 the order key never
# read them. `.nzsc_frag_very_weathered()`: the fragments of the row are very
# highly or completely weathered (TRUE), are not (FALSE: a lesser stage, or
# none breaks easily), or it is not recorded (NA).
.nzsc_frag_very_weathered <- function(h) {
  n <- nrow(h)
  ws <- tolower(trimws(as.character(h$weathering_stage %||% rep(NA_character_, n))))
  wf <- h$weathered_fragments_pct %||% rep(NA_real_, n)
  ifelse(!is.na(ws) & grepl("complet|saprolit|very high", ws), TRUE,
  ifelse(!is.na(ws) & grepl("fresh|unweather|slight|moderat|high|partly|weak", ws), FALSE,
  ifelse(!is.na(wf) & wf <= 0, FALSE, NA)))
}
# `.nzsc_frag_weathered()`: the row has weathered rock fragments (any stage
# above fresh, or a share that breaks easily), has none (fresh, or no share),
# or it is not recorded (NA).
.nzsc_frag_weathered <- function(h) {
  n <- nrow(h)
  ws <- tolower(trimws(as.character(h$weathering_stage %||% rep(NA_character_, n))))
  wf <- h$weathered_fragments_pct %||% rep(NA_real_, n)
  ifelse(!is.na(wf) & wf > 0, TRUE,
  ifelse(!is.na(ws) & grepl("fresh|unweather", ws), FALSE,
  ifelse(!is.na(ws) & grepl("weather|saprolit|complet|decompos", ws), TRUE,
  ifelse(!is.na(wf) & wf <= 0, FALSE, NA))))
}

# Shared state of the order gates: which mineral soil surface to read when
# the organic status of the top rows is undecided (v0.9.495, audit A7).
.nzsc_state <- new.env(parent = emptyenv())

.nzsc_horizons <- function(pedon) {
  h <- pedon$horizons
  n <- nrow(h)
  des <- .nzsc_designations(h$designation %||% rep(NA_character_, n), pedon$site)
  role <- des$role
  top <- h$top_cm; bot <- h$bottom_cm
  oc <- h$oc_pct
  fib <- h$fiber_content_unrubbed_pct %||% rep(NA_real_, n)
  if (n) {
    h <- data.table::copy(h)
    h$coarse_fragments_pct <- .nzsc_coarse_fragments(h)
  }
  # organic soil material: an L or O horizon; otherwise 18 % or more carbon,
  # or more than 20 % unrubbed fibre; a measured carbon below 18 % with no
  # fibre recorded is mineral
  organic <- ifelse(role %in% c("L", "O"), TRUE,
             ifelse((!is.na(oc) & oc >= 18) | (!is.na(fib) & fib > 20), TRUE,
             ifelse(des$known | !is.na(oc), FALSE, NA)))
  rock <- role %in% c("R")
  cem <- tolower(as.character(h$cementation_class %||% rep(NA_character_, n)))
  hard_rows <- rock | role %in% "CR" | cem %in% c("moderately", "strongly", "indurated")
  ord <- order(top, na.last = NA)
  # the soil surface (top of the first horizon) and the mineral soil surface
  # (the top of the first horizon that is not organic)
  soil_top <- if (length(ord)) top[ord[1L]] else NA_real_
  # v0.9.495 (Hugo, 2026-12-08, audit A7): the rows of undecided organic
  # status at the top give every mineral soil surface they allow (each of
  # them the first mineral row, those above it organic; or all organic).
  # .nzsc_ms_choices() reads a gate at each of them; .nzsc_state$ms_pick
  # selects one here.
  ms_opts <- numeric(0); ended <- FALSE
  for (i in ord) {
    if (isTRUE(organic[i])) next
    ms_opts <- c(ms_opts, top[i])
    if (!is.na(organic[i])) { ended <- TRUE; break }
  }
  # every choice is known only when a decided mineral row ends the run
  if (!ended) ms_opts <- numeric(0)
  pick <- .nzsc_state$ms_pick
  if (!is.null(pick) && length(ms_opts) >= 2L && pick <= length(ms_opts)) {
    z <- ms_opts[pick]
    und <- ord[is.na(organic[ord]) & !is.na(top[ord])]
    organic[und[top[und] < z]] <- TRUE
    organic[und[abs(top[und] - z) <= 0.5]] <- FALSE
  }
  ms <- NA_real_
  for (i in ord) {
    if (isTRUE(organic[i])) next
    if (is.na(organic[i])) { ms <- NA_real_; break }
    ms <- top[i]; break
  }
  if (is.na(ms) && length(ord) && all(organic[ord] %in% TRUE)) {
    ms <- suppressWarnings(max(bot[ord], na.rm = TRUE))
    if (!is.finite(ms) || anyNA(bot[ord])) ms <- NA_real_
  }
  # a row with no designation, or one that cannot be read, may be any
  # horizon (rows below the last designated one included)
  trailing <- rep(FALSE, n)
  unknown_role <- !des$known
  tx <- .nzsc_texture(h)
  list(h = h, n = n, des = des, role = role, known = des$known, any_known = any(des$known),
       unknown_role = unknown_role, trailing = trailing, organic = organic,
       mineral = !(organic %in% TRUE) & !rock, rock = rock, hard = hard_rows,
       thick = bot - top, soil_top = soil_top, ms = ms, ms_opts = ms_opts, ord = ord, tex = tx)
}

# v0.9.495 (Hugo, 2026-12-08, audit A7): an order gate whose mineral soil
# surface is undecided (rows of unknown organic status at the top) is read at
# every mineral soil surface those rows allow; it holds or fails when every
# choice gives the same verdict, and is undecided otherwise (until 0.9.494 it
# was undecided outright, and a profile whose top row had no designation fell
# through to Raw Soils). `gate` is the gate function itself; NULL when there
# is no choice to make, so the caller returns its undecided result.
.nzsc_ms_choices <- function(pedon, x, gate) {
  if (!is.null(.nzsc_state$ms_pick) || length(x$ms_opts) < 2L) return(NULL)
  on.exit(.nzsc_state$ms_pick <- NULL, add = TRUE)
  res <- lapply(seq_along(x$ms_opts), function(k) { .nzsc_state$ms_pick <- k; gate(pedon) })
  v <- lapply(res, function(r) r$passed)
  same <- all(vapply(v, function(z) identical(z, v[[1L]]), NA))
  out <- res[[1L]]
  out$passed <- if (same) v[[1L]] else NA
  out$evidence$mineral_surface_choices_cm <- x$ms_opts
  out$evidence$verdict_by_choice <- vapply(v, function(z) if (is.na(z)) NA else z, NA)
  note <- sprintf(paste("The organic status of the top row(s) is not recorded: the mineral soil surface may be at",
                        "%s cm; the gate was read at each (%s)."), paste(x$ms_opts, collapse = ", "),
                  if (same) "same verdict" else "verdicts differ: undecided")
  out$notes <- if (is.null(out$notes) || all(is.na(out$notes))) note else paste(out$notes, note)
  if (!same) out$missing <- unique(c(out$missing, "designation", "oc_pct"))
  out
}

# Rows by role (not buried). The role is the master horizon (A, E, B, C ...)
# or the transition as written (AB, BA, BC, B/C ...): a key that names "B or
# BC" lists both roles.
.nzsc_is <- function(x, roles) !x$des$buried & x$role %in% roles

# ---- colours ----------------------------------------------------------------------

# Low-chroma colours (moist): value 4 or more with chroma 2 or less, or value
# 6 or more with chroma 3 or less.
.nzsc_low_chroma <- function(h) {
  v <- h$munsell_value_moist; c <- h$munsell_chroma_moist
  ifelse(is.na(v) | is.na(c), NA, (v >= 4 & c <= 2) | (v >= 6 & c <= 3))
}

# Hue as a number on the Munsell circle (YR = 10, Y = 20 ...), larger is
# yellower; NA when not readable.
.nzsc_hue_num <- function(hue) {
  hue <- toupper(gsub("\\s+", "", as.character(hue)))
  num <- suppressWarnings(as.numeric(sub("^([0-9.]+).*$", "\\1", hue)))
  fam <- sub("^[0-9.]+", "", hue)
  base <- c(R = 0, YR = 10, Y = 20, GY = 30, G = 40, BG = 50, B = 60, PB = 70, P = 80, RP = 90)
  # a red-purple hue is redder than R: read below R on this scale
  out <- ifelse(is.na(num) | !fam %in% names(base), NA, unname(base[fam]) + num)
  ifelse(!is.na(out) & fam %in% "RP", out - 100, out)
}

# ---- diagnostic horizons and materials ---------------------------------------------

# Reductimorphic horizon of each row: a g or r suffix, or an O horizon
# (peat). The NZSC defines it by low-chroma colours in 50 % or more of the
# matrix, "consistent with long saturation", excluding those of eluvial
# horizons and of unweathered parent material, and identifies it by g or r;
# a designated horizon is read by its notation (Hugo's decision,
# 2026-10-28), as pale B horizons of Pallic Soils have low chroma without
# being reduced. Only a row with no designation is read by its moist matrix
# colour (organic material counting as peat).
# v0.9.495 (Hugo, 2026-12-08, from the book's exercises): measured values
# that contradict the letter win over it. A designated mineral horizon
# without g or r whose moist matrix has low-chroma colours and which gives
# a positive Childs' test (the definition: "low-chroma colours consistent
# with long saturation", "a positive response to Childs' test", p. 35) is
# reductimorphic, whatever its letter (a Bw of chroma 1 and hue 5Y with a
# positive Childs' test opens the Gley Soils); the letter decides when
# either measurement is missing. A g or r with a negative Childs' test is
# still read by its letter: the test needs ferrous iron only "at some time
# of the year".
.nzsc_childs_positive <- function(h) {
  ch <- tolower(trimws(as.character(h$childs_test %||% rep(NA_character_, nrow(h)))))
  ifelse(is.na(ch) | !nzchar(ch), NA, grepl("^pos|^yes|^true|^\\+", ch))
}
.nzsc_reductimorphic_rows <- function(x) {
  h <- x$h; des <- x$des
  lc <- .nzsc_low_chroma(h)
  # (eluvial horizons are left out: the definition excludes their low chroma)
  measured <- x$known & x$mineral & !x$role %in% "E" & lc %in% TRUE & .nzsc_childs_positive(h) %in% TRUE
  ifelse(des$g | des$r | x$role %in% "O", TRUE,
         ifelse(measured, TRUE,
         ifelse(x$known, FALSE, ifelse(x$organic %in% TRUE, TRUE, lc))))
}

# The rows that are reductimorphic by their measured colours and Childs'
# test against their letter (for the note in the trace).
.nzsc_reductimorphic_by_measure <- function(x) {
  which(!(x$des$g | x$des$r | x$role %in% "O") & x$known & x$mineral & !x$role %in% "E" &
          .nzsc_low_chroma(x$h) %in% TRUE & .nzsc_childs_positive(x$h) %in% TRUE)
}

# The horizon directly below each row in the same material (same
# lithologic prefix), or NA.
.nzsc_below <- function(x) {
  h <- x$h; des <- x$des
  vapply(seq_len(x$n), function(i) {
    if (is.na(h$bottom_cm[i])) return(NA_integer_)
    j <- which(!is.na(h$top_cm) & abs(h$top_cm - h$bottom_cm[i]) <= 0.5 & des$prefix == des$prefix[i])
    if (length(j)) j[1L] else NA_integer_
  }, 0L)
}

# A criterion that reads the ped shape, row by row. `f(t)` reads it from the
# lower-case structure types `t` (NA where none is recorded). A ped shape
# recorded as one of several, not known which (structure_type_one_of, with
# structure_type empty: "granular or polyhedral" for the older New Zealand
# term nut, NZ Soil Description Handbook 2024, Note 12.1) is read under each
# of its shapes: the criterion holds when it holds for every one, fails when
# it fails for every one, and is undecided otherwise. A criterion that needs
# polyhedral peds is thus undecided for a nut horizon, one that takes
# granular or polyhedral peds holds. Every other row reads as f() reads it.
.nzsc_by_shape <- function(h, f) {
  t <- tolower(as.character(h$structure_type))
  out <- f(t)
  alt <- tolower(trimws(as.character(h$structure_type_one_of %||% rep(NA_character_, length(t)))))
  rows <- which(is.na(t) & !is.na(alt) & nzchar(alt))
  for (v in unique(alt[rows])) {
    r <- rows[alt[rows] == v]
    shapes <- trimws(strsplit(v, "\\s+or\\s+")[[1L]])
    vals <- matrix(vapply(shapes, function(s) { t2 <- t; t2[r] <- s; as.logical(f(t2))[r] },
                          logical(length(r))), nrow = length(r))
    all_true <- apply(vals, 1L, function(z) all(z %in% TRUE))
    all_false <- apply(vals, 1L, function(z) all(z %in% FALSE))
    out[r] <- ifelse(all_true, TRUE, ifelse(all_false, FALSE, NA))
  }
  out
}

# Pedal (weak or stronger grade, not massive or single grain) of each row.
.nzsc_pedal <- function(h) {
  g <- tolower(as.character(h$structure_grade)); t <- tolower(as.character(h$structure_type))
  ifelse(grepl("weak|moderate|strong", g) & !grepl("massive|single", t), TRUE,
         ifelse(grepl("structureless|apedal|none", g) | grepl("massive|single", t), FALSE, NA))
}

# Weathered-B horizon of each row: a B horizon (not a pan, not a transition)
# marked w, or with a pedal structure of pedogenic origin, or a redder hue or
# higher chroma than the horizon below it in the same material, or less
# carbonate than it. A mineral row with no designation that shows any of
# these may be one (it may also be an A); a designated horizon of another
# kind is not.
.nzsc_weathered_b_rows <- function(x) {
  h <- x$h; des <- x$des; n <- x$n
  b <- .nzsc_is(x, "B") & !des$m
  pedal <- .nzsc_pedal(h)
  hue <- .nzsc_hue_num(h$munsell_hue_moist); chr <- h$munsell_chroma_moist; ca <- h$caco3_pct
  below <- .nzsc_below(x)
  colour <- vapply(seq_len(n), function(i) {
    j <- below[i]; if (is.na(j)) return(NA)
    if (anyNA(c(hue[i], hue[j], chr[i], chr[j]))) return(NA)
    hue[i] < hue[j] || chr[i] > chr[j]
  }, NA)
  decalc <- vapply(seq_len(n), function(i) { j <- below[i]
    if (is.na(j) || is.na(ca[i]) || is.na(ca[j])) NA else ca[i] < ca[j] }, NA)
  prop <- .any3v3(pedal, colour, decalc)
  maybe <- x$unknown_role & x$mineral
  ifelse(b, ifelse(des$w, TRUE, prop), ifelse(maybe, ifelse(prop %in% FALSE, FALSE, NA), FALSE))
}

.any3v3 <- function(a, b, c) ifelse(a %in% TRUE | b %in% TRUE | c %in% TRUE, TRUE,
                                     ifelse(a %in% FALSE & b %in% FALSE & c %in% FALSE, FALSE, NA))

# Distinct topsoil: an A horizon, at the surface or buried, 5 cm or more
# thick (with any L or O horizon over it) whose moist value or chroma is less
# than that of the horizon below it.
# v0.9.495 (Hugo, 2026-12-08, audit A4): the distinct topsoil is "normally
# designated an A horizon" and defined by its colour and thickness (p. 24):
# a transitional horizon whose first master is A (AB, A/B, AC, AE) is judged
# the same way; until 0.9.494 only a row designated A could be one.
.NZSC_A_ROLES <- c("A", "AB", "A/B", "AC", "A/C", "AE", "A/E")
.nzsc_distinct_topsoil_rows <- function(x) {
  h <- x$h; n <- x$n
  a <- x$role %in% .NZSC_A_ROLES & x$known
  v <- h$munsell_value_moist; c <- h$munsell_chroma_moist
  vapply(seq_len(n), function(i) {
    if (!a[i]) return(if (x$unknown_role[i]) NA else FALSE)
    if (is.na(h$bottom_cm[i])) return(NA)
    j <- which(!is.na(h$top_cm) & abs(h$top_cm - h$bottom_cm[i]) <= 0.5)
    if (!length(j)) return(NA)
    j <- j[1L]
    # thickness with the A horizons and the L or O horizons directly over it
    t0 <- h$top_cm[i]; seen <- i
    repeat {
      up <- which(!is.na(h$bottom_cm) & abs(h$bottom_cm - t0) <= 0.5 & (x$role %in% c(.NZSC_A_ROLES, "L", "O")) &
                  !(seq_len(n) %in% seen))
      if (!length(up)) break
      if (anyNA(h$top_cm[up])) return(NA)
      up <- up[h$top_cm[up] < t0]
      if (!length(up)) break
      seen <- c(seen, up); t0 <- min(h$top_cm[up])
    }
    thick <- h$bottom_cm[i] - t0
    if (is.na(thick)) return(NA)
    if (thick < 5) return(FALSE)
    if (anyNA(c(v[i], v[j], c[i], c[j]))) return(NA)
    v[i] < v[j] || c[i] < c[j]
  }, NA)
}

# Allophanic soil material of each row: sensitive or strongly sensitive, very
# weak or weak moist strength, non or slightly sticky and a strong
# reactive-aluminium test, or a P retention of 85 % or more; and a dry bulk
# density of the fine earth below 0.9 Mg/m3. A measured P retention decides
# the first part (the field tests stand in for it only when it is not
# measured: Hugo's decision, 2026-10-28). `density = FALSE` leaves the bulk
# density out (the Pumice subgroups MOL and MOBL, v0.9.300).
.nzsc_allophanic_rows <- function(x, density = TRUE) {
  h <- x$h; n <- x$n
  sens <- .nzsc_class_index(h$sensitivity_class %||% rep(NA, n), "sensitivity")
  str <- .nzsc_class_index(h$strength_moist %||% rep(NA, n), "strength")
  stk <- .nzsc_class_index(h$stickiness %||% rep(NA, n), "stickiness")
  naf <- .nzsc_class_index(h$naf_test %||% rep(NA, n), "naf")
  pr <- h$phosphate_retention_pct %||% rep(NA_real_, n)
  bd <- h$bulk_density_g_cm3
  route_a <- .and3v(.and3v(ifelse(is.na(sens), NA, sens >= 3), ifelse(is.na(str), NA, str %in% c(1, 2))),
                    .and3v(ifelse(is.na(stk), NA, stk <= 1), ifelse(is.na(naf), NA, naf >= 3)))
  either <- ifelse(!is.na(pr), pr >= 85, route_a)
  dens <- if (isTRUE(density)) ifelse(is.na(bd), NA, bd < 0.9) else rep(TRUE, n)
  ifelse(x$mineral, .and3v(either, dens), FALSE)
}

# Vitric soil material of each row: more than 35 % rock fragments of which at
# least 60 % rhyolitic pumice (fragments of a layer or rock origin naming
# pumice), or more than 40 % sand of which more than 30 % volcanic glass
# (volcanic_glass_pct, read as a share of the sand grains).
.nzsc_vitric_rows <- function(x) {
  h <- x$h; n <- x$n
  cf <- h$coarse_fragments_pct; sand <- h$sand_pct; vg <- h$volcanic_glass_pct %||% rep(NA_real_, n)
  org <- tolower(paste(h$layer_origin %||% rep(NA, n), h$rock_origin %||% rep(NA, n)))
  pumice <- grepl("pumice", org)
  a <- ifelse(is.na(cf), NA, ifelse(cf > 35, ifelse(pumice, TRUE, NA), FALSE))
  b <- ifelse(is.na(sand) | is.na(vg), NA, sand > 40 & vg > 30)
  ifelse(x$mineral, .any3v(a, b), FALSE)
}

# Calcareous horizon of each row: a k suffix, carbonate in the fine earth
# (CaCO3, carbonate segregations, or a visible reaction to HCl). With no
# carbonate recorded, a pH in water below 7.0 is read as no carbonate (free
# carbonate keeps the pH higher), as for the Australian key.
.nzsc_calcareous_rows <- function(x) {
  h <- x$h
  eff <- tolower(as.character(h$effervescence_class %||% rep(NA_character_, x$n)))
  eff_yes <- grepl("slight|moderate|strong|very|violent", eff) & !grepl("^non|^none", eff)
  eff_no <- grepl("^non|^none|^nil", eff)
  ca <- h$caco3_pct; seg <- h$secondary_carbonates_pct
  no_record <- (is.na(eff) | !nzchar(eff)) & is.na(ca) & (is.na(seg) | seg == 0) & !x$des$k
  acid <- !is.na(h$ph_h2o) & h$ph_h2o < 7.0
  ifelse(x$des$k | eff_yes | (!is.na(ca) & ca > 0) | (!is.na(seg) & seg > 0), TRUE,
         ifelse(eff_no | (!is.na(ca) & ca == 0) | (no_record & acid), FALSE, NA))
}

# Sodic features of each row: an n suffix; or an ESP of 6 or more (or 0.7
# cmol/kg exchangeable Na or more) with prismatic or blocky peds (the other
# morphological routes, dark clay coatings or skeletans or an Ew above, are
# not recorded apart from these).
.nzsc_sodic_rows <- function(x) {
  h <- x$h; n <- x$n
  esp <- h$esp_pct %||% rep(NA_real_, n)
  esp_c <- ifelse(!is.na(h$na_cmol) & !is.na(h$cec_cmol) & h$cec_cmol > 0, 100 * h$na_cmol / h$cec_cmol, esp)
  sod <- ifelse(!is.na(esp_c) & esp_c >= 6, TRUE, ifelse(!is.na(h$na_cmol) & h$na_cmol >= 0.7, TRUE,
         ifelse(is.na(esp_c) & is.na(h$na_cmol), NA, FALSE)))
  t <- tolower(as.character(h$structure_type))
  shape <- ifelse(grepl("block|prism|column", t), TRUE, NA)
  ifelse(x$des$n, TRUE, .and3v(sod, shape))
}

# Fluid horizons: moderately or very fluid. A fluidity class not recorded is
# read as non-fluid (fluid materials are recorded when met).
.nzsc_fluid_rows <- function(x) {
  f <- .nzsc_class_index(x$h$fluidity_class %||% rep(NA, x$n), "fluidity")
  ifelse(is.na(f), FALSE, f >= 2)
}

# Podzolic-B horizon of each row (Diagnostics, three routes):
# 1. a Bh (not a humus-pan);
# 2. a Bs, or a B horizon 5 cm or more thick with a strong reactive-aluminium
#    test and one of: a reddish hue with the highest chroma at its top, earthy
#    structure or weak blocks or polyhedra, very weak or weak strength; under
#    an eluvial horizon (not necessarily directly);
# 3. a Bs with dark coatings on 50 % of ped faces (not recorded: a Bs with no
#    eluvial horizon above stays undecided).
# A designated B of another kind passes route 2 only when its properties
# show it; a row with no designation under an eluvial horizon may be one.
.nzsc_podzolic_b_rows <- function(x) {
  h <- x$h; des <- x$des; n <- x$n
  b <- .nzsc_is(x, "B") & !des$m
  e_above <- vapply(seq_len(n), function(i) any(x$role %in% "E" & !x$des$buried & !is.na(h$top_cm) &
                                                 !is.na(h$top_cm[i]) & h$top_cm < h$top_cm[i]), NA)
  naf <- .nzsc_class_index(h$naf_test %||% rep(NA, n), "naf")
  g <- tolower(as.character(h$structure_grade))
  str_m <- .nzsc_class_index(h$strength_moist %||% rep(NA, n), "strength")
  str_d <- .nzsc_class_index(h$strength_dry %||% rep(NA, n), "strength")
  weakish <- .nzsc_by_shape(h, function(t)
    grepl("earthy", t) | (grepl("weak", g) & !grepl("moderate|strong", g) & grepl("block|polyhed", t)) |
      (!is.na(str_m) & str_m %in% c(1, 2)) | (!is.na(str_d) & str_d %in% c(1, 2)))
  thick5 <- !is.na(x$thick) & x$thick >= 5
  props <- ifelse(is.na(naf), NA, ifelse(naf >= 3, ifelse(weakish, thick5, NA), FALSE))
  # v0.9.495 (Hugo, 2026-12-08, audit C9): a mineral row with no designation
  # and no eluvial horizon above it may still be a Bh (route 1) or a Bs with
  # dark coatings (route 3): it is undecided unless its colour or carbon rule
  # out the Bh (moist value and chroma 3 or less, or value 4 with chroma 2;
  # 1 % or more carbon; .nzsc_bh_rows()) and no strong reactive-aluminium
  # test makes it a possible Bs (p. 34). Until 0.9.494 it was not one, so a
  # profile with no designations never keyed Podzol Soils.
  bh <- .nzsc_bh_rows(x)
  no_e <- ifelse(bh %in% FALSE & !(naf %in% 3), FALSE, NA)
  ifelse(b & des$h, TRUE,
  ifelse(b & des$s, ifelse(e_above, TRUE, NA),
  ifelse(b & e_above, ifelse(props %in% TRUE, TRUE, FALSE),
  ifelse(x$unknown_role & x$mineral & e_above, ifelse(props %in% FALSE, FALSE, NA),
  ifelse(x$unknown_role & x$mineral, no_e, FALSE)))))
}

# Pans and contacts from the notation, the recorded pan or cementation:
# fragipan (x), brittle-B ((x)), duripan (qm), humus-pan (Bhm), ironstone-pan
# (Blm), ortstein-pan (Bsm), placic (Bfm); lithic contact (R), paralithic
# contact (CR).
.nzsc_pan_rows <- function(x, kind = c("fragipan", "brittle", "duripan", "humus_pan", "ironstone_pan",
                                       "ortstein", "placic")) {
  kind <- match.arg(kind)
  pt <- tolower(as.character(x$h$pan_type %||% rep(NA_character_, x$n)))
  des <- x$des
  switch(kind,
    fragipan = des$x | grepl("fragipan", pt),
    brittle = des$x_weak,
    duripan = des$duripan | grepl("duripan|silcrete", pt),
    humus_pan = des$humus_pan | grepl("organic pan|humus", pt),
    ironstone_pan = des$ironstone_pan | grepl("ironstone|ferricrete", pt),
    ortstein = des$ortstein | grepl("ortstein", pt),
    placic = des$placic | grepl("thin ironpan|placic", pt))
}

# Oxidic horizon: a Bo (the definition is a B horizon); cutanic horizon: an
# E, B or BC marked (h); a mineral row with no designation may be either
# (an oxidic one only without a reactive-aluminium reaction). Cutanoxidic: a
# cutanic, clayey B horizon with polyhedral peds of 2-6 mm, moderately sticky
# or stickier and very plastic (the friable-failure and dusty-face criteria
# are not recorded and are not read).
.nzsc_oxidic_rows <- function(x) {
  naf <- .nzsc_class_index(x$h$naf_test %||% rep(NA, x$n), "naf")
  ifelse(.nzsc_is(x, "B") & x$des$o, TRUE,
         ifelse(x$unknown_role & x$mineral & !(naf %in% c(1, 2, 3)), NA, FALSE))
}
.nzsc_cutanic_rows <- function(x) {
  ifelse(.nzsc_is(x, c("E", "B", "BC")) & x$des$h_weak, TRUE, ifelse(x$unknown_role & x$mineral, NA, FALSE))
}
.nzsc_cutanoxidic_rows <- function(x) {
  h <- x$h
  cut <- .nzsc_cutanic_rows(x)
  clay <- ifelse(is.na(x$tex$group), NA, x$tex$group %in% "clayey")
  poly <- .nzsc_by_shape(h, function(t) ifelse(grepl("polyhed", t), TRUE, ifelse(is.na(t), NA, FALSE)))
  size <- h$ped_size_max_mm %||% rep(NA_real_, x$n)
  stk <- .nzsc_class_index(h$stickiness %||% rep(NA, x$n), "stickiness")
  pl <- tolower(as.character(h$plasticity %||% rep(NA, x$n)))
  very_plastic <- ifelse(is.na(pl) | !nzchar(pl), NA, grepl("^very", pl))
  ok <- .and3v(.and3v(ifelse(is.na(size), NA, size >= 2 & size <= 6), ifelse(is.na(stk), NA, stk >= 2)), very_plastic)
  b_or_maybe <- .nzsc_is(x, "B") | (x$unknown_role & x$mineral)
  ifelse(b_or_maybe & !(cut %in% FALSE), .and3v(.and3v(cut, clay), .and3v(poly, ok)), FALSE)
}

# Argillic horizon of each row (a B or BC, as its notation Bt, BCt): a t
# suffix; clay-enriched lamellae (a designation naming lamellae) whose
# combined thickness within 90 cm of the mineral soil surface is 15 cm or
# more (v0.9.298); or 5 % more clay than the horizon above it in the same
# material with clay coatings, or under an eluvial horizon at an abrupt or
# sharp boundary. A mineral row with no designation may be one unless its
# clay shows no increase.
.nzsc_argillic_rows <- function(x) {
  h <- x$h; n <- x$n; des <- x$des
  lam_row <- grepl("lamell", tolower(as.character(h$designation %||% rep(NA, n))))
  lam_th <- if (any(lam_row) && !is.na(x$ms))
    .asc_overlap(h$top_cm[lam_row], ifelse(is.na(h$bottom_cm[lam_row]), Inf, h$bottom_cm[lam_row]), x$ms, x$ms + 90)
    else 0
  lam_sum <- sum(lam_th, na.rm = TRUE)
  lam_ok <- if (!any(lam_row)) FALSE else if (lam_sum >= 15) TRUE else if (anyNA(lam_th) || is.na(x$ms)) NA else FALSE
  lam <- lam_row & lam_ok %in% TRUE
  films <- tolower(as.character(h$clay_films_amount %||% rep(NA, n)))
  films_yes <- nzchar(films) & !is.na(films) & !grepl("^none|^no|^absent", films)
  maybe <- x$unknown_role & x$mineral
  incr <- vapply(seq_len(n), function(i) {
    if (!(x$role[i] %in% c("B", "BC") || maybe[i]) || is.na(h$top_cm[i])) return(FALSE)
    j <- which(!is.na(h$bottom_cm) & abs(h$bottom_cm - h$top_cm[i]) <= 0.5 & des$prefix == des$prefix[i])
    if (!length(j) || is.na(h$clay_pct[i]) || is.na(h$clay_pct[j[1L]])) return(NA)
    if (h$clay_pct[i] < h$clay_pct[j[1L]] + 5) return(FALSE)
    abrupt <- tolower(as.character(h$boundary_distinctness[j[1L]] %||% NA)) %in% c("abrupt", "sharp", "very abrupt")
    if (films_yes[i] || (x$role[j[1L]] %in% "E" && abrupt)) TRUE else NA
  }, NA)
  ifelse(.nzsc_is(x, c("B", "BC")), ifelse(des$t | lam, TRUE, ifelse(lam_row & is.na(lam_ok), NA, incr %in% TRUE)),
         ifelse(maybe, ifelse(incr %in% FALSE, FALSE, NA), FALSE))
}

# Eluvial horizon: an E (Ew, Eg, Er, Ed ...).
.nzsc_eluvial_rows <- function(x) ifelse(.nzsc_is(x, "E"), TRUE, ifelse(x$unknown_role, NA, FALSE))
