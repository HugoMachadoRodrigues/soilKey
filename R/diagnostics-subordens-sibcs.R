# ============================================================================
# SiBCS 5a edicao (Embrapa, 2018) -- Diagnosticos do 2o nivel categorico
# (subordens), Caps 5-17.
#
# 44 subordens distribuidas em 13 ordens. Cada funcao testa o criterio
# diferenciador da subordem -- assumindo que o pedon ja passou no
# diagnostico da ordem (1o nivel). A funcao retorna um DiagnosticResult.
#
# A ordem das subordens dentro de cada ordem segue a chave do livro
# (Cap 5-17): a primeira subordem que satisfaz o criterio captura o
# perfil; "Haplicos" (ou equivalente) e o catch-all da ordem.
# ============================================================================


# Helper: extrai o B-horizon-like layer principal para testes Munsell
# tipicos (matiz/valor/croma na maior parte do horizonte B).
.b_layers <- function(pedon) {
  h <- pedon$horizons
  desg <- .desg_master(h$designation, site = pedon$site)
  if (any(!is.na(desg))) {
    b <- which(grepl("^B[wt]?", desg, ignore.case = FALSE) &
                 !grepl("^BC|^Bt0", desg))
    if (length(b) > 0L) return(b)
  }
  # Fallback: 2nd horizon and below (excludes A surface).
  if (nrow(h) >= 2L) seq.int(2L, nrow(h)) else integer(0)
}

# v0.9.447 (audit C6): the colour subordens read the moist colour (Cap 2,
# p. 107) on a continuous hue scale, in the maior parte of the section the
# text names. Until v0.9.446 a ladder of twelve hues ranked 10R to 2.5R as
# yellower than 10YR, so red hues passed "7,5YR ou mais amarelo"; the hues in
# between (3.5YR, 4YR, 6YR...) were not read; and one B layer decided.

# The place of a Munsell hue on the circle, growing from red to yellow:
# 10RP is 0, 10R is 10, 10YR is 20, 10Y is 30. "2,5YR ou mais vermelho" is a
# score of 12.5 or less, "7,5YR ou mais amarelo" 17.5 or more. A neutral hue
# (N) or what is not a hue gives NA.
.sibcs_hue_score <- function(hue) {
  off <- c(RP = -10, R = 0, YR = 10, Y = 20, GY = 30, G = 40, BG = 50,
           B = 60, PB = 70, P = 80)
  vapply(hue, function(x) {
    p <- .munsell_hue_parts(x)
    if (is.na(p$family) || p$family == "N" || is.na(p$number)) return(NA_real_)
    off[[p$family]] + p$number
  }, numeric(1), USE.NAMES = FALSE)
}

# The section of the colour subordens: the first 100 cm of the B, BA with it
# (\code{.sibcs_b_first_100()}), or without the BA where the text excludes it
# (Nitossolos Vermelhos, p. 234). In a profile with no B layer with its two
# depths, the layers below the surface one, as \code{.b_layers()} takes them.
.sibcs_colour_section <- function(pedon, include_ba = TRUE) {
  h <- pedon$horizons
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  if (!is.null(sec) && !include_ba) {
    dm <- .desg_master(h$designation[sec$layers], site = pedon$site)
    keep <- !grepl("^(BA|B/A)", dm)
    sec$layers <- sec$layers[keep]
    sec$thickness_cm <- sec$thickness_cm[keep]
  }
  if (is.null(sec) || length(sec$layers) == 0L) {
    i <- if (nrow(h) >= 2L) seq.int(2L, nrow(h)) else integer(0)
    th <- h$bottom_cm[i] - h$top_cm[i]
    th[is.na(th) | th < 0] <- 0
    sec <- list(layers = i, thickness_cm = th, fallback = TRUE)
  }
  sec
}

# Whether a colour holds in the maior parte of the section: \code{test} takes
# the hue score, the moist value and the moist chroma of the layers and gives
# TRUE, FALSE or NA for each. The maior parte is taken on the thickness whose
# colour is recorded (reading R3 a, as the activity of the clay and V are
# read), so a layer with no colour neither helps nor hinders.
.sibcs_colour_result <- function(pedon, name, test, include_ba = TRUE,
                                 reference) {
  h <- pedon$horizons
  sec <- .sibcs_colour_section(pedon, include_ba = include_ba)
  L <- sec$layers
  hues <- h$munsell_hue_moist[L]
  vals <- h$munsell_value_moist[L]
  chrs <- h$munsell_chroma_moist[L]
  holds <- if (length(L)) test(.sibcs_hue_score(hues), vals, chrs) else logical(0)
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = name, passed = mp$passed,
    layers = L[which(holds)],
    evidence = list(b_layers = L, hues = hues, values = vals, chromas = chrs,
                    holds = holds, thickness_cm = sec$thickness_cm,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed))
      c("munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist")
    else character(0),
    reference = reference
  )
}

# The colour tests, one value per layer (NA where the colour does not say).
.sibcs_col_vermelho <- function(s, v, c) s <= 12.5
.sibcs_col_amarelo  <- function(s, v, c) s >= 17.5
.sibcs_col_acinzentado <- function(s, v, c) .sibcs_and3v(s >= 17.5, v >= 5, c < 4)
.sibcs_col_bruno_acinzentado <- function(s, v, c)
  .sibcs_and3v(s >= 15, v >= 3, v <= 4, c <= 4)
# Carater cromico (Cap 1, p. 34): (a) 5YR or redder, value 3 or more and
# chroma 4 or more; (b) yellower than 5YR to 10YR, value 4 or more and chroma
# 4 or more; (c) yellower than 10YR to 5Y, value 5 or more and chroma above 4.
.sibcs_col_cromico <- function(s, v, c) {
  out <- rep(NA, length(s))
  a <- s <= 15; b <- s > 15 & s <= 20; cc <- s > 20 & s <= 25
  out[a %in% TRUE] <- .sibcs_and3v(v >= 3, c >= 4)[a %in% TRUE]
  out[b %in% TRUE] <- .sibcs_and3v(v >= 4, c >= 4)[b %in% TRUE]
  out[cc %in% TRUE] <- .sibcs_and3v(v >= 5, c > 4)[cc %in% TRUE]
  out[(s > 25) %in% TRUE] <- FALSE
  out
}
# The brunada colour of the Latossolos and Nitossolos Brunos (pp. 195, 234):
# 7,5YR or yellower with value 4 or less and chroma 6 or less; or 5YR (up to
# 7,5YR) with value 4 or less and chroma under 6.
.sibcs_col_bruno <- function(s, v, c) {
  out <- rep(FALSE, length(s))
  out[is.na(s)] <- NA
  y <- s >= 17.5; m <- s >= 15 & s < 17.5
  out[y %in% TRUE] <- .sibcs_and3v(v <= 4, c <= 6)[y %in% TRUE]
  out[m %in% TRUE] <- .sibcs_and3v(v <= 4, c < 6)[m %in% TRUE]
  out
}

# A three-valued AND taken element by element: FALSE where any is FALSE,
# TRUE where all are TRUE, NA otherwise.
.sibcs_and3v <- function(...) {
  x <- list(...)
  n <- max(lengths(x))
  vapply(seq_len(n), function(i) .and3(vapply(x, `[`, NA, i)), NA)
}

# The upper part of the B (inclusive BA) for the Brunos: the upper half of the
# B, BA with it and BC not (reading R4 a), each layer with the thickness it has
# inside that half.
.sibcs_b_upper_half <- function(pedon) {
  h <- pedon$horizons
  dm <- .desg_master(h$designation, site = pedon$site)
  b <- which(!is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm) &
               !is.na(h$top_cm) & !is.na(h$bottom_cm) & h$bottom_cm > h$top_cm)
  if (length(b) == 0L) return(NULL)
  top <- min(h$top_cm[b]); bottom <- max(h$bottom_cm[b])
  limit <- top + (bottom - top) / 2
  b <- b[h$top_cm[b] < limit]
  b <- b[order(h$top_cm[b])]
  list(layers = b, top_cm = top, limit_cm = limit,
       thickness_cm = pmin(h$bottom_cm[b], limit) - h$top_cm[b])
}

# Latossolos and Nitossolos Brunos (pp. 195, 234): carater retratil, and an A
# humico or organic carbon above 10 g/kg down to \code{oc_depth_cm}, and the
# brunada colour predominant in the upper part of the B. Until v0.9.446 the
# colour alone, of any B layer, with chroma 5 or less.
.sibcs_bruno <- function(pedon, name, oc_depth_cm, reference) {
  h <- pedon$horizons
  sec <- .sibcs_b_upper_half(pedon)
  colour <- NA; L <- integer(0); holds <- logical(0); mp <- NULL
  if (!is.null(sec)) {
    L <- sec$layers
    holds <- .sibcs_col_bruno(.sibcs_hue_score(h$munsell_hue_moist[L]),
                              h$munsell_value_moist[L],
                              h$munsell_chroma_moist[L])
    mp <- .sibcs_maior_parte(sec, holds)
    colour <- mp$passed
  }
  retratil <- carater_retratil(pedon)$passed
  humico <- horizonte_A_humico(pedon)$passed
  upto <- which(!is.na(h$top_cm) & h$top_cm < oc_depth_cm)
  oc <- h$oc_pct[upto]
  carbon <- if (length(upto) == 0L) NA
            else if (any((oc <= 1) %in% TRUE)) FALSE
            else if (anyNA(oc)) NA else TRUE
  carbon_or_humico <- .usda_or3(humico, carbon)
  passed <- .and3(retratil, carbon_or_humico, colour)
  missing <- character(0)
  if (is.na(passed)) {
    if (is.na(colour)) missing <- c(missing, "munsell_hue_moist",
                                    "munsell_value_moist", "munsell_chroma_moist")
    if (is.na(carbon_or_humico)) missing <- c(missing, "oc_pct")
    if (is.na(retratil)) missing <- c(missing, "retractile_present")
  }
  DiagnosticResult$new(
    name = name, passed = passed,
    layers = if (isTRUE(passed)) L[which(holds)] else integer(0),
    evidence = list(retratil = retratil, A_humico = humico,
                    carbon_above_10_g_kg = carbon, oc_depth_cm = oc_depth_cm,
                    colour = colour, upper_b_layers = L, holds = holds,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = missing,
    reference = reference
  )
}


# ============================================================
# 1. ARGISSOLOS (Cap 5) -- 5 subordens
# ============================================================

#' Argissolos Bruno-Acinzentados (SiBCS Cap 5, p. 115)
#'
#' Matiz 5YR ou mais amarelo, valor de 3 a 4 e croma \\<= 4 na maior parte
#' dos primeiros 100 cm do B (inclusive BA), and an expressive darkening of
#' the upper part of the B: (a) moist value and/or chroma below those of the
#' sub-horizon right below, and (b) dry value and/or chroma below those of at
#' least one sub-horizon above the darkened B. Since v0.9.447 the value is 3
#' to 4 (it was 4 or less) and the darkening is tested; with no dry colour
#' recorded it is undecided.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
argissolo_bruno_acinzentado <- function(pedon) {
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 5, Argissolos -- Bruno-Acinzentados"
  m <- .sibcs_colour_result(pedon, "argissolo_bruno_acinzentado",
                            .sibcs_col_bruno_acinzentado, reference = ref)
  if (isFALSE(m$passed)) return(m)
  h <- pedon$horizons
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  o <- order(h$top_cm)
  up <- if (is.null(sec)) NA_integer_ else sec$layers[1L]
  pos <- match(up, o)
  below <- if (!is.na(pos) && pos < length(o)) o[pos + 1L] else NA_integer_
  moist_darker <- if (is.na(below)) NA else
    .usda_or3(h$munsell_value_moist[up] < h$munsell_value_moist[below],
            h$munsell_chroma_moist[up] < h$munsell_chroma_moist[below])
  above <- if (!is.na(pos) && pos > 1L) o[seq_len(pos - 1L)] else integer(0)
  vd <- h$munsell_value_dry; cd <- h$munsell_chroma_dry
  dry_darker <- if (length(above) == 0L || is.null(vd) || is.null(cd)) NA else
    .usda_or3(vd[up] < vd[above], cd[up] < cd[above])
  passed <- .and3(m$passed, moist_darker, dry_darker)
  ev <- m$evidence
  ev$darkened_layer <- up
  ev$moist_darker_than_below <- moist_darker
  ev$dry_darker_than_above <- dry_darker
  missing <- character(0)
  if (is.na(passed)) {
    missing <- m$missing
    if (is.na(dry_darker)) missing <- c(missing, "munsell_value_dry",
                                        "munsell_chroma_dry")
  }
  DiagnosticResult$new(
    name = "argissolo_bruno_acinzentado", passed = passed,
    layers = if (isTRUE(passed)) m$layers else integer(0),
    evidence = ev, missing = unique(missing), reference = ref
  )
}


#' Argissolos Acinzentados (SiBCS Cap 5, p. 116)
#'
#' Matiz 7,5YR ou mais amarelo, valor \\>= 5 e croma \\< 4 na maior parte
#' dos primeiros 100 cm do B (inclusive BA).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
argissolo_acinzentado <- function(pedon) {
  .sibcs_colour_result(pedon, "argissolo_acinzentado", .sibcs_col_acinzentado,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, Argissolos -- Acinzentados")
}


#' Argissolos Amarelos (SiBCS Cap 5, p. 116)
#'
#' Matiz 7,5YR ou mais amarelo na maior parte dos primeiros 100 cm do B
#' (inclusive BA), not in the classes before it.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
argissolo_amarelo <- function(pedon) {
  .sibcs_colour_result(pedon, "argissolo_amarelo", .sibcs_col_amarelo,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, Argissolos -- Amarelos")
}


#' Argissolos Vermelhos (SiBCS Cap 5, p. 116)
#'
#' Matiz 2,5YR ou mais vermelho na maior parte dos primeiros 100 cm do B
#' (inclusive BA).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
argissolo_vermelho <- function(pedon) {
  .sibcs_colour_result(pedon, "argissolo_vermelho", .sibcs_col_vermelho,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, Argissolos -- Vermelhos")
}


#' Argissolos Vermelho-Amarelos (catch-all dos Argissolos)
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
argissolo_vermelho_amarelo <- function(pedon) {
  DiagnosticResult$new(
    name = "argissolo_vermelho_amarelo", passed = TRUE,
    layers = .b_layers(pedon),
    evidence = list(catch_all = TRUE),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, Argissolos -- Vermelho-Amarelos (catch-all)"
  )
}


# ============================================================
# 2. CAMBISSOLOS (Cap 6) -- 4 subordens
# ============================================================

# The layers of the horizonte histico designated O, the O histico of the
# text: material deposited under free drainage, saturated for less than 30
# consecutive days in the rainy season (Cap 2, p. 49). TRUE when the histic
# horizon passes with an O layer, NA when it is undecided and an O layer is
# there, FALSE otherwise (v0.9.453).
.sibcs_o_histico <- function(pedon) {
  hh <- horizonte_histico(pedon)
  h <- pedon$horizons
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  o <- which(parts$master %in% "O")
  o_in <- intersect(hh$layers, o)
  passed <- if (isTRUE(hh$passed)) length(o_in) > 0L
            else if (is.na(hh$passed) && length(o) > 0L) NA
            else FALSE
  list(passed = passed, layers = if (isTRUE(passed)) o_in else integer(0),
       histico = hh, missing = if (is.na(passed)) hh$missing else character(0))
}

#' Cambissolos Histicos (Cap 6, p. 139): horizonte O histico sem atender aos
#' criterios de espessura para Organossolos. Since v0.9.453 (audit C20) the
#' histic horizon is an O, as the text asks; until v0.9.452 an H passed too.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
cambissolo_histico <- function(pedon) {
  oh <- .sibcs_o_histico(pedon)
  passed <- if (isTRUE(organossolo(pedon)$passed)) FALSE else oh$passed
  DiagnosticResult$new(
    name = "cambissolo_histico", passed = passed,
    layers = oh$layers, evidence = list(o_histico = oh, histico = oh$histico),
    missing = oh$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 6, Cambissolos -- Histicos (p 139)"
  )
}

#' Cambissolos Humicos (Cap 6): horizonte A humico.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
cambissolo_humico <- function(pedon) {
  h <- horizonte_A_humico(pedon)
  DiagnosticResult$new(
    name = "cambissolo_humico", passed = h$passed,
    layers = h$layers, evidence = list(a_humico = h),
    missing = h$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 6, Cambissolos -- Humicos"
  )
}

#' Cambissolos Fluvicos (Cap 6): carater fluvico.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
cambissolo_fluvico <- function(pedon) {
  h <- carater_fluvico(pedon)
  DiagnosticResult$new(
    name = "cambissolo_fluvico", passed = h$passed,
    layers = h$layers, evidence = list(fluvico = h),
    missing = h$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 6, Cambissolos -- Fluvicos"
  )
}

#' Cambissolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
cambissolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "cambissolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 6, Cambissolos -- Haplicos (catch-all)"
  )
}


# ============================================================
# 3. CHERNOSSOLOS (Cap 7) -- 4 subordens
# ============================================================

#' Chernossolos Rendzicos (Cap 7, p. 157)
#'
#' A chernozemico and (a) a calcico or petrocalcico horizon or the carater
#' carbonatico coinciding with the A chernozemico and/or with the C horizon,
#' a Bi under 10 cm between the two admitted; or (b) a lithic contact, the A
#' chernozemico holding 150 g/kg of calcium carbonate equivalent or more.
#' Since v0.9.453 (audit C20) the carbonate is read where the text places it,
#' in the layers of the A chernozemico or of the C, with no B layer of 10 cm
#' or more in the profile, and path (b) is tested. Until v0.9.452 a carbonate
#' anywhere passed. A CaCO3 not determined is no carbonate (Hugo Rodrigues,
#' 27 November 2026).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
chernossolo_rendzico <- function(pedon) {
  h <- pedon$horizons
  ach <- horizonte_A_chernozemico(pedon)
  cal <- horizonte_calcico(pedon)
  pet <- horizonte_petrocalcico(pedon)
  cb  <- carater_carbonatico(pedon)
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  c_layers <- which(parts$master %in% "C")
  b_layers <- which(!is.na(parts$master) & grepl("^B", parts$master))
  b_thick <- sum(pmax(0, h$bottom_cm[b_layers] - h$top_cm[b_layers]), na.rm = TRUE)
  where <- unique(c(ach$layers, c_layers))
  carb_layers <- function(r) if (isTRUE(r$passed)) intersect(r$layers, where) else integer(0)
  L_a <- unique(c(carb_layers(cal), carb_layers(pet), carb_layers(cb)))
  path_a <- length(L_a) > 0L && b_thick < 10
  # undecided only when the calcic horizon is (the carbonate itself is never)
  if (!path_a && b_thick < 10 && (is.na(cal$passed) || is.na(pet$passed)))
    path_a <- NA
  cl <- contato_litico(pedon)
  A <- ach$layers
  caco3_a <- h$caco3_pct[A]
  caco3_a[is.na(caco3_a)] <- 0
  th <- pmax(0, h$bottom_cm[A] - h$top_cm[A])
  carb_a <- length(A) > 0L && sum(th, na.rm = TRUE) > 0 &&
    sum(caco3_a * th, na.rm = TRUE) / sum(th, na.rm = TRUE) >= 15
  path_b <- .and3(cl$passed, carb_a)
  passed <- .usda_or3(path_a, path_b)
  DiagnosticResult$new(
    name = "chernossolo_rendzico", passed = passed,
    layers = if (isTRUE(path_a)) L_a else if (isTRUE(path_b)) A else integer(0),
    evidence = list(calcico = cal, petrocalcico = pet, carbonatico = cb,
                    a_chernozemico = ach, b_thickness_cm = b_thick,
                    path_a = path_a, path_b = path_b, contato_litico = cl),
    missing = if (is.na(passed)) unique(c(cal$missing, pet$missing, cl$missing))
              else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 7, Chernossolos -- Rendzicos (p 157)"
  )
}

#' Chernossolos Ebanicos (Cap 7): carater ebanico (Cap 1, p. 35).
#' Since v0.9.452 (audit B4) the character as \code{carater_ebanico()} tests
#' it, the colours of the text, moist and dry, in the maior parte of the
#' subsurface horizon. Until v0.9.450 one B layer with the moist colour was
#' enough, an unrecorded colour was no, and a profile with no B layer threw
#' an error.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
chernossolo_ebanico <- function(pedon) {
  r <- carater_ebanico(pedon)
  DiagnosticResult$new(
    name = "chernossolo_ebanico", passed = r$passed, layers = r$layers,
    evidence = list(carater_ebanico = r), missing = r$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 7, Chernossolos -- Ebanicos"
  )
}

#' Chernossolos Argiluvicos (Cap 7): B textural abaixo do A chernozemico.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
chernossolo_argiluvico <- function(pedon) {
  bt <- B_textural(pedon)
  DiagnosticResult$new(
    name = "chernossolo_argiluvico", passed = bt$passed,
    layers = bt$layers, evidence = list(b_textural = bt),
    missing = bt$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 7, Chernossolos -- Argiluvicos"
  )
}

#' Chernossolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
chernossolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "chernossolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 7, Chernossolos -- Haplicos (catch-all)"
  )
}


# ============================================================
# 4. ESPODOSSOLOS (Cap 8) -- 3 subordens
# ============================================================

# Since v0.9.453 (audit C14) the subordens read the suffixes of the B
# designations as the text names them: Bh and/or Bhm for the Humiluvicos,
# Bs and/or Bsm for the Ferriluvicos, "principalmente, de modo isolado ou
# sobrepostos a outros tipos de horizontes (espodicos ou nao espodicos)"
# (p. 165), so a Bh over a Bs is a Humiluvico. The number of a sub-horizon
# and of a discontinuity is left out (Bh1, B2h, B21h, 2Bh). Until v0.9.452
# the patterns ^Bh\b and ^Bs\b missed Bh1, Bhm, Bsm, B2h and B21h, and the
# Humiluvicos asked for no Bs anywhere.

# The B layers whose suffixes carry the letter of the class and not the
# other one: "h" without "s" for the Humiluvicos (Bh, Bhm, Bh1, B2h), "s"
# without "h" for the Ferriluvicos (Bs, Bsm); a Bhs carries both and is
# left to the Ferri-humiluvicos.
.sibcs_espodico_suffix_layers <- function(pedon, letter) {
  other <- if (letter == "h") "s" else "h"
  parts <- .sibcs_desg_parts(pedon$horizons, site = pedon$site)
  sfx <- parts$suffix
  ok <- parts$master %in% "B" & !is.na(sfx) &
    grepl(letter, sfx, fixed = TRUE) & !grepl(other, sfx, fixed = TRUE)
  which(ok)
}

#' Espodossolos Humiluvicos (Cap 8, p. 165): horizonte espodico identificado
#' com os sufixos Bh e/ou Bhm, isolado ou sobreposto a outros horizontes.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
espodossolo_humiluvico <- function(pedon) {
  L <- .sibcs_espodico_suffix_layers(pedon, "h")
  DiagnosticResult$new(
    name = "espodossolo_humiluvico", passed = length(L) > 0L,
    layers = L, evidence = list(bh_layers = L),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 8, Espodossolos -- Humiluvicos (p 165)"
  )
}

#' Espodossolos Ferriluvicos (Cap 8, p. 165): horizonte espodico identificado
#' com os sufixos Bs e/ou Bsm, isolado ou sobreposto a outros horizontes.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
espodossolo_ferriluvico <- function(pedon) {
  L <- .sibcs_espodico_suffix_layers(pedon, "s")
  DiagnosticResult$new(
    name = "espodossolo_ferriluvico", passed = length(L) > 0L,
    layers = L, evidence = list(bs_layers = L),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 8, Espodossolos -- Ferriluvicos (p 165)"
  )
}

#' Espodossolos Ferri-humiluvicos (Cap 8, p. 165): "Outros Espodossolos que
#' nao se enquadram nas classes anteriores", the catch-all of the key. The
#' function reports the Bhs layers.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
espodossolo_ferri_humiluvico <- function(pedon) {
  h <- pedon$horizons
  has_bhs <- any(!is.na(h$designation) & grepl("^Bhs", .desg_master(h$designation, site = pedon$site)))
  DiagnosticResult$new(
    name = "espodossolo_ferri_humiluvico", passed = TRUE,
    layers = which(grepl("^Bhs", .desg_master(h$designation, site = pedon$site) %||% character(0))),
    evidence = list(has_bhs = has_bhs, catch_all = TRUE),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 8, Espodossolos -- Ferri-humiluvicos (catch-all)"
  )
}


# ============================================================
# 5. GLEISSOLOS (Cap 9) -- 4 subordens
# ============================================================

#' Gleissolos Tiomorficos (Cap 9): materiais sulfidricos OR horizonte
#' sulfurico em < 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
gleissolo_tiomorfico <- function(pedon) {
  hs <- horizonte_sulfurico(pedon)
  passed <- isTRUE(hs$passed)
  DiagnosticResult$new(
    name = "gleissolo_tiomorfico", passed = passed,
    layers = hs$layers, evidence = list(sulfurico = hs),
    missing = hs$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, Gleissolos -- Tiomorficos"
  )
}

#' Gleissolos Salicos (Cap 9): caracter salico em < 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
gleissolo_salico <- function(pedon) {
  cs <- carater_salico(pedon)
  DiagnosticResult$new(
    name = "gleissolo_salico", passed = cs$passed,
    layers = cs$layers, evidence = list(salico = cs),
    missing = cs$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, Gleissolos -- Salicos"
  )
}

#' Gleissolos Melanicos (Cap 9): horizonte hístico < 40 cm OR A humico,
#' proeminente, chernozemico.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
gleissolo_melanico <- function(pedon) {
  h <- horizonte_histico(pedon)
  ah <- horizonte_A_humico(pedon)
  ap <- horizonte_A_proeminente(pedon)
  ac <- horizonte_A_chernozemico(pedon)
  passed <- isTRUE(h$passed) || isTRUE(ah$passed) ||
              isTRUE(ap$passed) || isTRUE(ac$passed)
  DiagnosticResult$new(
    name = "gleissolo_melanico", passed = passed,
    layers = unique(c(h$layers, ah$layers, ap$layers, ac$layers)),
    evidence = list(histico = h, a_humico = ah,
                     a_proeminente = ap, a_chernozemico = ac),
    missing = unique(c(h$missing, ah$missing, ap$missing, ac$missing)),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, Gleissolos -- Melanicos"
  )
}

#' Gleissolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
gleissolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "gleissolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, Gleissolos -- Haplicos"
  )
}


# ============================================================
# 6. LATOSSOLOS (Cap 10) -- 4 subordens
# ============================================================

#' Latossolos Brunos (Cap 10, p. 195): caracter retratil, and an A humico or
#' organic carbon above 10 g/kg down to 70 cm, and in the upper part of the B
#' (inclusive BA) a brunada colour, 7,5YR or yellower with value \\<= 4 and
#' chroma \\<= 6, or 5YR with value \\<= 4 and chroma \\< 6 (moist).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
latossolo_bruno <- function(pedon) {
  .sibcs_bruno(pedon, "latossolo_bruno", oc_depth_cm = 70,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 10, Latossolos -- Brunos")
}

#' Latossolos Amarelos (Cap 10, p. 195): matiz 7,5YR ou mais amarelo na maior
#' parte dos primeiros 100 cm do B (inclusive BA).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
latossolo_amarelo <- function(pedon) {
  .sibcs_colour_result(pedon, "latossolo_amarelo", .sibcs_col_amarelo,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 10, Latossolos -- Amarelos")
}

#' Latossolos Vermelhos (Cap 10, p. 195): matiz 2,5YR ou mais vermelho na
#' maior parte dos primeiros 100 cm do B (inclusive BA).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
latossolo_vermelho <- function(pedon) {
  .sibcs_colour_result(pedon, "latossolo_vermelho", .sibcs_col_vermelho,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 10, Latossolos -- Vermelhos")
}

#' Latossolos Vermelho-Amarelos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
latossolo_vermelho_amarelo <- function(pedon) {
  DiagnosticResult$new(
    name = "latossolo_vermelho_amarelo", passed = TRUE,
    layers = .b_layers(pedon),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 10, Latossolos -- Vermelho-Amarelos"
  )
}


# ============================================================
# 7. LUVISSOLOS (Cap 11) -- 2 subordens
# ============================================================

#' Luvissolos Cromicos (Cap 11, p. 213): caracter cromico (Cap 1, p. 34) na
#' maior parte dos primeiros 100 cm do B (inclusive BA).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
luvissolo_cromico <- function(pedon) {
  .sibcs_colour_result(pedon, "luvissolo_cromico", .sibcs_col_cromico,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 11, Luvissolos -- Cromicos")
}

#' Luvissolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
luvissolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "luvissolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 11, Luvissolos -- Haplicos"
  )
}


# ============================================================
# 8. NEOSSOLOS (Cap 12) -- 4 subordens
# ============================================================

#' Neossolos Litolicos (Cap 12, p. 219): contato litico ou litico
#' fragmentario dentro de 50 cm a partir da superficie.
#'
#' Since v0.9.453 (audit C11) the contact is the one within 50 cm, as
#' \code{contato_litico()} and \code{contato_litico_fragmentario()} read it
#' with \code{max_depth_cm = 50}. Until v0.9.452 any contact passed once a
#' layer began within 50 cm, which is every profile.
#'
#' A profile that ends at 50 cm or less with no B horizon described is taken
#' to rest on the rock (v0.9.29), as the surveys often stop the description
#' at the contact without a layer for it. Since v0.9.453 (audit C12, reading
#' R2 a, decided by Hugo Rodrigues on 27 November 2026) this is a documented
#' inference: the result carries \code{evidence$inferred = TRUE}, and a name
#' reached through it has the evidence grade C at most, as a name reached
#' past an undecided test. A contact the description records, or one that
#' the depth of a lithic layer places within 50 cm, needs no inference.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
neossolo_litolico <- function(pedon) {
  cl <- contato_litico(pedon, max_depth_cm = 50)
  cf <- contato_litico_fragmentario(pedon, max_depth_cm = 50)
  h <- pedon$horizons
  direct <- .usda_or3(cl$passed, cf$passed)

  # the inference of v0.9.29: the description stops at 50 cm or less and
  # no horizon designation begins with B
  has_B_des <- !is.null(h$designation) &&
                  any(!is.na(h$designation) &
                        grepl("^[0-9]*B", .desg_master(h$designation, site = pedon$site)))
  any_bottom <- length(h$bottom_cm) > 0L && any(!is.na(h$bottom_cm))
  max_depth <- if (any_bottom) max(h$bottom_cm, na.rm = TRUE) else NA_real_
  shallow_no_B <- isTRUE(any_bottom) &&
                    !is.na(max_depth) && max_depth <= 50 &&
                    !isTRUE(has_B_des)

  inferred <- !isTRUE(direct) && isTRUE(shallow_no_B)
  passed <- if (isTRUE(direct) || inferred) TRUE else direct
  evidence <- list(
    litico              = cl,
    litico_fragmentario = cf,
    direct_pass         = direct,
    shallow_no_B_proxy  = shallow_no_B,
    inferred            = inferred,
    max_profile_depth_cm = max_depth,
    has_B_designation    = has_B_des
  )
  if (inferred)
    evidence$inference <- paste0(
      "no contact recorded: the description ends at ", max_depth,
      " cm with no B horizon, taken to rest on the rock")
  DiagnosticResult$new(
    name = "neossolo_litolico", passed = passed,
    layers = unique(c(cl$layers, cf$layers)),
    evidence = evidence,
    missing = if (is.na(passed)) unique(c(cl$missing, cf$missing)) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 12, Neossolos -- Litolicos (p 219)"
  )
}

#' Neossolos Fluvicos (Cap 12): caracter fluvico em < 150 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
neossolo_fluvico <- function(pedon) {
  cf <- carater_fluvico(pedon)
  DiagnosticResult$new(
    name = "neossolo_fluvico", passed = cf$passed,
    layers = cf$layers, evidence = list(fluvico = cf),
    missing = cf$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 12, Neossolos -- Fluvicos"
  )
}

#' Neossolos Regoliticos (Cap 12, pp. 219-220)
#'
#' The third subordem of the key, before the Quartzarenicos: soils with no
#' lithic or lithic fragmentary contact within 50 cm (the Litolicos are
#' keyed before), with an A or histic horizon over a C or Cr, and at least
#' one of (a) 4 \% or more of weatherable primary minerals in the total sand,
#' referred to 100 g of fine earth, in some horizon within 150 cm; (b) 5 \%
#' or more of the volume of the C or Cr, within 150 cm, made of fragments of
#' semi-weathered rock, saprolite or pseudomorphs of the rock.
#'
#' Since v0.9.453 (audit C10, reading R1 a, decided by Hugo Rodrigues on 27
#' November 2026) the two requirements are tested. Item (b) is read from the
#' coarse fragments (\code{coarse_fragments_pct}) of the C and Cr layers that
#' begin within 150 cm. Item (a) is undecided: the data model has no
#' weatherable minerals in the total sand (\code{weatherable_minerals_pct}
#' is the 20-200 um fraction of the Oxisols), so a profile without the
#' fragments of item (b) is a Regolitico only if those minerals are there,
#' which the data do not say. Until v0.9.452 the class was the catch-all of
#' the Neossolos and the last of the list.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
neossolo_regolitico <- function(pedon) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 12, Neossolos -- Regoliticos (pp 219-220)"
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  c_layers <- which(parts$master %in% "C" & !is.na(h$top_cm) & h$top_cm < 150)
  cfp <- h$coarse_fragments_pct %||% rep(NA_real_, nrow(h))
  frag <- cfp[c_layers]
  item_b <- if (any(frag >= 5, na.rm = TRUE)) TRUE
            else if (length(c_layers) == 0L || all(!is.na(frag))) FALSE
            else NA
  item_a <- NA
  passed <- .usda_or3(item_a, item_b)
  DiagnosticResult$new(
    name = "neossolo_regolitico", passed = passed,
    layers = if (isTRUE(item_b)) c_layers[which(frag >= 5)] else integer(0),
    evidence = list(c_layers = c_layers, coarse_fragments_pct = frag,
                    item_a_weatherable_minerals = item_a,
                    item_b_rock_fragments = item_b),
    missing = if (is.na(passed))
      c("weatherable_minerals_sand_pct",
        if (is.na(item_b)) "coarse_fragments_pct")
      else character(0),
    reference = ref
  )
}

#' Neossolos Quartzarenicos (Cap 12, p. 220)
#'
#' "Outros solos" with no lithic contact within 50 cm, an A-C sequence and
#' the texture areia or areia franca in every horizon down to 150 cm or to a
#' lithic contact. Since v0.9.453 (audit C13) the texture is the class of
#' the text, finer than francoarenosa (silt plus twice the clay below 30 \%,
#' \code{.francoarenosa_or_finer()}), in each layer above 150 cm and above
#' the rock; a layer whose texture is not measured leaves the test
#' undecided. Until v0.9.452 sand of 70 \% or more with clay below 20 \% was
#' enough, which admits the francoarenosa, and a layer with no texture was
#' left out. The 95 \% of quartz, chalcedony and opal of the sands is not
#' tested (no mineralogy of the sands in the data model). The class keys
#' after the Regoliticos (p. 220), as the last of the list.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
neossolo_quartzarenico <- function(pedon) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 12, Neossolos -- Quartzarenicos"
  dm <- .desg_master(h$designation, site = pedon$site)
  rock <- !is.na(dm) & grepl("^R", dm)
  L <- which(!is.na(h$top_cm) & h$top_cm < 150 & !rock)
  if (length(L) == 0L) {
    return(DiagnosticResult$new(
      name = "neossolo_quartzarenico", passed = FALSE,
      layers = integer(0), evidence = list(),
      missing = character(0), reference = ref))
  }
  finer <- .francoarenosa_or_finer(h$silt_pct[L], h$clay_pct[L])
  sandy <- !finer
  passed <- if (any(sandy %in% FALSE)) FALSE
            else if (all(sandy %in% TRUE)) TRUE
            else NA
  DiagnosticResult$new(
    name = "neossolo_quartzarenico", passed = passed,
    layers = if (isTRUE(passed)) L else integer(0),
    evidence = list(layers = L, sand = h$sand_pct[L], silt = h$silt_pct[L],
                    clay = h$clay_pct[L], areia_or_areia_franca = sandy),
    missing = if (is.na(passed)) c("silt_pct", "clay_pct") else character(0),
    reference = ref
  )
}


# ============================================================
# 9. NITOSSOLOS (Cap 13) -- 3 subordens
# ============================================================

#' Nitossolos Brunos (Cap 13, p. 234): as the Latossolos Brunos, with the
#' carbon above 10 g/kg down to 40 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
nitossolo_bruno <- function(pedon) {
  .sibcs_bruno(pedon, "nitossolo_bruno", oc_depth_cm = 40,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 13, Nitossolos -- Brunos")
}

#' Nitossolos Vermelhos (Cap 13, p. 234): matiz 2,5YR ou mais vermelho na
#' maior parte dos primeiros 100 cm do B (exclusive BA).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
nitossolo_vermelho <- function(pedon) {
  .sibcs_colour_result(pedon, "nitossolo_vermelho", .sibcs_col_vermelho,
    include_ba = FALSE,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 13, Nitossolos -- Vermelhos")
}

#' Nitossolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
nitossolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "nitossolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 13, Nitossolos -- Haplicos"
  )
}


# ============================================================
# 10. ORGANOSSOLOS (Cap 14) -- 3 subordens
# ============================================================

#' Organossolos Tiomorficos (Cap 14): materiais sulfidricos OR
#' horizonte sulfurico em < 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
organossolo_tiomorfico <- function(pedon) {
  hs <- horizonte_sulfurico(pedon)
  DiagnosticResult$new(
    name = "organossolo_tiomorfico", passed = hs$passed,
    layers = hs$layers, evidence = list(sulfurico = hs),
    missing = hs$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, Organossolos -- Tiomorficos"
  )
}

#' Organossolos Folicos (Cap 14, p. 243): saturados com agua no maximo por
#' 30 dias consecutivos por ano e com horizonte O histico. The O histico is
#' that saturation (Cap 2, p. 49: an O is deposited under free drainage,
#' saturated for less than 30 consecutive days), so since v0.9.453 (audit
#' C20) the class is the horizonte histico read in an O layer, the
#' designation that records the drainage. Until v0.9.452 any O layer passed,
#' histic or not.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
organossolo_folico <- function(pedon) {
  oh <- .sibcs_o_histico(pedon)
  DiagnosticResult$new(
    name = "organossolo_folico", passed = oh$passed,
    layers = oh$layers,
    evidence = list(o_histico = oh, histico = oh$histico,
                    designations = pedon$horizons$designation),
    missing = oh$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, Organossolos -- Folicos (p 243)"
  )
}

#' Organossolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
organossolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "organossolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, Organossolos -- Haplicos"
  )
}


# ============================================================
# 11. PLANOSSOLOS (Cap 15) -- 2 subordens
# ============================================================

#' Planossolos Natricos (Cap 15, p. 251)
#'
#' Horizonte planico and (a) the carater sodico immediately below an A or E
#' horizon, within 200 cm; or (b) the carater sodico in one or more horizons
#' within 150 cm, the upper part of the B having exchangeable Mg + Na above
#' Ca + H. Since v0.9.453 (audit C20) the two paths are tested: (a) in the
#' first layer of the B planico, the layer below the A or E; (b) in the
#' layers that begin within 150 cm, with the cations of the first layer of
#' the B planico, the H+ as the CEC at pH 7 less the bases and the Al. Until
#' v0.9.452 a sodic layer anywhere passed.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
planossolo_natrico <- function(pedon) {
  h <- pedon$horizons
  bp <- B_planico(pedon)
  cs <- carater_sodico(pedon)
  first <- if (length(bp$layers)) bp$layers[which.min(h$top_cm[bp$layers])] else NA_integer_
  pst_layer <- function(i) {
    if (is.na(i)) return(FALSE)
    cec <- h$cec_cmol[i]; na <- h$na_cmol[i]
    if (is.na(cec) || is.na(na) || cec <= 0) return(NA)
    100 * na / cec >= 15
  }
  path_a <- if (is.na(first)) FALSE
            else if (is.na(h$top_cm[first]) || h$top_cm[first] >= 200) FALSE
            else pst_layer(first)
  sod150 <- carater_sodico(pedon, max_depth_cm = 150)
  cations <- if (is.na(first)) FALSE else {
    s_b <- .sibcs_sum_bases(h, first)$value
    hh <- h$cec_cmol[first] - s_b - h$al_cmol[first]
    lhs <- h$mg_cmol[first] + h$na_cmol[first]
    rhs <- h$ca_cmol[first] + hh
    if (is.na(lhs) || is.na(rhs)) NA else lhs > rhs
  }
  path_b <- .and3(sod150$passed, cations)
  passed <- .usda_or3(path_a, path_b)
  DiagnosticResult$new(
    name = "planossolo_natrico", passed = passed,
    layers = if (isTRUE(path_a)) first else if (isTRUE(path_b)) sod150$layers else integer(0),
    evidence = list(sodico = cs, b_planico_first_layer = first,
                    path_a = path_a, path_b = path_b, mg_na_over_ca_h = cations),
    missing = if (is.na(passed)) unique(c(cs$missing, "mg_cmol", "ca_cmol", "al_cmol"))
              else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 15, Planossolos -- Natricos (p 251)"
  )
}

#' Planossolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
planossolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "planossolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 15, Planossolos -- Haplicos"
  )
}


# ============================================================
# 12. PLINTOSSOLOS (Cap 16) -- 3 subordens
# ============================================================

#' Plintossolos Petricos (Cap 16): horizonte concrecionario OR
#' litoplintico (sem horizonte plintico precedendo).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
plintossolo_petrico <- function(pedon) {
  hc <- horizonte_concrecionario(pedon)
  hl <- horizonte_litoplintico(pedon)
  hp <- horizonte_plintico(pedon)
  passed <- (isTRUE(hc$passed) || isTRUE(hl$passed)) &&
              !(isTRUE(hp$passed) &&
                  any(pedon$horizons$top_cm[hp$layers] <
                          min(c(hc$layers, hl$layers), Inf), na.rm = TRUE))
  DiagnosticResult$new(
    name = "plintossolo_petrico", passed = passed,
    layers = unique(c(hc$layers, hl$layers)),
    evidence = list(concrecionario = hc, litoplintico = hl,
                     plintico_above = hp),
    missing = unique(c(hc$missing, hl$missing)),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16, Plintossolos -- Petricos"
  )
}

#' Plintossolos Argiluvicos (Cap 16, p. 261): horizonte plintico e horizonte
#' B textural ou carater argiluvico. Since v0.9.453 (audit C20) the carater
#' argiluvico is tested with the B textural, and the result is three-valued;
#' until v0.9.452 only the B textural was read, with isTRUE().
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
plintossolo_argiluvico <- function(pedon) {
  hp <- horizonte_plintico(pedon)
  bt <- B_textural(pedon)
  ca <- carater_argiluvico(pedon)
  passed <- .and3(hp$passed, .usda_or3(bt$passed, ca$passed))
  DiagnosticResult$new(
    name = "plintossolo_argiluvico", passed = passed,
    layers = if (isTRUE(passed)) unique(c(hp$layers, bt$layers, ca$layers)) else integer(0),
    evidence = list(plintico = hp, b_textural = bt, carater_argiluvico = ca),
    missing = if (is.na(passed)) unique(c(hp$missing, bt$missing, ca$missing))
              else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16, Plintossolos -- Argiluvicos (p 261)"
  )
}

#' Plintossolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
plintossolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "plintossolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16, Plintossolos -- Haplicos"
  )
}


# ============================================================
# 13. VERTISSOLOS (Cap 17) -- 3 subordens
# ============================================================

#' Vertissolos Hidromorficos (Cap 17, p. 273)
#'
#' Horizonte glei within the first 50 cm, or between 50 and 100 cm when the
#' horizons above it have greyish colours in the greater part. Since
#' v0.9.453 (audit C20) the depth is tested and the carater redoxico, which
#' the text does not name, is not read; until v0.9.452 a glei anywhere or a
#' redoxico passed. The greyish colours are those the text gives the
#' Argissolos Acinzentados (p. 116): hue 7.5YR or yellower, value 5 or more
#' and chroma under 4, moist, in the maior parte of the thickness above the
#' glei whose colour is recorded; a neutral hue (N) with value 5 or more is
#' grey.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
vertissolo_hidromorfico <- function(pedon) {
  h <- pedon$horizons
  hg <- horizonte_glei(pedon)
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 17, Vertissolos -- Hidromorficos (p 273)"
  if (!isTRUE(hg$passed) || length(hg$layers) == 0L)
    return(DiagnosticResult$new(
      name = "vertissolo_hidromorfico", passed = hg$passed,
      layers = integer(0), evidence = list(glei = hg),
      missing = hg$missing, reference = ref))
  top <- min(h$top_cm[hg$layers], na.rm = TRUE)
  greyish <- NA
  if (top < 50) passed <- TRUE
  else if (top >= 100) passed <- FALSE
  else {
    L <- which(!is.na(h$top_cm) & !is.na(h$bottom_cm) & h$top_cm < top &
                 h$bottom_cm > h$top_cm)
    sec <- list(layers = L, thickness_cm = pmin(h$bottom_cm[L], top) - h$top_cm[L])
    hue <- h$munsell_hue_moist[L]
    v <- h$munsell_value_moist[L]; cc <- h$munsell_chroma_moist[L]
    holds <- .sibcs_col_acinzentado(.sibcs_hue_score(hue), v, cc)
    neutral <- !is.na(hue) & grepl("^\\s*N", toupper(hue))
    holds[neutral] <- ifelse(is.na(v[neutral]), NA, v[neutral] >= 5)
    greyish <- .sibcs_maior_parte(sec, holds)$passed
    passed <- greyish
  }
  DiagnosticResult$new(
    name = "vertissolo_hidromorfico", passed = passed,
    layers = if (isTRUE(passed)) hg$layers else integer(0),
    evidence = list(glei = hg, glei_top_cm = top, greyish_above = greyish),
    missing = if (is.na(passed))
      c("munsell_hue_moist", "munsell_value_moist", "munsell_chroma_moist")
      else character(0),
    reference = ref
  )
}

#' Vertissolos Ebanicos (Cap 17, p. 273): carater ebanico na maior parte dos
#' horizontes B e/ou C (inclusive BA ou CA) dentro de 100 cm da superficie.
#' Since v0.9.453 (audit C20) the section is that of the text,
#' \code{carater_ebanico(section = "b_and_c")}; until v0.9.452 it was the
#' first 100 cm of the B of the Chernossolos Ebanicos.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
vertissolo_ebanico <- function(pedon) {
  ce <- carater_ebanico(pedon, section = "b_and_c")
  DiagnosticResult$new(
    name = "vertissolo_ebanico", passed = ce$passed,
    layers = ce$layers, evidence = list(ebanico = ce),
    missing = ce$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 17, Vertissolos -- Ebanicos (p 273)"
  )
}

#' Vertissolos Haplicos (catch-all).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
vertissolo_haplico <- function(pedon) {
  DiagnosticResult$new(
    name = "vertissolo_haplico", passed = TRUE,
    layers = seq_len(nrow(pedon$horizons)),
    evidence = list(catch_all = TRUE), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 17, Vertissolos -- Haplicos"
  )
}
