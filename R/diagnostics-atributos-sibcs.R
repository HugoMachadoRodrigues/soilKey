# ============================================================================
# SiBCS 5a edicao (Embrapa, 2018) -- atributos diagnosticos (Cap 1, pp 29-48)
#
# Cada atributo e implementado como funcao pura no padrao DiagnosticResult.
# Muitos sao wrappers finos sobre sub-tests ja existentes (WRB Ch 3.1/3.2/3.3
# tem cobertura completa em soilKey >= v0.3.5); aqui usamos a nomenclatura e
# os limiares canonicos do SiBCS, que diferem em alguns casos do WRB.
#
# Referencia exata: Empresa Brasileira de Pesquisa Agropecuaria. Embrapa
# Solos. Sistema Brasileiro de Classificacao de Solos. 5a ed. rev. e ampl.
# Brasilia, DF: Embrapa, 2018, Cap 1, p 29-48.
# ============================================================================


# ---- Atividade da fracao argila (Ta / Tb) ---------------------------------

# ---- v0.9.458: the sections of the great groups (audit E3, E4, E10-E12) ---

#' The section in which a great group of the SiBCS reads the clay activity,
#' the base saturation or the carater aluminico, as the text names it for
#' the order (v0.9.458, audit E3, E4, E10 to E12, reading R26 a):
#' \describe{
#'   \item{"bc_100"}{"na maior parte dos horizontes B e/ou C (inclusive BA ou
#'     CA) dentro de 100 cm a partir da superficie" (Gleissolos, pp. 176-178);}
#'   \item{"all_50"}{"na maior parte dos horizontes dentro de 50 cm a partir
#'     da sua superficie" (Neossolos Litolicos, p. 221);}
#'   \item{"c_150"}{"na maior parte do horizonte ou camada C (inclusive CA)
#'     dentro de 150 cm" (Neossolos Fluvicos and Regoliticos, pp. 221-222);}
#'   \item{"b_150"}{"na maior parte do horizonte B (inclusive BA ou BE)
#'     dentro de 150 cm", or within 200 cm when the B begins below 150 cm
#'     (Planossolos Haplicos, pp. 252-253);}
#'   \item{"bc_first_100"}{"na maior parte dos primeiros 100 cm do horizonte
#'     B e/ou C (inclusive BA ou CA)" (Plintossolos, pp. 262-263).}
#' }
#' The layers with both depths, R left out, each with the thickness it has
#' inside the section. NULL when no layer is in it.
#' @noRd
.sibcs_named_section <- function(pedon, section) {
  h <- pedon$horizons
  dm <- .desg_master(h$designation, site = pedon$site)
  ok <- !is.na(h$top_cm) & !is.na(h$bottom_cm) & h$bottom_cm > h$top_cm
  rock <- !is.na(dm) & grepl("^R", dm)
  bc <- !is.na(dm) & grepl("^(B|C)", dm) & !rock
  mk <- function(L, lo, hi) {
    L <- L[order(h$top_cm[L])]
    if (!length(L)) return(NULL)
    list(layers = L, top_cm = lo, limit_cm = hi,
         thickness_cm = pmin(h$bottom_cm[L], hi) - pmax(h$top_cm[L], lo))
  }
  switch(section,
    bc_100 = mk(which(ok & bc & h$top_cm < 100), 0, 100),
    all_50 = mk(which(ok & !rock & h$top_cm < 50), 0, 50),
    c_150  = mk(which(ok & !is.na(dm) & grepl("^C", dm) & h$top_cm < 150), 0, 150),
    b_150  = {
      b <- which(ok & !is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm))
      hi <- if (length(b) && min(h$top_cm[b]) >= 150) 200 else 150
      mk(b[h$top_cm[b] < hi], 0, hi)
    },
    bc_first_100 = {
      L <- which(ok & bc)
      if (!length(L)) return(NULL)
      top <- min(h$top_cm[L])
      mk(L[h$top_cm[L] < top + 100], top, top + 100)
    },
    rlang::abort(sprintf("Unknown SiBCS section '%s'", section)))
}

# A per-layer condition read "na maior parte" of a named section: TRUE when
# the layers that have it make more than half of the thickness where it can
# be told, NA when no layer of the section says or the section is empty.
.sibcs_section_result <- function(pedon, section, holds_fun, name, missing,
                                  reference) {
  sec <- .sibcs_named_section(pedon, section)
  if (is.null(sec))
    return(DiagnosticResult$new(
      name = name, passed = NA, layers = integer(0),
      evidence = list(section = section, reason = "no layer in the section"),
      missing = c("designation", missing), reference = reference))
  holds <- holds_fun(pedon$horizons, sec$layers)
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = name, passed = mp$passed, layers = sec$layers[which(holds)],
    evidence = list(section_name = section, section = sec, holds = holds,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed)) missing else character(0),
    reference = reference)
}

.sibcs_ta_holds <- function(h, L, ta_min, high) {
  cec <- h$cec_cmol[L]; clay <- h$clay_pct[L]
  ta <- ifelse(!is.na(cec) & !is.na(clay) & clay > 0, cec * 100 / clay, NA_real_)
  applies <- .francoarenosa_or_finer(h$silt_pct[L], clay)
  # v0.9.530 (Hugo, 2026-12-31): an activity exactly on the limit is read as on
  # it (18.9 cmolc over 70 % is 27), whatever the stored decimals say
  over <- .limit_ge(ta, ta_min)
  ifelse(!is.na(ta) & applies %in% TRUE, if (high) over else !over, NA)
}

#' Atividade da fracao argila (SiBCS Cap 1, p 30)
#'
#' Calcula a atividade da fracao argila Ta = CEC * 1000 / argila (em
#' cmolc/kg de argila, sem correcao para carbono) por horizonte e
#' classifica como **alta (Ta)** se >= 27 cmolc/kg argila ou **baixa (Tb)**
#' se < 27. Nao se aplica a texturas areia / areia franca.
#'
#' Para distincao de classes pelo SiBCS, considera-se a atividade no
#' horizonte B (incl. BA, exc. BC) ou no horizonte C (incl. CA), quando
#' nao existe B.
#'
#' Since v0.9.257 the activity is judged where the book judges it. The key
#' and the definitions of the classes ask for it "na maior parte dos primeiros
#' 100 cm do horizonte B (inclusive BA)" (Cap. 4, p. 113-114, and the classes
#' of the lower levels), and Cap. 1 (p. 30) takes it "no horizonte B
#' (inclusive BA e exclusive BC) ou no horizonte C (inclusive CA), quando nao
#' existe B". In a profile with a B the attribute passes when the layers with
#' high activity make more than half of the thickness of that section, among
#' the layers where the activity can be told (\code{.sibcs_maior_parte()}).
#' A layer of the textural classes areia and areia franca is left out, as the
#' criterion "nao se aplica" to it; it is told by its sand, silt and clay, and
#' no longer by a clay under 15\%, which also left out the franco-arenosa.
#' Until v0.9.256 one layer of B or of C with high activity was enough: the C
#' of a profile, with little clay and a high ratio, made a Luvissolo of an
#' Argissolo, and kept a B nitico from being one.
#' In a profile with no B the attribute is read as before, in its C layers.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return Um \code{\link{DiagnosticResult}}; \code{passed = TRUE} sse a
#'   atividade e alta na maior parte dos primeiros 100 cm do horizonte B, ou,
#'   sem horizonte B, em pelo menos um horizonte C. \code{layers} =
#'   horizontes com atividade alta (Ta).
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, "Atividade da fracao
#'   argila", p. 30.
#' @param min_ta Numeric threshold or option (see Details).
#' @param section NULL (default), the section of the function; else the name of a section of the great groups, read by \code{.sibcs_named_section()} (since v0.9.458).
#' @noRd
atividade_argila_alta <- function(pedon, min_ta = 27, section = NULL) {
  # v0.9.458: the section of a great group (.sibcs_named_section())
  if (!is.null(section))
    return(.sibcs_section_result(pedon, section,
      function(h, L) .sibcs_ta_holds(h, L, min_ta, TRUE),
      "atividade_argila_alta", c("cec_cmol", "clay_pct"),
      "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"))
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "atividade_argila_alta", list(min_ta),
        .atividade_argila_alta_uncached(pedon = pedon, min_ta = min_ta))
}

# The computation of atividade_argila_alta().
.atividade_argila_alta_uncached <- function(pedon, min_ta = 27) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  if (!is.null(sec)) {
    L <- sec$layers
    cec <- h$cec_cmol[L]; clay <- h$clay_pct[L]
    ta <- ifelse(!is.na(cec) & !is.na(clay) & clay > 0, cec * 100 / clay, NA_real_)
    # "Este criterio nao se aplica a materiais de solo das classes texturais
    # areia e areia franca"
    applies <- .francoarenosa_or_finer(h$silt_pct[L], clay)
    holds <- ifelse(!is.na(ta) & applies %in% TRUE, .limit_ge(ta, min_ta), NA)  # v0.9.530
    mp <- .sibcs_maior_parte(sec, holds)
    # one entry for each layer of the section that says, as the readers of
    # the evidence expect them (the report, the assistant of the app)
    details <- lapply(which(!is.na(holds)), function(k) list(
      idx = L[k], cec_cmol = cec[k], clay_pct = clay[k],
      ta_cmolc_per_kg_clay = ta[k], threshold = min_ta, passed = holds[k]))
    names(details) <- as.character(L[!is.na(holds)])
    return(DiagnosticResult$new(
      name = "atividade_argila_alta",
      passed = mp$passed, layers = L[which(holds)],
      evidence = list(layers = details, section = sec,
                      ta_cmolc_per_kg_clay = ta,
                      sandy = L[which(applies %in% FALSE)],
                      threshold = min_ta,
                      thickness_high_cm = mp$holding_cm,
                      thickness_known_cm = mp$known_cm),
      missing = if (is.na(mp$passed)) c("cec_cmol", "clay_pct") else character(0),
      reference = ref
    ))
  }
  layers_b_c <- which(!is.na(h$designation) &
                        grepl("^(B|C)", .desg_master(h$designation, site = pedon$site), ignore.case = FALSE))
  if (length(layers_b_c) == 0L) {
    return(DiagnosticResult$new(
      name = "atividade_argila_alta", passed = NA, layers = integer(0),
      evidence = list(reason = "no B or C horizons in profile"),
      missing = "designation",
      reference = ref
    ))
  }
  details <- list(); passing <- integer(0); missing <- character(0)
  for (i in layers_b_c) {
    cec <- h$cec_cmol[i]; clay <- h$clay_pct[i]
    if (is.na(cec) || is.na(clay) || clay <= 0) {
      missing <- c(missing, "cec_cmol", "clay_pct"); next
    }
    # SiBCS exclui texturas areia / areia franca: clay >= 150 g/kg = 15%.
    if (clay < 15) {
      details[[as.character(i)]] <- list(idx = i, clay_pct = clay,
                                          excluded = "areia / areia franca")
      next
    }
    # CEC em cmolc/kg solo; clay em pct (g/100g). Ta em cmolc/kg argila.
    ta <- cec * 1000 / (clay * 10)   # cec * 1000/g_kg_clay; clay_pct * 10 -> g_kg
    details[[as.character(i)]] <- list(
      idx = i, cec_cmol = cec, clay_pct = clay,
      ta_cmolc_per_kg_clay = ta, threshold = min_ta,
      passed = .limit_ge(ta, min_ta)  # v0.9.530
    )
    if (.limit_ge(ta, min_ta)) passing <- c(passing, i)
  }
  evaluated <- length(details) - length(missing)
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L && length(missing) > 0L) NA
            else FALSE
  DiagnosticResult$new(
    name = "atividade_argila_alta",
    passed = passed, layers = passing,
    evidence = list(layers = details),
    missing = unique(missing),
    reference = ref
  )
}


#' Argila de atividade baixa, Tb (SiBCS Cap 1, p 30)
#'
#' Since v0.9.452 (audit R21 a) the low activity is a test of its own, the
#' activity under \code{max_ta} in the maior parte of the first 100 cm of the
#' B (inclusive BA), and no longer the negation of
#' \code{\link{atividade_argila_alta}}: where the layers of high and of low
#' activity are exactly half and half, neither holds, and the profile goes on
#' to the next class. A profile with no B is read as before, as the negation
#' of the high activity in its C layers.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_ta The activity, cmolc/kg of clay, under which it is low.
#' @param section NULL (default), the section of the function; else the name of a section of the great groups, read by \code{.sibcs_named_section()} (since v0.9.458).
#' @noRd
atividade_argila_baixa <- function(pedon, max_ta = 27, section = NULL) {
  if (!is.null(section))
    return(.sibcs_section_result(pedon, section,
      function(h, L) .sibcs_ta_holds(h, L, max_ta, FALSE),
      "atividade_argila_baixa", c("cec_cmol", "clay_pct"),
      "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"))
  .memo(pedon, "atividade_argila_baixa", list(max_ta),
        .atividade_argila_baixa_uncached(pedon = pedon, max_ta = max_ta))
}

# The computation of atividade_argila_baixa().
.atividade_argila_baixa_uncached <- function(pedon, max_ta = 27) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  if (is.null(sec)) {
    alta <- atividade_argila_alta(pedon, min_ta = max_ta)
    return(DiagnosticResult$new(
      name = "atividade_argila_baixa",
      passed = if (is.na(alta$passed)) NA else !isTRUE(alta$passed),
      layers = integer(0), evidence = list(atividade_argila_alta = alta),
      missing = alta$missing, reference = ref))
  }
  L <- sec$layers
  cec <- h$cec_cmol[L]; clay <- h$clay_pct[L]
  ta <- ifelse(!is.na(cec) & !is.na(clay) & clay > 0, cec * 100 / clay, NA_real_)
  applies <- .francoarenosa_or_finer(h$silt_pct[L], clay)
  holds <- ifelse(!is.na(ta) & applies %in% TRUE, !.limit_ge(ta, max_ta), NA)  # v0.9.530
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = "atividade_argila_baixa",
    passed = mp$passed, layers = L[which(holds)],
    evidence = list(section = sec, ta_cmolc_per_kg_clay = ta, holds = holds,
                    threshold = max_ta, thickness_low_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed)) c("cec_cmol", "clay_pct") else character(0),
    reference = ref
  )
}


#' The first 100 cm of the B horizon, the section in which SiBCS judges the
#' activity of the clay, the base saturation and other attributes of a class:
#' "na maior parte dos primeiros 100 cm do horizonte B (inclusive BA)". The B
#' layers (BA with them, BC and B/C not) that begin within 100 cm of the top
#' of the uppermost of them, each with the thickness it has inside that
#' section. NULL when the profile has no B layer with its two depths.
#' @noRd
.sibcs_b_first_100 <- function(h, depth_cm = 100, site = NULL) {
  dm <- .desg_master(h$designation, site = site)
  b <- which(!is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm) &
               !is.na(h$top_cm) & !is.na(h$bottom_cm) & h$bottom_cm > h$top_cm)
  if (length(b) == 0L) return(NULL)
  top <- min(h$top_cm[b]); limit <- top + depth_cm
  b <- b[h$top_cm[b] < limit]
  b <- b[order(h$top_cm[b])]
  list(layers = b, top_cm = top, limit_cm = limit,
       thickness_cm = pmin(h$bottom_cm[b], limit) - h$top_cm[b])
}

#' Whether a condition holds "na maior parte" of a section: in more than half
#' of the thickness of the layers where it can be told. \code{holds} has one
#' value for each layer of the section, NA where the layer does not say.
#' \code{passed} is NA when no layer says.
#' @noRd
.sibcs_maior_parte <- function(sec, holds) {
  known <- !is.na(holds)
  known_cm <- sum(sec$thickness_cm[known])
  holding_cm <- sum(sec$thickness_cm[known & holds %in% TRUE])
  list(passed = if (!any(known)) NA else holding_cm > known_cm / 2,
       holding_cm = holding_cm, known_cm = known_cm)
}


# ---- Saturacao por bases (V) -- eutrofico / distrofico --------------------

#' Solo eutrofico (SiBCS Cap 1, p 30)
#'
#' Returns TRUE se a saturacao por bases (V\%) >= 50\% no horizonte
#' diagnostico subsuperficial (B ou C). 65\% para A chernozemico.
#'
#' Since v0.9.257, in a profile with a B horizon the base saturation is
#' judged as the key and the definitions of the classes ask for it, "na maior
#' parte dos primeiros 100 cm do horizonte B (inclusive BA)": it is high when
#' the B layers with V of \code{min_v} or more make more than half of the
#' thickness of that section, among the layers where V is recorded. The BC is
#' not part of the section. Until v0.9.256 one layer of B or of C with a high
#' V was enough. A profile with no B is read as before, in its C layers, or in
#' all of its layers when it has no C either.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_v Numeric threshold or option (see Details).
#' @param section NULL (default), the section of the function; else the name of a section of the great groups, read by \code{.sibcs_named_section()} (since v0.9.458).
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
eutrofico <- function(pedon, min_v = 50, section = NULL) {
  if (!is.null(section))
    return(.sibcs_section_result(pedon, section,
      function(h, L) ifelse(is.na(h$bs_pct[L]), NA, h$bs_pct[L] >= min_v),
      "eutrofico", "bs_pct", "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"))
  h <- pedon$horizons
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  if (!is.null(sec)) {
    L <- sec$layers
    holds <- ifelse(is.na(h$bs_pct[L]), NA, h$bs_pct[L] >= min_v)
    mp <- .sibcs_maior_parte(sec, holds)
    # one entry for each layer of the section that says, as the readers of
    # the evidence expect them (the report, the assistant of the app)
    details <- lapply(which(!is.na(holds)), function(k) list(
      idx = L[k], bs_pct = h$bs_pct[L[k]], threshold = min_v,
      passed = holds[k]))
    names(details) <- as.character(L[!is.na(holds)])
    return(DiagnosticResult$new(
      name = "eutrofico",
      passed = mp$passed, layers = L[which(holds)],
      evidence = list(layers = details, section = sec,
                      bs_pct = h$bs_pct[L], threshold = min_v,
                      thickness_high_cm = mp$holding_cm,
                      thickness_known_cm = mp$known_cm),
      missing = if (is.na(mp$passed)) "bs_pct" else character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"
    ))
  }
  # Procurar horizontes B (preferencial) ou C
  candidates <- which(!is.na(h$designation) &
                        grepl("^B|^C", .desg_master(h$designation, site = pedon$site)))
  if (length(candidates) == 0L) candidates <- seq_len(nrow(h))
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in candidates) {
    v <- h$bs_pct[i]
    if (is.na(v)) { missing <- c(missing, "bs_pct"); next }
    details[[as.character(i)]] <- list(idx = i, bs_pct = v,
                                        threshold = min_v,
                                        passed = v >= min_v)
    if (v >= min_v) passing <- c(passing, i)
  }
  # Nothing evaluated is "no data", not "not eutrophic": with no layer to read,
  # FALSE here made distrofico() (its negation) pass, and an empty profile came
  # out Distrofico.
  if (length(details) == 0L && length(missing) == 0L) missing <- "bs_pct"
  passed <- if (length(passing) > 0L) TRUE
            else if (length(details) == 0L) NA
            else FALSE
  DiagnosticResult$new(
    name = "eutrofico",
    passed = passed, layers = passing,
    evidence = list(layers = details), missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"
  )
}

#' Solo distrofico (SiBCS Cap 1, p 30)
#'
#' V < 50\% no horizonte diagnostico subsuperficial.
#'
#' Since v0.9.452 (audit R21 a), in a profile with a B the base saturation
#' under \code{max_v} is tested in the maior parte of the first 100 cm of the
#' B (inclusive BA), as \code{\link{eutrofico}} tests the high one, and no
#' longer as its negation: where the layers of high and of low V are exactly
#' half and half, neither holds. A profile with no B is read as before, as
#' the negation of \code{\link{eutrofico}}.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_v Numeric threshold or option (see Details).
#' @param section NULL (default), the section of the function; else the name of a section of the great groups, read by \code{.sibcs_named_section()} (since v0.9.458).
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
distrofico <- function(pedon, max_v = 50, section = NULL) {
  if (!is.null(section))
    return(.sibcs_section_result(pedon, section,
      function(h, L) ifelse(is.na(h$bs_pct[L]), NA, h$bs_pct[L] < max_v),
      "distrofico", "bs_pct", "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"))
  h <- pedon$horizons
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  if (!is.null(sec)) {
    L <- sec$layers
    holds <- ifelse(is.na(h$bs_pct[L]), NA, h$bs_pct[L] < max_v)
    mp <- .sibcs_maior_parte(sec, holds)
    # one entry for each layer of the section that says, as the readers of
    # the evidence expect them (the report, the assistant of the app)
    details <- lapply(which(!is.na(holds)), function(k) list(
      idx = L[k], bs_pct = h$bs_pct[L[k]], threshold = max_v,
      passed = holds[k]))
    names(details) <- as.character(L[!is.na(holds)])
    return(DiagnosticResult$new(
      name = "distrofico", passed = mp$passed, layers = L[which(holds)],
      evidence = list(layers = details, section = sec,
                      bs_pct = h$bs_pct[L], threshold = max_v,
                      thickness_low_cm = mp$holding_cm,
                      thickness_known_cm = mp$known_cm),
      missing = if (is.na(mp$passed)) "bs_pct" else character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"
    ))
  }
  e <- eutrofico(pedon, min_v = max_v)
  passed <- if (is.na(e$passed)) NA else !isTRUE(e$passed)
  DiagnosticResult$new(
    name = "distrofico", passed = passed,
    layers = integer(0),
    evidence = list(eutrofico = e),
    missing = e$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30"
  )
}


# ---- Carater aluminico (criterio de Argissolos / Nitossolos) --------------

#' Carater aluminico (SiBCS Cap 1, pp 32-33)
#'
#' Al extraivel >= 4 cmolc/kg de solo, com saturacao por aluminio
#' [100 x Al / (S + Al)] >= 50\% e/ou saturacao por bases V < 50\%, read in
#' the B horizon, or in the C where there is no B.
#'
#' Since v0.9.452 (audit B1, E4) the character is judged where the classes
#' judge it, "na maior parte dos primeiros 100 cm do horizonte B (inclusive
#' BA)": it holds when the B layers that have it make more than half of the
#' thickness of that section, among the layers where it can be told
#' (\code{.sibcs_maior_parte()}). In a profile with no B, one C layer that has
#' it is enough, as before; with no B and no C, one layer of the profile.
#' Each layer is three-valued: the aluminium under 4 cmolc/kg is enough to
#' say no, and either saturation is enough to say yes, so a V not recorded no
#' longer leaves undecided a layer whose aluminium saturation decides (E4).
#' Until v0.9.450 the function was \code{carater_alitico()}, the 2018
#' character under the name of the earlier editions, and one B or C layer
#' anywhere was enough, the BC and a C below a B included; the old name is
#' kept as an alias.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_al Numeric threshold or option (see Details).
#' @param min_al_sat Numeric threshold or option (see Details).
#' @param max_v Numeric threshold or option (see Details).
#' @param section NULL (default), the section of the function; else the name of a section of the great groups, read by \code{.sibcs_named_section()} (since v0.9.458).
#' @noRd
carater_aluminico <- function(pedon, min_al = 4, min_al_sat = 50, max_v = 50,
                              section = NULL) {
  if (!is.null(section))
    return(.sibcs_section_result(pedon, section,
      function(h, L) vapply(L, function(i)
        .sibcs_aluminico_layer(h, i, min_al, min_al_sat, max_v)$holds, NA),
      "carater_aluminico", c("al_cmol", "bs_pct"),
      "Embrapa (2018), SiBCS 5a ed., Cap 1, pp. 32-33"))
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "carater_aluminico", list(min_al, min_al_sat, max_v),
        .carater_aluminico_uncached(pedon = pedon, min_al = min_al,
                                    min_al_sat = min_al_sat, max_v = max_v))
}

# The name of the earlier editions, kept so that existing calls still work.
carater_alitico <- function(pedon, min_al = 4, min_al_sat = 50, max_v = 50) {
  carater_aluminico(pedon, min_al = min_al, min_al_sat = min_al_sat,
                    max_v = max_v)
}

# Whether layer i of h has the carater aluminico: TRUE, FALSE or NA, with the
# values read.
.sibcs_aluminico_layer <- function(h, i, min_al, min_al_sat, max_v) {
  al <- h$al_cmol[i]; v <- h$bs_pct[i]
  s <- .sibcs_sum_bases(h, i)$value
  al_sat <- if (!is.na(s) && !is.na(al) && (s + al) > 0) 100 * al / (s + al)
            else NA_real_
  if (is.na(al_sat) && !is.null(h$al_sat_pct) && !is.na(h$al_sat_pct[i]))
    al_sat <- h$al_sat_pct[i]
  holds <- if (is.na(al)) NA
           else if (al < min_al) FALSE
           else .usda_or3(if (is.na(al_sat)) NA else al_sat >= min_al_sat,
                          if (is.na(v)) NA else v < max_v)
  list(holds = holds, al_cmol = al, al_sat_pct = al_sat, bs_pct = v)
}

# The computation of carater_aluminico().
.carater_aluminico_uncached <- function(pedon, min_al = 4, min_al_sat = 50, max_v = 50) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, pp. 32-33"
  one <- function(i) .sibcs_aluminico_layer(h, i, min_al, min_al_sat, max_v)
  detail <- function(L, r) {
    d <- lapply(seq_along(L), function(k) c(list(idx = L[k]), r[[k]]))
    names(d) <- as.character(L)
    d
  }
  sec <- .sibcs_b_first_100(h, site = pedon$site)
  if (!is.null(sec)) {
    L <- sec$layers
    r <- lapply(L, one)
    holds <- vapply(r, function(x) x$holds, NA)
    mp <- .sibcs_maior_parte(sec, holds)
    return(DiagnosticResult$new(
      name = "carater_aluminico", passed = mp$passed,
      layers = L[which(holds)],
      evidence = list(layers = detail(L, r), section = sec, holds = holds,
                      thickness_holding_cm = mp$holding_cm,
                      thickness_known_cm = mp$known_cm),
      missing = if (is.na(mp$passed)) c("al_cmol", "bs_pct") else character(0),
      reference = ref
    ))
  }
  dm <- .desg_master(h$designation, site = pedon$site)
  L <- which(!is.na(dm) & grepl("^C", dm))
  if (length(L) == 0L) L <- seq_len(nrow(h))
  r <- lapply(L, one)
  holds <- vapply(r, function(x) x$holds, NA)
  passed <- if (any(holds %in% TRUE)) TRUE
            else if (length(holds) && all(holds %in% FALSE)) FALSE
            else NA
  DiagnosticResult$new(
    name = "carater_aluminico", passed = passed, layers = L[which(holds)],
    evidence = list(layers = detail(L, r), holds = holds),
    missing = if (is.na(passed)) c("al_cmol", "bs_pct") else character(0),
    reference = ref
  )
}


# ---- Carater carbonatico ---------------------------------------------------

#' Carater carbonatico (SiBCS Cap 1, p 33)
#'
#' >= 150 g/kg (15\%) de CaCO3 equivalente em qualquer forma de
#' segregacao (incl. nodulos, concrecoes). Excludente: nao satisfaz
#' aos requisitos de horizonte calcico.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_caco3_pct Limite de CaCO3 (default 15\%).
#' @param max_depth_cm Profundidade maxima (\code{top_cm}) em que
#'        camadas qualificam (default \code{NULL} = sem restricao).
#'        SiBCS Cap 14 Subgrupos usam \code{max_depth_cm = 150}.
#' @noRd
carater_carbonatico <- function(pedon, min_caco3_pct = 15,
                                   max_depth_cm = NULL) {
  h <- pedon$horizons
  res <- test_caco3_concentration(h, min_pct = min_caco3_pct)
  layers <- res$layers
  if (!is.null(max_depth_cm) && length(layers) > 0L) {
    in_depth <- !is.na(h$top_cm[layers]) & h$top_cm[layers] < max_depth_cm
    layers <- layers[in_depth]
  }
  passed <- if (isTRUE(res$passed) && length(layers) == 0L) FALSE else res$passed
  # v0.9.445 (Hugo, 2026-11-27): the surveys determine the CaCO3 equivalent
  # only where the soil effervesces, so a CaCO3 not determined is no
  # carbonate, not an undecided measurement
  if (is.na(passed)) passed <- FALSE
  DiagnosticResult$new(
    name = "carater_carbonatico",
    passed = passed, layers = layers,
    evidence = list(caco3 = res, max_depth_cm = max_depth_cm),
    missing = if (isTRUE(passed)) res$missing else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 33"
  )
}

#' Carater hipocarbonatico (SiBCS Cap 1, p 33): CaCO3 entre 50 e 150 g/kg.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima em que camadas qualificam
#'        (default \code{NULL} = sem restricao). SiBCS Cap 14 Subgrupos
#'        de Organossolos Haplicos Sapricos usam
#'        \code{max_depth_cm = 150}.
#' @noRd
carater_hipocarbonatico <- function(pedon, max_depth_cm = NULL) {
  h <- pedon$horizons
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in seq_len(nrow(h))) {
    val <- h$caco3_pct[i]
    # v0.9.445: a CaCO3 not determined is no carbonate (Hugo, 2026-11-27)
    if (is.na(val)) next
    if (!is.null(max_depth_cm) && !is.na(h$top_cm[i]) &&
          h$top_cm[i] >= max_depth_cm) next
    layer_pass <- val >= 5 && val < 15
    details[[as.character(i)]] <- list(idx = i, caco3_pct = val,
                                        passed = layer_pass)
    if (layer_pass) passing <- c(passing, i)
  }
  passed <- length(passing) > 0L
  DiagnosticResult$new(
    name = "carater_hipocarbonatico",
    passed = passed, layers = passing,
    evidence = list(layers = details), missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 33"
  )
}


# ---- The sum of bases (valor S) ------------------------------------------

#' The sum of exchangeable bases (valor S, SiBCS Cap 1, p. 30) of layer `i`,
#' in cmolc/kg (v0.9.449, audit L4, reading R17 a): Ca + Mg + K + Na where
#' the four are recorded; Ca + Mg determined together (`ca_mg_cmol`) + K + Na
#' where Ca and Mg are not given apart; the sum the laboratory reports
#' (`sum_bases_cmol`); and, last, V x T / 100. NA when none can be read.
#' Returns the value and the route that gave it.
#' @noRd
.sibcs_sum_bases <- function(h, i) {
  g <- function(col) { v <- h[[col]]; if (is.null(v)) NA_real_ else v[i] }
  ca <- g("ca_cmol"); mg <- g("mg_cmol"); k <- g("k_cmol"); na <- g("na_cmol")
  if (!anyNA(c(ca, mg, k, na)))
    return(list(value = ca + mg + k + na, source = "cations"))
  camg <- g("ca_mg_cmol")
  if (!anyNA(c(camg, k, na)))
    return(list(value = camg + k + na, source = "ca_mg"))
  s <- g("sum_bases_cmol")
  if (!is.na(s)) return(list(value = s, source = "valor_s"))
  v <- g("bs_pct"); t <- g("cec_cmol")
  if (!anyNA(c(v, t))) return(list(value = v * t / 100, source = "v_times_t"))
  list(value = NA_real_, source = NA_character_)
}

# ---- Carater eutrico (subordem-diagnostic; pH alto + S alto) --------------

#' Carater eutrico (SiBCS Cap 1, p 35)
#'
#' Distinto de "eutrofico": exige pH(H2O) >= 5.7 conjugado com
#' S (soma de bases) >= 2.0 cmolc/kg solo dentro da secao de controle.
#'
#' Since v0.9.452 (audit B9) the character is judged in the section the
#' classes give it, "na maior parte dos horizontes (e/ou camadas) dentro de
#' 100 cm a partir da superficie" (Espodossolos, Neossolos, Plintossolos,
#' pp. 173, 225, 231, 264): the layers that have it make more than half of
#' the thickness of the first \code{max_depth_cm}, among the layers where it
#' can be told. Until v0.9.450 one layer at any depth was enough.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_pH Numeric threshold or option (see Details).
#' @param min_s Numeric threshold or option (see Details).
#' @param max_depth_cm The depth of the section, from the surface.
#' @noRd
carater_eutrico <- function(pedon, min_pH = 5.7, min_s = 2.0,
                            max_depth_cm = 100) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 35"
  L <- which(!is.na(h$top_cm) & !is.na(h$bottom_cm) &
               h$bottom_cm > h$top_cm & h$top_cm < max_depth_cm)
  if (length(L) == 0L)
    return(DiagnosticResult$new(
      name = "carater_eutrico", passed = NA, layers = integer(0),
      evidence = list(reason = "no layer with its depths within the section"),
      missing = c("top_cm", "bottom_cm"), reference = ref))
  sec <- list(layers = L,
              thickness_cm = pmin(h$bottom_cm[L], max_depth_cm) - h$top_cm[L])
  details <- list()
  holds <- vapply(L, function(i) {
    pH <- h$ph_h2o[i]
    sb <- .sibcs_sum_bases(h, i)
    details[[as.character(i)]] <<- list(idx = i, ph_h2o = pH,
                                         s_cmol = sb$value,
                                         s_source = sb$source)
    .and3(if (is.na(pH)) NA else pH >= min_pH,
          if (is.na(sb$value)) NA else sb$value >= min_s)
  }, NA)
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = "carater_eutrico", passed = mp$passed, layers = L[which(holds)],
    evidence = list(layers = details, section = sec, holds = holds,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed)) c("ph_h2o", "ca_cmol") else character(0),
    reference = ref
  )
}


# ---- Carateres flúvico, plíntico, redóxico, sódico, sólódico, sálico ----

#' Carater fluvico (SiBCS Cap 1, p 35-36): camadas estratificadas e/ou
#' distribuicao irregular de C organico. Reuso de fluvic_material (WRB).
#'
#' Since v0.9.452 (audit B10) the two requirements are joined by "e/ou", as
#' the text joins them ("pelo menos um dos seguintes requisitos"), and the
#' layers are read down to \code{max_depth_cm}, the 150 cm of the classes
#' (Neossolos Fluvicos, the fluvicos subgroups). Until v0.9.450 both were
#' required, within 100 cm.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm The depth of the section (default 150).
#' @noRd
carater_fluvico <- function(pedon, max_depth_cm = 150) {
  # v0.9.314: not the WRB 2022 reading
  res <- .fluvic_material_impl(pedon, max_top_cm = max_depth_cm, either = TRUE)
  DiagnosticResult$new(
    name = "carater_fluvico", passed = res$passed,
    layers = res$layers, evidence = list(fluvic_material = res),
    missing = res$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 35"
  )
}

#' Carater plintico (SiBCS Cap 1, p 36): plintita >= 5\% em quantidade
#' insuficiente para horizonte plintico, "ou que apresentam um ou mais
#' horizontes com quantidade satisfatoria de plintita, porem com espessura
#' insuficiente para caracterizar horizonte plintico". Since v0.9.452 (audit
#' B24) a layer with 15 \% or more of plinthite that is not part of a
#' horizonte plintico (\code{horizonte_plintico()}) has the character too;
#' until v0.9.450 only 5 to under 15 \% counted.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_plinthite_pct Numeric threshold or option (see Details).
#' @param max_plinthite_pct Numeric threshold or option (see Details).
#' @noRd
carater_plintico <- function(pedon, min_plinthite_pct = 5,
                                 max_plinthite_pct = 15) {
  h <- pedon$horizons
  passing <- integer(0); missing <- character(0); details <- list()
  # plinthite is a field observation: a layer with none recorded has none
  # (v0.9.445, audit G2/B21)
  hp <- if (any(!is.na(h$plinthite_pct) & h$plinthite_pct >= max_plinthite_pct))
          horizonte_plintico(pedon)$layers else integer(0)
  for (i in seq_len(nrow(h))) {
    val <- h$plinthite_pct[i]
    if (is.na(val)) next
    layer_pass <- val >= min_plinthite_pct &&
      (val < max_plinthite_pct || !(i %in% hp))
    details[[as.character(i)]] <- list(idx = i, plinthite_pct = val,
                                        passed = layer_pass)
    if (layer_pass) passing <- c(passing, i)
  }
  passed <- length(passing) > 0L
  DiagnosticResult$new(
    name = "carater_plintico", passed = passed, layers = passing,
    evidence = list(layers = details), missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 36"
  )
}

#' Carater redoxico (SiBCS Cap 1, p 36-37): feicoes redoximorficas
#' dentro da secao de controle, mosqueados no minimo comuns e distintos,
#' difusos somente quando abundantes.
#' \code{epirredoxico} se dentro de 50 cm; \code{endorredoxico} se
#' 50-150 cm.
#'
#' Since v0.9.449 (audit B23) the contrast of the mottles is read: a layer
#' holds with mottles of \code{min_redox_pct} or more that are distinct or
#' prominent, or with abundant mottles (more than 20 \%) of any contrast. The
#' mottles are a field observation, absent where not recorded (v0.9.445);
#' their contrast, where the mottles are recorded and not abundant, is a
#' property of what was observed and stays undecided when not recorded, as
#' a colour does.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_redox_pct Numeric threshold or option (see Details).
#' @param max_top_cm Numeric threshold or option (see Details).
#' @param abundant_pct The volume above which the mottles are abundant.
#' @noRd
carater_redoxico <- function(pedon, min_redox_pct = 5, max_top_cm = 150,
                             abundant_pct = 20) {
  h <- pedon$horizons
  layers_in_section <- which(!is.na(h$top_cm) & h$top_cm <= max_top_cm)
  rx <- h$redoximorphic_features_pct
  ct <- .field_term(h$mottle_contrast %||% rep(NA_character_, nrow(h)))
  holds <- vapply(layers_in_section, function(i) {
    if (is.na(rx[i]) || rx[i] < min_redox_pct) return(FALSE)
    if (rx[i] > abundant_pct) return(TRUE)
    if (is.na(ct[i]) || !nzchar(ct[i])) return(NA)
    grepl("distinct|prominent|distint|proemin", ct[i])
  }, logical(1))
  layers <- layers_in_section[holds %in% TRUE]
  undecided <- layers_in_section[is.na(holds)]
  passed <- if (length(layers)) TRUE else if (length(undecided)) NA else FALSE
  position <- if (length(layers) > 0L &&
                    any(h$top_cm[layers] <= 50, na.rm = TRUE))
                "epirredoxico" else if (length(layers) > 0L)
                "endorredoxico" else NA_character_
  DiagnosticResult$new(
    name = "carater_redoxico", passed = passed,
    layers = layers,
    evidence = list(redox_pct = rx[layers_in_section],
                    mottle_contrast = ct[layers_in_section],
                    holds = holds, layers_in_section = layers_in_section,
                    position = position),
    missing = if (is.na(passed)) "mottle_contrast" else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, pp. 36-37"
  )
}

#' Carater sodico (SiBCS Cap 1, p 39): saturacao por sodio (PST) >= 15\%.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_pst PST minimo (\%) (default 15).
#' @param max_depth_cm Profundidade maxima em que camadas qualificam
#'        (default \code{NULL}). SiBCS Cap 14 Subgrupos usam 150.
#' @noRd
carater_sodico <- function(pedon, min_pst = 15, max_depth_cm = NULL) {
  h <- pedon$horizons
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in seq_len(nrow(h))) {
    cec <- h$cec_cmol[i]; na <- h$na_cmol[i]
    if (is.na(cec) || is.na(na) || cec <= 0) {
      missing <- c(missing, "cec_cmol", "na_cmol"); next
    }
    if (!is.null(max_depth_cm) && !is.na(h$top_cm[i]) &&
          h$top_cm[i] >= max_depth_cm) next
    pst <- 100 * na / cec
    layer_pass <- pst >= min_pst
    details[[as.character(i)]] <- list(idx = i, na_cmol = na, cec_cmol = cec,
                                        pst_pct = pst, threshold = min_pst,
                                        passed = layer_pass)
    if (layer_pass) passing <- c(passing, i)
  }
  passed <- if (length(passing) > 0L) TRUE
            else if (length(details) == 0L && length(missing) > 0L) NA
            else FALSE
  DiagnosticResult$new(
    name = "carater_sodico", passed = passed, layers = passing,
    evidence = list(layers = details), missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 39"
  )
}

#' Carater solodico (SiBCS Cap 1, p 39): PST entre 6\% e < 15\%.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_pst PST minimo (\%) (default 6).
#' @param max_pst PST maximo (\%) (default 15).
#' @param max_depth_cm Profundidade maxima em que camadas qualificam
#'        (default \code{NULL}). SiBCS Cap 14 Subgrupos usam 150.
#' @noRd
carater_solodico <- function(pedon, min_pst = 6, max_pst = 15,
                                max_depth_cm = NULL) {
  h <- pedon$horizons
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in seq_len(nrow(h))) {
    cec <- h$cec_cmol[i]; na <- h$na_cmol[i]
    if (is.na(cec) || is.na(na) || cec <= 0) {
      missing <- c(missing, "cec_cmol", "na_cmol"); next
    }
    if (!is.null(max_depth_cm) && !is.na(h$top_cm[i]) &&
          h$top_cm[i] >= max_depth_cm) next
    pst <- 100 * na / cec
    layer_pass <- pst >= min_pst && pst < max_pst
    details[[as.character(i)]] <- list(idx = i, pst_pct = pst,
                                        passed = layer_pass)
    if (layer_pass) passing <- c(passing, i)
  }
  passed <- if (length(passing) > 0L) TRUE
            else if (length(details) == 0L && length(missing) > 0L) NA
            else FALSE
  DiagnosticResult$new(
    name = "carater_solodico", passed = passed, layers = passing,
    evidence = list(layers = details), missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 39"
  )
}

#' Carater salico (SiBCS Cap 1, p 38): CE >= 7 dS/m em alguma epoca.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_ec Limite de CE em dS/m (default 7).
#' @param max_depth_cm Profundidade maxima em que camadas qualificam
#'        (default \code{NULL}). SiBCS Cap 14 Subgrupos usam 150.
#' @noRd
carater_salico <- function(pedon, min_ec = 7, max_depth_cm = NULL) {
  h <- pedon$horizons
  res <- test_ec_concentration(h, min_dS_m = min_ec)
  layers <- res$layers
  if (!is.null(max_depth_cm) && length(layers) > 0L) {
    in_depth <- !is.na(h$top_cm[layers]) & h$top_cm[layers] < max_depth_cm
    layers <- layers[in_depth]
  }
  passed <- if (isTRUE(res$passed) && length(layers) == 0L) FALSE else res$passed
  DiagnosticResult$new(
    name = "carater_salico", passed = passed,
    layers = layers,
    evidence = list(ec = res, max_depth_cm = max_depth_cm),
    missing = res$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 38"
  )
}

#' Carater salino (SiBCS Cap 1, p 39): 4 <= CE < 7 dS/m.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_ec Limite inferior de CE em dS/m (default 4).
#' @param max_ec Limite superior (exclusivo) (default 7).
#' @param max_depth_cm Profundidade maxima em que camadas qualificam
#'        (default \code{NULL}). SiBCS Cap 14 Subgrupos usam 150.
#' @noRd
carater_salino <- function(pedon, min_ec = 4, max_ec = 7,
                              max_depth_cm = NULL) {
  h <- pedon$horizons
  passing <- integer(0); missing <- character(0); details <- list()
  for (i in seq_len(nrow(h))) {
    val <- h$ec_dS_m[i]
    if (is.na(val)) { missing <- c(missing, "ec_dS_m"); next }
    if (!is.null(max_depth_cm) && !is.na(h$top_cm[i]) &&
          h$top_cm[i] >= max_depth_cm) next
    layer_pass <- val >= min_ec && val < max_ec
    details[[as.character(i)]] <- list(idx = i, ec_dS_m = val,
                                        passed = layer_pass)
    if (layer_pass) passing <- c(passing, i)
  }
  passed <- if (length(passing) > 0L) TRUE
            else if (length(details) == 0L && length(missing) > 0L) NA
            else FALSE
  DiagnosticResult$new(
    name = "carater_salino", passed = passed, layers = passing,
    evidence = list(layers = details), missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 39"
  )
}


# ---- Mudanca textural abrupta (SiBCS-tunable) -----------------------------

#' Mudanca textural abrupta (SiBCS Cap 1, p 30-31)
#'
#' "Consiste em um consideravel aumento no teor de argila em pequena distancia
#' na zona de transicao entre o horizonte A ou E e o horizonte subjacente B":
#' \itemize{
#'   \item A or E with less than 200 g/kg of clay: the B has at least twice
#'         as much;
#'   \item A or E with 200 g/kg or more: the B has 200 g/kg more or above
#'         ("de 300 para no minimo 500, ou de 220 para no minimo 420"),
#' }
#' "em uma distancia vertical <= 7,5 cm".
#'
#' Since v0.9.244 the test is that of the book: the first B horizon is
#' compared with the horizon immediately above it, which has to be an A or
#' an E; and the distance is read from the distinctness of the transition
#' (\code{boundary_distinctness} of the horizon above: abrupt, under 2.5 cm,
#' or clear, 2.5 to 7.5 cm). Where it is recorded as gradual or diffuse there
#' is no abrupt change; where it is not recorded the change is undecided
#' (v0.9.445; until then the two horizons were compared). The layer returned is the first B horizon. A BA is a B horizon
#' here and a BC is not, as in item (h) of the B textural.
#'
#' Until v0.9.243 the function was the WRB
#' \code{\link{abrupt_textural_difference}}, which compares every pair of
#' adjoining layers, in the order of the rows: a jump of clay between two B
#' horizons, or from a B to a C, was an abrupt change. A profile with no
#' horizon designation at all is still tested that way.
#' @param pedon A \code{\link{PedonRecord}}.
#' @return A \code{\link{DiagnosticResult}} recording whether the diagnostic is present, the qualifying layers, and the supporting evidence.
#' @export
mudanca_textural_abrupta <- function(pedon) {
  # v0.9.400: memoised within a classification (R/memo.R)
  .memo(pedon, "mudanca_textural_abrupta", list(),
        .mudanca_textural_abrupta_uncached(pedon = pedon))
}

# The computation of mudanca_textural_abrupta().
.mudanca_textural_abrupta_uncached <- function(pedon) {
  d <- pedon$horizons$designation
  if (!any(!is.na(d) & nzchar(trimws(as.character(d))))) {
    res <- abrupt_textural_difference(pedon)
    # v0.9.312: the clay criteria of the WRB pairs only; the 2 cm transition
    # that WRB 2022 3.2.1 adds is not the 7.5 cm of this system
    pairs <- res$evidence$layer_pairs %||% list()
    lay <- as.integer(unlist(lapply(pairs, function(x)
      if (isTRUE(x$geometry_ok)) x$between[2] else NULL)))
    miss <- setdiff(res$missing, "boundary_distinctness")
    passed <- if (length(lay)) TRUE
              else if (!length(pairs) && length(miss)) NA
              else FALSE
    return(DiagnosticResult$new(
      name = "mudanca_textural_abrupta",
      passed = passed, layers = lay,
      evidence = list(abrupt = res),
      missing = if (isTRUE(passed)) character(0) else miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30-31"
    ))
  }
  ab <- .mudanca_abrupta_a_b(pedon$horizons, site = pedon$site)
  DiagnosticResult$new(
    name = "mudanca_textural_abrupta",
    passed = ab$passed, layers = if (isTRUE(ab$passed)) ab$first_b else integer(0),
    evidence = ab, missing = ab$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 30-31"
  )
}


#' The transition from the A or E to the first B horizon of a profile, as the
#' mudanca textural abrupta and the B planico read it (SiBCS 2018, Cap 1,
#' p. 30-31; Cap 2, p. 65).
#'
#' Returns a list: \code{first_b} and \code{above}, the layers compared
#' (\code{above} is NA when the layer over the first B is no A or E);
#' \code{jump}, whether the clay of the B is twice that of the layer above
#' (under 20\%) or 20 percentage points more; \code{within_7_5_cm}, from the
#' distinctness of the transition (NA when not recorded); \code{passed}, the
#' abrupt change (the jump within 7.5 cm; NA when the jump is there and the
#' distinctness is not recorded, or the clay is not measured);
#' \code{abrupt_transition}, a transition recorded as abrupt; \code{ratio}
#' and \code{ratio_limit}, the clay of the first B over that of the layer
#' above and the limit of item (h) of the B textural for it.
#' @noRd
.mudanca_abrupta_a_b <- function(h, site = NULL) {
  dm <- .desg_master(h$designation, site = site)
  out <- list(passed = FALSE, first_b = NA_integer_, above = NA_integer_,
              jump = NA, within_7_5_cm = NA, abrupt_transition = NA,
              ratio = NA_real_, ratio_limit = NA_real_, missing = character(0))
  # v0.9.246: the BC is no B sub-horizon here, as in item (h) of the
  # B textural ("excluido o BC"), to which the B planico refers; a BC was
  # taken for the first B when it came before any other.
  b <- which(!is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm) &
               !is.na(h$top_cm))
  if (length(b) == 0L) return(out)
  b <- b[order(h$top_cm[b])]
  out$first_b <- b[1]
  ord <- order(h$top_cm)
  pos <- match(b[1], ord)
  up  <- if (!is.na(pos) && pos > 1L) ord[pos - 1L] else NA_integer_
  if (is.na(up) || is.na(dm[up]) || !grepl("^[AE]", dm[up])) return(out)
  out$above <- up
  ca <- h$clay_pct[up]; cb <- h$clay_pct[b[1]]
  if (is.na(ca) || is.na(cb)) {
    out$passed <- NA
    out$missing <- "clay_pct"
    return(out)
  }
  # an increase: with no clay in the A or E, twice as much is any amount
  # v0.9.529: 40.3 - 20.3 is 20 points, whatever the stored decimals say
  out$jump <- cb > ca && (if (ca < 20) cb >= 2 * ca else .limit_ge(cb - ca, 20))
  out$within_7_5_cm <- .boundary_within_7_5_cm(h$boundary_distinctness[up])
  # v0.9.445 (audit G2/B13): the jump "em uma distancia vertical <= 7,5 cm";
  # where the distinctness of the transition is not recorded the distance is
  # not known, and the change is undecided
  out$passed <- .and3(out$jump, out$within_7_5_cm)
  if (is.na(out$passed)) out$missing <- "boundary_distinctness"
  bd <- .field_term(h$boundary_distinctness[up])
  out$abrupt_transition <- if (is.na(bd) || !nzchar(bd)) NA
    else grepl("abrupt", bd) && !grepl("clear|clara|gradual|difus|diffuse", bd)
  if (ca > 0) {
    out$ratio <- cb / ca
    out$ratio_limit <- if (ca > 40) 1.5 else if (ca >= 15) 1.7 else 1.8
  }
  out
}


# ---- Contato litico / litico fragmentario --------------------------------

#' Contato litico (SiBCS Cap 1, p 40): rocha continua dura. Reuso de
#' \code{\link{continuous_rock}} via designacao R / Cr.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima do contato (default
#'        \code{NULL}). SiBCS Cap 14 Subgrupos liticos de Folicos usam
#'        \code{max_depth_cm = 50}.
#' @noRd
contato_litico <- function(pedon, max_depth_cm = NULL) {
  h <- pedon$horizons
  res <- continuous_rock(pedon)
  layers <- res$layers
  # v0.9.458 (audit D22): a contact "dentro de 50 cm" may lie at 50 cm, the
  # depth of the soil above it; until v0.9.457 it had to begin above it
  if (!is.null(max_depth_cm) && length(layers) > 0L) {
    in_depth <- !is.na(h$top_cm[layers]) & h$top_cm[layers] <= max_depth_cm
    layers <- layers[in_depth]
  }
  passed <- if (isTRUE(res$passed) && length(layers) == 0L) FALSE else res$passed
  DiagnosticResult$new(
    name = "contato_litico", passed = passed,
    layers = layers, evidence = list(rock = res, max_depth_cm = max_depth_cm),
    missing = res$missing,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 40"
  )
}

#' Contato litico fragmentario (SiBCS Cap 1, p 40): rocha fragmentada.
#'
#' A lithic contact whose hard material is fragmented, so that the roots
#' and the water go through it. Since v0.9.452 (audit B6, reading R19 a) a Cr
#' layer is not read as one: the text sets the Cr (brando) of the
#' saproliticos against the lithic and the lithic fragmentary contacts (pp.
#' 122, 131, 137), and an R/Cr is a lithic contact (p. 40). The contact is
#' read where the survey records it: a designation that says "fragm", or the
#' site field \code{lithic_contact_fragmentary} (the BDsolos "Presenca
#' contato litico fragmentario"), with the contact at the top of the first R
#' or Cr layer, or at the bottom of the profile described. A contact not
#' recorded is absent, a field observation. Until v0.9.450 any Cr or R/Cr was
#' a fragmentary contact.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima do contato (default
#'        \code{NULL}). SiBCS Cap 14 Subgrupos fragmentarios de Folicos
#'        usam \code{max_depth_cm = 50}.
#' @noRd
contato_litico_fragmentario <- function(pedon, max_depth_cm = NULL) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p. 40"
  desg <- as.character(h$designation)
  layers <- which(!is.na(desg) & grepl("fragm", desg, ignore.case = TRUE))
  depth <- if (length(layers)) min(h$top_cm[layers], na.rm = FALSE) else NA_real_
  site_flag <- pedon$site$lithic_contact_fragmentary %||% NA
  by_site <- isTRUE(as.logical(site_flag))
  if (length(layers) == 0L && by_site) {
    dm <- .desg_master(h$designation, site = pedon$site)
    rock <- which(!is.na(dm) & grepl("^(R|Cr)", dm))
    depth <- if (length(rock)) min(h$top_cm[rock])
             else if (any(!is.na(h$bottom_cm))) max(h$bottom_cm, na.rm = TRUE)
             else NA_real_
    layers <- if (length(rock)) rock[which.min(h$top_cm[rock])] else integer(0)
  }
  found <- length(layers) > 0L || by_site
  passed <- if (!found) FALSE
            else if (is.null(max_depth_cm)) TRUE
            else if (is.na(depth)) NA
            else depth <= max_depth_cm
  DiagnosticResult$new(
    name = "contato_litico_fragmentario",
    passed = passed, layers = if (isTRUE(passed)) layers else integer(0),
    evidence = list(designation_layers = layers, site_record = site_flag,
                    contact_depth_cm = depth, max_depth_cm = max_depth_cm),
    missing = if (is.na(passed)) "top_cm" else character(0),
    reference = ref
  )
}


# ============================================================================
# v0.7.2: SiBCS pendentes
#
# Sete diagnosticos prontos para usar nos niveis 3o-4o (Grandes Grupos /
# Subgrupos) e nas chamadas de B_latossolico / B_nitico:
#
#   1. saprico / hemico / fibrico -- grau de decomposicao do material
#      organico em horizontes histicos. Cap 14 (Organossolos) usa no 3o
#      nivel para distinguir Organossolos Sapricos / Hemicos / Fibricos.
#
#   2. carater_acrico -- DeltapH (KCl - H2O) >= 0 e CECef <= 1.5 cmolc/kg
#      argila em horizontes B. Cap 1, p 31; Cap 10 (Latossolos Acricos).
#
#   3. carater_ebanico -- preto (value <= 3 e chroma <= 2 em umido) +
#      atividade da argila Ta + V% >= 65 em TODO horizonte B. Cap 7
#      (Chernossolos Ebanicos) e Cap 17 (Vertissolos Ebanicos).
#
#   4. carater_retratil -- COLE >= 0.06 OU slickensides + cracks. Cap 1,
#      p 33; usado por Vertissolos / Cambissolos / Argissolos retrateis.
#
#   5. carater_espodico -- evidencia iluvial de Al/Fe/MO em camada
#      >= 2.5 cm, insuficiente para B espodico mas indicando
#      espodicidade. Cap 1, p 35.
#
#   6. compute_ki / compute_kr / latossolo_ki_kr -- indices molares
#      SiO2/Al2O3 e SiO2/(Al2O3+Fe2O3) por ataque sulfurico-NaOH
#      (Embrapa Manual de Metodos). Limites canonicos para Latossolos:
#      Ki <= 2.2 e Kr <= 1.7 (Cap 10, p 173-176).
#
#   7. cerosidade -- diagnostico parametrizado quantidade x intensidade,
#      consumindo as colunas v0.7.2 clay_films_amount + clay_films_strength
#      (substituem o legado clay_films). Discriminante critico
#      Nitossolos vs Argissolos no Cap 13 (>= comum + >= moderada).
# ============================================================================


# ---- Three-valued ALL helper ---------------------------------------------

#' Three-valued ALL across a logical vector, NA-aware
#'
#' Returns FALSE if any element is exactly FALSE; TRUE if every element is
#' exactly TRUE; NA if no FALSE but at least one NA. Used inside SiBCS
#' pendente diagnostics that combine per-layer tests with proper
#' propagation.
#' @noRd
.three_valued_all <- function(x) {
  if (length(x) == 0L) return(NA)
  if (any(x %in% FALSE)) return(FALSE)
  if (all(x %in% TRUE))  return(TRUE)
  NA
}


# ---- Grau de decomposicao do material organico (von Post / fibras) -------

#' Classifica grau de decomposicao por camada: saprico / hemico / fibrico
#'
#' SiBCS Cap 1 (p. 43), derived from Soil Taxonomy:
#'
#'   Fibrico: >= 40\% fibras esfregadas e indice do pirofosfato >= 5 (o
#'            pirofosfato nao se aplica com 75\% ou mais de fibras)
#'   Hemico:  nao satisfaz fibrico nem saprico (fibras de 17 a 40\%)
#'   Saprico: < 17\% fibras esfregadas e indice do pirofosfato <= 3
#'
#' Since v0.9.452 (audit B12) the pyrophosphate index is read
#' (\code{pyrophosphate_index}). Where the fibre content is recorded and the
#' index that the class needs is not, the layer is undecided between the two
#' classes it may be. Where the fibre content is not recorded, the von Post
#' class the text gives for each material is read instead (1 to 4 fibrico, 5
#' or 6 hemico, 7 or more saprico), as before. Until v0.9.450 the fibre
#' content alone decided. \code{.decomposition_possible()} gives, for each
#' layer, the classes it may be; \code{.classify_decomposition()} the class,
#' or NA where more than one is possible or nothing is recorded.
#'
#' @noRd
.decomposition_possible <- function(fiber_pct, von_post, pyro = NULL) {
  if (is.null(pyro)) pyro <- rep(NA_real_, length(fiber_pct))
  all3 <- c("fibrico", "hemico", "saprico")
  lapply(seq_along(fiber_pct), function(i) {
    fp <- fiber_pct[i]; vp <- von_post[i]; ip <- pyro[i]
    if (!is.na(fp)) {
      if (fp >= 75) return("fibrico")
      if (fp >= 40) return(if (is.na(ip)) c("fibrico", "hemico")
                           else if (ip >= 5) "fibrico" else "hemico")
      if (fp >= 17) return("hemico")
      return(if (is.na(ip)) c("hemico", "saprico")
             else if (ip <= 3) "saprico" else "hemico")
    }
    if (!is.na(vp)) {
      if (vp <= 4) return("fibrico")
      if (vp <= 6) return("hemico")
      return("saprico")
    }
    all3
  })
}

.classify_decomposition <- function(fiber_pct, von_post, pyro = NULL) {
  vapply(.decomposition_possible(fiber_pct, von_post, pyro),
         function(x) if (length(x) == 1L) x else NA_character_,
         character(1))
}


.histic_layers <- function(h, site = NULL) {
  # Horizontes histicos canonicos: H (saturado) ou O (folico).
  which(!is.na(h$designation) & grepl("^[HO]", .desg_master(h$designation, site = site)))
}


.decomposition_diagnostic <- function(pedon, target,
                                         page = "Cap 14, pp 224-226") {
  h <- pedon$horizons
  hist_idx <- .histic_layers(h, site = pedon$site)
  if (length(hist_idx) == 0L) {
    return(DiagnosticResult$new(
      name = paste0(target, "_decomposicao"), passed = FALSE,
      layers = integer(0),
      evidence = list(reason = "no histic (H/O) layers"),
      missing = character(0),
      reference = paste0("Embrapa (2018), SiBCS 5a ed., ", page),
      notes = "Sem horizontes H/O -- grau de decomposicao nao se aplica."
    ))
  }
  fiber <- h$fiber_content_rubbed_pct[hist_idx]
  vp    <- h$von_post_index[hist_idx]
  pyro  <- h$pyrophosphate_index[hist_idx] %||% rep(NA_real_, length(hist_idx))
  poss  <- .decomposition_possible(fiber, vp, pyro)
  cls   <- vapply(poss, function(x) if (length(x) == 1L) x else NA_character_,
                  character(1))

  passing <- hist_idx[!is.na(cls) & cls == target]
  # v0.9.445 (audit G2/E14): a measurement not recorded is undecided; an H
  # or O layer with neither the fibre content nor the von Post index could
  # be of the class. v0.9.452 (B12): a layer may be of two classes only, when
  # the pyrophosphate index the class needs is not recorded
  could <- vapply(poss, function(x) length(x) > 1L && target %in% x, NA)
  # v0.9.458 (audit E14): "na maior parte dos horizontes e/ou camadas dentro
  # de 100 cm a partir da sua superficie" (pp. 244-245): the H and O layers
  # that begin within 100 cm, by thickness, among those whose class can be
  # told. Until v0.9.457 one layer of the class was enough.
  holds <- ifelse(!is.na(cls) & cls == target, TRUE, ifelse(could, NA, FALSE))
  tp <- h$top_cm[hist_idx]; bt <- h$bottom_cm[hist_idx]
  in100 <- !is.na(tp) & !is.na(bt) & bt > tp & tp < 100
  if (any(in100)) {
    sec <- list(layers = hist_idx[in100], thickness_cm = pmin(bt[in100], 100) - tp[in100])
    passed <- .sibcs_maior_parte(sec, holds[in100])$passed
    passing <- passing[passing %in% sec$layers]
  } else {
    passed <- if (length(passing) > 0L) TRUE else if (any(could)) NA else FALSE
  }
  missing <- if (is.na(passed))
               c("fiber_content_rubbed_pct", "pyrophosphate_index",
                 "von_post_index")
             else character(0)
  DiagnosticResult$new(
    name = paste0(target, "_decomposicao"),
    passed = passed, layers = passing,
    evidence = list(
      histic_layers            = hist_idx,
      fiber_content_rubbed_pct = fiber,
      von_post_index           = vp,
      pyrophosphate_index      = pyro,
      classification           = cls
    ),
    missing = missing,
    reference = paste0("Embrapa (2018), SiBCS 5a ed., ", page)
  )
}


#' Material organico saprico (SiBCS Cap 14)
#'
#' Material organico altamente decomposto: < 17\% de fibras esfregadas e
#' indice do pirofosfato <= 3 (Cap 1, p. 43), or, where the fibre content
#' is not recorded, von Post H7-H10. Discrimina Organossolos Sapricos no 3o
#' nivel categorico.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 14 (Organossolos),
#'             pp 224-226.
#' @export
saprico <- function(pedon) {
  .decomposition_diagnostic(pedon, "saprico")
}


#' Material organico hemico (SiBCS Cap 14)
#'
#' Material organico em decomposicao intermediaria, nem fibrico nem
#' saprico (17-40\% de fibras esfregadas; Cap 1, p. 43), or, where the fibre
#' content is not recorded, von Post H5-H6. Discrimina Organossolos Hemicos
#' no 3o nivel.
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 14 (Organossolos),
#'             pp 224-226.
#' @export
hemico <- function(pedon) {
  .decomposition_diagnostic(pedon, "hemico")
}


#' Material organico fibrico (SiBCS Cap 14)
#'
#' Material organico pouco decomposto: >= 40\% de fibras esfregadas e
#' indice do pirofosfato >= 5, o pirofosfato nao se aplicando com 75\% ou
#' mais de fibras (Cap 1, p. 43), or, where the fibre content is not
#' recorded, von Post H1-H4. Discrimina Organossolos Fibricos no 3o nivel.
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 14 (Organossolos),
#'             pp 224-226.
#' @export
fibrico <- function(pedon) {
  .decomposition_diagnostic(pedon, "fibrico")
}


# ---- Carater acrico (DeltapH >= 0 e CECef baixa) -------------------------

#' Carater acrico (SiBCS Cap 1, p 32)
#'
#' Soma de bases trocaveis (Ca, Mg, K, Na) + Al extraivel por KCl igual ou
#' inferior a 1,5 cmolc/kg de argila, com pH KCl >= 5,0 ou Delta pH (KCl -
#' H2O) positivo ou nulo. Discrimina os Latossolos Acricos e Acriferricos,
#' "com carater acrico em um ou mais horizontes dentro de 150 cm a partir da
#' superficie" (pp. 196-199).
#'
#' Since v0.9.452 (audit B3, reading R17 a) the sum of bases is read as the
#' other attributes read it (\code{.sibcs_sum_bases()}: the four cations, or
#' Ca + Mg determined together with K and Na, or the valor S, or V x T / 100)
#' and added to the aluminium, and any layer within \code{max_depth_cm} of the
#' surface is tested. Each layer is three-valued: S + Al above the limit is
#' enough to say no. Until v0.9.450 the effective CEC column was read, which
#' no survey of BDsolos fills, and B layers only, at any depth.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_ecec_clay Limite superior de (S + Al) por argila, cmolc/kg
#'        argila (default 1,5).
#' @param min_delta_ph Limite inferior de \eqn{\Delta pH} (default 0).
#' @param min_ph_kcl pH KCl a partir do qual a condicao (a) e satisfeita.
#' @param max_depth_cm Profundidade da secao, a partir da superficie.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 32; Cap 10
#'             (Latossolos), pp 196-199.
#' @noRd
carater_acrico <- function(pedon,
                              max_ecec_clay = 1.5,
                              min_delta_ph  = 0,
                              min_ph_kcl    = 5.0,
                              max_depth_cm  = 150) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p 32"
  L <- which(is.na(h$top_cm) | h$top_cm < max_depth_cm)
  details <- list()
  holds <- vapply(L, function(i) {
    sb <- .sibcs_sum_bases(h, i)
    al <- h$al_cmol[i]
    sal <- sb$value + al
    if (is.na(sal) && !is.null(h$ecec_cmol)) sal <- h$ecec_cmol[i]
    clay <- h$clay_pct[i]
    per_clay <- if (!is.na(sal) && !is.na(clay) && clay > 0) sal * 100 / clay
                else NA_real_
    pk <- h$ph_kcl[i]; pw <- h$ph_h2o[i]
    low <- if (is.na(per_clay)) NA else per_clay <= max_ecec_clay
    ph_ok <- .usda_or3(if (is.na(pk)) NA else pk >= min_ph_kcl,
                       if (is.na(pk) || is.na(pw)) NA
                       else (pk - pw) >= min_delta_ph)
    out <- .and3(low, ph_ok)
    details[[as.character(i)]] <<- list(
      idx = i, s_cmol = sb$value, s_source = sb$source, al_cmol = al,
      s_al_per_kg_clay = per_clay, ph_kcl = pk, ph_h2o = pw,
      delta_ph = if (!is.na(pk) && !is.na(pw)) pk - pw else NA_real_,
      passed = out)
    out
  }, NA)
  passed <- if (any(holds %in% TRUE)) TRUE
            else if (length(holds) && all(holds %in% FALSE)) FALSE
            else NA
  DiagnosticResult$new(
    name = "carater_acrico", passed = passed, layers = L[which(holds)],
    evidence = list(layers = details, holds = holds,
                    max_ecec_clay = max_ecec_clay,
                    min_delta_ph = min_delta_ph,
                    max_depth_cm = max_depth_cm),
    missing = if (is.na(passed))
      c("ca_cmol", "al_cmol", "clay_pct", "ph_kcl") else character(0),
    reference = ref
  )
}


# ---- Carater ebanico (cores escuras, quase pretas) -------------------------

#' Carater ebanico (SiBCS Cap 1, p 35)
#'
#' Dominancia de cores escuras, quase pretas, na maior parte do horizonte
#' diagnostico subsuperficial: (a) matiz 7,5YR ou mais amarelo, cor umida
#' com valor < 4 e croma < 3 e cor seca com valor < 6; (b) matiz mais
#' vermelho que 7,5YR, cor umida preta ou cinzento muito escuro e cor seca
#' com valor < 5. Discrimina os Chernossolos Ebanicos (Cap 7) e os
#' Vertissolos Ebanicos (Cap 17).
#'
#' Since v0.9.452 (audit B4, reading R18 a) the colours of the text are
#' tested, moist and dry, in the maior parte of the first 100 cm of the B
#' (inclusive BA), or of the C within 100 cm of the surface where there is no
#' B. "Preto ou cinzento muito escuro", the Munsell names, is a moist value
#' of 3 or less with chroma 1 or less, and a neutral hue is read with it. A
#' dry colour not recorded leaves a layer undecided, as the colours of the A
#' chernozemico are (reading R7 a). Until v0.9.450 the key read one B layer
#' and the moist colour only (value 3 or less and chroma 2 or less for the
#' redder hues), an unrecorded colour was no, and this function asked
#' besides a high activity and V of 65 \% or more, which the text does not.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm The depth of the first part of the B, or of the C.
#' @param section \code{"b_first_100"} (default), the first 100 cm of the B,
#'        else the C layers within \code{max_depth_cm}; \code{"b_and_c"}, the
#'        B and C layers, BA and CA with them, within \code{max_depth_cm}
#'        (Vertissolos Ebanicos, p. 273; since v0.9.458).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 35; Cap 7; Cap 17.
#' @noRd
carater_ebanico <- function(pedon, max_depth_cm = 100,
                            section = c("b_first_100", "b_and_c")) {
  section <- match.arg(section)
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p 35"
  sec <- if (section == "b_first_100")
           .sibcs_b_first_100(h, depth_cm = max_depth_cm, site = pedon$site)
  if (section == "b_and_c") {
    # v0.9.458 (audit C20): the Vertissolos Ebanicos read the character "na
    # maior parte dos horizontes B e/ou C (inclusive BA ou CA) dentro de 100
    # cm da superficie" (p. 273)
    dm <- .desg_master(h$designation, site = pedon$site)
    L <- which(!is.na(dm) & grepl("^(B|C)", dm) & !is.na(h$top_cm) &
                 !is.na(h$bottom_cm) & h$bottom_cm > h$top_cm &
                 h$top_cm < max_depth_cm)
    sec <- if (length(L)) list(layers = L,
                               thickness_cm = pmin(h$bottom_cm[L], max_depth_cm) - h$top_cm[L])
  }
  if (is.null(sec)) {
    dm <- .desg_master(h$designation, site = pedon$site)
    L <- which(!is.na(dm) & grepl("^C", dm) & !is.na(h$top_cm) &
                 !is.na(h$bottom_cm) & h$bottom_cm > h$top_cm &
                 h$top_cm < max_depth_cm)
    if (length(L) == 0L)
      return(DiagnosticResult$new(
        name = "carater_ebanico", passed = FALSE, layers = integer(0),
        evidence = list(reason = "no subsurface B or C horizon"),
        missing = character(0), reference = ref))
    sec <- list(layers = L,
                thickness_cm = pmin(h$bottom_cm[L], max_depth_cm) - h$top_cm[L])
  }
  L <- sec$layers
  hue <- h$munsell_hue_moist[L]
  score <- .sibcs_hue_score(hue)
  neutral <- !is.na(hue) & grepl("^\\s*N", toupper(hue))
  v <- h$munsell_value_moist[L]; cc <- h$munsell_chroma_moist[L]
  vd <- h$munsell_value_dry[L]
  holds <- vapply(seq_along(L), function(k) {
    yellow <- .and3(if (is.na(v[k])) NA else v[k] < 4,
                    if (is.na(cc[k])) NA else cc[k] < 3,
                    if (is.na(vd[k])) NA else vd[k] < 6)
    red <- .and3(if (is.na(v[k])) NA else v[k] <= 3,
                 if (is.na(cc[k])) NA else cc[k] <= 1,
                 if (is.na(vd[k])) NA else vd[k] < 5)
    if (neutral[k]) return(red)
    if (is.na(score[k])) return(if (identical(yellow, red)) yellow else NA)
    if (score[k] >= 17.5) yellow else red
  }, NA)
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = "carater_ebanico", passed = mp$passed, layers = L[which(holds)],
    evidence = list(section = sec, hues = hue, values = v, chromas = cc,
                    values_dry = vd, holds = holds,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed))
      c("munsell_value_moist", "munsell_chroma_moist", "munsell_value_dry")
      else character(0),
    reference = ref
  )
}


# ---- Carater retratil (COLE / contracao) ---------------------------------

#' Carater retratil (SiBCS Cap 1, p 38)
#'
#' Retracao acentuada da massa do solo apos a exposicao dos perfis ao
#' secamento, com fendas verticais pronunciadas e estruturas prismaticas
#' grandes e muito grandes que se desfazem em blocos (Latossolos e
#' Nitossolos Brunos e Vermelhos de textura argilosa e muito argilosa).
#'
#' Since v0.9.452 (audit B25, reading R20 a) the character is a field
#' observation: the text gives the method of its quantitative evaluation as
#' still being validated, and it is read from \code{retractile_present}, the
#' record of the character in a layer, within \code{max_depth_cm} when
#' given. Not recorded, absent. Until v0.9.450 a COLE of 0.06 or more, or
#' slickensides with cracks, the shrink-swell of the vertic soils, stood for
#' it.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm The depth of the section (default \code{NULL}, any).
#' @param min_cole,min_crack_width Not used since v0.9.452; kept so that
#'        existing calls still work.
#' @param b_first_100 TRUE to read it in the first 100 cm of the B only (the
#'        Latossolos retraticos, since v0.9.458).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 38.
#' @noRd
carater_retratil <- function(pedon, max_depth_cm = NULL,
                                min_cole        = 0.06,
                                min_crack_width = 1,
                                b_first_100     = FALSE) {
  h <- pedon$horizons
  rp <- h$retractile_present %||% rep(NA, nrow(h))
  ok <- as.logical(rp) %in% TRUE
  if (!is.null(max_depth_cm)) ok <- ok & !is.na(h$top_cm) & h$top_cm < max_depth_cm
  # v0.9.458 (audit D17): the Latossolos retraticos read it "dentro dos
  # primeiros 100 cm do horizonte B (inclusive BA)" (pp. 206-208)
  if (isTRUE(b_first_100)) {
    sec <- .sibcs_b_first_100(h, site = pedon$site)
    ok <- ok & seq_len(nrow(h)) %in% (sec$layers %||% integer(0))
  }
  layers <- which(ok)
  DiagnosticResult$new(
    name = "carater_retratil", passed = length(layers) > 0L, layers = layers,
    evidence = list(retractile_present = rp, max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 38"
  )
}


# ---- Carater espodico (subsuperficial, incipiente) -----------------------

#' Carater espodico (SiBCS Cap 1, p 35; Cap 8)
#'
#' Evidencia iluvial de Al / Fe / materia organica em camada de pelo
#' menos 2,5 cm de espessura, em quantidade insuficiente para qualificar
#' como horizonte B espodico (\code{\link{B_espodico}}), mas suficiente
#' para indicar espodicidade incipiente. Usado em Cambissolos /
#' Argissolos / Plintossolos espodicos (Caps 5, 6 e 16) e em
#' Espodossolos rasos (Cap 8).
#'
#' Diferenca para \code{\link{B_espodico}}: thickness >= 2,5 cm em vez
#' de exigir o gate completo de espessura espodica; OC >= 0,5\% em vez
#' do gate de iluviacao quantitativa; sinais de iluviacao Fe/Al
#' (\code{al_ox_pct} ou \code{fe_ox_pct} ou \code{fe_dcb_pct}).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness Espessura minima da camada espodica incipiente
#'        em cm (default 2,5).
#' @param min_oc_pct OC\% minimo em camada candidata (default 0,5).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 35; Cap 8
#'             (Espodossolos), pp 156-160.
#' @noRd
carater_espodico <- function(pedon,
                                min_thickness = 2.5,
                                min_oc_pct    = 0.5) {
  h <- pedon$horizons
  # v0.9.452 (audit B7): the illuvial accumulation is read in the layers
  # the survey designates h or s; until v0.9.450, with none, any B with 0.5
  # % of carbon and 0.5 % of Fe-DCB, which most B horizons have.
  candidate <- which(!is.na(h$designation) &
                       grepl("^Bh|^Bs|^Bsh|^Bhs", .desg_master(h$designation, site = pedon$site)))
  if (length(candidate) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_espodico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no Bh or Bs horizon"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 35"
    ))
  }
  thickness <- h$bottom_cm[candidate] - h$top_cm[candidate]
  oc        <- h$oc_pct[candidate]
  fe_dcb    <- h$fe_dcb_pct[candidate]
  al_ox     <- h$al_ox_pct[candidate]
  fe_ox     <- h$fe_ox_pct[candidate]
  thick_ok  <- !is.na(thickness) & thickness >= min_thickness
  oc_ok     <- !is.na(oc) & oc >= min_oc_pct
  iluv_ok   <- (!is.na(al_ox)  & al_ox  >= 0.2) |
               (!is.na(fe_ox)  & fe_ox  >= 0.1) |
               (!is.na(fe_dcb) & fe_dcb >= 0.5)
  pass <- thick_ok & oc_ok & iluv_ok
  passed_layers <- candidate[pass]
  passed <- length(passed_layers) > 0L
  missing <- character(0)
  if (all(is.na(oc))) missing <- c(missing, "oc_pct")
  if (all(is.na(al_ox)) && all(is.na(fe_ox)) && all(is.na(fe_dcb)))
    missing <- c(missing, "al_ox_pct", "fe_ox_pct", "fe_dcb_pct")
  DiagnosticResult$new(
    name = "carater_espodico", passed = passed, layers = passed_layers,
    evidence = list(candidate_layers = candidate,
                      thickness_cm = thickness, oc_pct = oc,
                      al_ox_pct = al_ox, fe_ox_pct = fe_ox,
                      fe_dcb_pct = fe_dcb,
                      min_thickness = min_thickness,
                      min_oc_pct    = min_oc_pct),
    missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 35"
  )
}


# ---- Ki / Kr quantitativos (ataque sulfurico) ----------------------------

#' Ki (silica:alumina molar) -- SiBCS Cap 1, p 32
#'
#' Calcula o indice molar Ki = SiO2 / Al2O3 a partir de teores
#' percentuais por ataque sulfurico-NaOH (Embrapa Manual de Metodos).
#' Massas molares: 60.08 (SiO2), 101.96 (Al2O3):
#'
#'   Ki (molar) = (\% SiO2 / 60.08) / (\% Al2O3 / 101.96)
#'              \eqn{\approx} 1.6973 \eqn{\times} (\% SiO2 / \% Al2O3)
#'
#' @param sio2_pct Teor de SiO2 por ataque sulfurico (\%).
#' @param al2o3_pct Teor de Al2O3 por ataque sulfurico (\%).
#' @return Ki molar (numeric); NA se algum input for NA ou Al2O3 \eqn{\le} 0.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 32; Embrapa Manual
#'             de Metodos de Analise de Solo (3a ed., 2017).
#' @examples
#' compute_ki(sio2_pct = 18, al2o3_pct = 20)  # ~1.53, abaixo do limite latossolico
#' @export
compute_ki <- function(sio2_pct, al2o3_pct) {
  ifelse(is.na(sio2_pct) | is.na(al2o3_pct) | al2o3_pct <= 0,
           NA_real_,
           (sio2_pct / 60.08) / (al2o3_pct / 101.96))
}


#' Kr (silica:sesquioxidos molar) -- SiBCS Cap 1, p 32
#'
#' Calcula o indice molar Kr = SiO2 / (Al2O3 + Fe2O3) usando massas
#' molares 60.08 (SiO2), 101.96 (Al2O3) e 159.69 (Fe2O3):
#'
#'   Kr (molar) = (\% SiO2 / 60.08) /
#'                (\% Al2O3 / 101.96 + \% Fe2O3 / 159.69)
#'
#' @param sio2_pct Teor de SiO2 por ataque sulfurico (\%).
#' @param al2o3_pct Teor de Al2O3 por ataque sulfurico (\%).
#' @param fe2o3_pct Teor de Fe2O3 por ataque sulfurico (\%).
#' @return Kr molar (numeric); NA se algum input for NA ou denominador
#'         \eqn{\le} 0.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 32.
#' @examples
#' compute_kr(sio2_pct = 18, al2o3_pct = 20, fe2o3_pct = 12)
#' @export
compute_kr <- function(sio2_pct, al2o3_pct, fe2o3_pct) {
  denom <- al2o3_pct / 101.96 + fe2o3_pct / 159.69
  ifelse(is.na(sio2_pct) | is.na(al2o3_pct) | is.na(fe2o3_pct) |
            denom <= 0,
           NA_real_,
           (sio2_pct / 60.08) / denom)
}


#' Ki/Kr para Latossolos (SiBCS Cap 10, p 173-176)
#'
#' Diagnostico SiBCS estrito sobre o B latossolico: requer Ki
#' \eqn{\le} max_ki em todos os horizontes B avaliados, e Kr
#' \eqn{\le} max_kr quando Fe2O3 estiver disponivel. Sub-classes
#' acricas (Latossolos Acricos) e acriferricas adicionalmente exigem
#' \code{carater_acrico}.
#'
#' Quando os campos de ataque sulfurico
#' (\code{sio2_sulfuric_pct}, \code{al2o3_sulfuric_pct},
#' \code{fe2o3_sulfuric_pct}) estao todos NA, o diagnostico retorna
#' \code{passed = NA} com \code{missing} explicito.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_ki Ki limite superior (default 2.2 -- limite kaolinitico
#'        SiBCS Cap 10).
#' @param max_kr Kr limite superior (default 1.7).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 10 (Latossolos),
#'             pp 173-176.
#' @noRd
latossolo_ki_kr <- function(pedon, max_ki = 2.2, max_kr = 1.7) {
  h <- pedon$horizons
  b_layers <- which(!is.na(h$designation) & grepl("^B", .desg_master(h$designation, site = pedon$site)))
  if (length(b_layers) == 0L) {
    return(DiagnosticResult$new(
      name = "latossolo_ki_kr", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no B horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 10, p 173-176"
    ))
  }
  sio2  <- h$sio2_sulfuric_pct[b_layers]
  al2o3 <- h$al2o3_sulfuric_pct[b_layers]
  fe2o3 <- h$fe2o3_sulfuric_pct[b_layers]
  ki <- compute_ki(sio2, al2o3)
  kr <- compute_kr(sio2, al2o3, fe2o3)
  ki_ok <- !is.na(ki) & ki <= max_ki
  # Kr is optional: only check when fe2o3 present (kr non-NA).
  kr_ok <- is.na(kr) | kr <= max_kr
  passing <- b_layers[ki_ok & kr_ok]
  evaluated <- sum(!is.na(ki))
  passed <- if (length(passing) > 0L) TRUE
            else if (evaluated == 0L) NA
            else FALSE
  missing <- character(0)
  if (all(is.na(ki)))
    missing <- c(missing, "sio2_sulfuric_pct", "al2o3_sulfuric_pct")
  if (all(is.na(kr)))
    missing <- c(missing, "fe2o3_sulfuric_pct")
  DiagnosticResult$new(
    name = "latossolo_ki_kr", passed = passed, layers = passing,
    evidence = list(b_layers           = b_layers,
                      sio2_sulfuric_pct  = sio2,
                      al2o3_sulfuric_pct = al2o3,
                      fe2o3_sulfuric_pct = fe2o3,
                      ki = ki, kr = kr,
                      max_ki = max_ki, max_kr = max_kr),
    missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 10, p 173-176"
  )
}


# ---- Cerosidade quantitativa (clay films amount x strength) --------------

# Look-up tables for ordinal mapping. Aceita PT-BR e EN; "shiny" -> "strong".
# Usar list() (nao c()) garante que `[[chave_inexistente]]` devolva NULL em
# vez de erro `subscript out of bounds`, o que permite a validacao explicita
# em cerosidade() reportar mensagens claras quando o usuario passa um termo
# desconhecido em min_amount / min_strength.
.cerosidade_amount_levels <- list(
  few = 1L, common = 2L, many = 3L, continuous = 4L,
  pouca = 1L, comum = 2L, abundante = 3L, continua = 4L
)
.cerosidade_strength_levels <- list(
  weak = 1L, moderate = 2L, strong = 3L,
  fraca = 1L, moderada = 2L, forte = 3L,
  shiny = 3L
)


.rank_term <- function(x, levels) {
  out <- rep(NA_integer_, length(x))
  if (is.null(x) || all(is.na(x))) return(out)
  nm <- tolower(trimws(x))
  for (i in seq_along(nm)) {
    if (is.na(nm[i])) next
    v <- levels[[nm[i]]]
    if (!is.null(v)) out[i] <- v
  }
  out
}


#' Cerosidade quantitativa (SiBCS Cap 13, p 207; Cap 1)
#'
#' Diagnostico parametrizado quantidade x intensidade de cerosidade
#' (clay films / cutans). Consume as colunas v0.7.2
#' \code{clay_films_amount} (ordinal: few/pouca, common/comum,
#' many/abundante, continuous/continua) e \code{clay_films_strength}
#' (ordinal: weak/fraca, moderate/moderada, strong/forte; "shiny"
#' mapeado a "strong"), introduzidas em substituicao ao legado
#' \code{clay_films}.
#'
#' Discriminante critico Nitossolos vs Argissolos no Cap 13:
#' Nitossolos exigem cerosidade \eqn{\ge} comum + \eqn{\ge} moderada
#' (defaults).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_amount Quantidade minima: \code{"few"}, \code{"common"},
#'        \code{"many"}, \code{"continuous"} (ou equivalentes em PT-BR).
#'        Default \code{"common"}.
#' @param min_strength Intensidade minima: \code{"weak"},
#'        \code{"moderate"}, \code{"strong"}. Default \code{"moderate"}.
#'        Pass \code{NULL} para ignorar a dimensao de intensidade.
#' @return \code{\link{DiagnosticResult}}; \code{passed = TRUE} se ao
#'         menos um horizonte B atende ambos os limiares.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 13 (Nitossolos), p 207;
#'             Cap 1 (atributos diagnosticos).
#' @export
cerosidade <- function(pedon,
                        min_amount   = "common",
                        min_strength = "moderate") {
  min_amt_rank <- .cerosidade_amount_levels[[tolower(min_amount)]]
  if (is.null(min_amt_rank))
    rlang::abort(sprintf("Unknown min_amount '%s'", min_amount))
  if (!is.null(min_strength)) {
    min_str_rank <- .cerosidade_strength_levels[[tolower(min_strength)]]
    if (is.null(min_str_rank))
      rlang::abort(sprintf("Unknown min_strength '%s'", min_strength))
  } else {
    min_str_rank <- 0L
  }

  h <- pedon$horizons
  b_layers <- which(!is.na(h$designation) & grepl("^B", .desg_master(h$designation, site = pedon$site)))
  if (length(b_layers) == 0L) {
    return(DiagnosticResult$new(
      name = "cerosidade", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no B horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 13, p 207"
    ))
  }
  amt <- h$clay_films_amount[b_layers]
  str <- h$clay_films_strength[b_layers]
  amt_rank <- .rank_term(amt, .cerosidade_amount_levels)
  str_rank <- .rank_term(str, .cerosidade_strength_levels)
  amt_ok <- !is.na(amt_rank) & amt_rank >= min_amt_rank
  str_ok <- if (is.null(min_strength))
              rep(TRUE, length(b_layers))
            else
              !is.na(str_rank) & str_rank >= min_str_rank
  passing <- b_layers[amt_ok & str_ok]
  passed <- length(passing) > 0L
  missing <- character(0)
  if (all(is.na(amt))) missing <- c(missing, "clay_films_amount")
  if (!is.null(min_strength) && all(is.na(str)))
    missing <- c(missing, "clay_films_strength")
  DiagnosticResult$new(
    name = "cerosidade", passed = passed, layers = passing,
    evidence = list(b_layers = b_layers,
                      clay_films_amount   = amt,
                      clay_films_strength = str,
                      amount_rank   = amt_rank,
                      strength_rank = str_rank,
                      min_amount = min_amount,
                      min_strength = min_strength),
    missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 13, p 207"
  )
}


# ============================================================================
# v0.7.3: SiBCS Cap 14 -- 2 novos atributos para os Subgrupos de Organossolos
# ============================================================================
#
# carater_terrico       -- horizontes minerais (A/Ag/Big/Cg) totalizando
#                          >= 30 cm dentro de 100 cm da superficie. Cap 14
#                          subgrupos terricos.
#
# carater_cambissolico  -- B_incipiente abaixo do hístico ou A. Cap 14
#                          subgrupos cambissolicos (Folicos).
# ============================================================================


# ---- Carater terrico (Cap 14, p 246) -------------------------------------

#' Carater terrico (SiBCS Cap 14)
#'
#' Solos com horizontes ou camadas constituidos por materiais minerais
#' (horizonte A, Ag, Big e/ou Cg), com espessura cumulativa
#' \eqn{\ge} \code{min_thickness_cm} dentro de \code{within_depth_cm}
#' da superficie do solo. Discrimina os Subgrupos terricos de
#' Organossolos (Cap 14, pp 245-250) e Cambissolos terricos (Cap 6).
#'
#' Padroes de designacao reconhecidos para horizonte mineral:
#' \itemize{
#'   \item \code{A}, \code{Ap}, \code{An} (mineral superficial)
#'   \item \code{Ag} (mineral hidromorfico)
#'   \item \code{Big}, \code{Bg} (B mineral hidromorfico)
#'   \item \code{Cg} (C mineral hidromorfico)
#'   \item \code{C}, \code{Cr}, \code{Crf} (mineral subsuperficial)
#' }
#'
#' Excluidos do somatorio: horizontes histicos (\code{H*}, \code{O*})
#' e horizontes cementados puros sem material mineral.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_thickness_cm Espessura cumulativa minima de material
#'        mineral (default 30 cm).
#' @param within_depth_cm Profundidade de busca (default 100 cm).
#' @return \code{\link{DiagnosticResult}}; \code{passed = TRUE} se a
#'         soma da espessura dos horizontes minerais (truncada em
#'         \code{within_depth_cm}) for \eqn{\ge}
#'         \code{min_thickness_cm}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 14, p 246
#'             (subgrupos terricos de Organossolos).
#' @noRd
carater_terrico <- function(pedon,
                               min_thickness_cm = 30,
                               within_depth_cm  = 100) {
  h <- pedon$horizons
  if (nrow(h) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_terrico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "empty horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, p 246"
    ))
  }
  # Mineral horizon designation pattern -- aceita A/Ap/An, Ag, Big/Bg, Cg/C/Cr.
  # Exclui horizontes histicos H/O.
  is_mineral <- !is.na(h$designation) &
                  grepl("^(A|Ag|Big|Bg|C|Cg|Cr|Crf)", .desg_master(h$designation, site = pedon$site)) &
                  !grepl("^[HO]", .desg_master(h$designation, site = pedon$site))
  if (!any(is_mineral)) {
    return(DiagnosticResult$new(
      name = "carater_terrico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no mineral horizons in profile"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, p 246"
    ))
  }
  mineral_idx <- which(is_mineral)
  # Truncate thickness contribution to within_depth_cm.
  top  <- h$top_cm[mineral_idx]
  bot  <- h$bottom_cm[mineral_idx]
  if (any(is.na(top)) || any(is.na(bot))) {
    return(DiagnosticResult$new(
      name = "carater_terrico", passed = NA, layers = integer(0),
      evidence = list(mineral_layers = mineral_idx),
      missing = c("top_cm", "bottom_cm"),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, p 246"
    ))
  }
  # Layer's contribution is bot - top, but capped at within_depth_cm
  # for the upper bound and at top for the lower bound (skip layers
  # entirely below within_depth_cm).
  capped_bot <- pmin(bot, within_depth_cm)
  capped_top <- pmax(top, 0)
  in_range   <- capped_bot > capped_top
  contributing <- mineral_idx[in_range]
  thickness_contrib <- pmax(0, capped_bot[in_range] - capped_top[in_range])
  cumulative <- sum(thickness_contrib, na.rm = TRUE)
  # v0.9.458 (audit E24): "com espessura (continua ou cumulativa) > 30 cm" (p. 245)
  passed <- cumulative > min_thickness_cm
  DiagnosticResult$new(
    name = "carater_terrico", passed = passed,
    layers = if (passed) contributing else integer(0),
    evidence = list(
      mineral_layers     = mineral_idx,
      contributing       = contributing,
      thickness_contrib  = thickness_contrib,
      cumulative_cm      = cumulative,
      min_thickness_cm   = min_thickness_cm,
      within_depth_cm    = within_depth_cm
    ),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, p 246"
  )
}


# ---- Carater cambissolico (Cap 14, p 247) --------------------------------

# ---- v0.7.5.A: Caracteres para Cap 6 (Cambissolos) ----------------------
#
# 3 diagnosticos novos:
#
#   carater_perferrico    Fe2O3 >= 360 g/kg (= 36%) por sulfurico em B
#                          (vs ferrico = 18-36%)
#   carater_vertissolico  horizonte vertico OU caracter vertico em
#                          posicao nao-Vertissolo, dentro de 150 cm
#   carater_argiluvico    B/A >= 1.4 with prismatic or moderate blocky
#                          structure, dentro de 150 cm
# -------------------------------------------------------------------------

# The iron oxides (Fe2O3 by the sulfuric attack) between lo (inclusive) and
# hi (exclusive) "na maior parte dos primeiros 100 cm do horizonte B
# (inclusive BA)", the section of the classes (pp. 118, 140, 196). Since
# v0.9.452 (audit B17); until v0.9.450 one B layer within 100 cm of the
# surface was enough. FALSE with no B.
.sibcs_fe_maior_parte <- function(pedon, lo, hi, name, depth_cm = 100) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p 42"
  sec <- .sibcs_b_first_100(h, depth_cm = depth_cm, site = pedon$site)
  if (is.null(sec))
    return(DiagnosticResult$new(
      name = name, passed = FALSE, layers = integer(0),
      evidence = list(reason = "no B horizons"), missing = character(0),
      reference = ref))
  L <- sec$layers
  fe <- h$fe2o3_sulfuric_pct[L]
  holds <- ifelse(is.na(fe), NA, fe >= lo & fe < hi)
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = name, passed = mp$passed, layers = L[which(holds)],
    evidence = list(section = sec, fe2o3_sulfuric_pct = fe, holds = holds,
                    min_fe2o3_pct = lo, max_fe2o3_pct = hi,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed)) "fe2o3_sulfuric_pct" else character(0),
    reference = ref
  )
}

#' Carater perferrico (SiBCS Cap 1; Cap 6 CX Perferricos)
#'
#' Teor de Fe2O3 (pelo ataque sulfurico-NaOH) >= 360 g/kg de solo
#' (= 36\%) na maior parte dos primeiros 100 cm do horizonte B.
#' Discrimina os Grandes Grupos Perferricos (acima do range
#' "ferrico" 180-360 g/kg). Cap 6 CX 4.3 e Cap 10 (Latossolos
#' Perferricos).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_fe2o3_pct Limite inferior em \% mass (default 36 = 360 g/kg).
#' @param max_depth_cm Profundidade maxima de B avaliado (default 100).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1; Cap 6, p 142;
#'             Cap 10 (Latossolos Perferricos).
#' @noRd
carater_perferrico <- function(pedon,
                                  min_fe2o3_pct = 36,
                                  max_depth_cm  = 100) {
  .sibcs_fe_maior_parte(pedon, min_fe2o3_pct, Inf, "carater_perferrico",
                        depth_cm = max_depth_cm)
}


#' Carater vertico (SiBCS Cap 1, p 40)
#'
#' Presenca de slickensides (superficies de friccao), fendas ou estruturas
#' cuneiformes e/ou paralelepipedicas em quantidade e expressao
#' insuficientes para caracterizar horizonte vertico. New in v0.9.452 (audit
#' B20): slickensides recorded in any amount, cracks of any width, or a
#' wedge-shaped or parallelepipedic structure (not a "tendencia"), in a
#' layer whose top lies within \code{max_depth_cm}. These are field
#' observations, absent where not recorded.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @noRd
carater_vertico <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  n <- nrow(h)
  in_sec <- !is.na(h$top_cm) & h$top_cm < max_depth_cm
  sl <- .field_term(h$slickensides %||% rep(NA_character_, n))
  sl_ok <- !.field_unrecorded(h$slickensides %||% rep(NA_character_, n)) &
    !grepl("^(ausen|absent|none|sem|nenhum)", sl)
  st <- .field_term(h$structure_type %||% rep(NA_character_, n))
  st_ok <- !is.na(st) & grepl("cunei|wedge|paralelep", st) & !grepl("tend", st)
  cr <- h$cracks_width_cm %||% rep(NA_real_, n)
  cr_ok <- !is.na(cr) & cr > 0
  layers <- which(in_sec & (sl_ok | st_ok | cr_ok))
  DiagnosticResult$new(
    name = "carater_vertico", passed = length(layers) > 0L, layers = layers,
    evidence = list(slickensides = which(in_sec & sl_ok),
                    wedge_or_parallelepipedic = which(in_sec & st_ok),
                    cracks = which(in_sec & cr_ok),
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 40"
  )
}


#' Carater vertissolico (SiBCS Cap 6)
#'
#' Horizonte vertico ou carater vertico em posicao nao diagnostica para
#' Vertissolos, dentro de \code{max_depth_cm} (default 150). Discrimina os
#' subgrupos vertissolicos (Cambissolos, Argissolos, Luvissolos, Gleissolos
#' e outros; pp. 146-150, 253-257).
#'
#' Since v0.9.452 (audit B20) the character counts with the horizon, as the
#' classes read them, and a horizonte vertico left undecided leaves the test
#' undecided where the character is absent. Until v0.9.450 only the horizon
#' was read, and an undecided horizon was read as absent. The "posicao nao
#' diagnostica" is the key's: the test is asked only of a profile that is not
#' a Vertissolo.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 40; Cap 6, pp 146-153;
#'             Cap 17 (Vertissolos).
#' @noRd
carater_vertissolico <- function(pedon, max_depth_cm = 150) {
  res <- horizonte_vertico(pedon)
  layers <- res$layers
  h <- pedon$horizons
  if (!is.null(max_depth_cm) && length(layers) > 0L) {
    in_depth <- !is.na(h$top_cm[layers]) &
                  h$top_cm[layers] < max_depth_cm
    layers <- layers[in_depth]
  }
  hv <- if (length(layers) > 0L) TRUE else if (is.na(res$passed)) NA else FALSE
  cv <- carater_vertico(pedon, max_depth_cm = max_depth_cm)
  passed <- .usda_or3(hv, cv$passed)
  DiagnosticResult$new(
    name = "carater_vertissolico", passed = passed,
    layers = if (isTRUE(passed)) sort(unique(c(layers, cv$layers))) else integer(0),
    evidence = list(horizonte_vertico = res, carater_vertico = cv,
                    max_depth_cm = max_depth_cm),
    missing = if (is.na(passed)) res$missing %||% character(0) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 40; Cap 6; Cap 17"
  )
}


#' Carater argiluvico (SiBCS Cap 1, p 33)
#'
#' Concentracao expressiva de argila no horizonte B, porem nao o suficiente
#' para um B textural ou B planico: (a) relacao textural B/A igual ou maior
#' que 1,4, calculada pelos criterios do B textural (Cap 2, p. 56, item h);
#' e (b) horizonte B com estrutura prismatica em qualquer grau, ou em blocos
#' de grau no minimo moderado. Discrimina os subgrupos argissolicos de
#' Cambissolos e Gleissolos.
#'
#' Since v0.9.452 (audit B8) the two items of the text are tested: the ratio
#' of the means of item (h) (\code{test_ratio_textural_sibcs()}) of 1.4 or
#' more, and a B layer (BC not) within \code{max_depth_cm} of the surface
#' with prismatic structure, or blocky of moderate grade or more. A structure
#' not recorded, or a blocky one whose grade is not, leaves a layer
#' undecided; clay not recorded leaves the ratio undecided. Until v0.9.450
#' the character asked for a whole B textural, which the classes that use it
#' cannot have, and a structure not recorded passed.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @param min_ratio The textural ratio (default 1.4).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 33; Cap 2, p 56.
#' @noRd
carater_argiluvico <- function(pedon, max_depth_cm = 150, min_ratio = 1.4) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p 33"
  # B layers with no depths give min() a warning there; the ratio is NA then
  rt <- suppressWarnings(test_ratio_textural_sibcs(h, site = pedon$site))
  ratio <- rt$details$ratio %||% NA_real_
  ratio_ok <- if (!is.na(ratio)) .limit_ge(ratio, min_ratio)  # v0.9.529
              else if ("clay_pct" %in% (rt$missing %||% character(0))) NA
              else FALSE
  dm <- .desg_master(h$designation, site = pedon$site)
  b <- which(!is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm) &
               (is.na(h$top_cm) | h$top_cm < max_depth_cm))
  st <- .field_term(h$structure_type[b])
  gr <- .field_grade_class(h$structure_grade[b])
  struct <- vapply(seq_along(b), function(k) {
    if (.field_unrecorded(h$structure_type[b[k]])) return(NA)
    if (grepl("^prism", st[k])) return(TRUE)
    if (grepl("^(bloc|block|polied|polyhed)", st[k]))
      return(if (is.na(gr[k])) NA else gr[k] >= 2L)
    FALSE
  }, NA)
  struct_ok <- if (any(struct %in% TRUE)) TRUE
               else if (length(struct) && all(struct %in% FALSE)) FALSE
               else if (length(struct)) NA else FALSE
  passed <- .and3(ratio_ok, struct_ok)
  DiagnosticResult$new(
    name = "carater_argiluvico", passed = passed,
    layers = if (isTRUE(passed)) b[which(struct)] else integer(0),
    evidence = list(ratio = ratio, ratio_details = rt$details,
                    ratio_ok = ratio_ok, b_layers = b, structure_ok = struct,
                    max_depth_cm = max_depth_cm),
    missing = if (is.na(passed))
      unique(c(if (is.na(ratio_ok)) "clay_pct",
               if (is.na(struct_ok)) c("structure_type", "structure_grade")))
      else character(0),
    reference = ref
  )
}


# ---- v0.7.4.C.2: Carater sombrico (Cap 5 PV Aluminicos sombricos) -------

#' Carater sombrico (SiBCS Cap 1; Cap 5 PV)
#'
#' Camada subsuperficial com acumulacao iluvial de materia organica,
#' caracterizada por cores escuras (\code{munsell_value_moist}
#' \eqn{\le} 4, \code{munsell_chroma_moist} \eqn{\le} 3) e
#' \code{oc_pct} \eqn{\ge} 0.5\%, em B abaixo de A/E. Distinto de B
#' espodico por nao requerer iluviacao Al/Fe. Tipico de solos
#' altitudinais (planaltos sul-brasileiros). Discrimina o Subgrupo
#' sombricos de Argissolos Vermelhos Aluminicos (Cap 5 PV 4.2.6).
#'
#' Implementacao v0.7.4 (aproximacao):
#' \itemize{
#'   \item Camada B (\code{designation} matches \code{^B}) com
#'         value \eqn{\le} max_value E chroma \eqn{\le} max_chroma E
#'         oc_pct \eqn{\ge} min_oc_pct, dentro de max_depth_cm.
#' }
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_value Default 4 (escuro).
#' @param max_chroma Default 3.
#' @param min_oc_pct Default 0.5\%.
#' @param max_depth_cm Default 150.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1; Cap 5 PV 4.2.6,
#'             p 130 (Lunardi Neto, 2012, perfil PVa).
#' @noRd
carater_sombrico <- function(pedon,
                                max_value    = 4,
                                max_chroma   = 3,
                                min_oc_pct   = 0.5,
                                max_depth_cm = 150) {
  h <- pedon$horizons
  b_layers <- which(!is.na(h$designation) & grepl("^B", .desg_master(h$designation, site = pedon$site)))
  if (!is.null(max_depth_cm)) {
    b_layers <- b_layers[!is.na(h$top_cm[b_layers]) &
                            h$top_cm[b_layers] < max_depth_cm]
  }
  if (length(b_layers) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_sombrico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no B horizons within max_depth_cm"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1; Cap 5 PV 4.2.6"
    ))
  }
  passing <- integer(0); missing <- character(0)
  for (i in b_layers) {
    val <- h$munsell_value_moist[i]
    chr <- h$munsell_chroma_moist[i]
    oc  <- h$oc_pct[i]
    if (is.na(val) || is.na(chr) || is.na(oc)) {
      missing <- c(missing, "munsell_value_moist", "munsell_chroma_moist",
                     "oc_pct")
      next
    }
    if (val <= max_value && chr <= max_chroma && oc >= min_oc_pct) {
      passing <- c(passing, i)
    }
  }
  passed <- if (length(passing) > 0L) TRUE
            else if (length(missing) > 0L && length(passing) == 0L) NA
            else FALSE
  DiagnosticResult$new(
    name = "carater_sombrico", passed = passed, layers = passing,
    evidence = list(b_layers = b_layers, max_value = max_value,
                      max_chroma = max_chroma, min_oc_pct = min_oc_pct,
                      max_depth_cm = max_depth_cm),
    missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1; Cap 5 PV 4.2.6"
  )
}


# ---- v0.7.8: Carater palico (Cap 11 Luvissolos Palicos) ------------------

#' Carater palico (SiBCS Cap 11)
#'
#' Solos com espessura do solum (A + B, inclusive E e exclusive BC)
#' maior que \code{min_solum_cm} (default 80). Discrimina os Grandes
#' Grupos Palicos de Luvissolos (Cap 11 TCp, TXp) -- "desenvolvimento
#' excessivo" (do latim "pale").
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_solum_cm Default 80.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 11, p 214.
#' @noRd
carater_palico <- function(pedon, min_solum_cm = 80) {
  # v0.9.458 (audit D21): the solum of the text, "A + B, inclusive E e
  # exclusive BC" (p. 214): every A, E and B layer, BA, Btn, Btg, Btx, Btf,
  # Btc and B21t with them, the BC, B/C and AC left out. Until v0.9.457 a
  # pattern of the designations missed most B sub-horizons.
  h <- pedon$horizons
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  dm <- .desg_master(h$designation, site = pedon$site)
  solum_idx <- which(!is.na(parts$master) & grepl("^(A|E|B)", parts$master) &
                       !grepl("^(BC|B/C|AC|A/C)", dm))
  if (length(solum_idx) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_palico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no solum (A/B/E) horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 11, p 214"
    ))
  }
  thickness <- h$bottom_cm[solum_idx] - h$top_cm[solum_idx]
  if (any(is.na(thickness))) {
    return(DiagnosticResult$new(
      name = "carater_palico", passed = NA, layers = integer(0),
      evidence = list(solum_idx = solum_idx),
      missing = c("top_cm", "bottom_cm"),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 11, p 214"
    ))
  }
  total_solum <- sum(thickness, na.rm = TRUE)
  passed <- total_solum > min_solum_cm
  DiagnosticResult$new(
    name = "carater_palico", passed = passed,
    layers = if (passed) solum_idx else integer(0),
    evidence = list(solum_layers = solum_idx,
                      total_solum_cm = total_solum,
                      min_solum_cm = min_solum_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 11, p 214"
  )
}


# ---- v0.7.7: Caracteres para Cap 10 (Latossolos) ------------------------
#
# 2 diagnosticos novos:
#
#   carater_rubrico   matiz mais vermelho que 5YR + chroma >= 4 em B
#   carater_psamitico clay < 20% nos primeiros 150 cm
# -------------------------------------------------------------------------

#' Carater rubrico (SiBCS Cap 1, p 38; Cap 10 Latossolos Brunos)
#'
#' Avermelhamento em profundidade nos Latossolos e Nitossolos Brunos: em
#' alguma parte da secao de controle (exclusive BC), cor umida com matiz mais
#' vermelho que 5YR e valor menor ou igual a 4, e cor seca com apenas uma
#' unidade a mais em valor. The subgroups give the section, "dentro dos
#' primeiros 100 cm do horizonte B (inclusive BA)" (pp. 199-200).
#'
#' Since v0.9.452 (audit B5, reading R18 a) the colours of the text are
#' tested: the moist value of 4 or less, and the dry value at most one unit
#' above the moist one; a hue redder than 5YR is a score under 15 on the
#' continuous scale of the colour subordens. A dry colour not recorded leaves
#' a layer undecided. Until v0.9.450 a chroma of 4 or more decided, the BC
#' counted, and the hues between those of a short list were not read.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_chroma Not used since v0.9.452; kept so that existing calls
#'        still work.
#' @param max_depth_cm The depth of the first part of the B (default 100).
#' @param max_value The moist value (default 4).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 38; Cap 10 LB, pp 199-200.
#' @noRd
carater_rubrico <- function(pedon, min_chroma = 4, max_depth_cm = 100,
                            max_value = 4) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, p 38; Cap 10 LB"
  sec <- .sibcs_b_first_100(h, depth_cm = max_depth_cm, site = pedon$site)
  if (is.null(sec))
    return(DiagnosticResult$new(
      name = "carater_rubrico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no B horizon"),
      missing = character(0), reference = ref))
  L <- sec$layers
  score <- .sibcs_hue_score(h$munsell_hue_moist[L])
  v <- h$munsell_value_moist[L]; vd <- h$munsell_value_dry[L]
  holds <- vapply(seq_along(L), function(k)
    .and3(if (is.na(score[k])) NA else score[k] < 15,
          if (is.na(v[k])) NA else v[k] <= max_value,
          if (is.na(vd[k]) || is.na(v[k])) NA else vd[k] <= v[k] + 1), NA)
  passed <- if (any(holds %in% TRUE)) TRUE
            else if (all(holds %in% FALSE)) FALSE
            else NA
  DiagnosticResult$new(
    name = "carater_rubrico", passed = passed, layers = L[which(holds)],
    evidence = list(b_layers = L, hue_score = score, values = v,
                    values_dry = vd, holds = holds,
                    max_depth_cm = max_depth_cm),
    missing = if (is.na(passed))
      c("munsell_hue_moist", "munsell_value_moist", "munsell_value_dry")
      else character(0),
    reference = ref
  )
}


#' Carater psamitico (SiBCS Cap 10)
#'
#' Solos com conteudo de argila inferior a \code{max_clay_pct}
#' (default 20\% = 200 g/kg) na maior parte dos primeiros
#' \code{max_depth_cm} (default 150 cm) a partir da superficie do
#' solo. Discrimina os Subgrupos psamiticos de Latossolos Amarelos
#' Distroficos (Cap 10 LA 2.6.1).
#'
#' Implementacao: testa se a media ponderada por espessura de
#' \code{clay_pct} dentro de [0, max_depth_cm] esta abaixo de
#' max_clay_pct.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_clay_pct Default 20\% = 200 g/kg.
#' @param max_depth_cm Default 150 cm.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 10 LA, p 203.
#' @noRd
carater_psamitico <- function(pedon,
                                max_clay_pct = 20,
                                max_depth_cm = 150,
                                no_cr_within_cm = NULL) {
  # v0.9.458 (audit D19): "conteudo de argila inferior a 200 g/kg na maior
  # parte dos primeiros 150 cm" (p. 203): the clay below 20 % in more than
  # half of the thickness where it is measured; until v0.9.457 the mean clay
  # weighted by thickness
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 10 LA, p 203"
  L <- which(!is.na(h$top_cm) & !is.na(h$bottom_cm) & h$top_cm < max_depth_cm &
               h$bottom_cm > h$top_cm)
  if (length(L) == 0L)
    return(DiagnosticResult$new(
      name = "carater_psamitico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no layers in upper max_depth_cm"),
      missing = "top_cm", reference = ref))
  sec <- list(layers = L, thickness_cm = pmin(h$bottom_cm[L], max_depth_cm) - h$top_cm[L])
  clay <- h$clay_pct[L]
  holds <- ifelse(is.na(clay), NA, clay < max_clay_pct)
  mp <- .sibcs_maior_parte(sec, holds)
  # v0.9.458 (audit E27): the Regoliticos Psamiticos ask also the "ausencia
  # de saprolito (horizonte ou camada Cr e/ou Cr/R) dentro de 50 cm" (p. 222)
  if (!is.null(no_cr_within_cm) && !isFALSE(mp$passed)) {
    dm <- .desg_master(h$designation, site = pedon$site)
    cr <- which(!is.na(dm) & grepl("^Cr", dm) & !is.na(h$top_cm) &
                  h$top_cm < no_cr_within_cm)
    if (length(cr)) mp$passed <- FALSE
  }
  DiagnosticResult$new(
    name = "carater_psamitico", passed = mp$passed,
    layers = L[which(holds)],
    evidence = list(clay_pct = clay, holds = holds, max_clay_pct = max_clay_pct,
                    max_depth_cm = max_depth_cm,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed)) "clay_pct" else character(0),
    reference = ref
  )
}


# ---- v0.7.6: Carater tionico (Cap 9 Gleissolos) -------------------------

#' Carater tionico (SiBCS Cap 9; Cap 1 thionic-related)
#'
#' Solos com horizonte sulfurico (\code{horizonte_sulfurico})
#' OU materiais sulfidricos a profundidades entre \code{min_depth_cm}
#' e \code{max_depth_cm} (default 100-150 cm). Discrimina os Subgrupos
#' tionicos de Gleissolos (Cap 9 GZsd, GMtal, GMtd, GXte) -- variante
#' "tionico subordinado" (vs Tiomorfico, que e a subordem completa).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_depth_cm Default 100 cm.
#' @param max_depth_cm Default 150 cm.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 9, pp 180-191.
#' @noRd
carater_tionico <- function(pedon,
                              min_depth_cm = 100,
                              max_depth_cm = 150) {
  # v0.9.458 (audit E24): "a profundidades maiores que 100 cm e menores ou
  # iguais a 150 cm" (p. 181); until v0.9.457 a top at 100 cm counted
  hs <- horizonte_sulfurico(pedon)
  layers <- hs$layers
  h <- pedon$horizons
  if (length(layers) > 0L) {
    in_window <- !is.na(h$top_cm[layers]) &
                   h$top_cm[layers] > min_depth_cm &
                   h$top_cm[layers] <= max_depth_cm
    layers <- layers[in_window]
  }
  # Tambem aceita sulfidic_s_pct >= 0.5 dentro do window
  sulfidic_layers <- which(!is.na(h$sulfidic_s_pct) &
                              h$sulfidic_s_pct >= 0.5 &
                              !is.na(h$top_cm) &
                              h$top_cm > min_depth_cm &
                              h$top_cm <= max_depth_cm)
  passing <- unique(c(layers, sulfidic_layers))
  passed <- length(passing) > 0L
  DiagnosticResult$new(
    name = "carater_tionico", passed = passed, layers = passing,
    evidence = list(horizonte_sulfurico = hs,
                      sulfidic_layers = sulfidic_layers,
                      min_depth_cm = min_depth_cm,
                      max_depth_cm = max_depth_cm),
    missing = hs$missing %||% character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9"
  )
}


# ---- v0.7.5.D: Caracteres para Cap 8 (Espodossolos) ---------------------
#
# 2 diagnosticos novos:
#
#   carater_espodico_profundo  B espodico com top em [200, 400] cm
#                              (Hiperespessos / Hidro-hiperespessos)
#   carater_hidromorfico       saturacao com agua em <100 cm + indicios
#                              hidromorficos (horizonte_glei OU redoxico)
# -------------------------------------------------------------------------

#' Carater B espodico profundo (SiBCS Cap 8)
#'
#' Solos com horizonte B espodico cujo \code{top_cm} esta entre
#' \code{min_top_cm} (default 200) e \code{max_top_cm} (default 400).
#' Discrimina os Grandes Grupos Hiperespessos / Hidro-hiperespessos
#' de Espodossolos (Cap 8 1.1, 1.3, 2.1, 2.3, 3.1, 3.3).
#'
#' Implementacao: chama \code{carater_espodico} e filtra por
#' \code{top_cm} no intervalo [\code{min_top_cm}, \code{max_top_cm}].
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_top_cm Default 200.
#' @param max_top_cm Default 400.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 8, pp 165-168.
#' @noRd
carater_espodico_profundo <- function(pedon,
                                         min_top_cm = 200,
                                         max_top_cm = 400) {
  # v0.9.458 (audit E5): the depth of the B espodico itself, its top
  # "a uma profundidade maior que 200 cm e menor ou igual a 400 cm" (or "menor
  # ou igual a 200 cm" with min_top_cm = -1), pp. 166-168. Until v0.9.457 the
  # caracter espodico, which needs the oxalate, stood for it, so the
  # Hidromorficos and Hiperespessos were never reached.
  be <- B_espodico(pedon)
  h <- pedon$horizons
  if (!isTRUE(be$passed) || length(be$layers) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_espodico_profundo", passed = if (is.na(be$passed)) NA else FALSE,
      layers = integer(0),
      evidence = list(B_espodico = be, reason = "B espodico nao passa"),
      missing = be$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 8, pp 166-168"
    ))
  }
  top <- min(h$top_cm[be$layers], na.rm = TRUE)
  passed <- is.finite(top) && top > min_top_cm && top <= max_top_cm
  DiagnosticResult$new(
    name = "carater_espodico_profundo", passed = passed,
    layers = if (passed) be$layers else integer(0),
    evidence = list(B_espodico = be, top_cm = top,
                    min_top_cm = min_top_cm, max_top_cm = max_top_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 8, pp 166-168"
  )
}


#' Carater hidromorfico (SiBCS Cap 8, pp. 166-168)
#'
#' The Hidromorficos and Hidro-hiperespessos of the Espodossolos: soils
#' saturated within 100 cm for some time in most years, with (a) a horizonte
#' H histico, and/or (b) for the Humiluvicos, an Eg horizon or areas of
#' manganese accumulation in the E or the B espodico within 100 cm; for the
#' Ferriluvicos and Ferri-humiluvicos, an Eg horizon or mottles and/or areas
#' of iron and/or manganese oxides in the E or the B espodico within 100 cm.
#'
#' Since v0.9.458 (audit E6, reading R28 a, decided by Hugo Rodrigues on 27
#' November 2026) the test is the one of each subordem
#' (\code{subordem = "humi"} or \code{"ferri"}). The saturation is read
#' from the features the text lists, which are its record: an H layer of the
#' horizonte histico; an E designated g; manganese nodules
#' (\code{manganiferous_nodules_pct}, \code{fe_mn_nodules_pct}) in the E
#' or the B espodico; for "ferri" also mottles (\code{redoximorphic_features_pct},
#' \code{mottles_present}) or a g in their designation. Field observations,
#' absent when not recorded. Until v0.9.457 one test for the three: a glei
#' horizon or a caracter redoxico anywhere within 100 cm, or an Eg.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 100 cm.
#' @param subordem "ferri" (default) or "humi".
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 8, pp 165-168.
#' @noRd
carater_hidromorfico <- function(pedon, max_depth_cm = 100,
                                 subordem = c("ferri", "humi")) {
  subordem <- match.arg(subordem)
  h <- pedon$horizons
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  sfx <- ifelse(is.na(parts$suffix), "", parts$suffix)
  in_d <- !is.na(h$top_cm) & h$top_cm < max_depth_cm
  hh <- horizonte_histico(pedon)
  h_layers <- if (isTRUE(hh$passed)) hh$layers[parts$master[hh$layers] %in% "H"] else integer(0)
  e <- which(in_d & parts$master %in% "E")
  be <- B_espodico(pedon)
  esp <- if (isTRUE(be$passed)) be$layers[in_d[be$layers]] else integer(0)
  eb <- union(e, esp)
  eg <- e[grepl("g", sfx[e], fixed = TRUE)]
  num <- function(col) { v <- h[[col]]; if (is.null(v)) rep(NA_real_, nrow(h)) else v }
  mn <- eb[(num("manganiferous_nodules_pct")[eb] > 0) %in% TRUE |
             (num("fe_mn_nodules_pct")[eb] > 0) %in% TRUE]
  mot <- if (subordem == "ferri")
           eb[(num("redoximorphic_features_pct")[eb] > 0) %in% TRUE |
                (h$mottles_present %||% rep(NA, nrow(h)))[eb] %in% TRUE |
                grepl("g", sfx[eb], fixed = TRUE)]
         else integer(0)
  layers <- sort(unique(c(h_layers, eg, mn, mot)))
  DiagnosticResult$new(
    name = "carater_hidromorfico", passed = length(layers) > 0L,
    layers = layers,
    evidence = list(h_histico = h_layers, eg = eg, manganese = mn,
                    mottles = mot, subordem = subordem,
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 8, pp 166-168"
  )
}

#' Arenicos and espessarenicos of the Espodossolos (SiBCS Cap 8, pp. 169-174):
#' "textura arenosa desde a sua superficie ate o inicio do horizonte B
#' espodico", which begins between 50 and 100 cm (arenicos) or deeper than
#' 100 cm and within 200 cm (espessarenicos). New in v0.9.458 (audit E7): the
#' texture is areia or areia franca (finer than francoarenosa nowhere) in
#' every layer above the B espodico, undecided where a layer has no texture.
#' Until v0.9.457 the subgroups read the depth of the first layer with 15 \%
#' of clay, which a sandy B espodico never gives.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_depth_cm,max_depth_cm The window of the top of the B espodico.
#' @param lower_inclusive TRUE (arenicos, "no minimo a 50 cm") or FALSE
#'        (espessarenicos, "maior que 100 cm").
#' @noRd
carater_arenico_espodico <- function(pedon, min_depth_cm = 50, max_depth_cm = 100,
                                     lower_inclusive = TRUE) {
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 8, pp 169-174"
  be <- B_espodico(pedon)
  h <- pedon$horizons
  if (!isTRUE(be$passed) || length(be$layers) == 0L)
    return(DiagnosticResult$new(
      name = "carater_arenico_espodico", passed = if (is.na(be$passed)) NA else FALSE,
      layers = integer(0), evidence = list(B_espodico = be),
      missing = be$missing %||% character(0), reference = ref))
  top <- min(h$top_cm[be$layers], na.rm = TRUE)
  in_win <- is.finite(top) &&
    (if (lower_inclusive) top >= min_depth_cm else top > min_depth_cm) &&
    top <= max_depth_cm
  if (!in_win)
    return(DiagnosticResult$new(
      name = "carater_arenico_espodico", passed = FALSE, layers = integer(0),
      evidence = list(top_cm = top), missing = character(0), reference = ref))
  above <- which(!is.na(h$top_cm) & h$top_cm < top)
  sandy <- !.francoarenosa_or_finer(h$silt_pct[above], h$clay_pct[above])
  passed <- if (any(sandy %in% FALSE)) FALSE else if (all(sandy %in% TRUE)) TRUE else NA
  DiagnosticResult$new(
    name = "carater_arenico_espodico", passed = passed,
    layers = if (isTRUE(passed)) above else integer(0),
    evidence = list(top_cm = top, layers_above = above, sandy = sandy),
    missing = if (is.na(passed)) c("silt_pct", "clay_pct") else character(0),
    reference = ref)
}


# ---- v0.7.4.C: Caracteres para Subgrupos de Argissolos PA + PV ---------
#
# 3 diagnosticos novos (Cap 5 PA + PV subgrupos):
#
#   carater_gleissolico       horizonte_glei dentro de max_depth_cm
#   carater_cambissolico_arg  4%+ minerais alteraveis OU 5%+ frag rocha em B
#                              (Cap 5 Argissolos -- distinto do
#                               carater_cambissolico Cap 14 Folicos)
#   carater_placico           horizonte placico (Fe/Mn cementado)
# -------------------------------------------------------------------------

#' Carater gleissolico (SiBCS Cap 5; horizonte_glei em posicao nao-Gleissolo)
#'
#' Solos com horizonte glei (\code{horizonte_glei}) em posicao
#' nao diagnostica para Gleissolos (i.e., dentro de
#' \code{max_depth_cm} mas NAO satisfazendo os requisitos completos de
#' Gleissolo). Discrimina os Subgrupos gleissolicos de Argissolos
#' (Cap 5 PA), Cambissolos (Cap 6) e outros.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima onde camadas qualificam
#'        (default 150).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, p 126; Cap 9
#'             (Gleissolos).
#' @noRd
carater_gleissolico <- function(pedon, max_depth_cm = 150) {
  res <- horizonte_glei(pedon)
  layers <- res$layers
  h <- pedon$horizons
  if (!is.null(max_depth_cm) && length(layers) > 0L) {
    in_depth <- !is.na(h$top_cm[layers]) &
                  h$top_cm[layers] < max_depth_cm
    layers <- layers[in_depth]
  }
  passed <- if (isTRUE(res$passed) && length(layers) == 0L) FALSE
            else isTRUE(res$passed) || (is.na(res$passed) && length(layers) > 0L)
  if (length(layers) > 0L) passed <- TRUE
  DiagnosticResult$new(
    name = "carater_gleissolico", passed = passed, layers = layers,
    evidence = list(horizonte_glei = res, max_depth_cm = max_depth_cm),
    missing = res$missing %||% character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 126"
  )
}


#' Carater cambissolico (Argissolos, Latossolos, Luvissolos)
#'
#' "4\% ou mais de minerais alteraveis visiveis (a olho nu ou com auxilio de
#' uma lente de 10 X) e/ou 5\% ou mais de fragmentos de rocha no horizonte B
#' (exclusive BC ou B/C)" within 150 cm (Argissolos, p. 126; Luvissolos, p.
#' 215); in the Latossolos the minerals and/or the rock fragments are there
#' "em porcentagens estimadas inferiores aos limites para definir horizonte B
#' incipiente", within 200 cm (pp. 204-212). DISTINTO do
#' \code{carater_cambissolico} (Cap 14 Organossolos Folicos).
#'
#' Since v0.9.458 (audit D11, reading R23 a, decided by Hugo Rodrigues on 27
#' November 2026) the two are read from what the description records,
#' \code{weatherable_minerals_visible_pct} and
#' \code{rock_fragments_described_pct}, field observations, absent when not
#' recorded. The gravel fraction of the laboratory
#' (\code{coarse_fragments_pct}), of any material, is not read as rock
#' fragments. Every B layer counts, BA, Btg, Btn and Btf with them, the BC
#' and B/C not. Until v0.9.457 5 \% of gravel was enough, and a pattern of
#' the designations left out most B sub-horizons.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_weatherable_pct,min_rock_pct The limits (4 and 5 \%).
#' @param max_depth_cm Default 150 cm (200 for the Latossolos).
#' @param any_amount TRUE for the Latossolos: any amount above zero, the
#'        limits of the B incipiente being the upper ones.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, p 126; Cap 10; Cap 11.
#' @noRd
carater_cambissolico_arg <- function(pedon,
                                        min_weatherable_pct = 4,
                                        min_rock_pct = 5,
                                        max_depth_cm = 150,
                                        any_amount = FALSE,
                                        min_coarse_pct = NULL) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 5, p 126"
  if (!is.null(min_coarse_pct)) min_rock_pct <- min_coarse_pct
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  dm <- .desg_master(h$designation, site = pedon$site)
  b <- which(!is.na(parts$master) & grepl("^B", parts$master) &
               !grepl("^(BC|B/C)", dm) & !is.na(h$top_cm))
  if (!is.null(max_depth_cm)) b <- b[h$top_cm[b] < max_depth_cm]
  wm <- (h$weatherable_minerals_visible_pct %||% rep(NA_real_, nrow(h)))[b]
  rf <- (h$rock_fragments_described_pct %||% rep(NA_real_, nrow(h)))[b]
  ok <- if (isTRUE(any_amount))
          (!is.na(wm) & wm > 0 & wm < min_weatherable_pct) |
            (!is.na(rf) & rf > 0 & rf < min_rock_pct)
        else (!is.na(wm) & wm >= min_weatherable_pct) |
               (!is.na(rf) & rf >= min_rock_pct)
  passing <- b[ok]
  DiagnosticResult$new(
    name = "carater_cambissolico_arg", passed = length(passing) > 0L,
    layers = passing,
    evidence = list(b_layers = b, weatherable_minerals_visible_pct = wm,
                    rock_fragments_described_pct = rf,
                    max_depth_cm = max_depth_cm, any_amount = any_amount),
    missing = character(0),
    reference = ref
  )
}


#' Carater placico (SiBCS Cap 5; horizonte placico cementado por Fe/Mn)
#'
#' Camada cimentada por Fe/Mn (geralmente fina, 1-25 mm), detectada via
#' \code{cementation_class \%in\% \{"strongly", "indurated"\}} dentro
#' de \code{max_depth_cm}. Discrimina os Subgrupos placicos de
#' Argissolos PA (Cap 5).
#'
#' Implementacao v0.7.4 (aproximacao): \code{cementation_class} forte
#' ou indurada. SiBCS estrito requeria espessura minima e composicao
#' Fe/Mn confirmada. Refinamento planejado para v0.8.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, p 125.
#' @noRd
carater_placico <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  passing <- integer(0); missing <- character(0)
  strong_or_ind <- c("strongly", "indurated")
  for (i in seq_len(nrow(h))) {
    if (!is.null(max_depth_cm) && !is.na(h$top_cm[i]) &&
          h$top_cm[i] >= max_depth_cm) next
    # cementation is a field observation: not recorded, absent
    # (v0.9.445, audit G2/B21)
    cem <- h$cementation_class[i]
    if (is.na(cem)) next
    if (tolower(cem) %in% strong_or_ind) passing <- c(passing, i)
  }
  passed <- length(passing) > 0L
  DiagnosticResult$new(
    name = "carater_placico", passed = passed, layers = passing,
    evidence = list(max_depth_cm = max_depth_cm,
                      criterion = "cementation_class strongly/indurated"),
    missing = unique(missing),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 125"
  )
}


# ---- v0.7.4.B.3: Caracteres para Subgrupos de Argissolos PVA -----------
#
# 9 diagnosticos novos (todos para Subgrupos do Cap 5: PVA, parte de PV
# e PA tambem):
#
#   carater_espessarenico    textura arenosa 100-200 cm
#   carater_petroplintico    concrecionario/litoplintico nao diagnostico
#   carater_planossolico     caracter planico (B planico, or redoxico above the B + abrupta)
#   carater_nitossolico      B/A > 1.5 + policromia + cerosidade comum+
#   carater_leptico          contato litico em 50-100 cm
#   carater_leptofragmentario contato litico fragmentario em 50-100 cm
#   carater_saprolitico      Cr (brando) <= 100 cm + sem contato litico
#   carater_luvissolico      Ta (>= 20) + S (>= 5 cmolc/kg)
#   carater_chernossolico    A chernozemico + atividade argila >= 20
# -------------------------------------------------------------------------

#' Carater espessarenico (SiBCS Cap 5)
#'
#' Textura arenosa (clay\% < \code{max_clay_pct}) da superficie ate
#' boundary em [100, 200] cm. Variante "espessa" do
#' \code{carater_arenico}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_clay_pct Limite superior de \% argila (default 15).
#' @param min_depth_cm Profundidade minima do boundary (default 100).
#' @param max_depth_cm Profundidade maxima do boundary (default 200).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, pp 130-131.
#' @noRd
carater_espessarenico <- function(pedon,
                                     max_clay_pct = 15,
                                     min_depth_cm = 100,
                                     max_depth_cm = 200) {
  # v0.9.458 (audit E24): "ate uma profundidade maior que 100 cm"; until
  # v0.9.458 a boundary at 100 cm was espessarenico and arenico both
  res <- carater_arenico(pedon,
                            max_clay_pct = max_clay_pct,
                            min_depth_cm = min_depth_cm,
                            max_depth_cm = max_depth_cm,
                            lower_inclusive = FALSE)
  res$name <- "carater_espessarenico"
  res$reference <- "Embrapa (2018), SiBCS 5a ed., Cap 5, pp 130-131"
  res
}


#' Carater concrecionario (SiBCS Cap 1, p 34)
#'
#' Petroplintita na forma de nodulos ou concrecoes em um ou mais horizontes
#' dentro da secao de controle, em quantidade e/ou espessura insuficientes
#' para horizonte concrecionario; minimo de 5 \% por volume. New in v0.9.452
#' (audit B22, reading R15 a): no survey records the volume of
#' petroplinthite, and the character is read from what they do record, a
#' layer designated "cn" within \code{max_depth_cm}, or the site field
#' \code{petroplinthite_present} (the BDsolos "Presenca Petroplintita"). Not
#' recorded, absent (a field observation); a profile with the horizonte
#' concrecionario does not have the character.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @noRd
carater_concrecionario <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  ds <- .sibcs_desg_parts(h, site = pedon$site)
  in_sec <- !is.na(h$top_cm) & h$top_cm < max_depth_cm
  layers <- which(in_sec & !is.na(ds$suffix) & grepl("cn", ds$suffix))
  site_flag <- isTRUE(as.logical(pedon$site$petroplinthite_present %||% NA))
  hz <- horizonte_concrecionario(pedon)
  found <- length(layers) > 0L || site_flag
  passed <- found && !isTRUE(hz$passed)
  DiagnosticResult$new(
    name = "carater_concrecionario", passed = passed,
    layers = if (passed) layers else integer(0),
    evidence = list(cn_layers = layers, site_record = site_flag,
                    horizonte_concrecionario = hz,
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 34"
  )
}

#' Carater litoplintico (SiBCS Cap 1, p 36)
#'
#' Petroplintita na forma continua e consolidada em um ou mais horizontes
#' dentro da secao de controle, de espessura insuficiente para horizonte
#' litoplintico. New in v0.9.452 (audit B22): a layer of the iron-cemented
#' material that \code{petroplinthic()} reads (an iron pan, or plinthite
#' strongly cemented), or an F horizon, within \code{max_depth_cm}, in a
#' profile without the horizonte litoplintico. Not recorded, absent.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @noRd
carater_litoplintico <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  ds <- .sibcs_desg_parts(h, site = pedon$site)
  in_sec <- !is.na(h$top_cm) & h$top_cm < max_depth_cm
  run <- .petroplinthic_run(h, min_thickness = 0)
  layers <- which(in_sec & ((run$per_layer %in% TRUE) |
                              (!is.na(ds$master) & grepl("^F", ds$master))))
  hz <- horizonte_litoplintico(pedon)
  passed <- length(layers) > 0L && !isTRUE(hz$passed)
  DiagnosticResult$new(
    name = "carater_litoplintico", passed = passed,
    layers = if (passed) layers else integer(0),
    evidence = list(layers = layers, horizonte_litoplintico = hz,
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 36"
  )
}


#' Carater petroplintico (SiBCS Cap 5)
#'
#' Caracteres concrecionario e/ou litoplintico ou horizontes
#' concrecionario / litoplintico em posicao NAO diagnostica para
#' Plintossolos Petricos, dentro de \code{max_depth_cm} (default 150).
#' Discrimina os Subgrupos petroplinticos de Argissolos (Cap 5: PA, PVA,
#' PV).
#'
#' Implementacao: passa se \code{horizonte_concrecionario} OU
#' \code{horizonte_litoplintico} retornarem TRUE em ao menos
#' uma camada com top < max_depth_cm.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150 cm.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5; Cap 16
#'             (Plintossolos).
#' @noRd
carater_petroplintico <- function(pedon, max_depth_cm = 150) {
  conc <- horizonte_concrecionario(pedon)
  lito <- horizonte_litoplintico(pedon)
  # v0.9.452 (audit B22): "caracteres concrecionario e/ou litoplintico ou
  # horizontes concrecionario e/ou litoplintico" (pp. 121-136, 201-207)
  cc <- carater_concrecionario(pedon, max_depth_cm = max_depth_cm)
  cl <- carater_litoplintico(pedon, max_depth_cm = max_depth_cm)
  h <- pedon$horizons
  filter_layers <- function(layers) {
    if (length(layers) == 0L) return(integer(0))
    in_depth <- !is.na(h$top_cm[layers]) &
                  h$top_cm[layers] < max_depth_cm
    layers[in_depth]
  }
  conc_layers <- filter_layers(conc$layers)
  lito_layers <- filter_layers(lito$layers)
  passing <- unique(c(conc_layers, lito_layers, cc$layers, cl$layers))
  passed <- length(passing) > 0L || isTRUE(cc$passed) || isTRUE(cl$passed)
  DiagnosticResult$new(
    name = "carater_petroplintico", passed = passed,
    layers = passing,
    evidence = list(concrecionario = conc, litoplintico = lito,
                      carater_concrecionario = cc,
                      carater_litoplintico = cl,
                      conc_layers_filtered = conc_layers,
                      lito_layers_filtered = lito_layers,
                      max_depth_cm = max_depth_cm),
    missing = unique(c(conc$missing %||% character(0),
                          lito$missing %||% character(0))),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5; Cap 16"
  )
}


#' Carater planossolico (SiBCS Cap 5)
#'
#' Horizonte B planico em posicao nao diagnostica para Planossolos, ou
#' caracter planico. Discrimina os Subgrupos planossolicos.
#'
#' The caracter planico (Cap 1, p. 36) is a dense horizon with slow
#' permeability and greyish or reduction colours that does not meet the B
#' planico, or "solos com carater redoxico acima do horizonte B conjugado com
#' mudanca textural abrupta". Since v0.9.452 (audit B11) the second path is
#' the text's: the caracter redoxico in a layer above the first B, and the
#' abrupt textural change, three-valued. Until v0.9.450 it was the abrupt
#' change with the caracter sodico.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima (default 150).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5; Cap 1, p 36;
#'             Cap 15 (Planossolos).
#' @noRd
carater_planossolico <- function(pedon, max_depth_cm = 150, b_planico = TRUE) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 5; Cap 1, p 36"
  # v0.9.458 (audit E19): in a Gleissolo a B planico cannot lie within 150 cm
  # (p. 175), and the planossolicos read the caracter planico alone
  bp  <- if (isTRUE(b_planico)) B_planico(pedon)
         else DiagnosticResult$new(name = "B_planico", passed = FALSE,
                                   layers = integer(0), evidence = list(),
                                   missing = character(0), reference = ref)
  if (isTRUE(bp$passed)) {
    in_depth <- !is.na(h$top_cm[bp$layers]) &
                  h$top_cm[bp$layers] < max_depth_cm
    bp_layers <- bp$layers[in_depth]
    if (length(bp_layers) > 0L) {
      return(DiagnosticResult$new(
        name = "carater_planossolico", passed = TRUE, layers = bp_layers,
        evidence = list(B_planico = bp, max_depth_cm = max_depth_cm),
        missing = character(0),
        reference = ref
      ))
    }
  }
  abr <- mudanca_textural_abrupta(pedon)
  rx <- carater_redoxico(pedon, max_top_cm = max_depth_cm)
  fb <- .mudanca_abrupta_a_b(h, site = pedon$site)$first_b
  above <- if (is.na(fb)) integer(0)
           else which(!is.na(h$top_cm) & h$top_cm < h$top_cm[fb])
  sec <- rx$evidence$layers_in_section
  hold <- rx$evidence$holds[sec %in% above]
  redox_above <- if (any(hold %in% TRUE)) TRUE
                 else if (anyNA(hold)) NA else FALSE
  second <- .and3(abr$passed, redox_above)
  # a B planico left undecided leaves the character undecided where the
  # second path does not hold (G1)
  passed <- .usda_or3(if (is.na(bp$passed)) NA else FALSE, second)
  DiagnosticResult$new(
    name = "carater_planossolico", passed = passed,
    layers = if (isTRUE(passed))
      sec[sec %in% above][which(hold)] else integer(0),
    evidence = list(B_planico = bp, second_path = second,
                      mudanca_textural_abrupta = abr,
                      carater_redoxico = rx,
                      redoxico_above_b = redox_above,
                      max_depth_cm = max_depth_cm),
    missing = if (is.na(passed))
      unique(c(bp$missing %||% character(0), abr$missing %||% character(0),
               rx$missing %||% character(0)))
      else character(0),
    reference = ref
  )
}


#' Carater nitossolico (SiBCS Cap 5)
#'
#' Solos com morfologia (estrutura e cerosidade) semelhante aos
#' Nitossolos, mas diferindo por apresentar relacao textural B/A
#' \eqn{>} 1,5 OU policromia (multiplas matizes Munsell em horizontes
#' B) dentro de \code{max_depth_cm} cm. Discrimina os Subgrupos
#' nitossolicos de Argissolos (Cap 5: PV, PVA).
#'
#' Implementacao v0.7.4 (aproximacao):
#' \itemize{
#'   \item \code{\link{cerosidade}} \eqn{\ge} comum + moderada, AND
#'   \item Razao textural B/A > \code{max_b_a_ratio} (default 1.5),
#'         OR policromia (\eqn{\ge} 2 matizes distintos em B).
#' }
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_b_a_ratio Razao maxima B/A para Nitossolos (default 1.5);
#'        Argissolos nitossolicos tem ratio > 1.5.
#' @param max_depth_cm Profundidade maxima do B avaliado (default 150).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, pp 129-131; Cap 13.
#' @noRd
carater_nitossolico <- function(pedon,
                                   max_b_a_ratio = 1.5,
                                   max_depth_cm  = 150) {
  cer <- cerosidade(pedon, min_amount = "common", min_strength = "moderate")
  if (!isTRUE(cer$passed)) {
    return(DiagnosticResult$new(
      name = "carater_nitossolico", passed = FALSE, layers = integer(0),
      evidence = list(cerosidade = cer, reason = "cerosidade < comum/moderada"),
      missing = cer$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  h <- pedon$horizons
  a_layers <- which(!is.na(h$designation) & grepl("^A", .desg_master(h$designation, site = pedon$site)) &
                       !grepl("^B", .desg_master(h$designation, site = pedon$site)))
  b_layers <- which(!is.na(h$designation) & grepl("^B", .desg_master(h$designation, site = pedon$site)))
  if (!is.null(max_depth_cm) && length(b_layers) > 0L) {
    b_layers <- b_layers[!is.na(h$top_cm[b_layers]) &
                             h$top_cm[b_layers] < max_depth_cm]
  }
  ratio <- if (length(a_layers) > 0L && length(b_layers) > 0L)
             mean(h$clay_pct[b_layers], na.rm = TRUE) /
               mean(h$clay_pct[a_layers], na.rm = TRUE)
           else NA_real_
  ratio_ok <- !is.na(ratio) && .limit_gt(ratio, max_b_a_ratio)  # v0.9.529
  hues <- unique(h$munsell_hue_moist[b_layers])
  hues <- hues[!is.na(hues)]
  policromia_ok <- length(hues) >= 2L
  differs <- isTRUE(ratio_ok) || isTRUE(policromia_ok)
  # v0.9.458 (audit D20, reading R25 a, decided by Hugo Rodrigues on 27
  # November 2026): "morfologia (estrutura e cerosidade) semelhante aos
  # Nitossolos" (pp. 129-138): the structure of the B nitico too, blocks or
  # prisms of moderate or strong grade in a B layer, as B_nitico() reads it,
  # undecided where the type or the grade is not recorded. Until v0.9.457
  # the structure was not read.
  struct <- .sibcs_nitic_structure3(h, b_layers)
  passed <- if (!differs) FALSE else struct
  DiagnosticResult$new(
    name = "carater_nitossolico", passed = passed,
    layers = if (isTRUE(passed)) b_layers else integer(0),
    evidence = list(cerosidade = cer, nitic_structure = struct,
                      a_layers = a_layers, b_layers = b_layers,
                      b_a_ratio = ratio, ratio_ok = ratio_ok,
                      hues_in_b = hues, policromia_ok = policromia_ok,
                      max_b_a_ratio = max_b_a_ratio,
                      max_depth_cm = max_depth_cm),
    missing = if (is.na(passed)) c("structure_type", "structure_grade") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, pp 129-131"
  )
}

# The structure of the B nitico (Cap 2, p. 62 c) in layers L: blocks or prisms
# (polyhedral with them) of moderate or strong grade. TRUE when a layer has
# both recorded; NA when a layer could have them, its type or its grade not
# recorded; FALSE otherwise (v0.9.458).
.sibcs_nitic_structure3 <- function(h, L) {
  if (length(L) == 0L) return(FALSE)
  st <- .field_term(h$structure_type[L])
  type_match <- !is.na(st) &
    grepl("blocks|block|blocos|bloco|prismatic|prismatica|polyhedral|polyedric|poliedric", st)
  type_known <- !.field_unrecorded(h$structure_type[L])
  gr <- .field_grade_class(h$structure_grade[L])
  if (any(type_match & gr %in% 2:3)) TRUE
  else if (any((type_match | !type_known) & (is.na(gr) | gr %in% 2:3))) NA
  else FALSE
}


#' Carater leptico (SiBCS Cap 5; contato litico em 50-100 cm)
#'
#' Solos com contato litico (\code{contato_litico}) a profundidade
#' entre 50 e 100 cm. Discrimina os Subgrupos lepticos de Argissolos
#' (Cap 5: PA, PV, PVA).
#'
#' Implementacao: chama \code{contato_litico(pedon)} sem bound, depois
#' filtra layers para top em [\code{min_depth_cm}, \code{max_depth_cm}].
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_depth_cm Default 50.
#' @param max_depth_cm Default 100.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, pp 127, 132.
#' @noRd
carater_leptico <- function(pedon,
                              min_depth_cm = 50,
                              max_depth_cm = 100) {
  res <- contato_litico(pedon)
  layers <- res$layers
  h <- pedon$horizons
  if (length(layers) > 0L) {
    # v0.9.458 (audit D22): "a uma profundidade maior que 50 cm e menor ou
    # igual a 100 cm"; a contact at 50 cm is a litico
    in_window <- !is.na(h$top_cm[layers]) &
                   h$top_cm[layers] > min_depth_cm &
                   h$top_cm[layers] <= max_depth_cm
    layers <- layers[in_window]
  }
  passed <- length(layers) > 0L
  DiagnosticResult$new(
    name = "carater_leptico", passed = passed, layers = layers,
    evidence = list(contato_litico = res,
                      min_depth_cm = min_depth_cm,
                      max_depth_cm = max_depth_cm),
    missing = res$missing %||% character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, pp 127, 132"
  )
}


#' Carater leptofragmentario (SiBCS Cap 5; Cr / fragmentary 50-100 cm)
#'
#' Solos com contato litico fragmentario (Cr / Crf) a profundidade
#' entre 50 e 100 cm. Discrimina os Subgrupos leptofragmentarios de
#' Argissolos (Cap 5: PA, PV, PVA).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_depth_cm Default 50.
#' @param max_depth_cm Default 100.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, pp 127, 132.
#' @noRd
carater_leptofragmentario <- function(pedon,
                                         min_depth_cm = 50,
                                         max_depth_cm = 100) {
  res <- contato_litico_fragmentario(pedon)
  layers <- res$layers
  h <- pedon$horizons
  if (length(layers) > 0L) {
    # v0.9.458 (audit D22): "a uma profundidade maior que 50 cm e menor ou
    # igual a 100 cm"; a contact at 50 cm is a litico
    in_window <- !is.na(h$top_cm[layers]) &
                   h$top_cm[layers] > min_depth_cm &
                   h$top_cm[layers] <= max_depth_cm
    layers <- layers[in_window]
  }
  passed <- length(layers) > 0L
  DiagnosticResult$new(
    name = "carater_leptofragmentario", passed = passed, layers = layers,
    evidence = list(contato_litico_fragmentario = res,
                      min_depth_cm = min_depth_cm,
                      max_depth_cm = max_depth_cm),
    missing = res$missing %||% character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, pp 127, 132"
  )
}


#' Carater saprolitico (SiBCS Cap 5)
#'
#' Solos com horizonte Cr (brando) e ausencia de contato litico ou
#' litico fragmentario, todos dentro de \code{max_depth_cm} (default
#' 100 cm). Discrimina os Subgrupos saproliticos de Argissolos
#' (Cap 5: PA, PV).
#'
#' Implementacao: requer (a) designation pattern \code{Cr}/\code{Crf}
#' (sem \code{R} continuo) em camada com \code{top < max_depth_cm}, e
#' (b) \code{contato_litico}\code{(pedon)} retorna FALSE.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 100.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, pp 122, 132.
#' @noRd
carater_saprolitico <- function(pedon, max_depth_cm = 100) {
  h <- pedon$horizons
  # Detecta R (rocha continua, NAO Cr/Crf brando) explicitamente para
  # evitar falso positivo do helper continuous_rock que pode casar Cr.
  r_layers <- which(!is.na(h$designation) &
                       grepl("^R$|^R[^/]|^R$", .desg_master(h$designation, site = pedon$site)) &
                       !grepl("^Cr", .desg_master(h$designation, site = pedon$site)))
  if (length(r_layers) > 0L) {
    r_layers <- r_layers[!is.na(h$top_cm[r_layers]) &
                            h$top_cm[r_layers] < max_depth_cm]
    if (length(r_layers) > 0L) {
      return(DiagnosticResult$new(
        name = "carater_saprolitico", passed = FALSE, layers = integer(0),
        evidence = list(R_layers = r_layers,
                          reason = "perfil tem contato litico R dentro de max_depth_cm"),
        missing = character(0),
        reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, pp 122, 132"
      ))
    }
  }
  cr_layers <- which(!is.na(h$designation) &
                       grepl("^Cr|^Crf", .desg_master(h$designation, site = pedon$site)))
  if (length(cr_layers) > 0L) {
    cr_layers <- cr_layers[!is.na(h$top_cm[cr_layers]) &
                              h$top_cm[cr_layers] < max_depth_cm]
  }
  passed <- length(cr_layers) > 0L
  DiagnosticResult$new(
    name = "carater_saprolitico", passed = passed, layers = cr_layers,
    evidence = list(cr_layers = cr_layers,
                      max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, pp 122, 132"
  )
}


#' Carater luvissolico (SiBCS Cap 5; Ta + S alta)
#'
#' Solos com atividade da argila \eqn{\ge} \code{min_ta} (default 20
#' cmolc/kg argila) E soma de bases (S) \eqn{\ge} \code{min_s} (default
#' 5 cmolc/kg solo), ambos na maior parte dos primeiros 100 cm do
#' horizonte B. Discrimina os Subgrupos luvissolicos de Argissolos
#' (Cap 5: PV, PVA).
#'
#' Note: o threshold de Ta para "luvissolico" e 20 (vs 27 para
#' \code{atividade_argila_alta} canonico). S = Ca + Mg + K + Na trocaveis.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_ta Threshold de atividade da argila em cmolc/kg argila
#'        (default 20).
#' @param min_s Threshold de S em cmolc/kg solo (default 5).
#' @param max_depth_cm Profundidade maxima de B avaliado (default 100).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, p 134; Cap 11
#'             (Luvissolos).
#' @noRd
carater_luvissolico <- function(pedon,
                                   min_ta       = 20,
                                   min_s        = 5,
                                   max_depth_cm = 100) {
  # v0.9.458 (audit D18): "ambos na maior parte dos primeiros 100 cm do
  # horizonte B (inclusive BA)" (pp. 134, 138), by thickness among the layers
  # where both are known; until v0.9.457 one B layer was enough
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 5, p 134"
  sec <- .sibcs_b_first_100(h, depth_cm = max_depth_cm, site = pedon$site)
  if (is.null(sec))
    return(DiagnosticResult$new(
      name = "carater_luvissolico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "no B horizons"),
      missing = character(0), reference = ref))
  details <- list()
  holds <- vapply(sec$layers, function(i) {
    cec <- h$cec_cmol[i]; clay <- h$clay_pct[i]
    ta <- if (!is.na(cec) && !is.na(clay) && clay > 0) cec * 100 / clay else NA_real_
    s_total <- .sibcs_sum_bases(h, i)$value
    out <- .and3(if (is.na(ta)) NA else .limit_ge(ta, min_ta),  # v0.9.530
                 if (is.na(s_total)) NA else s_total >= min_s)
    details[[as.character(i)]] <<- list(idx = i, ta_cmolc_per_kg_clay = ta,
                                        s_cmol = s_total, passed = out)
    out
  }, NA)
  mp <- .sibcs_maior_parte(sec, holds)
  DiagnosticResult$new(
    name = "carater_luvissolico", passed = mp$passed,
    layers = sec$layers[which(holds)],
    evidence = list(layers = details, section = sec, min_ta = min_ta,
                    min_s = min_s, max_depth_cm = max_depth_cm,
                    thickness_holding_cm = mp$holding_cm,
                    thickness_known_cm = mp$known_cm),
    missing = if (is.na(mp$passed))
      c("cec_cmol", "clay_pct", "ca_cmol", "mg_cmol", "k_cmol", "na_cmol")
      else character(0),
    reference = ref
  )
}


#' Carater chernossolico (SiBCS Cap 5; A chernozemico + Ta alta)
#'
#' Solos com horizonte A chernozemico
#' (\code{horizonte_A_chernozemico}) E atividade da argila
#' \eqn{\ge} \code{min_ta} (default 20 cmolc/kg argila) na maior parte
#' dos primeiros 100 cm do B (inclusive BA). Discrimina os Subgrupos
#' chernossolicos de Argissolos (Cap 5: PV, PVA).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_ta Threshold de atividade da argila (default 20).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5, p 134; Cap 7
#'             (Chernossolos).
#' @noRd
carater_chernossolico <- function(pedon, min_ta = 20) {
  ach <- horizonte_A_chernozemico(pedon)
  if (!isTRUE(ach$passed)) {
    return(DiagnosticResult$new(
      name = "carater_chernossolico", passed = FALSE, layers = integer(0),
      evidence = list(A_chernozemico = ach,
                        reason = "A chernozemico nao passa"),
      missing = ach$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 134"
    ))
  }
  ta_res <- atividade_argila_alta(pedon, min_ta = min_ta)
  passed <- isTRUE(ta_res$passed)
  DiagnosticResult$new(
    name = "carater_chernossolico", passed = passed,
    layers = if (passed) ta_res$layers else integer(0),
    evidence = list(A_chernozemico = ach, atividade_argila = ta_res,
                      min_ta = min_ta),
    missing = unique(c(ach$missing %||% character(0),
                          ta_res$missing %||% character(0))),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 134"
  )
}


# ---- Carater arenico (Cap 5; textura arenosa 50-100 cm) ------------------

#' Carater arenico (SiBCS Cap 5)
#'
#' Solos com textura arenosa (clay\% < \code{max_clay_pct}, default
#' 15\%) desde a superficie ate uma profundidade entre
#' \code{min_depth_cm} e \code{max_depth_cm} (default 50-100 cm).
#' Discrimina os Subgrupos arenicos de Argissolos (Cap 5: PAC, PA,
#' PV, PVA) e Neossolos (Cap 12).
#'
#' Implementacao: ordena horizontes por \code{top_cm}, identifica o
#' PRIMEIRO horizonte com \code{clay_pct >= max_clay_pct}, e verifica
#' que (a) todos os horizontes acima desse boundary sao arenosos
#' (sem camada argilosa intercalada acima) e (b) o boundary
#' (\code{top_cm}) cai no intervalo \code{[min_depth_cm,
#' max_depth_cm]}.
#'
#' Para "espessarenicos" (boundary 100-200 cm), use
#' \code{carater_espessarenico} (planejado v0.7.4.B.3).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_clay_pct Limite superior de \% argila para "arenoso"
#'        (default 15 = areia / areia franca).
#' @param min_depth_cm Profundidade minima do boundary (default 50).
#' @param max_depth_cm Profundidade maxima do boundary (default 100).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5 (Argissolos),
#'             pp 120-138.
#' @noRd
carater_arenico <- function(pedon,
                              max_clay_pct = 15,
                              min_depth_cm = 50,
                              max_depth_cm = 100,
                              lower_inclusive = TRUE) {
  h <- pedon$horizons
  if (nrow(h) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_arenico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "empty horizons"), missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  if (all(is.na(h$clay_pct))) {
    return(DiagnosticResult$new(
      name = "carater_arenico", passed = NA, layers = integer(0),
      evidence = list(reason = "all clay_pct NA"),
      missing = "clay_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  ord <- order(h$top_cm)
  ordered_clay <- h$clay_pct[ord]
  ordered_top  <- h$top_cm[ord]
  # Identify first clearly non-sandy layer (clay >= max_clay_pct).
  non_sandy_seq <- !is.na(ordered_clay) & ordered_clay >= max_clay_pct
  if (!any(non_sandy_seq)) {
    return(DiagnosticResult$new(
      name = "carater_arenico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "profile sem camada argilosa identificavel"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  first_idx <- which(non_sandy_seq)[1]
  # Verify all layers above first non-sandy are sandy (sem clay intercalada).
  if (first_idx > 1L) {
    above_clay <- ordered_clay[seq_len(first_idx - 1L)]
    if (any(!is.na(above_clay) & above_clay >= max_clay_pct)) {
      return(DiagnosticResult$new(
        name = "carater_arenico", passed = FALSE, layers = integer(0),
        evidence = list(reason = "camada argilosa intercalada acima do boundary"),
        missing = character(0),
        reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
      ))
    }
  }
  boundary_top <- ordered_top[first_idx]
  passed <- !is.na(boundary_top) &&
              (if (lower_inclusive) boundary_top >= min_depth_cm
               else boundary_top > min_depth_cm) &&
              boundary_top <= max_depth_cm
  DiagnosticResult$new(
    name = "carater_arenico", passed = passed,
    layers = if (passed) ord[seq_len(first_idx - 1L)] else integer(0),
    evidence = list(boundary_top_cm = boundary_top,
                      first_non_sandy_idx = ord[first_idx],
                      ordered_clay_pct = ordered_clay,
                      min_depth_cm = min_depth_cm,
                      max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
  )
}


# ---- Carater durico (Cap 1; cimentacao parcial por silica) ---------------

# The master horizon and the lowercase suffixes of each designation, as
# .desg_master() reads it (the discontinuity prefix and the numbers left
# out): "IIB3tsam" is "B" and "tsam". NA for a designation that is a word of
# the field sheet ("Camada", "2a camada", "Tradagem").
.sibcs_desg_parts <- function(h, site = NULL) {
  raw <- as.character(h$designation)
  dm <- .desg_master(h$designation, site = site)
  word <- is.na(raw) | is.na(dm) |
    grepl("camada|cam\\.|tradagem", raw, ignore.case = TRUE)
  master <- ifelse(word, NA_character_, sub("^([A-Z]+(/[A-Z]+)?).*$", "\\1", dm))
  suffix <- ifelse(word, NA_character_,
                   gsub("[^a-z]", "", substring(dm, nchar(master) + 1L)))
  list(master = master, suffix = suffix)
}

#' Carater durico (SiBCS Cap 1, pp 34-35)
#'
#' Cimentacao forte em um ou mais horizontes dentro da secao de controle,
#' incluindo duripa, ortstein, placico e outros horizontes com cimentacao
#' forte que nao sejam litoplintico, concrecionario ou petrocalcico.
#' Discrimina os subgrupos duricos (Argissolos Acinzentados, Espodossolos,
#' Latossolos).
#'
#' Since v0.9.452 (audit B14) the character is the strong cementation of the
#' text: a cementation class strong or indurated, a layer whose designation
#' carries the "m" of a cemented horizon (Bsm, Bhm, Cqm), a duripa or a
#' caracter placico, within \code{max_depth_cm}. The "m" of a petrocalcico
#' (km), of a concrecionario (cm) or of plinthite (fm), and an F horizon, are
#' not read. The cementation is a field observation, absent where not
#' recorded. Until v0.9.450 a weak or moderate cementation passed and a
#' strong one did not, and any silica nodule (\code{duripan_pct} above 0)
#' was enough.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima onde camadas qualificam
#'        (default 150, conforme SiBCS Cap 5: "dentro de 150 cm").
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, pp 34-35.
#' @noRd
carater_durico <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, pp. 34-35"
  in_sec <- is.na(h$top_cm) | h$top_cm < max_depth_cm
  cem <- .field_term(h$cementation_class %||% rep(NA_character_, nrow(h)))
  by_class <- in_sec & !is.na(cem) & grepl("strong|indurat|fort|extrem", cem)
  ds <- .sibcs_desg_parts(h, site = pedon$site)
  by_desg <- in_sec & !is.na(ds$master) & !grepl("^(R|F)", ds$master) &
    grepl("m", ds$suffix) & !grepl("km|cm|fm|mk|mc|mf", ds$suffix)
  dur <- duripa(pedon)
  plac <- carater_placico(pedon, max_depth_cm = max_depth_cm)
  dur_l <- dur$layers[!is.na(h$top_cm[dur$layers]) &
                        h$top_cm[dur$layers] < max_depth_cm]
  layers <- sort(unique(c(which(by_class), which(by_desg), dur_l,
                          if (isTRUE(plac$passed)) plac$layers)))
  DiagnosticResult$new(
    name = "carater_durico", passed = length(layers) > 0L, layers = layers,
    evidence = list(cementation_layers = which(by_class),
                    designation_layers = which(by_desg),
                    duripa = dur, placico = plac,
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = ref
  )
}


# ---- Carater latossolico (Cap 5; B latossolico abaixo do B textural) -----

#' Carater latossolico (SiBCS Cap 5)
#'
#' Solos com horizonte B latossolico (\code{\link{B_latossolico}}) abaixo
#' do horizonte B textural (\code{\link{B_textural}}), dentro de
#' \code{max_depth_cm} (default 150 cm). Discrimina os Subgrupos
#' latossolicos de Argissolos (Cap 5: PAC, PA, PV, PVA) -- transicao
#' entre Argissolo e Latossolo dentro do mesmo perfil.
#'
#' Implementacao: requer (1) \code{B_textural()} passa e (2) um
#' B latossolico abaixo dele, dentro de \code{max_depth_cm}.
#'
#' v0.9.241: the B textural is tested by the items of the book, and its
#' evidence lies in the upper sub-horizons of the B (the control section of
#' the relacao textural, the layers with the cerosidade of item i). The
#' B latossolico is looked for in the sub-horizons below those, with the
#' requirements of \code{\link{B_latossolico}}: texture, cation exchange
#' capacity, cerosidade at most few and weak, 50 cm of adjoining layers.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima do B latossolico (default 150).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5 (Argissolos),
#'             pp 121-138.
#' @noRd
carater_latossolico <- function(pedon, max_depth_cm = 150) {
  bt <- B_textural(pedon)
  if (!isTRUE(bt$passed)) {
    return(DiagnosticResult$new(
      name = "carater_latossolico", passed = FALSE, layers = integer(0),
      evidence = list(B_textural = bt,
                        reason = "B textural nao passa"),
      missing = bt$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  # the sub-horizons of the B textural that carry its evidence; all of its
  # layers when the test gives no such list (a profile with no designation)
  bt_upper <- bt$evidence$upper_layers %||% bt$layers
  if (length(bt_upper) == 0L) bt_upper <- bt$layers
  bl <- .b_latossolico_core(pedon, min_thickness = 50, max_cec_per_clay = 17,
                             not_latossolic = bt_upper, B_textural = bt)
  if (!isTRUE(bl$passed)) {
    return(DiagnosticResult$new(
      name = "carater_latossolico", passed = FALSE, layers = integer(0),
      evidence = list(B_textural = bt, B_latossolico = bl,
                        reason = "B latossolico nao passa"),
      missing = bl$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  h <- pedon$horizons
  bt_tops <- h$top_cm[bt_upper]
  if (all(is.na(bt_tops))) {
    return(DiagnosticResult$new(
      name = "carater_latossolico", passed = NA, layers = integer(0),
      evidence = list(B_textural = bt, B_latossolico = bl),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
    ))
  }
  bt_max_top <- max(bt_tops, na.rm = TRUE)
  bl_below <- bl$layers[!is.na(h$top_cm[bl$layers]) &
                          h$top_cm[bl$layers] > bt_max_top &
                          h$top_cm[bl$layers] < max_depth_cm]
  passed <- length(bl_below) > 0L
  DiagnosticResult$new(
    name = "carater_latossolico", passed = passed,
    layers = bl_below,
    evidence = list(B_textural = bt, B_latossolico = bl,
                      bt_max_top = bt_max_top,
                      bl_below = bl_below,
                      max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5"
  )
}


# ---- v0.9.458: the intergrades of the six orders of audit D ---------------

#' Latossolos argissolicos (SiBCS Cap 10, pp. 201-212)
#'
#' "Solos com relacao textural B/A igual ou maior que 1,4, e/ou que
#' apresentam, em alguma parte do horizonte B (exclusive BA), estrutura em
#' blocos moderada e cerosidade pouca e fraca dentro de 200 cm". Since
#' v0.9.458 (audit D6, reading R24 a, decided by Hugo Rodrigues on 27
#' November 2026) the "e/ou" of the text: the ratio by the means of item (h)
#' of the B textural, or the morphology in a B layer (BA left out) that
#' begins within 200 cm. Until v0.9.457 the subgroups called the caracter
#' argiluvico, which asks for prismatic or blocky structure with the ratio.
#' Three-valued: undecided when neither holds and the ratio or the
#' morphology cannot be told.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_ratio,max_depth_cm The limits (1.4, 200 cm).
#' @noRd
carater_argissolico_lat <- function(pedon, min_ratio = 1.4, max_depth_cm = 200) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 10, pp 201-212"
  rt <- suppressWarnings(test_ratio_textural_sibcs(h, site = pedon$site))
  ratio <- rt$details$ratio %||% NA_real_
  r_ok <- if (length(ratio) == 1L && !is.na(ratio)) .limit_ge(ratio, min_ratio)  # v0.9.529
          else if ("clay_pct" %in% (rt$missing %||% character(0))) NA
          else FALSE
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  dm <- .desg_master(h$designation, site = pedon$site)
  b <- which(!is.na(parts$master) & grepl("^B", parts$master) &
               !grepl("^(BA|B/A)", dm) & !is.na(h$top_cm) & h$top_cm < max_depth_cm)
  st <- .field_term(h$structure_type[b])
  blocky <- !is.na(st) & grepl("bloc|block", st)
  gr <- .field_grade_class(h$structure_grade[b])
  fa <- .clay_films_class(.field_term(h$clay_films_amount[b]))
  fs <- .field_grade_class(h$clay_films_strength[b])
  m <- vapply(seq_along(b), function(k) {
    s1 <- if (.field_unrecorded(h$structure_type[b[k]])) NA else blocky[k]
    s2 <- if (is.na(gr[k])) NA else gr[k] == 2L
    c1 <- if (is.na(fa[k])) NA else fa[k] %in% 1:2
    c2 <- if (is.na(fs[k])) NA else fs[k] == 1L
    .and3(s1, s2, c1, c2)
  }, NA)
  m_ok <- if (!length(b)) FALSE else if (any(m %in% TRUE)) TRUE
          else if (any(is.na(m))) NA else FALSE
  passed <- .usda_or3(r_ok, m_ok)
  DiagnosticResult$new(
    name = "carater_argissolico_lat", passed = passed,
    layers = if (isTRUE(m_ok)) b[which(m)] else integer(0),
    evidence = list(ratio = ratio, ratio_ok = r_ok, b_layers = b,
                    morphology = m, morphology_ok = m_ok),
    missing = if (is.na(passed))
      c("clay_pct", "structure_type", "structure_grade", "clay_films_amount",
        "clay_films_strength") else character(0),
    reference = ref
  )
}

#' Cambissolos latossolicos (SiBCS Cap 6, pp. 144-155)
#'
#' "B incipiente com caracteristicas morfologicas similares as do B
#' latossolico, porem com espessura ou uma ou mais caracteristicas fisicas,
#' quimicas ou mineralogicas que nao atendem aos requisitos para horizonte B
#' latossolico, dentro de 150 cm". Since v0.9.458 (audit D8, reading R22 a,
#' decided by Hugo Rodrigues on 27 November 2026) the characteristic read is
#' the clay activity: a B with the other requirements of the B latossolico,
#' 50 cm thick, whose CEC is 17 to under 27 cmolc/kg of clay, beginning
#' within 150 cm. Until v0.9.457 the subgroups called the test of the
#' Argissolos (a B latossolico below a B textural), which a Cambissolo
#' cannot meet.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150.
#' @noRd
carater_latossolico_camb <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  bl <- .b_latossolico_core(pedon, min_thickness = 50, max_cec_per_clay = 27)
  cec_clay <- ifelse(!is.na(h$clay_pct) & h$clay_pct > 0,
                     h$cec_cmol * 100 / h$clay_pct, NA_real_)
  L <- bl$layers[!is.na(h$top_cm[bl$layers]) & h$top_cm[bl$layers] < max_depth_cm &
                   !is.na(cec_clay[bl$layers]) & .limit_ge(cec_clay[bl$layers], 17)]  # v0.9.530
  passed <- if (length(L)) TRUE else if (is.na(bl$passed)) NA else FALSE
  DiagnosticResult$new(
    name = "carater_latossolico_camb", passed = passed, layers = L,
    evidence = list(B_latossolico_core = bl, cec_per_clay = cec_clay[bl$layers]),
    missing = if (is.na(passed)) bl$missing %||% character(0) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 6, pp 144-155"
  )
}

#' Nitossolos latossolicos (SiBCS Cap 13, pp. 239-242): "horizonte B
#' latossolico abaixo do horizonte B nitico dentro de 150 cm". Since v0.9.458
#' (audit D9) the B nitico is the horizon above; until v0.9.457 the
#' subgroups called the test of the Argissolos, a B latossolico below a B
#' textural.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150.
#' @noRd
carater_latossolico_nito <- function(pedon, max_depth_cm = 150) {
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 13, pp 239-242"
  bn <- B_nitico(pedon)
  if (!isTRUE(bn$passed) || length(bn$layers) == 0L)
    return(DiagnosticResult$new(
      name = "carater_latossolico_nito", passed = if (is.na(bn$passed)) NA else FALSE,
      layers = integer(0), evidence = list(B_nitico = bn),
      missing = bn$missing %||% character(0), reference = ref))
  h <- pedon$horizons
  bl <- .b_latossolico_core(pedon, min_thickness = 50, max_cec_per_clay = 17,
                            not_latossolic = bn$layers)
  bn_top <- max(h$top_cm[bn$layers], na.rm = TRUE)
  L <- bl$layers[!is.na(h$top_cm[bl$layers]) & h$top_cm[bl$layers] > bn_top &
                   h$top_cm[bl$layers] < max_depth_cm]
  passed <- if (length(L)) TRUE else if (is.na(bl$passed)) NA else FALSE
  DiagnosticResult$new(
    name = "carater_latossolico_nito", passed = passed, layers = L,
    evidence = list(B_nitico = bn, B_latossolico_core = bl),
    missing = if (is.na(passed)) bl$missing %||% character(0) else character(0),
    reference = ref
  )
}

#' Plintossolicos (SiBCS Cap 5, 6, 10, 11, 13): "carater plintico ou
#' horizonte plintico em posicao nao diagnostica para Plintossolos dentro de
#' 150 cm" (200 cm in the Latossolos). Since v0.9.458 (audit D14, D15) the
#' horizonte plintico counts with the character, within the depth of the
#' class; until v0.9.457 the subgroups called the caracter plintico alone,
#' at any depth.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150.
#' @noRd
carater_plintossolico <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  cp <- carater_plintico(pedon)
  hp <- horizonte_plintico(pedon)
  in_depth <- function(L) L[!is.na(h$top_cm[L]) & h$top_cm[L] < max_depth_cm]
  c_ok <- length(in_depth(cp$layers)) > 0L
  h_ok <- if (isTRUE(hp$passed)) length(in_depth(hp$layers)) > 0L else hp$passed
  passed <- .usda_or3(c_ok, h_ok)
  DiagnosticResult$new(
    name = "carater_plintossolico", passed = passed,
    layers = unique(c(in_depth(cp$layers), if (isTRUE(hp$passed)) in_depth(hp$layers))),
    evidence = list(carater_plintico = cp, horizonte_plintico = hp,
                    max_depth_cm = max_depth_cm),
    missing = if (is.na(passed)) hp$missing %||% character(0) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 121"
  )
}


# ---- v0.9.458: the subgroups of the seven orders of audit E ----------------

# The layers of a passing diagnostic that begin within max_depth_cm; the
# result TRUE / FALSE / NA as the diagnostic's.
.sibcs_within <- function(pedon, r, max_depth_cm) {
  h <- pedon$horizons
  if (!isTRUE(r$passed)) return(list(passed = r$passed, layers = integer(0)))
  L <- r$layers[!is.na(h$top_cm[r$layers]) & h$top_cm[r$layers] < max_depth_cm]
  list(passed = length(L) > 0L, layers = L)
}

#' Gleissolos cambissolicos (SiBCS Cap 9, pp. 180-194): "horizonte B
#' incipiente coincidente com horizonte glei dentro de 150 cm". New in
#' v0.9.458 (audit E9, reading R27 a, decided by Hugo Rodrigues on 27
#' November 2026): a B layer of the horizonte glei, not of a B textural or a
#' B espodico (no t, h or s in its suffixes), beginning within 150 cm, 10 cm
#' thick or more in all. B_incipiente() leaves out the glei layers, the
#' opposite of "coincidente".
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150.
#' @noRd
carater_bi_glei <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 9, pp 180-194"
  gl <- horizonte_glei(pedon)
  if (!isTRUE(gl$passed))
    return(DiagnosticResult$new(name = "carater_bi_glei", passed = gl$passed,
      layers = integer(0), evidence = list(glei = gl),
      missing = gl$missing %||% character(0), reference = ref))
  parts <- .sibcs_desg_parts(h, site = pedon$site)
  sfx <- ifelse(is.na(parts$suffix), "", parts$suffix)
  bt <- B_textural(pedon)
  L <- intersect(gl$layers, which(parts$master %in% "B" & !grepl("[ths]", sfx) &
                                    !is.na(h$top_cm) & h$top_cm < max_depth_cm))
  L <- setdiff(L, if (isTRUE(bt$passed)) bt$layers else integer(0))
  th <- sum(h$bottom_cm[L] - h$top_cm[L], na.rm = TRUE)
  passed <- length(L) > 0L && th >= 10
  DiagnosticResult$new(name = "carater_bi_glei", passed = passed,
    layers = if (passed) L else integer(0),
    evidence = list(glei = gl, b_layers = L, thickness_cm = th),
    missing = character(0), reference = ref)
}

#' Gleissolos luvissolicos (SiBCS Cap 9): "horizonte B textural coincidente
#' com horizonte glei dentro de 150 cm e sem mudanca textural abrupta". New
#' in v0.9.458 (audit E9); until v0.9.457 a B textural anywhere passed.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150.
#' @noRd
carater_bt_glei <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  bt <- B_textural(pedon); gl <- horizonte_glei(pedon)
  ab <- mudanca_textural_abrupta(pedon)
  L <- intersect(if (isTRUE(bt$passed)) bt$layers else integer(0),
                 if (isTRUE(gl$passed)) gl$layers else integer(0))
  L <- L[!is.na(h$top_cm[L]) & h$top_cm[L] < max_depth_cm]
  coinc <- if (length(L)) TRUE else if (is.na(bt$passed) || is.na(gl$passed)) NA else FALSE
  passed <- .and3(coinc, if (is.na(ab$passed)) NA else !ab$passed)
  DiagnosticResult$new(name = "carater_bt_glei", passed = passed,
    layers = if (isTRUE(passed)) L else integer(0),
    evidence = list(B_textural = bt, glei = gl, mudanca_textural_abrupta = ab),
    missing = if (is.na(passed)) unique(c(bt$missing, gl$missing, ab$missing)) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, pp 180-194")
}

#' Gleissolos argissolicos (SiBCS Cap 9): "horizonte B textural (sem
#' mudanca textural abrupta) ou horizonte B incipiente com carater
#' argiluvico dentro de 150 cm". New in v0.9.458 (audit E9, E21).
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Default 150.
#' @noRd
carater_argissolico_glei <- function(pedon, max_depth_cm = 150) {
  bt <- .sibcs_within(pedon, B_textural(pedon), max_depth_cm)
  ab <- mudanca_textural_abrupta(pedon)
  bi <- .sibcs_within(pedon, B_incipiente(pedon), max_depth_cm)
  ca <- carater_argiluvico(pedon, max_depth_cm = max_depth_cm)
  p1 <- .and3(bt$passed, if (is.na(ab$passed)) NA else !ab$passed)
  p2 <- .and3(bi$passed, ca$passed)
  passed <- .usda_or3(p1, p2)
  DiagnosticResult$new(name = "carater_argissolico_glei", passed = passed,
    layers = if (isTRUE(p1)) bt$layers else if (isTRUE(p2)) bi$layers else integer(0),
    evidence = list(b_textural_path = p1, b_incipiente_path = p2,
                    mudanca_textural_abrupta = ab, carater_argiluvico = ca),
    missing = if (is.na(passed)) c("clay_pct", "structure_type") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, pp 180-194")
}

#' Gleissolos neofluvissolicos (SiBCS Cap 9): "carater fluvico expresso pela
#' presenca de 4 ou mais camadas estratificadas dentro de 100 cm, as quais
#' se diferenciam, sobretudo, quanto a granulometria". New in v0.9.458
#' (audit E20): the caracter fluvico within 100 cm with four layers or more
#' that begin within 100 cm; until v0.9.457 the caracter fluvico within 150
#' cm, of the other orders.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
carater_neofluvissolico_glei <- function(pedon, max_depth_cm = 100, min_layers = 4) {
  h <- pedon$horizons
  cf <- carater_fluvico(pedon, max_depth_cm = max_depth_cm)
  n <- sum(!is.na(h$top_cm) & h$top_cm < max_depth_cm)
  passed <- .and3(cf$passed, n >= min_layers)
  DiagnosticResult$new(name = "carater_neofluvissolico_glei", passed = passed,
    layers = if (isTRUE(passed)) cf$layers else integer(0),
    evidence = list(carater_fluvico = cf, n_layers = n),
    missing = if (is.na(passed)) cf$missing %||% character(0) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 9, pp 181-194")
}

#' Horizonte H histico (SiBCS Cap 2, p. 49): the horizonte histico in an H
#' layer, deposited under excess water. The Gleissolos Tiomorficos Histicos
#' (p. 176) and the Neossolos Quartzarenicos Hidromorficos (p. 223) ask the
#' H; new in v0.9.458 (audit E25), until v0.9.457 an O passed too.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
horizonte_H_histico <- function(pedon) {
  hh <- horizonte_histico(pedon)
  parts <- .sibcs_desg_parts(pedon$horizons, site = pedon$site)
  hl <- which(parts$master %in% "H")
  L <- intersect(hh$layers, hl)
  passed <- if (isTRUE(hh$passed)) length(L) > 0L
            else if (is.na(hh$passed) && length(hl)) NA else FALSE
  DiagnosticResult$new(name = "horizonte_H_histico", passed = passed,
    layers = if (isTRUE(passed)) L else integer(0),
    evidence = list(histico = hh, h_layers = hl),
    missing = if (is.na(passed)) hh$missing %||% character(0) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2, p 49")
}

#' Neossolos Quartzarenicos Hidromorficos (SiBCS Cap 12, pp. 222-223)
#'
#' A high water table for much of the year, "imperfeitamente ou mal
#' drenados", with (a) a horizonte H histico; and/or (b) permanent
#' saturation within 50 cm; and/or (c) the water table within 150 cm in the
#' dry season; and/or (d) the water table within 50 cm for some time in most
#' years, with the colours of items 1 to 6. New in v0.9.458 (audit E28): the
#' drainage class of the site (imperfectly, poorly or very poorly drained)
#' records the water table; with it, (a) or the colours of (d) in a layer
#' within 50 cm. Items (b) and (c) are observations of the water table that
#' no field records, absent. Until v0.9.457 the hydromorphic test of the
#' Espodossolos stood for it.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
carater_hidromorfico_rq <- function(pedon) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 12, pp 222-223"
  d <- tolower(as.character(pedon$site$drainage_class %||% pedon$site$drainage %||% NA))
  d <- iconv(d, "UTF-8", "ASCII//TRANSLIT")
  wet <- !is.na(d) && grepl("imperfeit|mal drenad|imperfectly|poorly", d)
  if (!wet)
    return(DiagnosticResult$new(name = "carater_hidromorfico_rq", passed = FALSE,
      layers = integer(0), evidence = list(drainage = d), missing = character(0),
      reference = ref))
  hh <- horizonte_H_histico(pedon)
  L <- which(!is.na(h$top_cm) & h$top_cm < 50)
  s <- .sibcs_hue_score(h$munsell_hue_moist[L])
  hue <- toupper(trimws(as.character(h$munsell_hue_moist[L])))
  v <- h$munsell_value_moist[L]; cc <- h$munsell_chroma_moist[L]
  mot <- (h$redoximorphic_features_pct[L] > 0) %in% TRUE |
    (h$mottles_present %||% rep(NA, nrow(h)))[L] %in% TRUE
  colour <- (cc %in% 0) |
    (!is.na(s) & s <= 20 & v %in% 4:10 & cc %in% 1) |
    (!is.na(s) & s <= 20 & !is.na(cc) & cc <= 2 & mot) |
    (!is.na(s) & s >= 22.5 & s < 30 & !is.na(cc) & cc <= 3 & mot) |
    (!is.na(s) & s >= 22.5 & s < 30 & !is.na(cc) & cc <= 1) |
    (!is.na(hue) & grepl("^5(GY|G|BG|B)$", hue))
  dl <- L[which(colour)]
  passed <- isTRUE(hh$passed) || length(dl) > 0L
  DiagnosticResult$new(name = "carater_hidromorfico_rq", passed = passed,
    layers = unique(c(hh$layers, dl)),
    evidence = list(drainage = d, h_histico = hh, colour_layers = dl),
    missing = character(0), reference = ref)
}

#' Neossolos Quartzarenicos Orticos argissolicos (SiBCS Cap 12, p. 232):
#' "lamelas de textura francoarenosa ou mais fina cuja espessura total e
#' menor que 15 cm, nao caracterizando o horizonte B textural, dentro de 150
#' cm". New in v0.9.458 (audit E16), read from \code{lamellae_cumulative_cm}
#' (above 0 and under 15 cm), a field observation, absent when not recorded;
#' until v0.9.457 the subgroup asked for a B textural, which a Neossolo
#' cannot have.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
carater_lamelas_rq <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  lm <- h$lamellae_cumulative_cm %||% rep(NA_real_, nrow(h))
  L <- which(!is.na(h$top_cm) & h$top_cm < max_depth_cm & !is.na(lm) & lm > 0)
  tot <- sum(lm[L])
  passed <- length(L) > 0L && tot < 15
  DiagnosticResult$new(name = "carater_lamelas_rq", passed = passed,
    layers = if (passed) L else integer(0),
    evidence = list(lamellae_cm = tot), missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 12, p 232")
}

#' Neossolos Quartzarenicos Orticos latossolicos (SiBCS Cap 12, p. 232):
#' "morfologia semelhante a de Latossolos com textura media, que apresentam
#' textura areia franca no limite para francoarenosa e fraco desenvolvimento
#' de estrutura (muito pequena granular), ambas dentro de 150 cm". New in
#' v0.9.458 (audit E16): a layer within 150 cm of areia franca near the
#' limit (silt plus twice the clay of 25 \% or more, under 30 \%) with weak
#' granular structure; undecided where the structure of such a layer is not
#' recorded. Until v0.9.457 the subgroup asked for a B textural.
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
carater_latossolico_rq <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  L <- which(!is.na(h$top_cm) & h$top_cm < max_depth_cm)
  x <- h$silt_pct[L] + 2 * h$clay_pct[L]
  near <- !is.na(x) & x >= 25 & x < 30
  st <- .field_term(h$structure_type[L]); gr <- .field_grade_class(h$structure_grade[L])
  ok <- vapply(seq_along(L), function(k) {
    if (!near[k]) return(FALSE)
    if (.field_unrecorded(h$structure_type[L[k]]) || is.na(gr[k])) return(NA)
    grepl("granul", st[k]) && gr[k] == 1L
  }, NA)
  passed <- if (any(ok %in% TRUE)) TRUE else if (anyNA(ok)) NA else FALSE
  DiagnosticResult$new(name = "carater_latossolico_rq", passed = passed,
    layers = L[which(ok)], evidence = list(near_limit = L[near]),
    missing = if (is.na(passed)) c("structure_type", "structure_grade") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 12, p 232")
}

#' The B latossolico or the B incipiente within 150 cm, coincident or not
#' with the horizonte concrecionario: the Plintossolos Petricos
#' Concrecionarios latossolicos and cambissolicos (SiBCS Cap 16, p. 265).
#' New in v0.9.458 (audit E17); until v0.9.457 the tests of the Argissolos.
#' @param pedon A \code{\link{PedonRecord}}.
#' @param horizon "latossolico" or "incipiente".
#' @noRd
carater_b_plintossolo_concrecionario <- function(pedon, horizon = c("latossolico", "incipiente"),
                                                 max_depth_cm = 150) {
  horizon <- match.arg(horizon)
  r <- if (horizon == "latossolico") B_latossolico(pedon) else B_incipiente(pedon)
  w <- .sibcs_within(pedon, r, max_depth_cm)
  DiagnosticResult$new(name = "carater_b_plintossolo_concrecionario", passed = w$passed,
    layers = w$layers, evidence = list(horizon = horizon, result = r),
    missing = if (is.na(w$passed)) r$missing %||% character(0) else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16, p 265")
}

#' Neossolos Litolicos Carbonaticos (SiBCS Cap 12, p. 220): "carater
#' carbonatico em um ou mais horizontes ou camadas ou com horizonte calcico,
#' ambos dentro de 50 cm, sem horizonte A chernozemico". New in v0.9.458
#' (audit E18).
#' @param pedon A \code{\link{PedonRecord}}.
#' @noRd
carater_carbonatico_litolico <- function(pedon, max_depth_cm = 50) {
  cb <- carater_carbonatico(pedon, max_depth_cm = max_depth_cm)
  cal <- .sibcs_within(pedon, horizonte_calcico(pedon), max_depth_cm)
  ach <- horizonte_A_chernozemico(pedon)
  passed <- .and3(.usda_or3(cb$passed, cal$passed),
                  if (is.na(ach$passed)) NA else !ach$passed)
  DiagnosticResult$new(name = "carater_carbonatico_litolico", passed = passed,
    layers = if (isTRUE(passed)) unique(c(cb$layers, cal$layers)) else integer(0),
    evidence = list(carbonatico = cb, calcico = cal, a_chernozemico = ach),
    missing = if (is.na(passed)) c("caco3_pct", "oc_pct") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 12, p 220")
}


# ---- Carater espesso-humico (Cap 5 PBAC subgrupos) -----------------------

#' Carater espesso-humico (SiBCS Cap 5, p 119)
#'
#' Solos com horizonte A humico e conteudo de carbono >= \code{min_oc_pct}
#' (default 1\% = 10 g/kg) extendendo-se ate \code{min_depth_cm} (default
#' 80 cm) ou mais de profundidade. Discrimina os Subgrupos
#' "espesso-humicos" de Argissolos Bruno-Acinzentados Ta Aluminicos
#' (Cap 5 PBAC 1.1.2) -- camadas humosas espessas tipicas de
#' Argissolos do RS.
#'
#' Implementacao: requer (1) \code{horizonte_A_humico} passa
#' AND (2) ha camada com \code{oc_pct} >= \code{min_oc_pct} cuja
#' \code{bottom_cm} >= \code{min_depth_cm}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_oc_pct Limite inferior de OC\% nas camadas inferiores
#'        (default 1.0 = 10 g/kg).
#' @param min_depth_cm Profundidade minima de extensao do C alto
#'        (default 80 cm).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 5 (Argissolos), p 119.
#' @noRd
carater_humico_espesso <- function(pedon,
                                       min_oc_pct   = 1.0,
                                       min_depth_cm = 80) {
  ah <- horizonte_A_humico(pedon)
  if (!isTRUE(ah$passed)) {
    return(DiagnosticResult$new(
      name = "carater_humico_espesso", passed = FALSE,
      layers = integer(0),
      evidence = list(A_humico = ah,
                        reason = "horizonte A humico nao passa"),
      missing = ah$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 119"
    ))
  }
  h <- pedon$horizons
  if (all(is.na(h$oc_pct))) {
    return(DiagnosticResult$new(
      name = "carater_humico_espesso", passed = NA,
      layers = integer(0),
      evidence = list(A_humico = ah),
      missing = "oc_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 119"
    ))
  }
  carbon_layers <- which(!is.na(h$oc_pct) & h$oc_pct >= min_oc_pct)
  passed <- FALSE
  deepest_bottom <- NA_real_
  if (length(carbon_layers) > 0L) {
    bottoms <- h$bottom_cm[carbon_layers]
    if (any(!is.na(bottoms))) {
      deepest_bottom <- max(bottoms, na.rm = TRUE)
      passed <- deepest_bottom >= min_depth_cm
    }
  }
  DiagnosticResult$new(
    name = "carater_humico_espesso", passed = passed,
    layers = if (passed) carbon_layers else integer(0),
    evidence = list(A_humico = ah,
                      carbon_layers = carbon_layers,
                      deepest_bottom_cm = deepest_bottom,
                      min_oc_pct = min_oc_pct,
                      min_depth_cm = min_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 5, p 119"
  )
}


# ---- Carater coeso (Cap 1, pp 32-33) -------------------------------------

#' Carater coeso (SiBCS Cap 1, pp 32-33)
#'
#' Solos com horizontes coesos: muito duros a extremamente duros
#' quando secos, friaveis a firmes quando umidos, decorrentes do
#' empacotamento das particulas e/ou cimentacao. Discrimina os
#' Grandes Grupos Distrocoesos / Eutrocoesos de Argissolos
#' (Cap 5, pp 117-119) e Latossolos (Cap 10).
#'
#' Criterios canonicos:
#' \itemize{
#'   \item \code{rupture_resistance} \eqn{\in}\{"very hard",
#'         "extremely hard"\} (em estado seco)
#'   \item \code{consistence_moist} \eqn{\in}\{"friable", "firm"\}
#'         (em estado umido)
#'   \item Excluido: textura areia / areia franca (\code{clay_pct} < 15\%)
#' }
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade maxima onde camadas qualificam
#'        (default \code{150}, conforme SiBCS Cap 5: "dentro de
#'        150 cm a partir da superficie").
#' @return \code{\link{DiagnosticResult}}; \code{passed = TRUE} se ao
#'         menos uma camada (com textura suficiente) atende aos dois
#'         criterios de consistencia.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, pp 32-33;
#'             Cap 5 (Argissolos), pp 117-119.
#' @noRd
carater_coeso <- function(pedon, max_depth_cm = 150) {
  h <- pedon$horizons
  ref <- "Embrapa (2018), SiBCS 5a ed., Cap 1, pp 33-34"
  # v0.9.452 (audit B2, reading R16 a): the subsurface pedogenetic horizons
  # (the AB, BA and B where the text finds it, the E and C too), not the A,
  # nor an organic layer, R or Cr; textura media, argilosa or muito argilosa
  # (franco-arenosa or finer), a texture not recorded leaving the layer
  # undecided; the consistence is a field observation, absent where not
  # recorded. A range of the dry consistence is read by its lower end ("dura
  # a muito dura" is not "muito dura"), and the moist one must lie within
  # friavel to firme. Until v0.9.450 the A counted, a clay under 15 % was the
  # texture excluded, and a consistence not recorded was undecided.
  ds <- .sibcs_desg_parts(h, site = pedon$site)
  dry <- .field_term(h$rupture_resistance %||% rep(NA_character_, nrow(h)))
  moist <- .field_term(h$consistence_moist %||% rep(NA_character_, nrow(h)))
  low <- function(x) sub("\\s+(a|to)\\s+.*$", "", x)
  high <- function(x) sub("^.*\\s+(a|to)\\s+", "", x)
  hard <- c("very hard", "extremely hard", "muito dura", "extremamente dura")
  frfi <- c("friable", "firm", "friavel", "firme")
  texture <- .francoarenosa_or_finer(h$silt_pct, h$clay_pct)
  details <- list()
  holds <- vapply(seq_len(nrow(h)), function(i) {
    if (!is.na(h$top_cm[i]) && h$top_cm[i] >= max_depth_cm) return(FALSE)
    m <- ds$master[i]
    if (!is.na(m) && (grepl("^(H|O|R|Cr)", m) || (grepl("^A", m) && !grepl("^AB", m))))
      return(FALSE)
    d <- dry[i]; w <- moist[i]
    if (is.na(d) || !nzchar(d) || is.na(w) || !nzchar(w)) return(FALSE)
    cons <- low(d) %in% hard && low(w) %in% frfi && high(w) %in% frfi
    out <- .and3(cons, texture[i])
    details[[as.character(i)]] <<- list(idx = i, rupture_resistance = d,
                                         consistence_moist = w,
                                         texture_ok = texture[i], passed = out)
    out
  }, NA)
  passed <- if (any(holds %in% TRUE)) TRUE else if (anyNA(holds)) NA else FALSE
  DiagnosticResult$new(
    name = "carater_coeso", passed = passed, layers = which(holds %in% TRUE),
    evidence = list(layers = details, max_depth_cm = max_depth_cm),
    missing = if (is.na(passed)) c("clay_pct", "silt_pct") else character(0),
    reference = ref
  )
}


# ---- Carater ferrico (Fe2O3 sulfurico em B) -----------------------------

#' Carater ferrico (SiBCS Cap 1, p 35; Cap 5 e Cap 10)
#'
#' Teor de Fe2O3 (pelo ataque sulfurico-NaOH) entre 180 e 360 g/kg
#' de solo (= 18\%-36\% mass) na maior parte dos primeiros 100 cm do
#' horizonte B. Acima de 360 g/kg = "perferrico" (nao implementado
#' aqui). Discrimina os Grandes Grupos Eutroferricos / Distroferricos
#' / Aluminoferricos de Latossolos (Cap 10), Argissolos (Cap 5
#' Eutroferricos) e Cambissolos (Cap 6 Aluminoferricos).
#'
#' Since v0.9.452 (audit B17) the range is tested "na maior parte" of the
#' first \code{max_depth_cm} of the B (inclusive BA), by thickness, among the
#' layers where it is recorded; until v0.9.450 one B layer was enough.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_fe2o3_pct Limite inferior de Fe2O3 sulfurico em \% mass
#'        (default 18 = 180 g/kg).
#' @param max_fe2o3_pct Limite superior (exclusivo) em \% mass
#'        (default 36 = 360 g/kg).
#' @param max_depth_cm Profundidade maxima de B avaliado (default 100).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 35; Cap 5
#'             (Argissolos Eutroferricos, p 118); Cap 10 (Latossolos).
#' @noRd
carater_ferrico <- function(pedon,
                              min_fe2o3_pct = 18,
                              max_fe2o3_pct = 36,
                              max_depth_cm  = 100) {
  .sibcs_fe_maior_parte(pedon, min_fe2o3_pct, max_fe2o3_pct,
                        "carater_ferrico", depth_cm = max_depth_cm)
}


#' Carater cambissolico (SiBCS Cap 14)
#'
#' Solos com B incipiente (\code{\link{B_incipiente}}) abaixo do
#' horizonte hístico (H/O) ou A. Discrimina os Subgrupos cambissolicos
#' de Organossolos Folicos (Cap 14, pp 247-248): Folicos Fibricos /
#' Hemicos / Sapricos cambissolicos.
#'
#' Implementado como uma interseccao de duas condicoes:
#' \enumerate{
#'   \item \code{B_incipiente} passa em ao menos um horizonte
#'   \item Esse horizonte B incipiente esta abaixo de um horizonte
#'         H/O (hístico) ou A
#' }
#' Em pedons sem H/O ou A acima do B incipiente, o teste falha
#' (B incipiente isolado nao caracteriza Organossolo Cambissolico).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 14, pp 247-248.
#' @noRd
carater_cambissolico <- function(pedon) {
  h <- pedon$horizons
  if (nrow(h) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_cambissolico", passed = FALSE, layers = integer(0),
      evidence = list(reason = "empty horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, pp 247-248"
    ))
  }
  # Step 1: B incipiente em alguma camada
  bi <- B_incipiente(pedon)
  if (!isTRUE(bi$passed)) {
    return(DiagnosticResult$new(
      name = "carater_cambissolico", passed = FALSE,
      layers = integer(0),
      evidence = list(B_incipiente = bi,
                        reason = "no B incipiente layer"),
      missing = bi$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, pp 247-248"
    ))
  }
  # Step 2: pelo menos um horizonte B incipiente esta ABAIXO de um H/O ou A
  bi_layers <- bi$layers
  hist_or_a_idx <- which(!is.na(h$designation) &
                            grepl("^[HO]|^A", .desg_master(h$designation, site = pedon$site)))
  if (length(hist_or_a_idx) == 0L) {
    return(DiagnosticResult$new(
      name = "carater_cambissolico", passed = FALSE, layers = integer(0),
      evidence = list(B_incipiente = bi,
                        reason = "no histic (H/O) or A layer above B incipiente"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, pp 247-248"
    ))
  }
  # Para cada B incipiente, verificar se HÁ H/O ou A com bottom_cm <= top_cm do B.
  passing_bi <- integer(0)
  for (bi_i in bi_layers) {
    bi_top <- h$top_cm[bi_i]
    above_match <- any(!is.na(h$bottom_cm[hist_or_a_idx]) &
                          h$bottom_cm[hist_or_a_idx] <= bi_top)
    if (isTRUE(above_match)) passing_bi <- c(passing_bi, bi_i)
  }
  passed <- length(passing_bi) > 0L
  DiagnosticResult$new(
    name = "carater_cambissolico", passed = passed,
    layers = passing_bi,
    evidence = list(B_incipiente = bi,
                      hist_or_a_layers = hist_or_a_idx,
                      passing_bi = passing_bi),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 14, pp 247-248"
  )
}


# ---- v0.7.11: Caracteres para Subgrupos de Planossolos (Cap 15) -----------
#
# 2 diagnosticos novos baseados na profundidade do topo do horizonte
# B planico (\code{\link{B_planico}}):
#
#   subgrupo_planossolo_espessos   B planico topo > 100 e <= 200 cm
#   subgrupo_planossolo_mesicos    B planico topo em [50, 100] cm
#
# A condicao adicional "textura francoarenosa ou mais fina" do livro
# eh implicitamente satisfeita pela ordem das chaves: arenicos (clay
# < 15%) e espessarenicos sao testados antes, pelo que solos que
# falham aqueles e passam estes tem textura mais fina.
# -------------------------------------------------------------------------

#' Subgrupo "espessos" de Planossolos (B planico profundo, > 100 cm)
#'
#' Discrimina os Subgrupos espessos de Planossolos (Cap 15:
#' SNs Espessos, SNo Espessos, SXs Espessos, SXal Espessos,
#' SXd Espessos, SXe Espessos): B planico cujo topo ocorre entre
#' \code{min_top_cm} (exclusivo) e \code{max_top_cm} (inclusivo).
#'
#' Implementacao: identifica B planico via
#' \code{\link{B_planico}}, captura o topo (mais raso) das camadas
#' que passam, e testa se cai em \code{(min_top_cm, max_top_cm]}.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_top_cm Profundidade minima exclusiva do topo do
#'        B planico (default 100; passa se top > 100).
#' @param max_top_cm Profundidade maxima inclusiva (default 200).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 15 (Planossolos),
#'             pp 251-260.
#' @export
subgrupo_planossolo_espessos <- function(pedon,
                                            min_top_cm = 100,
                                            max_top_cm = 200) {
  bp <- B_planico(pedon)
  h <- pedon$horizons
  if (!isTRUE(bp$passed)) {
    return(DiagnosticResult$new(
      name = "subgrupo_planossolo_espessos", passed = bp$passed,
      layers = integer(0),
      evidence = list(B_planico = bp,
                        reason = "B planico nao identificado"),
      missing = bp$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 15"
    ))
  }
  bp_layers <- bp$layers
  bp_tops <- h$top_cm[bp_layers]
  bp_tops <- bp_tops[!is.na(bp_tops)]
  if (length(bp_tops) == 0L) {
    return(DiagnosticResult$new(
      name = "subgrupo_planossolo_espessos", passed = NA,
      layers = integer(0),
      evidence = list(B_planico = bp, reason = "top_cm NA"),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 15"
    ))
  }
  topo_min <- min(bp_tops)
  # v0.9.458 (audit E26): "com textura francoarenosa ou mais fina em um ou
  # mais horizontes desde a sua superficie ate o inicio do horizonte B
  # planico" (pp. 254-259); until v0.9.457 the texture was left to the order
  # of the list, which in the Salicos and Aluminicos has no espessarenicos
  # before the espessos
  above <- which(!is.na(h$top_cm) & h$top_cm < topo_min)
  fine <- .francoarenosa_or_finer(h$silt_pct[above], h$clay_pct[above])
  texture_ok <- if (any(fine %in% TRUE)) TRUE else if (anyNA(fine)) NA else FALSE
  passed <- .and3(topo_min > min_top_cm && topo_min <= max_top_cm, texture_ok)
  DiagnosticResult$new(
    name = "subgrupo_planossolo_espessos", passed = passed,
    layers = if (isTRUE(passed)) bp_layers else integer(0),
    evidence = list(B_planico = bp, topo_min_cm = topo_min,
                      texture_above = fine, texture_ok = texture_ok,
                      min_top_cm = min_top_cm, max_top_cm = max_top_cm),
    missing = if (is.na(passed)) c("silt_pct", "clay_pct") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 15"
  )
}


#' Subgrupo "mesicos" de Planossolos (B planico topo em [50, 100] cm)
#'
#' Discrimina os Subgrupos mesicos de Planossolos (Cap 15:
#' SNs Mesicos, SNo Mesicos, SXs Mesicos, SXal Mesicos, SXd Mesicos,
#' SXe Mesicos): B planico cujo topo ocorre entre \code{min_top_cm}
#' (inclusivo) e \code{max_top_cm} (inclusivo).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_top_cm Profundidade minima inclusiva (default 50).
#' @param max_top_cm Profundidade maxima inclusiva (default 100).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 15 (Planossolos).
#' @export
subgrupo_planossolo_mesicos <- function(pedon,
                                           min_top_cm = 50,
                                           max_top_cm = 100) {
  bp <- B_planico(pedon)
  h <- pedon$horizons
  if (!isTRUE(bp$passed)) {
    return(DiagnosticResult$new(
      name = "subgrupo_planossolo_mesicos", passed = bp$passed,
      layers = integer(0),
      evidence = list(B_planico = bp,
                        reason = "B planico nao identificado"),
      missing = bp$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 15"
    ))
  }
  bp_layers <- bp$layers
  bp_tops <- h$top_cm[bp_layers]
  bp_tops <- bp_tops[!is.na(bp_tops)]
  if (length(bp_tops) == 0L) {
    return(DiagnosticResult$new(
      name = "subgrupo_planossolo_mesicos", passed = NA,
      layers = integer(0),
      evidence = list(B_planico = bp, reason = "top_cm NA"),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 15"
    ))
  }
  topo_min <- min(bp_tops)
  # v0.9.458 (audit E26): "com textura francoarenosa ou mais fina em um ou
  # mais horizontes desde a sua superficie ate o inicio do horizonte B
  # planico" (pp. 254-259); until v0.9.457 the texture was left to the order
  # of the list, which in the Salicos and Aluminicos has no espessarenicos
  # before the espessos
  above <- which(!is.na(h$top_cm) & h$top_cm < topo_min)
  fine <- .francoarenosa_or_finer(h$silt_pct[above], h$clay_pct[above])
  texture_ok <- if (any(fine %in% TRUE)) TRUE else if (anyNA(fine)) NA else FALSE
  passed <- .and3(topo_min >= min_top_cm && topo_min <= max_top_cm, texture_ok)
  DiagnosticResult$new(
    name = "subgrupo_planossolo_mesicos", passed = passed,
    layers = if (isTRUE(passed)) bp_layers else integer(0),
    evidence = list(B_planico = bp, topo_min_cm = topo_min,
                      texture_above = fine, texture_ok = texture_ok,
                      min_top_cm = min_top_cm, max_top_cm = max_top_cm),
    missing = if (is.na(passed)) c("silt_pct", "clay_pct") else character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 15"
  )
}


# ---- v0.7.12: Caracteres para Subgrupos de Plintossolos (Cap 16) -----------
#
# 3 diagnosticos novos:
#
#   subgrupo_plintossolo_espessos              horizonte plintico topo
#                                              em (100, 200] cm
#   subgrupo_plintossolo_endico_litoplintico   horizonte litoplintico topo
#                                              >= 40 cm
#   subgrupo_plintossolo_endico_concrecionario horizonte concrecionario
#                                              topo >= 40 cm
# ---------------------------------------------------------------------------

#' Subgrupo "espessos" de Plintossolos (horizonte plintico topo > 100 cm)
#'
#' Discrimina os Subgrupos espessos de Plintossolos Argiluvicos
#' (FT*Es) e Haplicos (FXacEs, FXdEs, FXeEs): horizonte plintico cujo
#' topo ocorre entre \code{min_top_cm} (exclusivo) e
#' \code{max_top_cm} (inclusivo).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_top_cm Profundidade minima exclusiva (default 100).
#' @param max_top_cm Profundidade maxima inclusiva (default 200).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 16 (Plintossolos),
#'             pp 261-272.
#' @export
subgrupo_plintossolo_espessos <- function(pedon,
                                            min_top_cm = 100,
                                            max_top_cm = 200) {
  hp <- horizonte_plintico(pedon)
  h <- pedon$horizons
  if (!isTRUE(hp$passed)) {
    return(DiagnosticResult$new(
      name = "subgrupo_plintossolo_espessos", passed = hp$passed,
      layers = integer(0),
      evidence = list(horizonte_plintico = hp,
                        reason = "horizonte plintico nao identificado"),
      missing = hp$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
    ))
  }
  hp_layers <- hp$layers
  hp_tops <- h$top_cm[hp_layers]
  hp_tops <- hp_tops[!is.na(hp_tops)]
  if (length(hp_tops) == 0L) {
    return(DiagnosticResult$new(
      name = "subgrupo_plintossolo_espessos", passed = NA,
      layers = integer(0),
      evidence = list(horizonte_plintico = hp, reason = "top_cm NA"),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
    ))
  }
  topo_min <- min(hp_tops)
  passed <- topo_min > min_top_cm && topo_min <= max_top_cm
  DiagnosticResult$new(
    name = "subgrupo_plintossolo_espessos", passed = passed,
    layers = if (passed) hp_layers else integer(0),
    evidence = list(horizonte_plintico = hp, topo_min_cm = topo_min,
                      min_top_cm = min_top_cm, max_top_cm = max_top_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
  )
}


#' Subgrupo "endico" de Plintossolos Litoplinticos (topo de horizonte
#' litoplintico >= 40 cm)
#'
#' Discrimina o Subgrupo FFlpEn (Plintossolos Petricos Litoplinticos
#' endicos): horizonte litoplintico cujo topo ocorre a >=
#' \code{min_top_cm} cm.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_top_cm Profundidade minima inclusiva (default 40).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 16, p 264.
#' @export
subgrupo_plintossolo_endico_litoplintico <- function(pedon,
                                                       min_top_cm = 40) {
  hl <- horizonte_litoplintico(pedon)
  h <- pedon$horizons
  if (!isTRUE(hl$passed)) {
    return(DiagnosticResult$new(
      name = "subgrupo_plintossolo_endico_litoplintico", passed = hl$passed,
      layers = integer(0),
      evidence = list(horizonte_litoplintico = hl,
                        reason = "horizonte litoplintico nao identificado"),
      missing = hl$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
    ))
  }
  hl_layers <- hl$layers
  hl_tops <- h$top_cm[hl_layers]
  hl_tops <- hl_tops[!is.na(hl_tops)]
  if (length(hl_tops) == 0L) {
    return(DiagnosticResult$new(
      name = "subgrupo_plintossolo_endico_litoplintico", passed = NA,
      layers = integer(0),
      evidence = list(horizonte_litoplintico = hl, reason = "top_cm NA"),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
    ))
  }
  topo_min <- min(hl_tops)
  passed <- topo_min >= min_top_cm
  DiagnosticResult$new(
    name = "subgrupo_plintossolo_endico_litoplintico", passed = passed,
    layers = if (passed) hl_layers else integer(0),
    evidence = list(horizonte_litoplintico = hl, topo_min_cm = topo_min,
                      min_top_cm = min_top_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
  )
}


#' Subgrupo "endico" de Plintossolos Concrecionarios (topo de horizonte
#' concrecionario >= 40 cm)
#'
#' Discrimina o Subgrupo FFcoEn (Plintossolos Petricos Concrecionarios
#' endicos): horizonte concrecionario cujo topo ocorre a >=
#' \code{min_top_cm} cm.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_top_cm Profundidade minima inclusiva (default 40).
#' @return \code{\link{DiagnosticResult}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 16, p 264.
#' @export
subgrupo_plintossolo_endico_concrecionario <- function(pedon,
                                                         min_top_cm = 40) {
  hc <- horizonte_concrecionario(pedon)
  h <- pedon$horizons
  if (!isTRUE(hc$passed)) {
    return(DiagnosticResult$new(
      name = "subgrupo_plintossolo_endico_concrecionario", passed = hc$passed,
      layers = integer(0),
      evidence = list(horizonte_concrecionario = hc,
                        reason = "horizonte concrecionario nao identificado"),
      missing = hc$missing %||% character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
    ))
  }
  hc_layers <- hc$layers
  hc_tops <- h$top_cm[hc_layers]
  hc_tops <- hc_tops[!is.na(hc_tops)]
  if (length(hc_tops) == 0L) {
    return(DiagnosticResult$new(
      name = "subgrupo_plintossolo_endico_concrecionario", passed = NA,
      layers = integer(0),
      evidence = list(horizonte_concrecionario = hc, reason = "top_cm NA"),
      missing = "top_cm",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
    ))
  }
  topo_min <- min(hc_tops)
  passed <- topo_min >= min_top_cm
  DiagnosticResult$new(
    name = "subgrupo_plintossolo_endico_concrecionario", passed = passed,
    layers = if (passed) hc_layers else integer(0),
    evidence = list(horizonte_concrecionario = hc, topo_min_cm = topo_min,
                      min_top_cm = min_top_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 16"
  )
}
