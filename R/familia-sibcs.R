# =============================================================
# SiBCS 5a edicao -- 5o nivel categorico (Familias) -- Cap 18
# =============================================================
#
# O 5o nivel difere fundamentalmente dos niveis 1-4: ao inves de
# uma chave deterministica "primeiro que passa", cada perfil
# recebe N adjetivos compostos simultaneos, organizados em
# dimensoes ortogonais. Cada ordem do SiBCS usa um subconjunto
# dessas dimensoes.
#
# As dimensoes (Cap 18, pp 281-288):
#
#  Dimensao                    Helper                  Aplicabilidade
#  -------------------------   ---------------------   ----------------
#  Grupamento textural         familia_grupamento_     Todas, exceto RQ
#                              textural
#  Subgrupamento textural      familia_subgrupamento_  Substitui o
#                              textural                grupamento em
#                                                       solos arenosos
#                                                       (E, Lp, RY, RR,
#                                                       RQ, e SGs are/
#                                                       espessar de PA,
#                                                       PV, T, S, F)
#  Distribuicao de cascalhos   familia_distribuicao_   Todas (se cascalho
#                              cascalhos                > 80 g/kg)
#  Constituicao esqueletica    familia_constituicao_   Todas (se >35% e
#                              esqueletica              <90% > 2cm)
#  Tipo de A diagnostico       familia_tipo_horizonte_ Todas, exceto onde
#                              superficial             ja em nivel mais
#                                                       alto
#  Prefixos epi/meso/endo      familia_prefixo_        v0.7.14.B
#                              profundidade
#  Saturacao de bases          familia_saturacao_      v0.7.14.B
#                              bases
#  Saturacao por aluminio      familia_saturacao_      v0.7.14.B
#                              aluminio (alico)
#  Mineralogia (areia)         familia_mineralogia_    v0.7.14.C
#                              areia
#  Mineralogia (argila Lat)    familia_mineralogia_    v0.7.14.C
#                              argila_latossolo
#  Atividade da argila         familia_atividade_      v0.7.14.C
#                              argila
#  Teor de oxidos de ferro     familia_oxidos_ferro    v0.7.14.C
#  Propriedades andicas        familia_andico          v0.7.14.C
#  Material subjacente         familia_material_       v0.7.14.D (Org)
#  (Organossolos)              subjacente
#  Espessura material organico familia_espessura_      v0.7.14.D (Org)
#  > 100 cm                    organica_alta
#  Lenhosidade (Organossolos)  familia_lenhosidade     v0.7.14.D (Org)
#
# =============================================================


# ---- FamilyAttribute R6 class ------------------------------------------

#' Classe S4-like para atributos de Familia (5o nivel SiBCS)
#'
#' Estrutura categorica (em vez de booleana) que representa um
#' adjetivo composto da Familia. \code{value} eh o adjetivo
#' atribuido (string) ou \code{NULL} quando a dimensao nao se
#' aplica ou nao foi possivel determinar.
#'
#' @field name Nome da dimensao (e.g. "grupamento_textural").
#' @field value Adjetivo atribuido (e.g. "argilosa") ou NULL.
#' @field evidence Lista nomeada com valores intermediarios.
#' @field missing Vetor de colunas necessarias mas indisponiveis.
#' @field reference String com referencia bibliografica.
#'
#' @export
FamilyAttribute <- R6::R6Class("FamilyAttribute",
  public = list(
    name = NULL,
    value = NULL,
    evidence = NULL,
    missing = NULL,
    reference = NULL,

    #' @description Build a FamilyAttribute.
    #' @param name Nome da dimensao (e.g. "grupamento_textural").
    #' @param value Adjetivo atribuido (e.g. "argilosa") ou \code{NULL}.
    #' @param evidence Lista nomeada com valores intermediarios.
    #' @param missing Vetor de colunas necessarias mas indisponiveis.
    #' @param reference String com referencia bibliografica.
    initialize = function(name,
                            value = NULL,
                            evidence = list(),
                            missing = character(0),
                            reference = "") {
      self$name <- name
      self$value <- value
      self$evidence <- evidence
      self$missing <- missing
      self$reference <- reference
    },

    #' @description Pretty-print the attribute.
    #' @param ... Ignored (S3 print signature compatibility).
    print = function(...) {
      cat("<FamilyAttribute>\n")
      cat("  name:    ", self$name, "\n", sep = "")
      cat("  value:   ",
          if (is.null(self$value)) "<NULL>" else self$value, "\n", sep = "")
      if (length(self$missing) > 0L) {
        cat("  missing: ", paste(self$missing, collapse = ", "),
            "\n", sep = "")
      }
      invisible(self)
    }
  )
)


# ---- Helpers internos -----------------------------------------------------

# Calcula media ponderada (por espessura) das colunas de textura nas
# camadas dentro de uma faixa de profundidade.
.weighted_avg_in_depth <- function(h, col, max_depth_cm = 200,
                                       min_depth_cm = 0) {
  vals <- h[[col]]
  tops <- h$top_cm
  bots <- h$bottom_cm
  ok <- !is.na(vals) & !is.na(tops) & !is.na(bots) &
          tops >= min_depth_cm & tops < max_depth_cm
  if (!any(ok)) return(NA_real_)
  v <- vals[ok]
  t <- pmax(tops[ok], min_depth_cm)
  b <- pmin(bots[ok], max_depth_cm)
  thk <- pmax(b - t, 0)
  if (sum(thk) == 0) return(NA_real_)
  sum(v * thk, na.rm = TRUE) / sum(thk)
}


# v0.9.458 (audit F3, F4, reading R33 a): the classes of the texture of a
# part of the profile, and the notation. The silt, when not given, is what
# the sand and the clay leave.
.familia_grupo_classe <- function(sand, clay) {
  if (is.na(clay) || is.na(sand)) return(NULL)
  if (sand - clay > 70) "arenosa"
  else if (clay > 60) "muito_argilosa"
  else if (clay >= 35) "argilosa"
  else if (sand > 15) "m\u00e9dia"
  else "siltosa"
}

# The subgrupamento of p. 283 by the textural classes of the triangle (Fig.
# 1): muito arenosa the areia, arenosa-media the areia franca, media-arenosa
# the francoarenosa with more than 520 g/kg of sand, media-argilosa the
# franco-argiloarenosa.
.familia_subgrupo_classe <- function(sand, silt, clay) {
  if (is.na(clay) || is.na(sand)) return(NULL)
  if (is.na(silt)) silt <- max(0, 100 - sand - clay)
  areia <- silt + 1.5 * clay < 15
  areia_franca <- !areia && silt + 2 * clay < 30
  francoarenosa <- !areia && !areia_franca &&
    ((clay >= 7 && clay < 20 && sand > 52) || (clay < 7 && silt < 50))
  franco_argiloarenosa <- clay >= 20 && clay < 35 && silt < 28 && sand > 45
  if (clay > 60) "muito_argilosa"
  else if (clay >= 35) "argilosa"
  else if (areia) "muito_arenosa"
  else if (areia_franca) "arenosa-media"
  else if (francoarenosa && sand > 52) "media-arenosa"
  else if (franco_argiloarenosa) "media-argilosa"
  else if (sand < 15) "siltosa"
  else "media-siltosa"
}

# The texture of the family in the notation of the text (Cap 1, pp. 46-47;
# Cap 18, p. 284): one class, or a binary one, the A and E against the B and
# C, when the two differ ("media/argilosa"). The mineral horizons within the
# control section, weighted by thickness.
.familia_textura_notacao <- function(pedon, max_depth_cm, classe_fun, sub = FALSE) {
  h <- .mineral_horizons(pedon$horizons, site = pedon$site)
  dm <- .desg_master(h$designation, site = pedon$site)
  part <- function(hh) {
    cl <- .weighted_avg_in_depth(hh, "clay_pct", max_depth_cm = max_depth_cm)
    sa <- .weighted_avg_in_depth(hh, "sand_pct", max_depth_cm = max_depth_cm)
    si <- .weighted_avg_in_depth(hh, "silt_pct", max_depth_cm = max_depth_cm)
    list(cl = cl, sa = sa, si = si,
         classe = if (sub) classe_fun(sa, si, cl) else classe_fun(sa, cl))
  }
  all <- part(h)
  up <- !is.na(dm) & grepl("^(A|E)", dm) & !grepl("^(AB|AC)", dm)
  lo <- !is.na(dm) & grepl("^(B|C)", dm)
  a <- if (any(up)) part(h[up, , drop = FALSE]) else NULL
  b <- if (any(lo)) part(h[lo, , drop = FALSE]) else NULL
  value <- all$classe
  if (!is.null(a) && !is.null(b) && !is.null(a$classe) && !is.null(b$classe) &&
        !identical(a$classe, b$classe))
    value <- paste0(a$classe, "/", b$classe)
  list(value = value, clay = all$cl, sand = all$sa, silt = all$si,
       upper = a$classe, lower = b$classe)
}

# ---- Dimensao 1: Grupamento textural (Cap 1, p 46) -------------------------

#' Familia: grupamento textural (Cap 1, p 46)
#'
#' Retorna o grupamento textural do solo na secao de controle.
#' Classes (em g kg-1):
#' \itemize{
#'   \item arenosa: areia + areia franca, i.e. (sand_pct - clay_pct) > 70
#'   \item media: clay < 35 e sand > 15, exceto arenosa
#'   \item argilosa: clay entre 35 e 60
#'   \item muito_argilosa: clay > 60
#'   \item siltosa: clay < 35 e sand < 15
#' }
#'
#' Aplicavel a todas as ordens do SiBCS, exceto Neossolos
#' Quartzarenicos (RQ), nas quais o subgrupamento eh mais
#' apropriado.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default
#'        200 cm).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p. 46-47;
#'             Cap 18, p. 281.
#' @noRd
familia_grupamento_textural <- function(pedon, max_depth_cm = 200) {
  tx <- .familia_textura_notacao(pedon, max_depth_cm, .familia_grupo_classe)
  if (is.na(tx$clay) || is.na(tx$sand)) {
    miss <- character(0)
    if (is.na(tx$clay)) miss <- c(miss, "clay_pct")
    if (is.na(tx$sand)) miss <- c(miss, "sand_pct")
    return(FamilyAttribute$new(
      name = "grupamento_textural", value = NULL,
      evidence = list(reason = "textura insuficiente"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 46"
    ))
  }
  FamilyAttribute$new(
    name = "grupamento_textural", value = tx$value,
    evidence = list(clay_pct_avg = tx$clay, sand_pct_avg = tx$sand,
                    a_e = tx$upper, b_c = tx$lower,
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 46-47"
  )
}


# ---- Dimensao 2: Subgrupamento textural (Cap 18, p 283) -------------------

#' Familia: subgrupamento textural (Cap 18, p 283; em validacao)
#'
#' Subgrupamento textural mais detalhado, aplicavel em
#' substituicao ao grupamento para Espodossolos, Latossolos
#' psamiticos, Neossolos Fluvicos Psamiticos, Neossolos
#' Regoliticos, Neossolos Quartzarenicos, e SGs arenicos /
#' espessarenicos de Argissolos / Luvissolos / Planossolos /
#' Plintossolos. Tambem em solos com textura arenosa e/ou media.
#'
#' Classes (em g kg-1; referidas a media ponderada da secao de controle):
#' \itemize{
#'   \item muito_arenosa: classe textural areia (sand >= 85)
#'   \item arenosa-media: classe textural areia franca (sand >= 70 e
#'     <= 91; clay <= 15)
#'   \item media-arenosa: francoarenosa, sand > 52
#'   \item media-argilosa: franco-argiloarenosa (clay 20-35, sand >=
#'     45)
#'   \item media-siltosa: clay < 35 e sand > 15, excluindo as 4
#'     classes acima
#'   \item siltosa: clay < 35 e sand < 15
#'   \item argilosa: clay 35-60
#'   \item muito_argilosa: clay > 60
#' }
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default
#'        200 cm).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p. 283.
#' @noRd
familia_subgrupamento_textural <- function(pedon, max_depth_cm = 200) {
  tx <- .familia_textura_notacao(pedon, max_depth_cm, .familia_subgrupo_classe,
                                 sub = TRUE)
  if (is.na(tx$clay) || is.na(tx$sand)) {
    miss <- character(0)
    if (is.na(tx$clay)) miss <- c(miss, "clay_pct")
    if (is.na(tx$sand)) miss <- c(miss, "sand_pct")
    return(FamilyAttribute$new(
      name = "subgrupamento_textural", value = NULL,
      evidence = list(reason = "textura insuficiente"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 283"
    ))
  }
  FamilyAttribute$new(
    name = "subgrupamento_textural", value = tx$value,
    evidence = list(clay_pct_avg = tx$clay, sand_pct_avg = tx$sand,
                    silt_pct_avg = tx$silt, a_e = tx$upper, b_c = tx$lower,
                    max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 283"
  )
}


# ---- Dimensao 3: Distribuicao de cascalhos (Cap 1, p 47-48) ---------------

#' Familia: distribuicao de cascalhos no perfil (Cap 1, p 47-48)
#'
#' Utiliza coarse_fragments_pct (\% volume de cascalhos 2 mm a 2 cm
#' relativo a terra fina) como modificador do grupamento textural.
#'
#' Classes (Santos et al., 2015; valores em g kg-1):
#' \itemize{
#'   \item pouco_cascalhenta: 8\% <= cascalho < 15\%
#'   \item cascalhenta: 15\% <= cascalho <= 50\%
#'   \item muito_cascalhenta: cascalho > 50\%
#' }
#'
#' Aplica-se a TODAS as classes que apresentam cascalho > 80 g/kg
#' (8\% do volume) na secao de controle.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 200).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 47-48; Cap 18,
#'             p 284.
#' @noRd
familia_distribuicao_cascalhos <- function(pedon, max_depth_cm = 200) {
  h <- .mineral_horizons(pedon$horizons, site = pedon$site)
  cf <- .weighted_avg_in_depth(h, "coarse_fragments_pct",
                                  max_depth_cm = max_depth_cm)
  if (is.na(cf)) {
    return(FamilyAttribute$new(
      name = "distribuicao_cascalhos", value = NULL,
      evidence = list(reason = "coarse_fragments_pct nao informado"),
      missing = "coarse_fragments_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 47-48"
    ))
  }
  classe <- if (cf < 8) NULL  # nao se aplica
            else if (cf < 15) "pouco_cascalhenta"
            else if (cf <= 50) "cascalhenta"
            else "muito_cascalhenta"
  FamilyAttribute$new(
    name = "distribuicao_cascalhos", value = classe,
    evidence = list(coarse_fragments_pct_avg = cf,
                      max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 47-48"
  )
}


# ---- Dimensao 4: Constituicao esqueletica (Cap 1, p 48) -------------------

#' Familia: constituicao esqueletica (Cap 1, p 48)
#'
#' Solo com mais de 35\% e menos de 90\% do volume constituido
#' por material mineral com diametro > 2 cm. Acima de 90\%, eh
#' considerado tipo de terreno (nao classificavel).
#'
#' O schema atual nao distingue cascalho (2 mm-2 cm) de calhaus
#' (> 2 cm). Como aproximacao conservadora, esta funcao retorna
#' "esqueletica" quando \code{coarse_fragments_pct} esta no
#' intervalo (35\%, 90\%). Refinamento futuro requer adicionar
#' uma coluna distinta para fragmentos > 2 cm.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 200).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 48; Cap 18,
#'             p 284.
#' @noRd
familia_constituicao_esqueletica <- function(pedon, max_depth_cm = 200) {
  # v0.9.458 (audit F5, reading R31 a, decided by Hugo Rodrigues on 27
  # November 2026): the material over 2 cm is read from the calhaus of the
  # laboratory (cobbles_stones_wt_pct, a mass, 2 to 20 cm), taken as an
  # estimate of its volume. The gravel (coarse_fragments_pct, 2 mm to 2 cm)
  # is not material over 2 cm and is not read; until v0.9.457 it was.
  h <- .mineral_horizons(pedon$horizons, site = pedon$site)
  if (is.null(h$cobbles_stones_wt_pct))
    h$cobbles_stones_wt_pct <- rep(NA_real_, nrow(h))
  cf <- .weighted_avg_in_depth(h, "cobbles_stones_wt_pct",
                                  max_depth_cm = max_depth_cm)
  if (is.na(cf)) {
    return(FamilyAttribute$new(
      name = "constituicao_esqueletica", value = NULL,
      evidence = list(reason = "cobbles_stones_wt_pct nao informado"),
      missing = "cobbles_stones_wt_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 48"
    ))
  }
  classe <- if (cf > 35 && cf < 90) "esquel\u00e9tica" else NULL
  FamilyAttribute$new(
    name = "constituicao_esqueletica", value = classe,
    evidence = list(cobbles_stones_wt_pct_avg = cf,
                    max_depth_cm = max_depth_cm, estimated = TRUE,
                    note = "the mass of the calhaus read as the volume over 2 cm"),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 48"
  )
}


# ---- Dimensao 5: Tipo de horizonte diagnostico superficial (Cap 2) --------

#' Familia: tipo de horizonte diagnostico superficial (Cap 2)
#'
#' Retorna o tipo do horizonte A (ou H/O) presente, em ordem de
#' precedencia: \code{histico} > \code{chernozemico} >
#' \code{humico} > \code{proeminente} > \code{moderado} >
#' \code{fraco}. Se nenhum diagnostico passa, retorna NULL.
#'
#' Aplica-se a TODAS as classes de solo, exceto para aquelas que
#' ja consideram o tipo de A em nivel categorico mais alto (e.g.
#' Chernossolos, Organossolos, Neossolos Litolicos Humicos /
#' Histicos).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 2 (p 49-54);
#'             Cap 18, p 284.
#' @noRd
familia_tipo_horizonte_superficial <- function(pedon) {
  hi <- horizonte_histico(pedon)
  an <- horizonte_A_antropico(pedon)
  ch <- horizonte_A_chernozemico(pedon)
  hu <- horizonte_A_humico(pedon)
  pr <- horizonte_A_proeminente(pedon)
  mo <- horizonte_A_moderado(pedon)
  fr <- horizonte_A_fraco(pedon)
  # v0.9.458 (audit F7, reading R30 a): the A antropico, a surface
  # diagnostic horizon of its own (Cap 2, p. 53), right after the histico
  classe <- if (isTRUE(hi$passed)) "h\u00edstico"
            else if (isTRUE(an$passed)) "antr\u00f3pico"
            else if (isTRUE(ch$passed)) "chernoz\u00eamico"
            else if (isTRUE(hu$passed)) "h\u00famico"
            else if (isTRUE(pr$passed)) "proeminente"
            else if (isTRUE(mo$passed)) "moderado"
            else if (isTRUE(fr$passed)) "fraco"
            else NULL
  miss <- unique(c(hi$missing %||% character(0),
                    ch$missing %||% character(0),
                    hu$missing %||% character(0),
                    pr$missing %||% character(0),
                    mo$missing %||% character(0),
                    fr$missing %||% character(0)))
  # v0.9.458 (audit F6, decision G2): the A moderado is what is left when the
  # other types fail; where the surface horizon has no carbon, no V or no
  # moist colour they could not be told, and the type is undecided
  if (identical(classe, "moderado")) {
    h <- pedon$horizons
    k <- if (nrow(h)) which.min(h$top_cm) else integer(0)
    if (length(k) && (is.na(h$oc_pct[k]) || is.na(h$bs_pct[k]) ||
                        is.na(h$munsell_value_moist[k]) ||
                        is.na(h$munsell_chroma_moist[k]))) {
      classe <- NULL
      miss <- unique(c(miss, "oc_pct", "bs_pct", "munsell_value_moist",
                       "munsell_chroma_moist"))
    }
  }
  FamilyAttribute$new(
    name = "tipo_horizonte_superficial", value = classe,
    evidence = list(histico = isTRUE(hi$passed),
                      antropico = isTRUE(an$passed),
                      chernozemico = isTRUE(ch$passed),
                      humico = isTRUE(hu$passed),
                      proeminente = isTRUE(pr$passed),
                      moderado = isTRUE(mo$passed),
                      fraco = isTRUE(fr$passed)),
    missing = miss,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 2"
  )
}


# ---- Motor classify_sibcs_familia -----------------------------------------

# Mapa estatico: ordem (1a letra do codigo SG) -> dimensoes aplicaveis
# nessa ordem. v0.7.14.A inclui apenas as dimensoes ja implementadas;
# mais dimensoes serao adicionadas ao registry conforme implementadas.
#
# Convencoes:
#  - "use_subgrupamento": ordem usa subgrupamento textural em vez do
#                         grupamento (E, RQ, RR; outras ordens podem
#                         tambem usar para SGs arenico/espessarenico,
#                         tratado depois com sg_code).
#  - "skip_tipo_A":       ordem ja usa o tipo de A em nivel mais alto
#                         (M chernozemico, O = histico).
.familia_dimensoes_por_ordem <- function() {
  # Convencoes:
  #  - use_subgrupamento: ordem usa subgrupamento textural em vez do
  #      grupamento (E, RQ, RR; outras ordens podem tambem usar para
  #      SGs arenico/espessarenico, tratado depois com sg_code).
  #  - skip_tipo_A: ordem ja usa o tipo de A em nivel mais alto
  #      (M chernozemico, O = histico).
  #  - skip_sat_bases: ordem ja usa V em nivel mais alto (e.g.
  #      ordens com classes Distrofico/Eutrofico nos GGs: L, C, P,
  #      N, R [exceto RQ], T, S [parcial], F, V).
  #  - skip_alico: ordem ja usa carater alitico em nivel mais alto.
  #  - mineralogia_areia: ordem se beneficia da mineralogia da areia.
  #      Aplicavel a Cambissolos, Chernossolos, Gleissolos, Luvissolos,
  #      Neossolos (excepto Quartzarenicos), Nitossolos, Planossolos,
  #      Plintossolos, Vertissolos (Cap 18, p 286).
  #  - mineralogia_argila_lat: somente Latossolos (e opcionalmente
  #      Argissolos, Cambissolos, Plintossolos com info da argila).
  #  - skip_atividade_argila: ordem ja usa atividade da argila em
  #      nivel mais alto (Latossolos = Tb por definicao; Chernossolos /
  #      Luvissolos / Vertissolos = Ta por definicao).
  #  - skip_oxidos_ferro: ordem ja usa Fe2O3 em nivel mais alto
  #      (Latossolos *f / Argissolos *f / Cambissolos *f / Nitossolos
  #      *f / Plintossolos *f / Vertissolos sem Fe).
  #  - andico: aplicavel para Cambissolos Histicos e Organossolos
  #      Folicos (sera filtrado por sg_code no motor).
  list(
    "P" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = FALSE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = FALSE),
    "L" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = FALSE,
                  mineralogia_argila_lat = TRUE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = FALSE),
    "C" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = TRUE),  # Cambissolos Histicos
    "M" = list(use_subgrupamento = FALSE, skip_tipo_A = TRUE,
                  skip_sat_bases = TRUE, skip_alico = FALSE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = FALSE),
    "E" = list(use_subgrupamento = TRUE,  skip_tipo_A = FALSE,
                  skip_sat_bases = FALSE, skip_alico = FALSE,
                  mineralogia_areia = FALSE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = TRUE,
                  andico = FALSE),
    "G" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = FALSE, skip_alico = FALSE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = TRUE,
                  andico = FALSE),
    "N" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = FALSE),
    "R" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = FALSE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = FALSE),
    "T" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = TRUE,
                  andico = FALSE),
    "S" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = TRUE,
                  andico = FALSE),
    "F" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = TRUE, skip_alico = TRUE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = FALSE,
                  andico = FALSE),
    "V" = list(use_subgrupamento = FALSE, skip_tipo_A = FALSE,
                  skip_sat_bases = FALSE, skip_alico = FALSE,
                  mineralogia_areia = TRUE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = FALSE,
                  skip_oxidos_ferro = TRUE,
                  andico = FALSE),
    "O" = list(use_subgrupamento = FALSE, skip_tipo_A = TRUE,
                  skip_textura = TRUE,  # v0.9.297: material subjacente instead
                  skip_sat_bases = TRUE, skip_alico = FALSE,
                  mineralogia_areia = FALSE,
                  mineralogia_argila_lat = FALSE,
                  skip_atividade_argila = TRUE,
                  skip_oxidos_ferro = TRUE,
                  andico = TRUE)  # Organossolos Folicos
  )
}


#' Classifica um perfil no 5o nivel categorico do SiBCS (Familia)
#'
#' Aplica as dimensoes pertinentes a ordem do solo e devolve uma
#' lista nomeada de \code{\link{FamilyAttribute}}. O label
#' textual da Familia eh formado adicionando-se cada \code{value}
#' nao-nulo apos a designacao do 4o nivel, separados por
#' virgulas (Cap 18, p 281).
#'
#' Esta funcao NAO eh uma chave determinista: cada perfil recebe
#' SIMULTANEAMENTE todos os adjetivos pertinentes (multi-rotulo).
#'
#' @section Status v0.7.14.A:
#' Implementadas 5 dimensoes -- grupamento textural, subgrupamento
#' textural, distribuicao de cascalhos, constituicao esqueletica,
#' tipo de horizonte superficial. Outras dimensoes (prefixos epi/
#' meso/endo, saturacao de bases, alico, mineralogia, atividade da
#' argila, oxidos de ferro, andico, especificos de Organossolos)
#' adicionadas em sub-commits subsequentes.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param ordem_code Codigo da ordem (1 letra: "P", "L", ...). Se
#'        \code{NULL}, sera derivado de \code{sg_code}.
#' @param sg_code Codigo do subgrupo do 4o nivel (e.g. "PVdAr").
#'        Opcional; usado para ajustes especificos por SG (e.g.
#'        forcar subgrupamento textural em arenicos/espessarenicos).
#' @param max_depth_cm Profundidade da secao de controle (default
#'        200 cm).
#' @param nome_superior Nome da classe nos niveis mais altos (e.g. o
#'        nome do subgrupo). Opcional; quando ja diz Eutroficos /
#'        Distroficos, a saturacao por bases nao e repetida, e quando ja
#'        diz Aluminicos, o termo "alico" nao e repetido (Cap 18, p 285).
#' @return Lista nomeada de \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, pp 281-288.
#' @export
classify_sibcs_familia <- function(pedon,
                                       ordem_code   = NULL,
                                       sg_code      = NULL,
                                       max_depth_cm = 200,
                                       nome_superior = NULL) {
  # v0.9.400: one memo scope for the length of this call (R/memo.R)
  if (.memo_open()) on.exit(.memo_close(), add = TRUE)
  if (is.null(ordem_code) && !is.null(sg_code)) {
    ordem_code <- substr(sg_code, 1L, 1L)
  }
  if (is.null(ordem_code)) {
    rlang::abort("ordem_code ou sg_code deve ser fornecido")
  }
  cfg_map <- .familia_dimensoes_por_ordem()
  cfg <- cfg_map[[ordem_code]] %||% list(use_subgrupamento = FALSE,
                                            skip_tipo_A = FALSE,
                                            skip_sat_bases = FALSE,
                                            skip_alico = FALSE,
                                            mineralogia_areia = FALSE,
                                            mineralogia_argila_lat = FALSE,
                                            skip_atividade_argila = FALSE,
                                            skip_oxidos_ferro = FALSE,
                                            andico = FALSE)

  nome <- if (is.null(nome_superior)) "" else paste(nome_superior, collapse = " ")
  # v0.9.458 (audit F9, F11; decision of 0.9.297): the base saturation and
  # the "alico" are left out where the class itself already says them, read
  # on its name (below), and in the Chernossolos and Luvissolos, whose order
  # asks the high V (Cap 3, pp. 90, 95). Until v0.9.457 they were also left
  # out by order, in most orders.
  cfg$skip_sat_bases <- ordem_code %in% c("M", "T")
  cfg$skip_alico <- FALSE
  # v0.9.458 (audit F2): the subgrupamento of the arenicos and espessarenicos
  # of the Argissolos, Luvissolos, Planossolos and Plintossolos, read on the
  # name; until v0.9.457 on the end of the code, which half of them missed
  if (ordem_code %in% c("P", "T", "S", "F") &&
        grepl("ar(\u00ea|e)nicos|espessar(\u00ea|e)nicos", nome, ignore.case = TRUE))
    cfg$use_subgrupamento <- TRUE
  if (!is.null(sg_code) && grepl("(Ar|Ea)$", sg_code)) {
    cfg$use_subgrupamento <- TRUE
  }
  # v0.9.458 (audit F1, reading R34 a): the textural group is for every class
  # "a excecao dos Neossolos Quartzarenicos" (p. 282); they take the
  # subgrupamento
  if (grepl("Quartzar(\u00ea|e)nicos", nome, ignore.case = TRUE))
    cfg$use_subgrupamento <- TRUE
  # v0.9.458 (audit F16, F17): among the Neossolos only the Litolicos and the
  # Regoliticos take the iron oxides (p. 287)
  if (ordem_code == "R" &&
        !grepl("Lit(\u00f3|o)licos|Regol(\u00ed|i)ticos", nome, ignore.case = TRUE))
    cfg$skip_oxidos_ferro <- TRUE
  # v0.9.458 (audit F18): nor where the great group already says them
  if (grepl("f(\u00e9|e)rricos", nome, ignore.case = TRUE))
    cfg$skip_oxidos_ferro <- TRUE
  # v0.9.458 (audit F20): the andico for the Cambissolos Histicos and the
  # Organossolos Folicos only (p. 287)
  if (!grepl("Cambissolos H(\u00ed|i)sticos|Organossolos F(\u00f3|o)licos", nome,
             ignore.case = TRUE))
    cfg$andico <- FALSE

  out <- list()

  # v0.9.297: the Organossolos give the texture of the material under the
  # organic one (Cap 18, p 288; "material subjacente" below), not a
  # textural group of the profile (Hugo's decision, 2026-10-28).
  if (!isTRUE(cfg$skip_textura)) {
    # Dimensao 1 / 2: textura -- mutuamente exclusivas
    if (isTRUE(cfg$use_subgrupamento)) {
      out$subgrupamento_textural <-
        familia_subgrupamento_textural(pedon, max_depth_cm = max_depth_cm)
    } else {
      out$grupamento_textural <-
        familia_grupamento_textural(pedon, max_depth_cm = max_depth_cm)
    }

    # Dimensao 3: cascalhos
    out$distribuicao_cascalhos <-
      familia_distribuicao_cascalhos(pedon, max_depth_cm = max_depth_cm)

    # Dimensao 4: esqueletica
    out$constituicao_esqueletica <-
      familia_constituicao_esqueletica(pedon, max_depth_cm = max_depth_cm)
  }

  # v0.9.458 (audit F23): the concretions, with the prefix of their depth
  # ("endoconcrecionario", p. 81), where the class does not say them
  if (!grepl("concrecion|petroplint|P(\u00e9|e)tricos", nome, ignore.case = TRUE)) {
    out$concrecionario <- familia_concrecionario(pedon)
  }

  # Dimensao 5: tipo de A diagnostico
  if (!isTRUE(cfg$skip_tipo_A)) {
    out$tipo_horizonte_superficial <-
      familia_tipo_horizonte_superficial(pedon)
    # v0.9.458 (audit F8): "exceto para as que ja os consideram em nivel
    # categorico mais elevado" (p. 284): a type the name already says
    v <- out$tipo_horizonte_superficial$value
    if (!is.null(v) &&
          ((v == "h\u00famico" && grepl("h(\u00fa|u)mic", nome, ignore.case = TRUE)) ||
           (v == "h\u00edstico" && grepl("h(\u00ed|i)stic", nome, ignore.case = TRUE)) ||
           (v == "chernoz\u00eamico" && grepl("chernoss(\u00f3|o)lic", nome, ignore.case = TRUE))))
      out$tipo_horizonte_superficial$value <- NULL
  }

  # v0.9.297: "exceto para as que ja a consideram em nivel categorico mais
  # elevado" (Cap 18, p 285) is read on the class itself: a name that
  # already says Eutroficos / Distroficos takes no base saturation, and one
  # that already says Aluminicos takes no "alico" (Hugo's decision,
  # 2026-10-28). Until then Gleissolos Haplicos Ta Eutroficos repeated
  # "eutrofico".
  # v0.9.458: the Eutroferricos, Distroferricos, Eutrocoesos and Distrocoesos
  # say it too
  if (grepl("(eutr|distr)(\u00f3|o)", nome, ignore.case = TRUE)) {
    cfg$skip_sat_bases <- TRUE
  }
  if (grepl("alum(\u00ed|i)nic", nome, ignore.case = TRUE)) {
    cfg$skip_alico <- TRUE
  }

  # Dimensao 6 (v0.7.14.B): saturacao por bases (V)
  if (!isTRUE(cfg$skip_sat_bases)) {
    out$saturacao_bases <- familia_saturacao_bases(pedon)
  }

  # Dimensao 7 (v0.7.14.B): saturacao por aluminio (alico)
  if (!isTRUE(cfg$skip_alico)) {
    out$saturacao_aluminio <- familia_saturacao_aluminio(pedon)
  }

  # Dimensao 8 (v0.7.14.C): mineralogia da fracao areia
  if (isTRUE(cfg$mineralogia_areia)) {
    out$mineralogia_areia <- familia_mineralogia_areia(
      pedon, max_depth_cm = max_depth_cm
    )
  }

  # Dimensao 9 (v0.7.14.C): mineralogia da fracao argila (Latossolos)
  if (isTRUE(cfg$mineralogia_argila_lat)) {
    out$mineralogia_argila <- familia_mineralogia_argila_latossolo(
      pedon, max_depth_cm = max_depth_cm
    )
  }

  # Dimensao 10 (v0.7.14.C): atividade da argila
  if (!isTRUE(cfg$skip_atividade_argila)) {
    out$atividade_argila <- familia_atividade_argila(pedon)
  }

  # Dimensao 11 (v0.7.14.C): teor de oxidos de ferro
  if (!isTRUE(cfg$skip_oxidos_ferro)) {
    # v0.9.458 (audit F19): the Nitossolos are ferricos from 150 g/kg (p. 42)
    out$oxidos_ferro <- familia_oxidos_ferro(
      pedon, min_ferrico_pct = if (ordem_code == "N") 15 else 18)
  }

  # Dimensao 12 (v0.7.14.C): propriedades andicas
  # Sempre testavel quando ordem permite, MAS so retornara value
  # nao-nulo para subgrupos histicos (Cambissolos / Organossolos Folicos)
  if (isTRUE(cfg$andico)) {
    out$andico <- familia_andico(pedon)
  }

  # Dimensoes 13-15 (v0.7.14.D): especificas de Organossolos
  if (ordem_code == "O") {
    out$material_subjacente <-
      familia_organossolo_material_subjacente(pedon,
                                                 max_depth_cm = max_depth_cm)
    out$espessura_organica <- familia_organossolo_espessura(pedon)
    out$lenhosidade <- familia_organossolo_lenhosidade(pedon)
  }

  out
}


# ---- v0.7.14.B: prefixos epi/meso/endo + saturacoes ----------------------

#' Familia: concrecoes (Cap 18, p 81, 284-285; v0.9.458, audit F23)
#'
#' The petroplinthite of the caracter or the horizonte concrecionario, with
#' the prefix of the depth where it begins: "epiconcrecionario",
#' "mesoconcrecionario", "endoconcrecionario" (the example of p. 81). Read
#' from what the survey records (a "cn" designation, the site field
#' \code{petroplinthite_present}); a field observation, absent when not
#' recorded.
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{FamilyAttribute}}.
#' @noRd
familia_concrecionario <- function(pedon) {
  cc <- carater_concrecionario(pedon, max_depth_cm = 200)
  hc <- horizonte_concrecionario(pedon)
  h <- pedon$horizons
  L <- unique(c(cc$layers, if (isTRUE(hc$passed)) hc$layers))
  prefixo <- if (length(L)) .classifica_prefixo_profundidade(h$top_cm[L]) else NULL
  classe <- if (isTRUE(cc$passed) || isTRUE(hc$passed))
              paste0(prefixo %||% "", "concrecion\u00e1rio") else NULL
  FamilyAttribute$new(
    name = "concrecionario", value = classe,
    evidence = list(carater_concrecionario = cc$passed,
                    horizonte_concrecionario = hc$passed, layers = L),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, pp 81, 284-285"
  )
}

# Helper interno: recebe vetor de top_cm onde um atributo ocorre,
# devolve "epi" / "meso" / "endo" / NULL (atributo nao ocorre).
.classifica_prefixo_profundidade <- function(tops_cm) {
  tops_cm <- tops_cm[!is.na(tops_cm)]
  if (length(tops_cm) == 0L) return(NULL)
  topo_min <- min(tops_cm)
  if (topo_min < 50)          "epi"
  else if (topo_min < 100)    "meso"
  else                          "endo"
}


#' Familia: prefixo de profundidade epi-/meso-/endo- (Cap 18, p 284-285)
#'
#' Classifica a profundidade onde um diagnostico ocorre em
#' um dos tres prefixos:
#' \itemize{
#'   \item \code{epi-}: topo da primeira camada que satisfaz < 50 cm
#'   \item \code{meso-}: topo da primeira camada em [50, 100) cm
#'   \item \code{endo-}: topo da primeira camada em >= 100 cm
#' }
#'
#' Wrapper generico para ser usado com qualquer
#' \code{\link{DiagnosticResult}}. Retorna NULL se o diagnostico
#' nao passou ou se nao ha camadas identificadas.
#'
#' @param diag Um \code{\link{DiagnosticResult}} com \code{layers}
#'        (indices de horizontes que satisfazem o atributo).
#' @param horizons \code{data.table} de horizontes do pedon.
#' @return String "epi" / "meso" / "endo" ou NULL.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 284-285.
#' @noRd
familia_prefixo_profundidade <- function(diag, horizons) {
  if (!isTRUE(diag$passed)) return(NULL)
  layers <- diag$layers %||% integer(0)
  if (length(layers) == 0L) return(NULL)
  tops <- horizons$top_cm[layers]
  .classifica_prefixo_profundidade(tops)
}


#' Familia: saturacao por bases (Cap 18, p 285)
#'
#' Retorna \code{"eutrofico"} (V >= 50\%) ou \code{"distrofico"}
#' (V < 50\%) baseado na media ponderada de \code{bs_pct} na
#' secao de controle. Pode ser combinado com prefixos
#' epi-/meso-/endo- via \code{familia_prefixo_profundidade}.
#'
#' Aplicavel a todas as classes que ainda nao consideram saturacao
#' por bases em nivel categorico mais alto (p.ex. Latossolos
#' Eutroficos / Distroficos ja a consideram).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default
#'        150 cm; p. 31 do SiBCS define a secao de controle dos
#'        Argissolos / Latossolos como 0-150 cm de B).
#' @param threshold Limiar de eutrofico (default 50\%).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 31; Cap 18,
#'             p 285.
#' @noRd
familia_saturacao_bases <- function(pedon, max_depth_cm = 150,
                                       threshold = 50) {
  # v0.9.458 (audit F10, reading R36 a): V is taken in the subsurface
  # diagnostic horizon, B or C (Cap 1, p. 31): the B layers (BC out), or the C
  # with no B; no prefix epi-, meso-, endo- until "quando pertinente" has a
  # reading. Until v0.9.457 every horizon within 150 cm, the A included.
  h <- pedon$horizons
  dm <- .desg_master(h$designation, site = pedon$site)
  b <- !is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm)
  hh <- if (any(b)) h[b, , drop = FALSE]
        else h[!is.na(dm) & grepl("^C", dm), , drop = FALSE]
  v <- if (nrow(hh)) .weighted_avg_in_depth(hh, "bs_pct", max_depth_cm = max_depth_cm)
       else NA_real_
  if (is.na(v)) {
    return(FamilyAttribute$new(
      name = "saturacao_bases", value = NULL,
      evidence = list(reason = "bs_pct nao informado no B ou C"),
      missing = "bs_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 31"
    ))
  }
  classe <- if (v >= threshold) "eutr\u00f3fico" else "distr\u00f3fico"
  FamilyAttribute$new(
    name = "saturacao_bases", value = classe,
    evidence = list(bs_pct_avg = v, threshold = threshold,
                      max_depth_cm = max_depth_cm,
                      horizon = if (any(b)) "B" else "C"),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 31; Cap 18, p 285"
  )
}


#' Familia: saturacao por aluminio -- "alico" (Cap 18, p 285)
#'
#' Aplica o termo "alico" quando, em qualquer camada do horizonte
#' B (ou C, na ausencia de B):
#' \itemize{
#'   \item al_sat_pct >= 50\% (saturacao por Al = 100*Al/(S+Al)),
#'   \item E al_cmol > 0.5 cmolc/kg.
#' }
#' Quando aplicavel, o prefixo de profundidade (epi-/meso-/endo-)
#' eh determinado pelo topo da primeira camada que satisfaz, e
#' concatenado ao adjetivo: "epialico", "mesoalico", "endoalico".
#'
#' Aplicavel a classes cujo carater alumınico nao tenha sido
#' considerado em nivel categorico mais alto (p.ex. Argissolos
#' Aluminicos ja o usam).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_al_sat Default 50.
#' @param min_al_cmol Default 0.5.
#' @return \code{\link{FamilyAttribute}} com \code{value} igual a
#'         \code{"epialico"} / \code{"mesoalico"} / \code{"endoalico"}
#'         ou NULL.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 285.
#' @noRd
familia_saturacao_aluminio <- function(pedon,
                                          min_al_sat = 50,
                                          min_al_cmol = 0.5) {
  h <- pedon$horizons
  # v0.9.458 (audit F12, reading R32 a): any mineral layer, the A included,
  # whose depth gives the prefix ("epialico"); until v0.9.457 the B and C
  dm <- .desg_master(h$designation, site = pedon$site)
  layers_b <- which(is.na(dm) | !grepl("^(R|H|O)", dm))
  if (length(layers_b) == 0L) {
    return(FamilyAttribute$new(
      name = "saturacao_aluminio", value = NULL,
      evidence = list(reason = "no mineral horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 285"
    ))
  }
  als <- h$al_sat_pct[layers_b]
  alc <- h$al_cmol[layers_b]
  miss <- character(0)
  if (all(is.na(als))) miss <- c(miss, "al_sat_pct")
  if (all(is.na(alc))) miss <- c(miss, "al_cmol")
  if (length(miss) > 0L) {
    return(FamilyAttribute$new(
      name = "saturacao_aluminio", value = NULL,
      evidence = list(reason = "Al insuficiente"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 285"
    ))
  }
  passes <- !is.na(als) & !is.na(alc) &
              als >= min_al_sat & alc > min_al_cmol
  if (!any(passes)) {
    return(FamilyAttribute$new(
      name = "saturacao_aluminio", value = NULL,
      evidence = list(reason = "nenhuma camada B/C atinge alico"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 285"
    ))
  }
  passing_layers <- layers_b[passes]
  prefixo <- .classifica_prefixo_profundidade(h$top_cm[passing_layers])
  classe <- if (is.null(prefixo)) "\u00e1lico" else paste0(prefixo, "\u00e1lico")
  FamilyAttribute$new(
    name = "saturacao_aluminio", value = classe,
    evidence = list(passing_layers = passing_layers,
                      al_sat_pct = als[passes],
                      al_cmol    = alc[passes],
                      prefixo    = prefixo),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 285"
  )
}


# ---- v0.7.14.C: mineralogia + atividade da argila + oxidos Fe + andico ---

#' Familia: mineralogia da fracao areia (Cap 18, p 286)
#'
#' Identifica predominio de minerais facilmente alteraveis na
#' fracao areia (>= 0,05 mm) na secao de controle. Classes:
#' \itemize{
#'   \item \code{micacea}: \code{sand_mica_pct >= 15} (\% volume).
#'   \item \code{anfibolitica}: \code{sand_amphibole_pct >= 15}.
#'   \item \code{feldspatica}: \code{sand_feldspar_pct >= 15}.
#' }
#'
#' Quando os percentuais especificos estao ausentes, busca a
#' coluna \code{sand_mineralogy} (atalho qualitativo, valores
#' aceitos: "micacea", "anfibolitica", "feldspatica").
#'
#' Aplicavel a Cambissolos, Chernossolos, Gleissolos, Luvissolos,
#' Neossolos (excepto Quartzarenicos), Nitossolos, Planossolos,
#' Plintossolos e Vertissolos.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 200).
#' @param threshold Limiar de \% volume (default 15).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 286.
#' @noRd
familia_mineralogia_areia <- function(pedon, max_depth_cm = 200,
                                          threshold = 15) {
  h <- pedon$horizons
  pcts <- list(
    micacea     = .weighted_avg_in_depth(h, "sand_mica_pct",
                                              max_depth_cm = max_depth_cm),
    anfibolitica = .weighted_avg_in_depth(h, "sand_amphibole_pct",
                                              max_depth_cm = max_depth_cm),
    feldspatica  = .weighted_avg_in_depth(h, "sand_feldspar_pct",
                                              max_depth_cm = max_depth_cm)
  )
  # Tenta % explicito primeiro
  qualifying <- vapply(pcts, function(p) !is.na(p) && p >= threshold,
                          logical(1))
  classe <- NULL
  if (any(qualifying)) {
    # Se mais de um qualifica, retorna o de maior valor
    vals <- unlist(pcts)
    vals[!qualifying] <- -Inf
    key <- names(vals)[which.max(vals)]
    classe <- c(micacea = "mic\u00e1cea", anfibolitica = "anfibol\u00edtica",
                feldspatica = "feldsp\u00e1tica")[[key]]
  } else {
    # Fallback: coluna qualitativa sand_mineralogy
    sm <- h$sand_mineralogy
    if (!is.null(sm)) {
      tops <- h$top_cm
      bots <- h$bottom_cm
      ok <- !is.na(sm) & !is.na(tops) & !is.na(bots) &
              tops < max_depth_cm
      if (any(ok)) {
        candidates <- unique(sm[ok])
        candidates <- candidates[candidates %in%
                                     c("mic\u00e1cea", "anfibol\u00edtica",
                                       "feldsp\u00e1tica")]
        if (length(candidates) >= 1) classe <- candidates[1]
      }
    }
  }
  miss <- character(0)
  if (all(vapply(pcts, is.na, logical(1)))) {
    if (is.null(classe)) {
      miss <- c("sand_mica_pct", "sand_amphibole_pct",
                  "sand_feldspar_pct", "sand_mineralogy")
    }
  }
  FamilyAttribute$new(
    name = "mineralogia_areia", value = classe,
    evidence = list(pcts = pcts, threshold = threshold,
                      max_depth_cm = max_depth_cm),
    missing = miss,
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 286"
  )
}


#' Familia: mineralogia da fracao argila para Latossolos
#' (Cap 18, p 286-287)
#'
#' Classifica via Ki = SiO2/(Al2O3) e Kr = SiO2/(Al2O3 + Fe2O3)
#' molares (helpers \code{\link{compute_ki}} / \code{\link{compute_kr}}):
#' \itemize{
#'   \item \code{caulinitico}: Ki > 0.75 e Kr > 0.75
#'   \item \code{caulinitico-oxidico}: Ki > 0.75 e Kr <= 0.75
#'   \item \code{gibsitico-oxidico}: Ki <= 0.75 e Kr <= 0.75
#'   \item \code{oxidico}: Kr <= 0.75 (predominio Fe2O3 + Al2O3)
#' }
#'
#' Aplicavel principalmente para Latossolos; tambem pode ser
#' usado em Argissolos, Cambissolos e Plintossolos quando ha
#' informacao de mineralogia da argila pelo menos semiquantitativa.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 200).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 286-287.
#' @noRd
familia_mineralogia_argila_latossolo <- function(pedon,
                                                    max_depth_cm = 200) {
  h <- pedon$horizons
  sio2 <- .weighted_avg_in_depth(h, "sio2_sulfuric_pct",
                                    max_depth_cm = max_depth_cm)
  al2o3 <- .weighted_avg_in_depth(h, "al2o3_sulfuric_pct",
                                     max_depth_cm = max_depth_cm)
  fe2o3 <- .weighted_avg_in_depth(h, "fe2o3_sulfuric_pct",
                                     max_depth_cm = max_depth_cm)
  miss <- character(0)
  if (is.na(sio2)) miss <- c(miss, "sio2_sulfuric_pct")
  if (is.na(al2o3)) miss <- c(miss, "al2o3_sulfuric_pct")
  if (is.na(fe2o3)) miss <- c(miss, "fe2o3_sulfuric_pct")
  if (length(miss) > 0L) {
    return(FamilyAttribute$new(
      name = "mineralogia_argila", value = NULL,
      evidence = list(reason = "Ki/Kr nao computavel"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 286-287"
    ))
  }
  ki <- compute_ki(sio2, al2o3)
  kr <- compute_kr(sio2, al2o3, fe2o3)
  classe <- if (is.na(ki) || is.na(kr)) NULL
            else if (ki > 0.75 && kr > 0.75) "caulin\u00edtico"
            else if (ki > 0.75 && kr <= 0.75) "caulin\u00edtico-ox\u00eddico"
            else if (ki <= 0.75 && kr <= 0.75) "gibs\u00edtico-ox\u00eddico"
            else NULL
  FamilyAttribute$new(
    name = "mineralogia_argila", value = classe,
    evidence = list(sio2_sulfuric_pct = sio2,
                      al2o3_sulfuric_pct = al2o3,
                      fe2o3_sulfuric_pct = fe2o3,
                      ki = ki, kr = kr),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 286-287"
  )
}


#' Familia: mineralogia da fracao argila (geral, nao-Latossolos)
#'
#' Classifica a mineralogia da argila para Argissolos, Cambissolos,
#' Plintossolos, Luvissolos, Nitossolos, Vertissolos, Chernossolos,
#' Planossolos, Gleissolos quando ha informacao quantitativa de
#' atividade da argila e/ou Ki/Kr. Cobre as classes nao endereçadas
#' por \code{familia_mineralogia_argila_latossolo}:
#' \itemize{
#'   \item \code{esmectitica}: T_argila >= \code{ta_threshold} (default
#'         27 cmolc/kg argila), indicando dominancia de argilas 2:1
#'         expansivas (esmectita / vermiculita / micas hidratadas).
#'   \item \code{caulinitica}: Ki >= \code{ki_caulinitico_min} (default
#'         0.75) e Kr >= \code{kr_caulinitico_min} (default 0.75),
#'         alem de T_argila < \code{ta_threshold}.
#'   \item \code{oxidica}: Kr < \code{kr_caulinitico_min}, indicando
#'         predominancia de oxihidrooxidos de Fe e Al.
#'   \item \code{mista}: nenhum dos outros gates fechou
#'         conclusivamente -- evidencia heterogenea ou incompleta.
#' }
#' Quando os tres atributos (T_argila, Ki, Kr) estiverem ausentes, o
#' resultado fica \code{NULL} e os atributos faltantes sao reportados.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 200).
#' @param ta_threshold Limite cmolc/kg argila para esmectitica
#'        (default 27).
#' @param ki_caulinitico_min Limite Ki para caulinitica (default 0.75).
#' @param kr_caulinitico_min Limite Kr para caulinitica vs oxidica
#'        (default 0.75).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 286-287.
#' @export
familia_mineralogia_argila_geral <- function(pedon,
                                                max_depth_cm        = 200,
                                                ta_threshold        = 27,
                                                ki_caulinitico_min  = 0.75,
                                                kr_caulinitico_min  = 0.75) {
  h <- pedon$horizons

  cec  <- .weighted_avg_in_depth(h, "cec_cmol",  max_depth_cm = max_depth_cm)
  clay <- .weighted_avg_in_depth(h, "clay_pct",  max_depth_cm = max_depth_cm)
  ta   <- if (!is.na(cec) && !is.na(clay) && clay > 0) cec * 100 / clay else NA_real_

  sio2  <- .weighted_avg_in_depth(h, "sio2_sulfuric_pct",  max_depth_cm = max_depth_cm)
  al2o3 <- .weighted_avg_in_depth(h, "al2o3_sulfuric_pct", max_depth_cm = max_depth_cm)
  fe2o3 <- .weighted_avg_in_depth(h, "fe2o3_sulfuric_pct", max_depth_cm = max_depth_cm)
  ki    <- if (!is.na(sio2) && !is.na(al2o3))                 compute_ki(sio2, al2o3)               else NA_real_
  kr    <- if (!is.na(sio2) && !is.na(al2o3) && !is.na(fe2o3)) compute_kr(sio2, al2o3, fe2o3)        else NA_real_

  miss <- character(0)
  if (is.na(ta) && is.na(ki) && is.na(kr)) {
    if (is.na(cec))  miss <- c(miss, "cec_cmol")
    if (is.na(clay)) miss <- c(miss, "clay_pct")
    if (is.na(sio2)) miss <- c(miss, "sio2_sulfuric_pct")
    if (is.na(al2o3)) miss <- c(miss, "al2o3_sulfuric_pct")
    if (is.na(fe2o3)) miss <- c(miss, "fe2o3_sulfuric_pct")
    return(FamilyAttribute$new(
      name = "mineralogia_argila", value = NULL,
      evidence = list(reason = "T_argila e Ki/Kr ausentes"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 286-287"
    ))
  }

  # v0.9.458 (audit F22): the text has only the Ki/Kr classes (p. 286),
  # for the Latossolos and, with data, the Argissolos, Cambissolos and
  # Plintossolos; the "esmectitica" (T >= 27) and "mista" of v0.7.14 are not
  # in it. The activity is still reported in the evidence.
  classe <- if (is.na(ki) || is.na(kr)) NULL
            else if (ki > ki_caulinitico_min && kr > kr_caulinitico_min) "caulin\u00edtico"
            else if (ki > ki_caulinitico_min && kr <= kr_caulinitico_min) "caulin\u00edtico-ox\u00eddico"
            else if (ki <= ki_caulinitico_min && kr <= kr_caulinitico_min) "gibs\u00edtico-ox\u00eddico"
            else NULL

  FamilyAttribute$new(
    name = "mineralogia_argila", value = classe,
    evidence = list(ta_argila = ta, ki = ki, kr = kr,
                      cec_cmol = cec, clay_pct = clay,
                      sio2_sulfuric_pct = sio2,
                      al2o3_sulfuric_pct = al2o3,
                      fe2o3_sulfuric_pct = fe2o3),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 286-287"
  )
}


#' Familia: subgrupamento de atividade da fracao argila (Cap 18, p 287)
#'
#' Classifica pela CTC da fracao argila T = (cec_cmol * 100 / clay_pct):
#' \itemize{
#'   \item \code{Tmb}: T < 8 cmolc/kg argila (muito baixa)
#'   \item \code{Tmob}: 8 <= T < 17 (moderadamente baixa)
#'   \item \code{Tm}: 17 <= T < 27 (media)
#'   \item \code{Tmoa}: 27 <= T < 40 (moderadamente alta)
#'   \item \code{Tma}: T >= 40 (muito alta)
#' }
#'
#' Considerada na maior parte do horizonte B (ou C, na ausencia de B).
#' Nao aplicavel a solos de classe textural areia ou areia franca
#' (clay < 15 g kg-1 = 1,5\%).
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 150).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 287.
#' @noRd
familia_atividade_argila <- function(pedon, max_depth_cm = 200) {
  # v0.9.458 (audit F13, F14): "na maior parte do horizonte B (inclusive BA)
  # ou no horizonte C (inclusive CA), quando nao existe B, dentro da secao de
  # controle" and "nao e utilizado para solos de classes de textura areia e
  # areia franca" (p. 287): the B layers (BC out), or the C with no B, the
  # ratio of their thickness-weighted CEC and clay; not applied when their
  # texture is areia or areia franca. Until v0.9.457 every horizon within
  # 150 cm, the A included, and a clay under 1.5 % was the only exclusion.
  h <- pedon$horizons
  dm <- .desg_master(h$designation, site = pedon$site)
  b <- !is.na(dm) & grepl("^B", dm) & !grepl("^B/?C", dm)
  hh <- if (any(b)) h[b, , drop = FALSE]
        else h[!is.na(dm) & grepl("^C", dm), , drop = FALSE]
  cec <- if (nrow(hh)) .weighted_avg_in_depth(hh, "cec_cmol", max_depth_cm = max_depth_cm) else NA_real_
  clay <- if (nrow(hh)) .weighted_avg_in_depth(hh, "clay_pct", max_depth_cm = max_depth_cm) else NA_real_
  silt <- if (nrow(hh)) .weighted_avg_in_depth(hh, "silt_pct", max_depth_cm = max_depth_cm) else NA_real_
  miss <- character(0)
  if (is.na(cec)) miss <- c(miss, "cec_cmol")
  if (is.na(clay)) miss <- c(miss, "clay_pct")
  if (length(miss) > 0L) {
    return(FamilyAttribute$new(
      name = "atividade_argila", value = NULL,
      evidence = list(reason = "CEC ou clay nao informado no B ou C"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  sand <- if (nrow(hh)) .weighted_avg_in_depth(hh, "sand_pct", max_depth_cm = max_depth_cm) else NA_real_
  if (is.na(silt) && !is.na(sand)) silt <- max(0, 100 - sand - clay)
  fine <- .francoarenosa_or_finer(silt, clay)
  if (is.na(fine)) {
    return(FamilyAttribute$new(
      name = "atividade_argila", value = NULL,
      evidence = list(reason = "classe textural indecidida (areia ou areia franca?)",
                        clay_pct = clay),
      missing = "silt_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  if (isFALSE(fine)) {
    return(FamilyAttribute$new(
      name = "atividade_argila", value = NULL,
      evidence = list(reason = "textura areia/areia franca",
                        clay_pct = clay, silt_pct = silt),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  T_argila <- cec * 100 / clay
  # v0.9.530 (Hugo, 2026-12-31): a T exactly on a limit opens the class above
  classe <- if (!.limit_ge(T_argila, 8)) "Tmb"
            else if (!.limit_ge(T_argila, 17)) "Tmob"
            else if (!.limit_ge(T_argila, 27)) "Tm"
            else if (!.limit_ge(T_argila, 40)) "Tmoa"
            else "Tma"
  FamilyAttribute$new(
    name = "atividade_argila", value = classe,
    evidence = list(cec_cmol_avg = cec, clay_pct_avg = clay,
                      T_argila_cmol_kg = T_argila,
                      horizon = if (any(b)) "B" else "C"),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
  )
}


#' Familia: teor de oxidos de ferro (Cap 1, p 42)
#'
#' Classifica pelo teor de Fe2O3 (g/kg de solo, equivalente a
#' fe2o3_sulfuric_pct * 10) na maior parte do horizonte B:
#' \itemize{
#'   \item \code{hipoferrico}: < 80 g/kg (= < 8\%)
#'   \item \code{mesoferrico}: 80 - 180 g/kg ([8\%, 18\%))
#'   \item \code{ferrico}: 180 - 360 g/kg ([18\%, 36\%))
#'   \item \code{perferrico}: >= 360 g/kg (>= 36\%)
#' }
#'
#' Aplicavel a Argissolos, Cambissolos, Chernossolos, Latossolos,
#' Neossolos Litolicos, Neossolos Regoliticos, Nitossolos e
#' Plintossolos. Quando o atributo ja foi considerado em nivel
#' categorico mais alto (e.g. Latossolos Eutroferricos /
#' Distroferricos / Acriferricos), o motor de Familia pula esta
#' dimensao.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 150).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 42.
#' @noRd
familia_oxidos_ferro <- function(pedon, max_depth_cm = 150, min_ferrico_pct = 18) {
  h <- pedon$horizons
  b_layers <- which(!is.na(h$designation) & grepl("^B", .desg_master(h$designation, site = pedon$site)))
  # v0.9.458 (audit F16): the Neossolos Litolicos and Regoliticos, which take
  # the iron oxides (p. 287), have no B; their horizons are read
  if (length(b_layers) == 0L && any(!is.na(h$fe2o3_sulfuric_pct)))
    b_layers <- which(!is.na(h$fe2o3_sulfuric_pct))
  if (length(b_layers) == 0L) {
    return(FamilyAttribute$new(
      name = "oxidos_ferro", value = NULL,
      evidence = list(reason = "no B horizons"),
      missing = "designation",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 42"
    ))
  }
  fe_avg <- .weighted_avg_in_depth(h, "fe2o3_sulfuric_pct",
                                      max_depth_cm = max_depth_cm)
  if (is.na(fe_avg)) {
    return(FamilyAttribute$new(
      name = "oxidos_ferro", value = NULL,
      evidence = list(reason = "fe2o3_sulfuric_pct nao informado"),
      missing = "fe2o3_sulfuric_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 42"
    ))
  }
  classe <- if (fe_avg < 8) "hipof\u00e9rrico"
            else if (fe_avg < min_ferrico_pct) "mesof\u00e9rrico"
            else if (fe_avg < 36) "f\u00e9rrico"
            else "perf\u00e9rrico"
  FamilyAttribute$new(
    name = "oxidos_ferro", value = classe,
    evidence = list(fe2o3_sulfuric_pct_avg = fe_avg,
                      max_depth_cm = max_depth_cm),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 42"
  )
}


#' Familia: propriedades andicas (Cap 1, p 42-43)
#'
#' Aplica o termo "andico" quando, em qualquer horizonte:
#' \itemize{
#'   \item densidade do solo <= 0,9 g/cm3, E
#'   \item retencao de fosfato >= 85\%, E
#'   \item Alo + 0.5 * Feo >= 2\% (oxalato extraivel)
#' }
#'
#' Aplicavel para Cambissolos Histicos e Organossolos Folicos
#' (Cap 18 p 287), em fase de validacao.
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_db Densidade maxima (default 0.9 g/cm3).
#' @param min_pret Retencao minima de fosfato (default 85\%).
#' @param min_aloxfeox Limite de Alo + 0.5*Feo (default 2\%).
#' @return \code{\link{FamilyAttribute}} com \code{value} =
#'         \code{"andico"} ou NULL.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 1, p 42-43;
#'             Cap 18, p 287.
#' @noRd
familia_andico <- function(pedon, max_db = 0.9, min_pret = 85,
                              min_aloxfeox = 2) {
  h <- pedon$horizons
  db <- h$bulk_density_g_cm3
  pret <- h$phosphate_retention_pct
  alox <- h$al_ox_pct
  feox <- h$fe_ox_pct
  miss <- character(0)
  if (all(is.na(db))) miss <- c(miss, "bulk_density_g_cm3")
  if (all(is.na(pret))) miss <- c(miss, "phosphate_retention_pct")
  if (all(is.na(alox))) miss <- c(miss, "al_ox_pct")
  if (all(is.na(feox))) miss <- c(miss, "fe_ox_pct")
  if (length(miss) > 0L) {
    return(FamilyAttribute$new(
      name = "andico", value = NULL,
      evidence = list(reason = "criterios andicos nao computaveis"),
      missing = miss,
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 42-43"
    ))
  }
  passes <- !is.na(db) & db <= max_db &
              !is.na(pret) & pret >= min_pret &
              !is.na(alox) & !is.na(feox) &
              (alox + 0.5 * feox) >= min_aloxfeox
  classe <- if (any(passes)) "\u00e2ndico" else NULL
  FamilyAttribute$new(
    name = "andico", value = classe,
    evidence = list(passing_layers = which(passes),
                      max_db = max_db, min_pret = min_pret,
                      min_aloxfeox = min_aloxfeox),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 1, p 42-43"
  )
}


# ---- v0.7.14.D: Organossolos especificos (Cap 18, p 287-288) -------------

# Helper: identifica camadas orgânicas no perfil via designation
# H/O (horizontes organicos no SiBCS Cap 14).
.organic_layers <- function(h, site = NULL) {
  is_org <- !is.na(h$designation) & grepl("^[HO]", .desg_master(h$designation, site = site))
  # v0.9.458 (audit F21): organic material is defined by its carbon, 80 g/kg
  # or more (Cap 1); a layer with that carbon is organic whatever its
  # designation
  if (!is.null(h$oc_pct)) is_org <- is_org | (!is.na(h$oc_pct) & h$oc_pct >= 8)
  which(is_org)
}

# v0.9.297: the horizons without the organic ones (H/O), for the texture
# of the family. The textural group, the gravel class and the skeletal
# constitution describe mineral soil material (Cap 1, p 46-48), so an H or
# O horizon does not enter their averages, in any order (Hugo's decision,
# 2026-10-28).
.mineral_horizons <- function(h, site = NULL) {
  org <- .organic_layers(h, site = site)
  if (!length(org)) return(h)
  keep <- setdiff(seq_len(nrow(h)), org)
  h[keep, , drop = FALSE]
}


#' Familia: material subjacente em Organossolos (Cap 18, p 287)
#'
#' Identifica a textura da primeira camada nao-organica abaixo das
#' camadas organicas, na secao de controle. Retorna o grupamento
#' textural daquele material como adjetivo (e.g. "arenoso",
#' "argiloso").
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param max_depth_cm Profundidade da secao de controle (default 200).
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 287.
#' @noRd
familia_organossolo_material_subjacente <- function(pedon,
                                                       max_depth_cm = 200) {
  h <- pedon$horizons
  if (nrow(h) == 0L) {
    return(FamilyAttribute$new(
      name = "material_subjacente", value = NULL,
      evidence = list(reason = "no horizons"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  ord <- order(h$top_cm, na.last = TRUE)
  org <- .organic_layers(h, site = pedon$site)
  # Primeira camada nao-organica DEPOIS da ultima organica
  org_in_order <- ord[ord %in% org]
  if (length(org_in_order) == 0L) {
    return(FamilyAttribute$new(
      name = "material_subjacente", value = NULL,
      evidence = list(reason = "nenhuma camada organica encontrada"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  pos_last_org <- max(which(ord %in% org))
  candidates <- ord[seq_len(length(ord))][-seq_len(pos_last_org)]
  candidates <- candidates[!is.na(h$top_cm[candidates]) &
                              h$top_cm[candidates] < max_depth_cm]
  candidates <- setdiff(candidates, org)
  if (length(candidates) == 0L) {
    return(FamilyAttribute$new(
      name = "material_subjacente", value = NULL,
      evidence = list(reason = "no material mineral subjacente na SC"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  i <- candidates[1]
  clay <- h$clay_pct[i]
  sand <- h$sand_pct[i]
  if (is.na(clay) || is.na(sand)) {
    return(FamilyAttribute$new(
      name = "material_subjacente", value = NULL,
      evidence = list(reason = "textura mineral subjacente NA",
                        layer = i),
      missing = c("clay_pct", "sand_pct"),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  classe <- if (sand - clay > 70) "arenoso"
            else if (clay > 60) "muito_argiloso"
            else if (clay >= 35) "argiloso"
            else if (clay < 35 && sand < 15) "siltoso"
            else "medio"
  FamilyAttribute$new(
    name = "material_subjacente", value = classe,
    evidence = list(layer = i, clay_pct = clay, sand_pct = sand),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
  )
}


#' Familia: espessura > 100 cm de material organico em Organossolos
#' (Cap 18, p 287)
#'
#' Retorna \code{"espesso"} quando a soma das espessuras de
#' camadas organicas a partir da superficie excede 100 cm
#' (Cap 18 p 287: "Organossolos com mais de 100 cm de material
#' organico a partir da sua superficie").
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @param min_cm Default 100 cm.
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 287.
#' @noRd
familia_organossolo_espessura <- function(pedon, min_cm = 100) {
  h <- pedon$horizons
  org <- .organic_layers(h, site = pedon$site)
  if (length(org) == 0L) {
    return(FamilyAttribute$new(
      name = "espessura_organica", value = NULL,
      evidence = list(reason = "no organic layers"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
    ))
  }
  # v0.9.458 (audit F21): "mais de 100 cm de material organico a partir da
  # sua superficie" (p. 288): the organic layers continuous from the top
  oo <- order(h$top_cm); thk <- 0
  for (j in oo) {
    if (j %in% org) thk <- thk + max(h$bottom_cm[j] - h$top_cm[j], 0, na.rm = TRUE)
    else break
  }
  classe <- if (thk > min_cm) "espesso" else NULL
  FamilyAttribute$new(
    name = "espessura_organica", value = classe,
    evidence = list(thickness_cm = thk, threshold_cm = min_cm,
                      organic_layers = org),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 287"
  )
}


#' Familia: lenhosidade em Organossolos (Cap 18, p 288)
#'
#' Classifica a presenca de galhos / fragmentos de troncos > 2 cm em
#' camadas organicas, "a semelhanca do utilizado para qualificar
#' as classes de pedregosidade" (Cap 18 p 288):
#' \itemize{
#'   \item \code{lenhoso}: 10\% <= woody_fragments < 30\%
#'   \item \code{muito_lenhoso}: 30\% <= woody_fragments <= 50\%
#'   \item \code{extremamente_lenhoso}: woody_fragments > 50\%
#' }
#' (Limites adotados a partir das classes de pedregosidade,
#' Santos et al. 2015.)
#'
#' @param pedon A \code{\link{PedonRecord}}.
#' @return \code{\link{FamilyAttribute}}.
#' @references Embrapa (2018), SiBCS 5a ed., Cap 18, p 288.
#' @noRd
familia_organossolo_lenhosidade <- function(pedon) {
  h <- pedon$horizons
  org <- .organic_layers(h, site = pedon$site)
  if (length(org) == 0L) {
    return(FamilyAttribute$new(
      name = "lenhosidade", value = NULL,
      evidence = list(reason = "no organic layers"),
      missing = character(0),
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 288"
    ))
  }
  wf <- h$woody_fragments_pct[org]
  if (all(is.na(wf))) {
    return(FamilyAttribute$new(
      name = "lenhosidade", value = NULL,
      evidence = list(reason = "woody_fragments_pct nao informado"),
      missing = "woody_fragments_pct",
      reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 288"
    ))
  }
  max_wf <- max(wf, na.rm = TRUE)
  # v0.9.458 (reading R36 a): the classes of the stoniness (Santos et al.,
  # 2015), 3-15, 15-50 and 50-90 %; until v0.9.457 10, 30 and 50 %
  classe <- if (max_wf >= 50) "extremamente_lenhoso"
            else if (max_wf >= 15) "muito_lenhoso"
            else if (max_wf >= 3) "lenhoso"
            else NULL
  FamilyAttribute$new(
    name = "lenhosidade", value = classe,
    evidence = list(woody_fragments_pct_max = max_wf,
                      organic_layers = org),
    missing = character(0),
    reference = "Embrapa (2018), SiBCS 5a ed., Cap 18, p 288"
  )
}


# v0.9.296: the terms of the book for the values of each dimension. The
# codes in FamilyAttribute$value stay as they are (code and tests read
# them); only the label uses the book's wording (SiBCS 2018, Cap 18,
# pp 281-288, and its example on p 81: "Latossolo Amarelo Acrico
# petroplintico, textura argilosa cascalhenta, endoconcrecionario, A
# moderado, ..."). A value with no entry is shown with its underscores
# read as spaces.
.familia_termos <- function() {
  textura <- c(
    "arenosa" = "arenosa", "muito_argilosa" = "muito argilosa",
    "argilosa" = "argilosa", "m\u00e9dia" = "m\u00e9dia", "media" = "m\u00e9dia",
    "siltosa" = "siltosa", "muito_arenosa" = "muito arenosa",
    "arenosa-media" = "arenosa-m\u00e9dia",
    "media-arenosa" = "m\u00e9dia-arenosa",
    "media-argilosa" = "m\u00e9dia-argilosa",
    "media-siltosa" = "m\u00e9dia-siltosa")
  list(
    grupamento_textural    = textura,
    subgrupamento_textural = textura,
    distribuicao_cascalhos = c("pouco_cascalhenta" = "pouco cascalhenta",
                               "cascalhenta" = "cascalhenta",
                               "muito_cascalhenta" = "muito cascalhenta"),
    material_subjacente    = c("arenoso" = "arenoso",
                               "muito_argiloso" = "muito argiloso",
                               "argiloso" = "argiloso",
                               "siltoso" = "siltoso",
                               "medio" = "m\u00e9dio"),
    lenhosidade            = c("lenhoso" = "lenhoso",
                               "muito_lenhoso" = "muito lenhoso",
                               "extremamente_lenhoso" = "extremamente lenhoso"))
}

# The book's term for one value of one dimension.
.familia_termo <- function(dimensao, valor) {
  # v0.9.458: a binary notation ("media/argilosa") is written part by part
  if (grepl("/", valor, fixed = TRUE))
    return(paste(vapply(strsplit(valor, "/", fixed = TRUE)[[1]],
                        function(x) .familia_termo(dimensao, x), ""), collapse = "/"))
  t <- .familia_termos()[[dimensao]]
  if (!is.null(t) && valor %in% names(t)) return(unname(t[[valor]]))
  gsub("_", " ", valor, fixed = TRUE)
}


#' Constroi label textual de Familia a partir de \code{classify_sibcs_familia}
#'
#' Escreve as caracteristicas do 5o nivel na forma do livro (Cap 18, pp
#' 281-288), separadas por virgula e na ordem em que o capitulo as
#' apresenta. O grupamento (ou subgrupamento) textural vem precedido de
#' "textura", seguido sem virgula da distribuicao de cascalhos e de
#' "esqueletica", com a mineralogia da areia entre parenteses ("textura
#' argilosa cascalhenta", "textura media (micacea)"); o tipo de horizonte
#' superficial vem como "A moderado" ("horizonte histico" para o
#' histico, decisao de Hugo de 2026-10-28); o material subjacente dos
#' Organossolos como "material subjacente argiloso". Os demais valores
#' ja sao os termos do livro (eutrofico, epialico, cauliniticos,
#' mesoferrico, Tmb, andico, espesso, lenhoso).
#'
#' @param familia Lista de \code{\link{FamilyAttribute}}, retorno de
#'        \code{\link{classify_sibcs_familia}}.
#' @return String com as caracteristicas separadas por ", ", ou vazia
#'         se nenhuma se aplica.
#' @noRd
familia_label <- function(familia) {
  dims <- vapply(familia, function(fa) as.character(fa$name %||% ""),
                 character(1))
  vals <- lapply(familia, function(fa) fa$value)
  val  <- function(d) {
    i <- which(dims == d & !vapply(vals, is.null, logical(1)))
    if (length(i)) as.character(vals[[i[1L]]]) else NULL
  }
  grupo_textura <- c("grupamento_textural", "subgrupamento_textural",
                     "distribuicao_cascalhos", "constituicao_esqueletica",
                     "mineralogia_areia")
  textura_feita <- FALSE
  out <- character(0)
  for (k in seq_along(familia)) {
    d <- dims[k]
    v <- vals[[k]]
    if (d %in% grupo_textura) {
      if (textura_feita) next
      textura_feita <- TRUE
      tex <- val("grupamento_textural") %||% val("subgrupamento_textural")
      tex_d <- if (!is.null(val("grupamento_textural"))) "grupamento_textural"
               else "subgrupamento_textural"
      partes <- c(
        if (!is.null(tex)) paste("textura", .familia_termo(tex_d, tex)),
        if (!is.null(val("distribuicao_cascalhos")))
          .familia_termo("distribuicao_cascalhos", val("distribuicao_cascalhos")),
        if (!is.null(val("constituicao_esqueletica")))
          .familia_termo("constituicao_esqueletica", val("constituicao_esqueletica")))
      min_areia <- val("mineralogia_areia")
      frase <- paste(partes, collapse = " ")
      if (!is.null(min_areia)) {
        m <- .familia_termo("mineralogia_areia", min_areia)
        frase <- if (nzchar(frase)) sprintf("%s (%s)", frase, m) else m
      }
      if (nzchar(frase)) out <- c(out, frase)
      next
    }
    if (is.null(v)) next
    v <- as.character(v)
    out <- c(out, switch(d,
      tipo_horizonte_superficial =
        if (identical(v, "h\u00edstico")) "horizonte h\u00edstico" else paste("A", v),
      material_subjacente =
        paste("material subjacente", .familia_termo(d, v)),
      .familia_termo(d, v)))
  }
  paste(out, collapse = ", ")
}
