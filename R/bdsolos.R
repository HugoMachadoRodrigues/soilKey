# =============================================================================
# v0.9.55 -- BDsolos (Sistema de Informacao de Solos Brasileiros) R-side helpers.
#
# BDsolos is the canonical Embrapa Brazilian soil profile database
# (~9,000 perfis). Distribuicao: Single-Page App em PHP de 2014 com
# fluxo interativo de 3 etapas; o caminho de export e CSV ZIP ou HTML.
# A API REST nao e publica.
#
# This module ships three R-side helpers:
#
#   load_bdsolos_csv(path)         -- robust loader: auto-detects which
#                                      column convention the CSV uses
#                                      (Munsell, granulometry, chemistry,
#                                      taxonomy) and returns a list of
#                                      PedonRecord. Always works once the
#                                      CSV is on disk.
#
#   inspect_bdsolos_csv(path)      -- diagnostic helper. Prints the raw
#                                      schema, the soilKey column mapping
#                                      that load_bdsolos_csv() will use,
#                                      and any columns it cannot map.
#                                      Run this before load_bdsolos_csv()
#                                      to validate the CSV shape.
#
#   download_bdsolos(out_dir,      -- best-effort programmatic download
#                     accept_terms,    via headless Chrome (chromote).
#                     filter_uf,        Drives the 3-step web form. Heavy
#                     ...)              queries (no UF filter, all 9k
#                                      profiles) frequently overload the
#                                      Embrapa server -- prefer batching
#                                      by UF and stitching the resulting
#                                      CSVs. Marked experimental.
#
# Per the Embrapa terms-of-use (consulta_publica.html splash):
# - The data is licensed for personal / academic use; commercial use
#   requires a separate Embrapa licence.
# - Publications using BDsolos data must cite the source per ABNT.
# - The user must accept the terms before downloading; this package
#   surfaces that via the explicit `accept_terms = TRUE` argument so
#   no download happens without informed consent.
# =============================================================================


# ---- Column-name detection ---------------------------------------------

#' Canonical mapping from BDsolos column-name variants to soilKey schema
#'
#' BDsolos exports use Portuguese column names with variable casing and
#' diacritic handling. This table records the regex patterns that
#' identify each soilKey horizon column. Patterns are matched
#' case-insensitively, after stripping diacritics and the underscore
#' between word fragments.
#'
#' @keywords internal
.BDSOLOS_COLUMN_PATTERNS <- list(
  # ---- horizon geometry ----
  designation       = "(simb_horiz|^simbolo_horizonte$|^horizonte$|^simbolo$)",
  top_cm            = "(limite_sup|^profundidade_superior$|prof_sup|^topo)",
  bottom_cm         = "(limite_inf|^profundidade_inferior$|prof_inf|^base)",
  # ---- Munsell (matiz / valor / croma)
  # BDsolos full schema uses "Cor da Amostra Umida - Matiz/Valor/Croma"
  # which normalises to "cor_da_amostra_umida_matiz" etc. Earlier exports
  # used shorter forms.
  munsell_hue_moist    = "(cor_da_amostra_umida_matiz|cor_umida_matiz|matiz_umido|matiz_umida|^matiz$)",
  munsell_value_moist  = "(cor_da_amostra_umida_valor|cor_umida_valor|valor_umido|valor_umida)",
  munsell_chroma_moist = "(cor_da_amostra_umida_croma|cor_umida_croma|croma_umido|croma_umida)",
  munsell_hue_dry      = "(cor_da_amostra_seca_matiz|cor_seca_matiz|matiz_seco|matiz_seca)",
  munsell_value_dry    = "(cor_da_amostra_seca_valor|cor_seca_valor|valor_seco|valor_seca)",
  munsell_chroma_dry   = "(cor_da_amostra_seca_croma|cor_seca_croma|croma_seco|croma_seca)",
  # ---- structure / consistence / clay films ----
  structure_grade   = "(estrutura_grau|grau_estrutura|grau_de_desenvolvimento_1)",
  structure_size    = "(estrutura_tamanho|tamanho_estrutura|^tamanho_1)",
  structure_type    = "(estrutura_tipo|tipo_estrutura|^forma_1)",
  clay_films_amount = "(cerosidade_quantidade|cerosidade_qtd)",
  clay_films_strength = "(cerosidade_grau|grau_cerosidade|cerosidade_grau_de_desenvolvimento)",
  # v0.9.232: "Superficie de friccao - Quantidade" (Pouca / Comum / Abundante),
  # kept as written; test_slickensides_present() reads both languages.
  slickensides      = "(superficies?_de_friccao_quantidade)",
  # v0.9.245: "Descricao Original", the text of the field description of the
  # horizon. It is not stored; the slickensides and the wedge-shaped or
  # parallelepipedic structure it names are read from it where the
  # structured columns are empty (.bdsolos_description_reads()).
  description_raw   = "(^descricao_original$)",
  # v0.9.241: "Transicao de horizonte subjacente - Nitidez" (Abrupta / Clara /
  # Gradual / Difusa) and "- Topografia", of the transition to the horizon
  # below; kept as written. The distance of a mudanca textural abrupta
  # (7.5 cm) is read from the first.
  boundary_distinctness = "(^transicao.*nitidez)",
  boundary_topography   = "(^transicao.*topografia)",
  # v0.9.449: the consistence, dry ("Grau de Consistencia - Seca") and moist
  # ("- Umida"), in the classes of the schema (rupture_resistance, the dry
  # consistence, and consistence_moist): "Muito dura" is "very hard",
  # "Friavel" is "friable", and a range ("Dura a muito dura") is read by its
  # lower end, as a minimum is (.bdsolos_consistence()). Until v0.9.447 the
  # dry consistence went to a column the schema does not have and the moist
  # one stayed in Portuguese, so that no test read either (audit L3).
  rupture_resistance = "(consistencia_seco|consistencia_seca|grau_de_consistencia_seca)",
  consistence_moist = "(consistencia_umido|consistencia_umida|grau_de_consistencia_umida)",
  # v0.9.449: the second and third structure of the horizon ("Grau de
  # Desenvolvimento / Tamanho / Forma - 2a and 3a ocorrencia"), read with the
  # first (.bdsolos_structure_occurrences(), audit L5).
  structure_grade_2_raw = "(^grau_de_desenvolvimento_2)",
  structure_grade_3_raw = "(^grau_de_desenvolvimento_3)",
  structure_size_2_raw  = "(^tamanho_2)",
  structure_size_3_raw  = "(^tamanho_3)",
  structure_type_2_raw  = "(^forma_2)",
  structure_type_3_raw  = "(^forma_3)",
  # ---- texture (BDsolos g/kg -> soilKey %)
  # Full BDsolos: "Composicao Granulometrica da terra fina - Argila (g/Kg)"
  clay_pct          = "(composicao_granulometrica_da_terra_fina_argila|^argila_g_kg|^argila$|argila_total)",
  silt_pct          = "(composicao_granulometrica_da_terra_fina_silte|^silte_g_kg|^silte$|silte_total)",
  sand_pct          = "(composicao_granulometrica_da_terra_fina_areia_total|^areia_total$|^areia_g_kg|^areia$)",
  coarse_fragments_pct = "(cascalho|^cf$|coarse_frag|fracoes_da_amostra_total_cascalho)",
  # v0.9.449: "Fracoes da amostra total - Calhaus (g/Kg)", the fragments of 2
  # to 20 cm, a mass fraction of the whole sample, converted to % (audit L9).
  cobbles_stones_wt_pct = "(fracoes_da_amostra_total_calhaus)",
  # ---- acidity ----
  ph_h2o            = "(^ph_h2o$|ph_em_agua|ph_agua|^ph_water)",
  ph_kcl            = "(^ph_kcl$|ph_em_kcl)",
  ph_cacl2          = "(^ph_cacl2$|ph_em_cacl2)",
  # ---- organics ----
  oc_pct            = "(c_org|^carbono_organico|^oc$|^c$|c_organico)",
  n_total_pct       = "(^nitrogenio_total|^n_total)",
  # ---- exchange complex (full BDsolos: Complexo Sortivo - <X>)
  ca_cmol           = "(complexo_sortivo_calcio|ca_troc|calcio_trocavel|^ca$)",
  mg_cmol           = "(complexo_sortivo_magnesio|mg_troc|magnesio_trocavel|^mg$)",
  k_cmol            = "(complexo_sortivo_potassio|k_troc|potassio_trocavel|^k$)",
  na_cmol           = "(complexo_sortivo_sodio|na_troc|sodio_trocavel|^na$)",
  al_cmol           = "(complexo_sortivo_aluminio_trocavel|al_troc|aluminio_trocavel|^al$)",
  # v0.9.449: "Complexo Sortivo - Ca + Mg", where the survey determined the
  # two together, and "- Valor S", the sum of bases the laboratory reports
  # (audit L4). Neither fills ca_cmol or mg_cmol.
  ca_mg_cmol        = "(^complexo_sortivo_ca_mg$)",
  sum_bases_cmol    = "(^complexo_sortivo_valor_s)",
  cec_cmol          = "(complexo_sortivo_valor_t|^cec$|^ctc$|capacidade_troca_cationica)",
  bs_pct            = "(complexo_sortivo_valor_v|^v$|saturacao_bases|sat_bases|^bs$)",
  al_sat_pct        = "(complexo_sortivo_saturacao_por_aluminio|saturacao_aluminio|sat_aluminio|^m$)",
  # v0.9.449: "Equivalente de Carbonato de Calcio" is in g/kg, though its
  # header names no unit (values up to 930); converted to % (audit L1).
  caco3_pct         = "(equivalente_de_carbonato_de_calcio|caco3|carbonato_calcio)",
  # v0.9.449: "Fosforo assimilavel (mg/kg)" is read with its decimal comma
  # and a value below the limit of detection ("<1") as the limit; until
  # v0.9.447 a single "<1" in a state file made the whole column text, and
  # its decimal values were lost (audit L8). v0.9.450: the Embrapa
  # laboratories extract it with Mehlich-1 (Manual de Metodos), the
  # extractant the SiBCS A antropico names (p. 53); it goes to
  # p_mehlich1_mg_kg. Until v0.9.449 it went to p_mehlich3_mg_kg, a
  # different extractant, which the WRB and USDA tests read (audit A6).
  p_mehlich1_mg_kg  = "(fosforo_assimilavel|p_assim|^p$|p_mehlich)",
  # v0.9.449: "Condutividade Eletrica" (dS/m), which the caracter salino and
  # salico read; not read until v0.9.447 (audit L2).
  ec_dS_m           = "(^condutividade_eletrica$)",
  # ---- physics ----
  bulk_density_g_cm3 = "(densidade_solo_aparente|densidade_solo|densidade_aparente|^ds$|^bd$)",
  # ---- iron / aluminium oxides ----
  # v0.9.221: dithionite (CDB) Fe and sulfuric-attack Fe2O3 are different
  # determinations. "Ataque sulfurico - Fe2O3" (total Fe as oxide, g/kg; what
  # the SiBCS ferrico / perferrico classes read) goes to fe2o3_sulfuric_pct;
  # "CDB - Ferro (g/kg)" (free Fe, element; what WRB's Fe-dith criteria read)
  # to fe_dcb_pct. Until v0.9.220 the sulfuric column, which comes first in the
  # export, filled fe_dcb_pct, unconverted (43 g/kg read as 43%), and the CDB
  # column was dropped.
  fe_dcb_pct        = "(cdb_ferro|ferro_dcb|fe_dcb)",
  fe2o3_sulfuric_pct = "(^ataque_sulfurico_fe2o3$)",
  # v0.9.243: "Ataque sulfurico - SiO2" and "- Al2O3" (g/kg), from which the
  # Ki index is computed (compute_ki). The export has a Ki column of its own,
  # which the computed index reproduces.
  sio2_sulfuric_pct  = "(^ataque_sulfurico_sio2$)",
  al2o3_sulfuric_pct = "(^ataque_sulfurico_al2o3$)",
  fe_ox_pct         = "(oxalato_de_amonio_ferro)",
  al_ox_pct         = "(oxalato_de_amonio_aluminio)",
  si_ox_pct         = "(oxalato_de_amonio_silica)",
  # ---- v0.9.61: redoximorphic mottles (Mosqueado - Quantidade)
  # BDsolos export ordinal "pouco / comum / abundante" -> percent via
  # .bdsolos_mosqueado_to_pct(). Used by gleyic_properties / glei_horizon
  # to fire Gleissolos diagnostics on perfis hidromorficos.
  mottles_quantity_ord = "(mosqueado_quantidade|qtd_mosqueado|mosq_qtd)",
  # v0.9.449: "Mosqueado - Contraste" (Difuso / Distinto / Proeminente), one
  # entry per mottle, in the classes of the schema (faint / distinct /
  # prominent; .bdsolos_mottle_contrast(), audit B23).
  mottle_contrast      = "(^mosqueado_contraste$)",
  # ---- v0.9.235: the colours of a variegated horizon and of the mottles
  # ("Variegado - Matiz / Valor / Croma", "Mosqueado - Matiz / Valor /
  # Croma"). A cell lists one entry per colour, separated by ":" ("10YR:5YR",
  # "6:5", "3:6"); .bdsolos_colour_list() joins the three cells into the
  # notations of `variegated_colors` and `mottle_colors`.
  variegated_hue_raw    = "(^variegado_matiz$)",
  variegated_value_raw  = "(^variegado_valor$)",
  variegated_chroma_raw = "(^variegado_croma$)",
  mottle_hue_raw        = "(^mosqueado_matiz$)",
  mottle_value_raw      = "(^mosqueado_valor$)",
  mottle_chroma_raw     = "(^mosqueado_croma$)"
)


#' Convert BDsolos mottle-quantity ordinal class to percent
#'
#' BDsolos exports the "Mosqueado - Quantidade" field as an ordinal
#' Portuguese class (pouco/comum/abundante in singular OR plural,
#' with various accent / casing variants). The soilKey schema uses
#' \code{redoximorphic_features_pct} (numeric volume %). This helper
#' maps the ordinal to a representative midpoint percent so that the
#' \code{\link{gleyic_properties}} diagnostic can fire on field-described
#' mottles.
#'
#' Mapping (per Embrapa / SiBCS field-description manual):
#' \tabular{lll}{
#'   Ordinal     \tab Percent range \tab Midpoint used \cr
#'   pouco       \tab less than 2 pct     \tab 1 \cr
#'   comum       \tab 2 to 20 pct         \tab 10 \cr
#'   abundante   \tab more than 20 pct    \tab 30 \cr
#'   ausente / empty / NA \tab 0 pct      \tab NA (missing) \cr
#' }
#'
#' The export lists one entry per mottle, separated by ":" ("Comum:Pouca");
#' the horizon has the largest of them. Since v0.9.449 a range ("Pouca a
#' comum") is read by its lower end, as a minimum is (decision of 12 October
#' 2026, audit L6); until then it was read by its upper term.
#'
#' @param x Character vector of mottle-quantity ordinal labels.
#' @return Numeric vector of representative percent values (NA for
#'         empty / unknown labels).
#' @noRd
.bdsolos_mosqueado_to_pct <- function(x) {
  if (length(x) == 0L) return(numeric(0))
  pct <- c(1, 10, 30)
  vapply(.bdsolos_entries(x), function(e) {
    k <- .bdsolos_ordinal(e, c("^pouc", "^comu", "^abunda"))
    # Ausente / vazio / NA -> NA (NOT 0): a missing observation is not
    # the same as a confirmed-absent observation.
    if (all(is.na(k))) NA_real_ else pct[max(k, na.rm = TRUE)]
  }, numeric(1))
}


#' The entries of a BDsolos cell that lists one per mottle or per occurrence,
#' separated by ":", each read by the lower end of its range ("Pouca a comum"
#' is "pouca"), unaccented and in lower case. A list per element of `x`
#' (character(0) for NA or an empty cell).
#' @noRd
.bdsolos_entries <- function(x) {
  lapply(as.character(x), function(v) {
    if (is.na(v) || !nzchar(trimws(v))) return(character(0))
    e <- .field_term(strsplit(v, ":", fixed = TRUE)[[1]])
    e <- trimws(sub("\\s+a\\s+.*$", "", e))
    e[nzchar(e)]
  })
}


#' The rank of each term in an ordered set of patterns (the first that
#' matches; NA when none does).
#' @noRd
.bdsolos_ordinal <- function(x, patterns) {
  vapply(x, function(v) {
    k <- which(vapply(patterns, function(p) grepl(p, v), logical(1)))
    if (length(k)) k[length(k)] else NA_integer_
  }, integer(1), USE.NAMES = FALSE)
}


#' The contrast of the mottles of a horizon, in the classes of the schema
#' (v0.9.449, audit B23): "Difuso" faint, "Distinto" distinct, "Proeminente"
#' prominent; one entry per mottle, as the export lists them, separated by
#' "; " ("distinct; faint"), each read by the lower end of a range ("Distinto
#' a proeminente" is distinct). NA when none is recorded.
#' @noRd
.bdsolos_mottle_contrast <- function(x) {
  cls <- c("faint", "distinct", "prominent")
  vapply(.bdsolos_entries(x), function(e) {
    k <- .bdsolos_ordinal(e, c("^difus", "^distint", "^proemin"))
    k <- k[!is.na(k)]
    if (length(k)) paste(cls[k], collapse = "; ") else NA_character_
  }, character(1))
}


#' The consistence of a horizon, dry or moist, in the classes of the schema
#' (v0.9.449, audit L3). Dry ("Grau de Consistencia - Seca"): solta loose,
#' macia soft, ligeiramente dura slightly hard, dura hard, muito dura very
#' hard, extremamente dura extremely hard; it goes to rupture_resistance.
#' Moist ("- Umida"): solta loose, muito friavel very friable, friavel
#' friable, firme firm, muito firme very firm, extremamente firme extremely
#' firm. A range is read by its weaker class, whichever term the survey wrote
#' first ("Dura a muito dura" is hard, "Firme a friavel" friable), as a
#' minimum is read. A term the table does not have gives NA.
#' @noRd
.bdsolos_consistence <- function(x, state = c("dry", "moist")) {
  state <- match.arg(state)
  if (state == "dry") {
    cls <- c("loose", "soft", "slightly hard", "hard", "very hard", "extremely hard")
    pat <- c("^solt", "^maci", "^ligeiramente dur", "^dur", "^muito dur", "^extremamente dur")
  } else {
    cls <- c("loose", "very friable", "friable", "firm", "very firm", "extremely firm")
    pat <- c("^solt", "^muito friave", "^friave", "^firm", "^muito firm", "^extremamente firm")
  }
  vapply(as.character(x), function(v) {
    if (is.na(v) || !nzchar(trimws(v))) return(NA_character_)
    terms <- trimws(strsplit(.field_term(v), "\\s+a\\s+")[[1]])
    k <- .bdsolos_ordinal(terms, pat)
    if (any(is.na(k))) NA_character_ else cls[min(k)]
  }, character(1), USE.NAMES = FALSE)
}


#' A number as the BDsolos export types it (v0.9.449, audit L8): a decimal
#' comma ("45,3") and a value below the limit of detection ("<1", "< 4,6",
#' read as the limit, an upper bound); anything else that is not a number
#' gives NA.
#' @noRd
.bdsolos_number <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  v <- gsub(",", ".", trimws(as.character(x)), fixed = TRUE)
  v <- sub("^<\\s*", "", v)
  suppressWarnings(as.numeric(v))
}


#' The structure of a horizon read from the three occurrences of the export
#' (v0.9.449, audit L5). The SiBCS tests of the B (nitico, textural,
#' incipiente, the caracter argiluvico) ask for a blocky or prismatic
#' structure, and a B described "granular e blocos subangulares" has one. In
#' a B horizon (`designation`), where the first occurrence is not blocky,
#' prismatic, columnar, wedge-shaped or parallelepipedic and a later one is,
#' that occurrence (its form, grade and size together) is the structure of
#' the horizon; elsewhere, and in the other layers, the first stays (the A
#' chernozemico and the B latossolico read a granular structure as well).
#' A massive structure "que se desfaz" keeps the structure it breaks into,
#' the next occurrence recorded ("Macica porosa que se desfaz em Granular",
#' with the grade and size of that occurrence where recorded; v0.9.499).
#' Returns the three columns.
#' @noRd
.bdsolos_structure_occurrences <- function(type, grade, size, raw,
                                           designation = NULL) {
  n <- length(type)
  d <- if (is.null(designation)) rep(NA_character_, n) else as.character(designation)
  in_b <- !is.na(d) & grepl("^B", .desg_master(d))
  blocky <- function(x) !is.na(x) &
    grepl("bloc|prism|colun|cuneif|paralelep", .field_term(x))
  for (k in c("2", "3")) {
    tk <- raw[[paste0("structure_type_", k, "_raw")]]
    if (is.null(tk)) next
    tk <- as.character(tk)
    i <- in_b & !blocky(type) & blocky(tk)
    if (!any(i)) next
    gk <- raw[[paste0("structure_grade_", k, "_raw")]]
    zk <- raw[[paste0("structure_size_", k, "_raw")]]
    type[i]  <- tk[i]
    grade[i] <- if (is.null(gk)) NA_character_ else as.character(gk)[i]
    size[i]  <- if (is.null(zk)) NA_character_ else as.character(zk)[i]
  }
  # v0.9.499 (Hugo, 2026-12-09, item 12): a massive structure "que se
  # desfaz" (that breaks into another) keeps the structure it breaks into,
  # the next occurrence recorded: "Macica porosa que se desfaz" and
  # "Granular" are "Macica porosa que se desfaz em Granular", with the grade
  # and size of that occurrence where it records them. Until 0.9.498 the
  # second structure was lost unless it was blocky in a B horizon.
  ft <- .field_term(type)
  for (k in c("2", "3")) {
    tk <- raw[[paste0("structure_type_", k, "_raw")]]
    if (is.null(tk)) next
    tk <- as.character(tk)
    i <- !is.na(ft) & grepl("^(macica|massive)", ft) & grepl("desfaz", ft) &
      !grepl("desfaz em ", ft) & !.field_unrecorded(tk) &
      !grepl("^(macica|massive)", .field_term(tk))
    if (!any(i)) next
    gk <- raw[[paste0("structure_grade_", k, "_raw")]]
    zk <- raw[[paste0("structure_size_", k, "_raw")]]
    type[i] <- paste(trimws(type[i]), "em", trimws(tk[i]))
    if (!is.null(gk)) {
      g <- as.character(gk)
      j <- i & !.field_unrecorded(g)
      grade[j] <- g[j]
    }
    if (!is.null(zk)) {
      z <- as.character(zk)
      j <- i & !.field_unrecorded(z)
      size[j] <- z[j]
    }
    ft <- .field_term(type)
  }
  list(type = type, grade = grade, size = size)
}


#' Litter layers measured upward from the mineral surface (v0.9.449, audit
#' L7, reading R35 a): an O written "3-0" (top 3, bottom 0) lies from -3 to 0
#' cm, the mineral surface staying at zero, and one written "5-3" from -5 to
#' -3. A layer is read so when its top depth is greater than its bottom
#' depth and its designation is that of a litter layer (O, or the 0 and A0 /
#' Ao some surveys write); other inverted depths ("BC 153-0", typing errors)
#' are left as they are.
#' @noRd
.bdsolos_upward_layers <- function(top, bottom, designation) {
  d <- if (is.null(designation)) rep(NA_character_, length(top)) else as.character(designation)
  up <- !is.na(top) & !is.na(bottom) & top > bottom &
    !is.na(d) & grepl("^(O|0|A0|Ao)", trimws(d))
  top[up] <- -top[up]
  bottom[up] <- -bottom[up]
  list(top = top, bottom = bottom)
}


#' Site-level columns (BDsolos full export). Mapped at the site, not
#' horizon, level.
#' @keywords internal
.BDSOLOS_SITE_PATTERNS <- list(
  profile_id      = "(^codigo_pa$|^id_perfil$|^profile_id$|^cod_perfil$)",
  profile_id_alt  = "(^numero_pa$)",
  uf              = "(^uf$|^estado$)",
  municipio       = "(^municipio$)",
  altitude_m      = "(^altitude_m$|^altitude$)",
  reference_sibcs = "(^classificacao_atual$|^classificacao$|^taxon_sibcs$|^classe_sibcs$)",
  reference_wrb   = "(^classificacao_fao_wrb$|^classificacao_wrb$|^taxon_wrb$)",
  reference_st    = "(^classificacao_soil_taxonomy$|^taxon_st$|^taxon_soil_taxonomy$)",
  drainage        = "(^classe_de_drenagem$|^drenagem$)",
  # v0.9.242: "Tipo", the kind of sampling point: "Perfil completo", "Perfil
  # parcial" or "Amostra extra".
  sampling_type   = "(^tipo$)",
  parent_material = "(^material_de_origem$|^material_origem$)",
  vegetacao       = "(^uso_atual$|^vegetacao$|^fase_de_vegetacao_primaria$)",
  lat_graus       = "(^latitude_graus$)",
  lat_minutos     = "(^latitude_minutos$)",
  lat_segundos    = "(^latitude_segundos$)",
  lat_hemisferio  = "(^latitude_hemisferio$)",
  lon_graus       = "(^longitude_graus$)",
  lon_minutos     = "(^longitude_minutos$)",
  lon_segundos    = "(^longitude_segundos$)",
  lon_hemisferio  = "(^longitude_hemisferio$)",
  # v0.9.452 (audit B6, B22; readings R19 a, R15 a): what the survey records
  # of the profile as a whole, "Sim" or "Nao"
  lithic_contact_fragmentary = "(^presenca_(de_)?contato_li[a-z]*_fragmentario$)",
  petroplinthite_present     = "(^presenca_(de_)?petroplintita$)",
  # Direct decimal lat/lon (legacy / FEBR-style exports)
  lat_decimal     = "(^latitude$|^lat$|^coord_y$|^y$)",
  lon_decimal     = "(^longitude$|^lon$|^lng$|^coord_x$|^x$)"
)


#' A "Sim" or "Nao" of the export as TRUE or FALSE; NA when not recorded.
#' @noRd
.bdsolos_yes_no <- function(x) {
  if (length(x) == 0L || is.na(x)) return(NA)
  x <- tolower(trimws(x))
  if (grepl("^s", x)) TRUE else if (grepl("^n", x)) FALSE else NA
}


#' Strip Latin-1 diacritics + lowercase for fuzzy matching
#'
#' iconv ASCII//TRANSLIT renders Portuguese diacritics as bigraphs
#' (e.g. a-tilde -> ~a, c-cedilla -> c') which then get collapsed
#' into spurious underscores. Pre-replace the common Portuguese
#' diacritics by hand for deterministic output.
#'
#' @noRd
.bdsolos_norm <- function(x) {
  s <- tolower(as.character(x))
  # Portuguese diacritic map (24 chars in / 24 chars out), written
  # with Unicode escapes so the package source stays ASCII-pure
  # (R CMD check --as-cran requirement).
  # In:  a-acute a-grave a-circ a-tilde a-uml e-acute e-grave e-circ
  #      e-uml i-acute i-grave i-circ i-uml o-acute o-grave o-circ
  #      o-tilde o-uml u-acute u-grave u-circ u-uml c-cedilla n-tilde
  # Out: 5 a + 4 e + 4 i + 5 o + 4 u + c + n
  # Diacritic input source built from integer code points so the
  # package source stays ASCII-pure (R CMD check --as-cran).
  diac_in <- intToUtf8(c(
    0xe1L, 0xe0L, 0xe2L, 0xe3L, 0xe4L,    # a-acute, grave, circ, tilde, uml
    0xe9L, 0xe8L, 0xeaL, 0xebL,           # e-acute, grave, circ, uml
    0xedL, 0xecL, 0xeeL, 0xefL,           # i-acute, grave, circ, uml
    0xf3L, 0xf2L, 0xf4L, 0xf5L, 0xf6L,    # o-acute, grave, circ, tilde, uml
    0xfaL, 0xf9L, 0xfbL, 0xfcL,           # u-acute, grave, circ, uml
    0xe7L, 0xf1L                          # c-cedilla, n-tilde
  ))
  s <- chartr(diac_in, "aaaaaeeeeiiiiooooouuuucn", s)
  s <- gsub("[^a-z0-9_]+", "_", s)
  s <- gsub("_+", "_", s)
  s <- gsub("^_|_$", "", s)
  s
}


#' Guess the soilKey horizon column for a BDsolos column name
#'
#' Returns the canonical soilKey column name, or \code{NA_character_}
#' if no pattern matches.
#' @noRd
.bdsolos_match_column <- function(raw_name) {
  norm <- .bdsolos_norm(raw_name)
  if (!nzchar(norm)) return(NA_character_)
  for (sk_col in names(.BDSOLOS_COLUMN_PATTERNS)) {
    pat <- .BDSOLOS_COLUMN_PATTERNS[[sk_col]]
    if (grepl(pat, norm, ignore.case = TRUE, perl = TRUE)) {
      return(sk_col)
    }
  }
  NA_character_
}


# ---- v0.9.58: real BDsolos export support ------------------------------

#' Detect the line where the BDsolos CSV header starts
#'
#' BDsolos exports prepend a 1-line preamble plus an empty line before
#' the actual schema header (a long quoted-string row with hundreds of
#' fields). This walks the first N lines and returns the 1-based index
#' of the header row.
#'
#' @noRd
.bdsolos_find_header_line <- function(path, n_probe = 10L) {
  # v0.9.60: quote-aware field counting per physical line. The earlier
  # strsplit(fixed = TRUE) implementation counted separators blindly,
  # so embedded ";" in quoted descriptions (e.g. "Klaus Peter
  # Wittern; Elias Pedroso ..." in BDsolos surveyor fields, or
  # geology remarks containing ";") inflated data-row counts above
  # the true 268-field header, and which.max() returned the FIRST
  # data row as the "header". The result was 0% taxon / 0% Munsell on
  # the real Embrapa export (e.g. RJ.csv), even though v0.9.58 claimed
  # the opposite from a synthetic fixture.
  #
  # We use scan(text = ..., sep = ..., quote = "\"") per readLines()
  # entry rather than utils::count.fields(), because count.fields
  # silently drops blank lines, breaking the 1:1 line-number mapping
  # the loader needs to skip the BDsolos preamble (line 1 = comment,
  # line 2 = blank, line 3 = real header).
  lines <- readLines(path, n = n_probe, encoding = "UTF-8", warn = FALSE)
  if (length(lines) == 0L) return(1L)
  count_one <- function(s, sep) {
    if (!nzchar(s)) return(0L)
    tryCatch(
      length(scan(text = s, sep = sep, quote = "\"", what = "character",
                    quiet = TRUE, comment.char = "")),
      error   = function(e) 0L,
      warning = function(w) 0L
    )
  }
  best_per_sep <- vapply(c(";", ",", "\t"), function(sep) {
    cnts <- vapply(lines, count_one, integer(1L), sep = sep)
    max(c(0L, cnts))
  }, integer(1L))
  if (max(best_per_sep) < 2L) return(1L)
  sep <- c(";", ",", "\t")[which.max(best_per_sep)]
  cnts <- vapply(lines, count_one, integer(1L), sep = sep)
  target <- max(cnts)
  hit <- which(cnts == target)
  if (length(hit) == 0L) return(1L)
  as.integer(hit[1L])
}


#' Auto-detect the BDsolos field separator (`,`, `;`, or tab)
#' @noRd
.bdsolos_detect_sep <- function(path, header_line = 1L) {
  hdr <- readLines(path, n = header_line, encoding = "UTF-8")[header_line]
  candidates <- c(";" = ";", "," = ",", "\t" = "\t")
  counts <- vapply(candidates,
                     function(s) length(strsplit(hdr, s, fixed = TRUE)[[1L]]),
                     integer(1L))
  names(candidates)[which.max(counts)]
}


#' Convert BDsolos coords (graus / minutos / segundos / hemisferio) to decimal
#'
#' @noRd
.bdsolos_dms_to_decimal <- function(graus, minutos, segundos, hemisferio) {
  g <- suppressWarnings(as.numeric(graus))
  m <- suppressWarnings(as.numeric(minutos))
  s <- suppressWarnings(as.numeric(segundos))
  if (is.na(g)) return(NA_real_)
  if (is.na(m)) m <- 0
  if (is.na(s)) s <- 0
  dec <- g + m / 60 + s / 3600
  # v0.9.143: the BDsolos CSV records the hemisphere as a FULL Portuguese word
  # ("Sul" / "Oeste" / "Norte" / "Leste"), not the single letter the prior code
  # matched (S/W/O) -- so the southern/western sign was never applied and every
  # Brazilian coordinate was mirrored into the N/E hemisphere (a SoilGrids /
  # spatial-prior bug; the deterministic key does not use coordinates). Negate
  # for any hemisphere starting with S (Sul), O (Oeste) or W (West).
  hem <- toupper(trimws(as.character(hemisferio)))
  if (length(hem) >= 1L && !is.na(hem[1L]) && nzchar(hem[1L]) &&
      grepl("^(S|W|O)", hem[1L])) {
    dec <- -dec
  }
  dec
}


#' Discover taxonomic column (the surveyor's SiBCS classification)
#' @noRd
.bdsolos_match_taxon_column <- function(raw_name) {
  norm <- .bdsolos_norm(raw_name)
  pat <- "(classificacao|taxon_sibcs|sibcs_class|nome_classe|^classe$|class_sibcs)"
  if (grepl(pat, norm, ignore.case = TRUE, perl = TRUE)) "taxon_sibcs"
  else NA_character_
}


# ---- Public: inspect_bdsolos_csv ---------------------------------------

#' Diagnostic inspection of a BDsolos CSV before loading
#'
#' Reads the CSV header, attempts to map each column to the soilKey
#' horizon schema via \code{.bdsolos_match_column}, and prints
#' three sections:
#'
#' \itemize{
#'   \item \strong{Mapped columns} -- BDsolos name -> soilKey name
#'   \item \strong{Unmapped columns} -- columns the loader will ignore
#'         (review these before running \code{load_bdsolos_csv} to make
#'         sure no critical attribute is silently dropped)
#'   \item \strong{Munsell coverage} -- whether matiz / valor / croma
#'         are present in either umido or seco variants
#' }
#'
#' Run this before \code{\link{load_bdsolos_csv}} on any new CSV from
#' BDsolos, especially if the export schema looks unfamiliar (BDsolos
#' has shipped multiple schema versions over the years).
#'
#' @param path Path to the CSV downloaded from BDsolos.
#' @param sep Field separator (default \code{","}; some BDsolos exports
#'        use \code{";"} or tab).
#' @return Invisibly, a list with \code{mapped}, \code{unmapped},
#'         \code{munsell_present}, \code{taxon_column}.
#' @export
inspect_bdsolos_csv <- function(path, sep = NULL) {
  if (!file.exists(path)) {
    stop(sprintf("inspect_bdsolos_csv(): file not found: %s", path))
  }
  hdr_line <- .bdsolos_find_header_line(path)
  if (is.null(sep) || !nzchar(sep)) {
    sep <- .bdsolos_detect_sep(path, header_line = hdr_line)
  }
  hdr <- readLines(path, n = hdr_line, encoding = "UTF-8")[hdr_line]
  cols <- strsplit(hdr, sep, fixed = TRUE)[[1L]]
  cols <- trimws(gsub('"', "", cols))
  mapped   <- character(0)
  unmapped <- character(0)
  taxon_column <- NA_character_
  for (raw in cols) {
    sk <- .bdsolos_match_column(raw)
    tax <- .bdsolos_match_taxon_column(raw)
    if (!is.na(sk)) {
      mapped[raw] <- sk
    } else if (!is.na(tax)) {
      taxon_column <- raw
    } else if (nzchar(raw)) {
      unmapped <- c(unmapped, raw)
    }
  }
  has_matiz_um <- any(grepl("munsell_hue_moist", mapped, fixed = TRUE))
  has_valor_um <- any(grepl("munsell_value_moist", mapped, fixed = TRUE))
  has_croma_um <- any(grepl("munsell_chroma_moist", mapped, fixed = TRUE))
  munsell_present <- list(matiz_umido = has_matiz_um,
                            valor_umido = has_valor_um,
                            croma_umido = has_croma_um)
  cli::cli_h2(sprintf("inspect_bdsolos_csv: %s", basename(path)))
  cli::cli_alert_info(sprintf("Header line: %d   separator: %s",
                                hdr_line,
                                if (sep == "\t") "TAB" else sep))
  cli::cli_alert_info(sprintf("Total columns: %d", length(cols)))
  cli::cli_alert_info(sprintf("Mapped to soilKey: %d", length(mapped)))
  cli::cli_alert_info(sprintf("Unmapped: %d", length(unmapped)))
  if (length(mapped) > 0L) {
    cli::cli_h3("Mapped columns")
    for (raw in names(mapped)) {
      cli::cli_text(sprintf("  {.field %-30s} -> {.code %s}", raw, mapped[raw]))
    }
  }
  if (length(unmapped) > 0L) {
    cli::cli_h3("Unmapped columns (will be ignored)")
    for (raw in unmapped) cli::cli_text(sprintf("  {.field %s}", raw))
  }
  cli::cli_h3("Munsell coverage")
  cli::cli_text(sprintf("  matiz_umido:  %s", if (has_matiz_um) "FOUND" else "MISSING"))
  cli::cli_text(sprintf("  valor_umido:  %s", if (has_valor_um) "FOUND" else "MISSING"))
  cli::cli_text(sprintf("  croma_umido:  %s", if (has_croma_um) "FOUND" else "MISSING"))
  cli::cli_h3("Taxon column (surveyor's SiBCS reference)")
  cli::cli_text(sprintf("  %s", taxon_column %||% "(NOT FOUND)"))
  invisible(list(
    mapped          = mapped,
    unmapped        = unmapped,
    munsell_present = munsell_present,
    taxon_column    = taxon_column
  ))
}


# ---- Public: load_bdsolos_csv ------------------------------------------

#' Load a BDsolos CSV export as a list of PedonRecord objects
#'
#' Reads the long-format BDsolos CSV (one row per horizon, with a
#' profile-id key) and returns a list of \code{\link{PedonRecord}}
#' objects. Auto-detects the column-name convention via
#' \code{\link{inspect_bdsolos_csv}} and maps to the soilKey horizon
#' schema. Texture (argila / silte / areia) is converted from g/kg to
#' percent (BDsolos canonical unit).
#'
#' Iron (v0.9.221): \code{"CDB - Ferro (g/kg)"} (dithionite-citrate-
#' bicarbonate, free Fe as the element) goes to \code{fe_dcb_pct}, which
#' the WRB Fe-dith criteria read (nitic horizon, Ferric, Ferritic);
#' \code{"Ataque sulfurico - Fe2O3"} (total Fe of the sulfuric attack, as
#' the oxide) goes to \code{fe2o3_sulfuric_pct}, which the SiBCS
#' ferrico / perferrico classes read; \code{"Oxalato de Amonio - Ferro"}
#' goes to \code{fe_ox_pct}. All three are converted from g/kg to \%.
#' Until v0.9.220 the sulfuric Fe2O3 filled \code{fe_dcb_pct}, unconverted.
#'
#' Silica and alumina (v0.9.243): \code{"Ataque sulfurico - SiO2"} and
#' \code{"- Al2O3"} go to \code{sio2_sulfuric_pct} and
#' \code{al2o3_sulfuric_pct}, converted from g/kg to \%. The Ki index
#' (molecular SiO2 / Al2O3), which SiBCS asks of the B latossolico, is
#' computed from them; it reproduces the Ki column of the export.
#'
#' Text of the horizon description (v0.9.245): the column
#' \code{"Descricao Original"} holds the field description of each horizon
#' as the survey wrote it. Two things are read from it where the structured
#' columns are empty, and the text itself is not kept: the amount of
#' slickensides written beside the term (\code{"''slickenside'' comum e
#' moderado"} fills \code{slickensides} with \code{"Comum"}; a mention with
#' no amount fills nothing), and a wedge-shaped or parallelepipedic
#' structure (\code{"cuneiforme"}, \code{"paralelepipedica"}, added to
#' \code{structure_type}; a structure "com tendencia a paralelepipedica" is
#' not one). SiBCS knows the vertic horizon by these two features, and the
#' surveys that predate the structured sheet describe them only there.
#' Since v0.9.251 the amount and the grade of the cerosidade are read the
#' same way (\code{"cerosidade comum e moderada"} fills
#' \code{clay_films_amount} with \code{"Comum"} and
#' \code{clay_films_strength} with \code{"Moderada"}), each where its own
#' cell is empty.
#'
#' Reading (v0.9.222): the file is read with \code{utils::read.csv2}. The
#' export quotes every field, and its free-text fields hold line breaks and,
#' in some states, quotation marks of their own; \code{read.csv2} returns
#' the export's records for all 27 state files. \code{data.table::fread},
#' used until v0.9.221, split such records at the line breaks (in BA, GO, PI
#' and RS, where the lines of text became profiles of their own) or stopped
#' with an error that left the next \code{fread()} of the R session waiting
#' forever (after DF, MT, PA, PB or SP). An empty text field is \code{NA} in
#' every file; a quotation mark inside a text field is dropped.
#'
#' Kind of sampling point (v0.9.242): the column \code{"Tipo"} of the export
#' goes to \code{site$sampling_type}, as written: \code{"Perfil completo"},
#' \code{"Perfil parcial"} or \code{"Amostra extra"}. An extra sample is, in
#' most cases, two sampled layers of a point (a topsoil and a subsoil sample,
#' often with a gap between them), not a described profile: the thickness of
#' its layers is that of the samples. About a third of the records of the
#' national export are extra samples; \code{\link{benchmark_bdsolos}}
#' reports the kinds apart.
#'
#' Columns read since v0.9.449 (SiBCS audit L1 to L9, B23):
#' \itemize{
#'   \item \code{"Equivalente de Carbonato de Calcio"} and \code{"Fracoes da
#'         Amostra Total - Calhaus (g/Kg)"}, both in g/kg, go to
#'         \code{caco3_pct} and \code{cobbles_stones_wt_pct} in \%; the CaCO3
#'         was stored unconverted until v0.9.447.
#'   \item \code{"Condutividade Eletrica"} (dS/m) goes to \code{ec_dS_m}.
#'   \item \code{"Complexo Sortivo - Ca + Mg"} and \code{"- Valor S"} go to
#'         \code{ca_mg_cmol} and \code{sum_bases_cmol}; \code{ca_cmol} and
#'         \code{mg_cmol} keep only what the survey gave apart.
#'   \item The consistence, dry and moist, is put in the classes of the
#'         schema (\code{rupture_resistance}, \code{consistence_moist}:
#'         "Muito dura" is "very hard", "Friavel" "friable"), a range by its
#'         weaker class.
#'   \item The second and third structure: where the first is not blocky,
#'         prismatic, columnar, wedge-shaped or parallelepipedic and a later
#'         one is, that one (form, grade and size) is the structure of the
#'         horizon.
#'   \item The contrast of the mottles goes to \code{mottle_contrast}
#'         ("faint", "distinct", "prominent", one per mottle, separated by
#'         "; "); the amount of the mottles reads a range by its lower end.
#'   \item The phosphorus keeps its decimal commas, and a value below the
#'         limit of detection ("<1") is read as the limit. Since v0.9.450 it
#'         goes to \code{p_mehlich1_mg_kg}, the extractant of the Embrapa
#'         laboratories (until v0.9.449 to \code{p_mehlich3_mg_kg}).
#'   \item A litter layer measured upward ("O1 3-0") lies above the mineral
#'         surface, from -3 to 0 cm.
#' }
#'
#' Profile-id columns are auto-detected: looks for any column whose
#' normalised name matches
#' \code{"id_perfil|profile_id|cod_perfil|^perfil$|sample_id|^id$"};
#' falls back to the first column when none match.
#'
#' @param path Path to the BDsolos CSV.
#' @param sep Field separator. Default \code{","}; BDsolos sometimes
#'        exports with \code{";"} or tab -- pass it explicitly.
#' @param verbose If \code{TRUE} (default), prints a one-line summary.
#' @return A list of \code{\link{PedonRecord}} objects. Each pedon
#'         has \code{site$id} from the profile-id column, the
#'         taxonomic reference (when present) at
#'         \code{site$reference_sibcs}, and one horizon row per CSV
#'         row matching the profile id.
#' @seealso \code{\link{inspect_bdsolos_csv}},
#'          \code{\link{download_bdsolos}}.
#' @export
load_bdsolos_csv <- function(path, sep = NULL, verbose = TRUE) {
  if (!file.exists(path)) {
    stop(sprintf("load_bdsolos_csv(): file not found: %s", path))
  }
  hdr_line <- .bdsolos_find_header_line(path)
  if (is.null(sep) || !nzchar(sep)) {
    sep <- .bdsolos_detect_sep(path, header_line = hdr_line)
  }
  skip <- max(0L, hdr_line - 1L)
  d <- .bdsolos_read_table(path, sep = sep, skip = skip)
  if (is.null(d) || nrow(d) == 0L) {
    stop("load_bdsolos_csv(): CSV is empty.")
  }

  # Map columns: build normalised lookup once
  raw_names <- names(d)
  norm_names <- vapply(raw_names, .bdsolos_norm, character(1L))
  norm_to_raw <- setNames(raw_names, norm_names)

  # Site-level column resolution
  pick_site <- function(pattern) {
    hits <- names(norm_to_raw)[grepl(pattern, names(norm_to_raw),
                                        ignore.case = TRUE, perl = TRUE)]
    if (length(hits) == 0L) return(NA_character_)
    norm_to_raw[[hits[1L]]]
  }
  site_cols <- lapply(.BDSOLOS_SITE_PATTERNS, pick_site)

  # Horizon-level column mapping
  sk_map <- character(0)
  for (i in seq_along(raw_names)) {
    sk <- .bdsolos_match_column(raw_names[i])
    if (!is.na(sk) && !(sk %in% sk_map)) sk_map[raw_names[i]] <- sk
  }
  # Taxon column fallback (when classificacao_atual is absent)
  taxon_col <- site_cols$reference_sibcs
  if (is.na(taxon_col)) {
    for (raw in raw_names) {
      tax <- .bdsolos_match_taxon_column(raw)
      if (!is.na(tax)) { taxon_col <- raw; break }
    }
  }
  # Profile id: prefer codigo_pa, fall back to numero_pa or first column
  id_col <- site_cols$profile_id
  if (is.na(id_col)) id_col <- site_cols$profile_id_alt
  if (is.na(id_col)) id_col <- raw_names[1L]

  ids <- as.character(d[[id_col]])
  uids <- unique(ids[!is.na(ids) & nzchar(ids)])
  out <- vector("list", length(uids))
  for (k in seq_along(uids)) {
    rid <- uids[k]
    # Use %in% (returns FALSE for NA) rather than == (returns NA)
    # to avoid data.table's NA-row inclusion via NA index.
    rows <- d[ids %in% rid, ]
    if (nrow(rows) == 0L) next
    hz <- .bdsolos_rows_to_horizons(rows, sk_map)
    # Coords: prefer direct decimal lat/lon when present, fall back to
    # graus / minutos / segundos / hemisferio (BDsolos full schema).
    lat <- NA_real_; lon <- NA_real_
    if (!is.na(site_cols$lat_decimal)) {
      lat <- suppressWarnings(as.numeric(rows[[site_cols$lat_decimal]][1L]))
    }
    if (!is.na(site_cols$lon_decimal)) {
      lon <- suppressWarnings(as.numeric(rows[[site_cols$lon_decimal]][1L]))
    }
    if (!is.finite(lat) && !is.na(site_cols$lat_graus)) {
      lat <- .bdsolos_dms_to_decimal(
        rows[[site_cols$lat_graus]][1L],
        if (!is.na(site_cols$lat_minutos))    rows[[site_cols$lat_minutos]][1L]    else 0,
        if (!is.na(site_cols$lat_segundos))   rows[[site_cols$lat_segundos]][1L]   else 0,
        if (!is.na(site_cols$lat_hemisferio)) rows[[site_cols$lat_hemisferio]][1L] else "")
    }
    if (!is.finite(lon) && !is.na(site_cols$lon_graus)) {
      lon <- .bdsolos_dms_to_decimal(
        rows[[site_cols$lon_graus]][1L],
        if (!is.na(site_cols$lon_minutos))    rows[[site_cols$lon_minutos]][1L]    else 0,
        if (!is.na(site_cols$lon_segundos))   rows[[site_cols$lon_segundos]][1L]   else 0,
        if (!is.na(site_cols$lon_hemisferio)) rows[[site_cols$lon_hemisferio]][1L] else "")
    }
    safe_field <- function(col_name) {
      if (is.na(col_name)) return(NA_character_)
      v <- as.character(rows[[col_name]][1L])
      if (length(v) == 0L || is.na(v) || !nzchar(trimws(v))) NA_character_
      else trimws(v)
    }
    site <- list(
      id      = rid,
      lat     = lat,
      lon     = lon,
      country = "BR",
      state           = safe_field(site_cols$uf),
      municipality    = safe_field(site_cols$municipio),
      altitude_m      = suppressWarnings(as.numeric(safe_field(site_cols$altitude_m))),
      reference_sibcs = if (!is.na(taxon_col)) safe_field(taxon_col) else NA_character_,
      reference_wrb   = safe_field(site_cols$reference_wrb),
      reference_st    = safe_field(site_cols$reference_st),
      drainage        = safe_field(site_cols$drainage),
      sampling_type   = gsub("\\s+", " ", safe_field(site_cols$sampling_type)),
      parent_material = safe_field(site_cols$parent_material),
      land_cover      = safe_field(site_cols$vegetacao),
      lithic_contact_fragmentary =
        .bdsolos_yes_no(safe_field(site_cols$lithic_contact_fragmentary)),
      petroplinthite_present =
        .bdsolos_yes_no(safe_field(site_cols$petroplinthite_present)),
      reference_source = "Embrapa BDsolos"
    )
    out[[k]] <- PedonRecord$new(site = site, horizons = hz)
  }
  if (isTRUE(verbose)) {
    n_with_munsell <- sum(vapply(out, function(p) {
      any(!is.na(p$horizons$munsell_hue_moist))
    }, logical(1L)))
    n_with_taxon <- sum(vapply(out, function(p) {
      !is.na(p$site$reference_sibcs %||% NA_character_)
    }, logical(1L)))
    n_with_coords <- sum(vapply(out, function(p) {
      isTRUE(is.finite(p$site$lat)) && isTRUE(is.finite(p$site$lon))
    }, logical(1L)))
    cli::cli_alert_success(sprintf(
      "load_bdsolos_csv(): %d perfis (Munsell em %d, taxon em %d, coords em %d)",
      length(out), n_with_munsell, n_with_taxon, n_with_coords
    ))
  }
  out
}


#' Read the table of a BDsolos CSV export
#'
#' Base R's reader, for every file. The export quotes every field, and its
#' free-text fields hold line breaks and, in some states, quotation marks of
#' their own. \code{utils::read.csv2} returns the export's records for all 27
#' state files of the national export (checked against its record terminator,
#' \code{";} at the end of a line).
#'
#' \code{data.table::fread} does not, so it is not used here (v0.9.222):
#' \itemize{
#'   \item with quotation marks inside a field it gives up on quoted line
#'         breaks and returns one row per line of text (RS: 3,853 rows for
#'         897 records), without an error;
#'   \item on other such files it stops with "attempt to set index N/N in
#'         SET_STRING_ELT" from inside an OpenMP critical section, which
#'         stays locked: the next \code{fread()} in the R session never
#'         returns (data.table 1.18.4).
#' }
#' @noRd
.bdsolos_read_table <- function(path, sep, skip) {
  tryCatch(
    data.table::as.data.table(
      utils::read.csv2(path, skip = skip, header = TRUE,
                        fileEncoding = "UTF-8",
                        stringsAsFactors = FALSE,
                        sep = sep,
                        na.strings = c("", "NA", "n.d.", "ND"))
    ),
    error = function(e) {
      stop(sprintf("load_bdsolos_csv(): could not read '%s': %s",
                   path, conditionMessage(e)), call. = FALSE)
    }
  )
}


#' A Munsell hue as the BDsolos export types it, in the notation the
#' diagnostics read: no spaces, and a dot for the decimal comma ("7,5YR" and
#' "7,5 YR" are "7.5YR"). Anything else is left as it is.
#' @noRd
.bdsolos_hue <- function(x) {
  x <- gsub("[[:space:]]+", "", as.character(x))
  sub("^([0-9]+),([0-9]+)", "\\1.\\2", x)
}


#' The colours of a variegated horizon, or of its mottles, as the BDsolos
#' export gives them: three cells (hue, value, chroma), each listing one entry
#' per colour separated by ":" ("10YR:5YR", "6:5", "3:6"). Returns, for each
#' horizon, the Munsell notations separated by ";" ("10YR 6/3; 5YR 5/6"), or
#' NA when no hue is recorded. Any of the three may be NULL (column absent).
#' @noRd
.bdsolos_colour_list <- function(hue, value, chroma) {
  n <- max(length(hue), length(value), length(chroma))
  if (n == 0L) return(character(0))
  cell <- function(x, i) {
    if (is.null(x) || is.na(x[i])) return(character(0))
    strsplit(as.character(x[i]), ":", fixed = TRUE)[[1]]
  }
  vapply(seq_len(n), function(i)
    .munsell_notation_list(cell(hue, i), cell(value, i), cell(chroma, i)),
    character(1))
}


#' Convert a subset of BDsolos rows (one perfil) to a soilKey horizons table
#' @noRd
.bdsolos_rows_to_horizons <- function(rows, sk_map) {
  spec <- horizon_column_spec()
  hz_list <- list()
  colour_raw <- list()
  for (raw in names(sk_map)) {
    sk <- sk_map[[raw]]
    val <- rows[[raw]]
    # v0.9.235: the three cells of the variegated colours, and of the mottle
    # colours, are joined after the loop.
    if (grepl("^(variegated|mottle)_(hue|value|chroma)_raw$", sk) ||
          grepl("^structure_(type|grade|size)_[23]_raw$", sk) ||
          identical(sk, "description_raw")) {
      colour_raw[[sk]] <- val
      next
    }
    # v0.9.61: BDsolos "Mosqueado - Quantidade" is an ordinal class
    # (pouco / comum / abundante). Map to representative percent and
    # write to the schema column `redoximorphic_features_pct` so that
    # `gleyic_properties` / `glei_horizon` can fire on hidromorficos.
    if (identical(sk, "mottles_quantity_ord")) {
      hz_list[["redoximorphic_features_pct"]] <-
        .bdsolos_mosqueado_to_pct(val)
      next
    }
    if (identical(sk, "mottle_contrast")) {
      hz_list[["mottle_contrast"]] <- .bdsolos_mottle_contrast(val)
      next
    }
    if (sk %in% c("rupture_resistance", "consistence_moist")) {
      hz_list[[sk]] <- .bdsolos_consistence(
        val, if (sk == "rupture_resistance") "dry" else "moist")
      next
    }
    type_target <- spec[[sk]] %||% "character"
    if (type_target == "numeric") {
      val <- .bdsolos_number(val)
      # BDsolos canonical columns are always g/kg for texture + OC.
      # Detect the source name to decide unit conversion deterministically.
      raw_norm <- .bdsolos_norm(raw)
      if (sk %in% c("clay_pct", "silt_pct", "sand_pct") &&
            grepl("^(argila|silte|areia)|composicao_granulometrica.*?(argila|silte|areia)|.*g_kg$",
                    raw_norm)) {
        val <- val / 10  # g/kg -> %
      } else if (sk %in% c("clay_pct", "silt_pct", "sand_pct")) {
        # Generic source -> heuristic: median > 100 means g/kg
        med <- stats::median(val[is.finite(val)], na.rm = TRUE)
        if (is.finite(med) && med > 100) val <- val / 10
      }
      if (sk == "oc_pct" &&
            grepl("(c_org|carbono_org)", raw_norm)) {
        val <- val / 10  # BDsolos g/kg -> %
      } else if (sk == "oc_pct") {
        med <- stats::median(val[is.finite(val)], na.rm = TRUE)
        if (is.finite(med) && med > 25) val <- val / 10
      }
      # v0.9.221: BDsolos reports the iron determinations in g/kg ("CDB -
      # Ferro (g/kg)", "Ataque sulfurico - Fe2O3"); soilKey stores %.
      if (sk %in% c("fe_dcb_pct", "fe_ox_pct", "fe2o3_sulfuric_pct",
                    "sio2_sulfuric_pct", "al2o3_sulfuric_pct") &&
            grepl("(g_kg|^ataque_sulfurico|^cdb_)", raw_norm)) {
        val <- val / 10  # g/kg -> %
      }
      # v0.9.232: "Fracoes da amostra total - Cascalho (g/kg)" is a mass
      # fraction in g/kg too; it was stored as it came, so that 560 g/kg of
      # gravel read as 560 %.
      if (sk == "coarse_fragments_pct" && grepl("g_kg", raw_norm)) {
        val <- val / 10  # g/kg -> %
      }
      # v0.9.449: the calhaus (g/kg) and the CaCO3 equivalent (g/kg, with no
      # unit in the header) are mass fractions too (audit L9, L1).
      if (sk == "cobbles_stones_wt_pct" && grepl("g_kg", raw_norm)) {
        val <- val / 10  # g/kg -> %
      }
      if (sk == "caco3_pct" && grepl("^equivalente_de_carbonato_de_calcio", raw_norm)) {
        val <- val / 10  # g/kg -> %
      }
      # v0.9.449: a negative phosphorus is no determination (audit L8)
      if (sk == "p_mehlich1_mg_kg") val[!is.na(val) & val < 0] <- NA_real_
    } else if (type_target == "integer") {
      val <- suppressWarnings(as.integer(val))
    } else if (type_target == "character") {
      val <- as.character(val)
      # v0.9.232: a Munsell hue typed with a decimal comma ("7,5YR") is the
      # hue "7.5YR", as the FEBR loader already reads it.
      if (sk %in% c("munsell_hue_moist", "munsell_hue_dry")) {
        val <- .bdsolos_hue(val)
      }
    } else if (type_target == "logical") {
      val <- as.logical(val)
    }
    hz_list[[sk]] <- val
  }
  # v0.9.449: the second and third structure (audit L5)
  if (any(grepl("^structure_type_[23]_raw$", names(colour_raw)))) {
    nr <- nrow(rows)
    st <- .bdsolos_structure_occurrences(
      hz_list[["structure_type"]]  %||% rep(NA_character_, nr),
      hz_list[["structure_grade"]] %||% rep(NA_character_, nr),
      hz_list[["structure_size"]]  %||% rep(NA_character_, nr),
      colour_raw, hz_list[["designation"]])
    hz_list[["structure_type"]]  <- st$type
    hz_list[["structure_grade"]] <- st$grade
    hz_list[["structure_size"]]  <- st$size
  }
  # v0.9.449: litter layers measured upward (audit L7, reading R35 a)
  if (!is.null(hz_list[["top_cm"]]) && !is.null(hz_list[["bottom_cm"]])) {
    ud <- .bdsolos_upward_layers(hz_list[["top_cm"]], hz_list[["bottom_cm"]],
                                 hz_list[["designation"]])
    hz_list[["top_cm"]] <- ud$top
    hz_list[["bottom_cm"]] <- ud$bottom
  }
  if (!is.null(colour_raw$variegated_hue_raw)) {
    hz_list[["variegated_colors"]] <- .bdsolos_colour_list(
      colour_raw$variegated_hue_raw, colour_raw$variegated_value_raw,
      colour_raw$variegated_chroma_raw)
  }
  if (!is.null(colour_raw$mottle_hue_raw)) {
    hz_list[["mottle_colors"]] <- .bdsolos_colour_list(
      colour_raw$mottle_hue_raw, colour_raw$mottle_value_raw,
      colour_raw$mottle_chroma_raw)
  }
  # v0.9.245: what the text of the description says and the structured
  # columns do not
  if (!is.null(colour_raw$description_raw)) {
    rd <- .bdsolos_description_reads(colour_raw$description_raw)
    if (any(!is.na(rd$slickensides))) {
      sl <- hz_list[["slickensides"]] %||% rep(NA_character_, nrow(rows))
      fill <- (is.na(sl) | !nzchar(trimws(sl))) & !is.na(rd$slickensides)
      sl[fill] <- rd$slickensides[fill]
      hz_list[["slickensides"]] <- sl
    }
    if (any(!is.na(rd$structure))) {
      st <- hz_list[["structure_type"]] %||% rep(NA_character_, nrow(rows))
      add <- !is.na(rd$structure) &
        !grepl("cuneiform|paralelepip", .field_term(st))
      blank <- is.na(st) | !nzchar(trimws(st))
      st[add & blank]  <- rd$structure[add & blank]
      st[add & !blank] <- paste(st[add & !blank], rd$structure[add & !blank],
                                sep = "; ")
      hz_list[["structure_type"]] <- st
    }
    # v0.9.251: the cerosidade, its amount and its grade, each where its
    # own cell is empty
    fr <- .bdsolos_films_reads(colour_raw$description_raw)
    for (k in c("amount", "grade")) {
      col <- c(amount = "clay_films_amount", grade = "clay_films_strength")[[k]]
      if (any(!is.na(fr[[k]]))) {
        v <- hz_list[[col]] %||% rep(NA_character_, nrow(rows))
        fill <- (is.na(v) | !nzchar(trimws(v))) & !is.na(fr[[k]])
        v[fill] <- fr[[k]][fill]
        hz_list[[col]] <- v
      }
    }
  }
  if (length(hz_list) == 0L) {
    return(make_empty_horizons(nrow(rows)))
  }
  hz <- data.table::as.data.table(hz_list)
  # Order by top_cm if present
  if ("top_cm" %in% names(hz)) {
    hz <- hz[order(hz$top_cm), ]
  }
  ensure_horizon_schema(hz)
}


# ---- Public: download_bdsolos (experimental) ---------------------------

#' Download the BDsolos consulta-publica CSV (experimental, requires chromote)
#'
#' Drives the Embrapa BDsolos web form via headless Chrome
#' (\code{chromote}) to produce a CSV of all profiles + all attributes.
#' Marked **experimental**: heavy queries (no UF filter) frequently
#' overload the Embrapa server. Prefer \code{filter_uf =} batches of
#' one or two states at a time and stitch the resulting CSVs.
#'
#' Per the Embrapa terms-of-use, the data is licensed for personal /
#' academic use and publications must cite the source per ABNT.
#' \strong{Set \code{accept_terms = TRUE} to acknowledge this and let
#' the function click "Concordo" on your behalf.}
#'
#' @param out_path File path for the downloaded CSV.
#' @param accept_terms Logical. Must be \code{TRUE} to proceed; the
#'        function aborts otherwise. Documents informed consent to
#'        the BDsolos terms (personal/academic use, ABNT citation).
#' @param filter_uf Optional 2-letter UF code (e.g. \code{"RJ"},
#'        \code{"SC"}). Strongly recommended -- the full-table query
#'        often times out.
#' @param attributes Character vector. Which attribute groups to
#'        request. Defaults to the full SiBCS-classification-relevant
#'        set (Identificacao + Localizacao + Classificacao for Pontos
#'        de Amostragem, Identificacao + Morfologicas + Fisicas +
#'        Quimicas for Horizontes; Mineralogicas excluded for
#'        performance). Pass \code{"all"} to include Mineralogicas.
#' @param timeout_seconds Total timeout for the AJAX query.
#'        Default 600 (10 min).
#' @param chromote_session Optional pre-built \code{chromote::ChromoteSession}.
#'        Useful to share a session across calls.
#' @param verbose If \code{TRUE} (default), prints progress.
#' @return File path to the downloaded CSV (invisible).
#'
#' @examples
#' \dontrun{
#' # Single UF (fast, recommended)
#' download_bdsolos("soil_data/bdsolos/RJ.csv",
#'                   accept_terms = TRUE,
#'                   filter_uf    = "RJ")
#'
#' # Stitch multiple UFs
#' for (uf in c("RJ", "SP", "MG", "ES")) {
#'   download_bdsolos(file.path("soil_data/bdsolos",
#'                                paste0(uf, ".csv")),
#'                     accept_terms = TRUE, filter_uf = uf)
#' }
#'
#' # Then load all of them
#' csvs <- list.files("soil_data/bdsolos", "\\.csv$", full.names = TRUE)
#' all_pedons <- unlist(lapply(csvs, load_bdsolos_csv), recursive = FALSE)
#' length(all_pedons)
#' }
#' @seealso \code{\link{load_bdsolos_csv}},
#'          \code{\link{inspect_bdsolos_csv}}.
#' @export
download_bdsolos <- function(out_path,
                               accept_terms      = FALSE,
                               filter_uf         = NULL,
                               attributes        = "default",
                               timeout_seconds   = 600,
                               chromote_session  = NULL,
                               verbose           = TRUE) {
  if (!isTRUE(accept_terms)) {
    stop("download_bdsolos(): the BDsolos terms-of-use require explicit ",
         "acceptance. Read the terms at ",
         "https://www.bdsolos.cnptia.embrapa.br/consulta_publica.html ",
         "and re-run with `accept_terms = TRUE`. The data is licensed for ",
         "personal / academic use; commercial use requires a separate ",
         "Embrapa licence; publications must cite the source per ABNT.")
  }
  if (!requireNamespace("chromote", quietly = TRUE)) {
    stop("download_bdsolos() requires the 'chromote' package. ",
         "Install with `install.packages(\"chromote\")`.")
  }

  if (is.null(chromote_session)) {
    if (isTRUE(verbose)) cli::cli_alert_info("Starting headless Chrome session...")
    chromote_session <- chromote::ChromoteSession$new()
    on.exit(try(chromote_session$close(), silent = TRUE), add = TRUE)
  }
  # Bump per-CDP-command timeout for resilience against the slow
  # Embrapa server. chromote's default is ~5s for Runtime.evaluate;
  # individual evals here are quick (the heavy work is deferred via
  # setTimeout) but the term-acceptance redirect / SPA bootstrap can
  # block briefly.
  Sys.setenv(CHROMOTE_TIMEOUT = as.character(max(60L, as.integer(timeout_seconds))))

  url <- "https://www.bdsolos.cnptia.embrapa.br/consulta_publica.html"
  chromote_session$Page$navigate(url)
  chromote_session$Page$loadEventFired(timeout_ = 30)
  Sys.sleep(2)  # let the SPA bootstrap

  # Step 0: accept terms
  if (isTRUE(verbose)) cli::cli_alert_info("Accepting terms...")
  .bdsolos_eval(chromote_session, "
    var btns = document.querySelectorAll('input[type=button], button');
    for (var i = 0; i < btns.length; i++) {
      if ((btns[i].value || btns[i].textContent || '').match(/Concordo/i)) {
        btns[i].click(); break;
      }
    }
  ")
  Sys.sleep(2)

  # Step 1: select all attributes from Pontos de Amostragem and Horizontes
  if (isTRUE(verbose)) cli::cli_alert_info("Step 1: selecting attributes...")
  attr_js <- if (identical(attributes, "all")) "" else
    "['Mineralogicas', 'Mineralogicas']"
  .bdsolos_eval(chromote_session, sprintf("
    document.querySelectorAll('input[type=checkbox]').forEach(function(cb) {
      var lbl = (cb.parentElement && cb.parentElement.textContent || '').trim();
      // Always tick: Pontos (Identificacao, Localizacao, Classificacao,
      // Descricao do Ambiente) + Horizontes (Identificacao, Morfologicas,
      // Fisicas, Quimicas).
      if (/Identificacao|Localizacao|Classificacao|Ambiente|Morfologicas|Fisicas|Quimicas/i.test(lbl)) {
        if (!cb.checked) cb.click();
      }
      if (/Mineralogicas/i.test(lbl) && %s.length > 0) {
        if (!cb.checked) cb.click();
      }
    });
    // Click 'Ir para a etapa 2'
    var nextBtn = document.querySelector('input[onclick*=\"goStep2\"], button[onclick*=\"goStep2\"]');
    if (nextBtn) nextBtn.click();
  ", attr_js))
  Sys.sleep(3)

  # Step 2: optionally apply UF filter, then submit
  if (!is.null(filter_uf)) {
    if (isTRUE(verbose)) cli::cli_alert_info(sprintf("Step 2: filter UF = %s", filter_uf))
    .bdsolos_eval(chromote_session, sprintf("
      // Find the Localizacao filter checkbox under Pontos de Amostragem
      // and trigger it; then set the UF dropdown.
      // (Heuristic: filter UI varies; this is best-effort.)
      document.querySelectorAll('input[type=checkbox]').forEach(function(cb) {
        var lbl = (cb.parentElement && cb.parentElement.textContent || '').trim();
        if (/^Localizacao$/i.test(lbl) && !cb.checked) cb.click();
      });
      // Wait, then look for a UF select
      setTimeout(function() {
        var sels = document.querySelectorAll('select');
        for (var i = 0; i < sels.length; i++) {
          var nm = (sels[i].name || sels[i].id || '').toLowerCase();
          if (/uf|estado/.test(nm)) {
            sels[i].value = '%s'.toUpperCase();
            sels[i].dispatchEvent(new Event('change'));
            break;
          }
        }
      }, 500);
    ", filter_uf))
    Sys.sleep(3)
  }

  # Submit Etapa 2 -> server-side query.
  # realizaBusca() fires a synchronous-ish AJAX that can take minutes
  # on the Embrapa server. chromote's default Runtime.evaluate timeout
  # (~5-10s) cannot wait that long, so we DEFER the call via
  # setTimeout(0) -- the JS frame returns immediately, the AJAX runs
  # in the background, and we then poll the DOM for Etapa 3 from R.
  if (isTRUE(verbose)) {
    cli::cli_alert_info("Submitting Etapa 2 (server-side query, may take minutes)...")
  }
  tryCatch(
    .bdsolos_eval(chromote_session, "
      setTimeout(function() {
        if (typeof realizaBusca === 'function') realizaBusca();
      }, 0);
      'fired';
    "),
    error = function(e) {
      # If the eval itself times out, the AJAX is likely still running
      # in the background -- continue to the polling loop.
      if (isTRUE(verbose)) {
        cli::cli_alert_warning(sprintf(
          "Eval reported timeout (%s); will poll DOM for Etapa 3 anyway.",
          conditionMessage(e)
        ))
      }
      invisible(NULL)
    }
  )

  # Wait for Etapa 3 to materialise. Each polling probe is a tiny eval
  # so it should never trip the chromote timeout.
  parsed <- list(has_e3 = FALSE, has_csv_radio = FALSE)
  start <- Sys.time()
  poll_count <- 0L
  while (as.numeric(difftime(Sys.time(), start, units = "secs")) < timeout_seconds) {
    Sys.sleep(5)
    poll_count <- poll_count + 1L
    state <- tryCatch(
      .bdsolos_eval(chromote_session, "
        JSON.stringify({
          has_e3: document.body.innerText.indexOf('ETAPA 3') >= 0 ||
                  document.body.innerText.indexOf('Etapa 3') >= 0,
          has_csv_radio: document.querySelectorAll('input[type=radio][value=csv]').length > 0,
          loading: /aguarde|carregando|processando/i.test(document.body.innerText)
        });
      "),
      error = function(e) NULL
    )
    if (is.null(state)) next
    parsed <- tryCatch(jsonlite::fromJSON(state),
                        error = function(e) list(has_e3 = FALSE,
                                                  has_csv_radio = FALSE))
    if (isTRUE(verbose) && poll_count %% 6L == 0L) {
      cli::cli_alert_info(sprintf(
        "  ... polling Etapa 3 (%ds elapsed, has_e3 = %s, loading = %s)",
        round(as.numeric(difftime(Sys.time(), start, units = "secs"))),
        isTRUE(parsed$has_e3),
        isTRUE(parsed$loading)
      ))
    }
    if (isTRUE(parsed$has_e3) && isTRUE(parsed$has_csv_radio)) break
  }
  if (!(isTRUE(parsed$has_e3) && isTRUE(parsed$has_csv_radio))) {
    stop("download_bdsolos(): server query timed out after ",
         timeout_seconds, "s polling for Etapa 3. ",
         "Try a smaller filter (filter_uf = '...') or increase ",
         "timeout_seconds. The Embrapa server is often slow under load.")
  }

  # Step 3: select all results, choose CSV radio, submit
  if (isTRUE(verbose)) cli::cli_alert_info("Step 3: selecting all results, format = CSV")
  .bdsolos_eval(chromote_session, "
    // Select the 'Todos' link if present
    var links = document.querySelectorAll('a, span');
    for (var i = 0; i < links.length; i++) {
      if ((links[i].textContent || '').trim().match(/^Todos$/i)) {
        links[i].click(); break;
      }
    }
    // Pick the CSV radio
    var radios = document.querySelectorAll('input[type=radio]');
    for (var i = 0; i < radios.length; i++) {
      if ((radios[i].value || '').toLowerCase() === 'csv') {
        radios[i].click(); break;
      }
    }
    // Click 'Visualizar Resultados Selecionados'
    var btns = document.querySelectorAll('input[type=button], button');
    for (var i = 0; i < btns.length; i++) {
      if ((btns[i].value || btns[i].textContent || '').match(/Resultados Selecionados/i)) {
        btns[i].click(); break;
      }
    }
  ")

  # Capture the CSV: BDsolos serves it as a new tab / inline content.
  # Best-effort: read the response body via fetch.
  Sys.sleep(5)
  csv_text <- .bdsolos_eval(chromote_session, "
    // Try to grab the visible CSV text directly from the page.
    var pre = document.querySelector('pre, textarea');
    if (pre) return pre.textContent || pre.value;
    return document.body.innerText;
  ")
  if (is.null(csv_text) || nchar(csv_text) < 100L) {
    stop("download_bdsolos(): the page did not contain CSV-like content. ",
         "The Embrapa export flow may have changed; please download manually ",
         "and use load_bdsolos_csv() instead.")
  }
  writeLines(csv_text, out_path, useBytes = TRUE)
  if (isTRUE(verbose)) {
    cli::cli_alert_success(sprintf("Saved CSV to %s (%d bytes)",
                                     out_path,
                                     file.info(out_path)$size))
  }
  invisible(out_path)
}


#' Evaluate JS in a chromote session, returning a string result
#' @noRd
.bdsolos_eval <- function(chromote_session, js) {
  out <- chromote_session$Runtime$evaluate(js, returnByValue = TRUE)
  if (is.null(out$result)) return(NULL)
  out$result$value
}


#' What the text of a horizon description says of slickensides and of
#' wedge-shaped or parallelepipedic structure (v0.9.245).
#'
#' The export of BDsolos carries, beside its structured columns, the text of
#' the field description of each horizon ("Descricao Original"). The surveys
#' that predate the structured sheet describe there what the vertic horizon
#' is known by: "''slickenside'' comum e moderado", "superficies de friccao
#' abundantes", "moderada media paralelepipedica composta de blocos".
#'
#' \code{slickensides}: the amount written beside the term, as the
#' structured column words it ("Pouca", "Comum", "Abundante"; "muito" is
#' read as abundant). See \code{.bdsolos_amount_beside()}. A mention with no
#' amount gives NA: the vertic horizon asks for an amount, and a term alone
#' states none.
#'
#' \code{structure}: "cuneiforme", "paralelepipedica" or both, where the text
#' names them as the structure of the horizon. A structure "com tendencia a
#' paralelepipedica" is not one, nor is one the text denies.
#'
#' The terms are matched in the spellings the export has ("slikenside",
#' "silkensides", "suoerficies de friccao", "paralelepedica"). Vectorised
#' over the rows.
#' @noRd
.bdsolos_description_reads <- function(x) {
  t <- gsub("[[:space:]]+", " ", .field_term(x))
  n <- length(t)
  amount <- rep(NA_character_, n)
  structure <- rep(NA_character_, n)
  term  <- .BDSOLOS_SLICKENSIDES_TERM
  shape <- "cuneiform|paralelep[a-z]*d"
  for (i in which(!is.na(t) & (grepl(term, t) | grepl(shape, t)))) {
    phrases <- strsplit(t[i], "[;.]")[[1]]
    for (p in phrases[grepl(term, phrases)]) {
      parts <- strsplit(p, ",")[[1]]
      for (q in parts[grepl(term, parts)]) {
        a <- .bdsolos_amount_beside(q, term)
        if (!is.na(a)) { amount[i] <- a; break }
      }
      if (!is.na(amount[i])) break
    }
    ph <- phrases[grepl(shape, phrases)]
    # up to the next comma, what a tendency or a denial is said of
    ph <- gsub("(tend(e|em|encia|endo)|sem|ausencia de|nao ha|nao apresenta) [^,]*",
               " ", ph)
    wedge <- any(grepl("cuneiform", ph))
    paral <- any(grepl("paralelep[a-z]*d", ph))
    if (wedge && paral) structure[i] <- "cuneiforme e paralelepipedica"
    else if (wedge) structure[i] <- "cuneiforme"
    else if (paral) structure[i] <- "paralelepipedica"
  }
  list(slickensides = amount, structure = structure)
}

#' The slickensides of a horizon description, in the spellings of the
#' export: "slickenside(s)", "slikenside", "silkensides", "slikeside",
#' "superficie(s) de friccao", "suoerficies de friccao".
#' @noRd
.BDSOLOS_SLICKENSIDES_TERM <-
  "s[lit][a-z]{1,4}k[a-z]{0,3}sides?|su[a-z]{1,2}erficies? de fricc?[a-z]+"

#' The amount written beside a term in a part of a horizon description:
#' directly before the term ("abundantes superficies de friccao", "muitos
#' slickensides", "presenca comum de superficies de friccao") or after it
#' ("slickenside comum e moderado", "fraco e pouco"). NA when the part
#' denies the feature, compares it ("mais abundantes que o horizonte
#' superior") or states no amount. An amount that stands before the term
#' with other words between is that of another feature ("cerosidade forte e
#' abundante apresentando slickensides") and is not read.
#' @noRd
.bdsolos_amount_beside <- function(q, term) {
  if (grepl(paste0("(sem|ausencia de|nao ha|nao apresenta) [^,;]*(", term, ")"), q))
    return(NA_character_)
  amt <- "(pouc|rar|comu|a?bund|muit)[a-z]*"
  q <- gsub(paste0("\\b(mais|menos) ", amt), " ", q)
  # a "muito" that qualifies a grade, a size or a consistence is no amount
  q <- gsub("\\bmuit[oa]s? (fort|frac|moderad|pequen|grand|dur|firm|plast|pegaj|coerent|coes|argil)",
            "\\1", q)
  cls <- function(w) {
    if (grepl("^(a?bund|muit)", w)) "Abundante"
    else if (grepl("^comu", w)) "Comum"
    else "Pouca"
  }
  m <- regmatches(q, regexpr(paste0("\\b", amt, " (de )?[^a-z]*(", term, ")"), q))
  if (length(m)) return(cls(m))
  after <- sub(paste0("^.*?(", term, ")"), "", q, perl = TRUE)
  w <- regmatches(after, regexpr(paste0("\\b", amt), after))
  if (length(w)) return(cls(w))
  NA_character_
}


#' Cerosidade in the spellings of the export ("serosidade", "crosidade").
#' @noRd
.BDSOLOS_FILMS_TERM <- "[cs]e?rosidade"

#' The amount and the grade of cerosidade written beside the term in the text
#' of a horizon description (v0.9.251): "cerosidade comum e moderada",
#' "cerosidade fraca e pouca", "pouca cerosidade". Returns
#' \code{list(amount, grade)}, as the structured columns word them ("Pouca",
#' "Comum", "Abundante"; "Fraca", "Moderada", "Forte"; two of them as a
#' range, "Fraca a moderada"). NA where the text states none: a bare mention,
#' a denial, or words that are of something else ("cor da cerosidade (10YR
#' 4/4) com mosqueado pouco"). Vectorised over the rows.
#' @noRd
.bdsolos_films_reads <- function(x) {
  t <- gsub("[[:space:]]+", " ", .field_term(x))
  n <- length(t); amount <- rep(NA_character_, n); grade <- rep(NA_character_, n)
  for (i in which(!is.na(t) & grepl(.BDSOLOS_FILMS_TERM, t))) {
    for (p in strsplit(t[i], "[;.]")[[1]]) {
      if (!grepl(.BDSOLOS_FILMS_TERM, p)) next
      for (q in strsplit(p, ",")[[1]]) {
        if (!grepl(.BDSOLOS_FILMS_TERM, q)) next
        r <- .bdsolos_films_beside(q)
        if (is.na(amount[i])) amount[i] <- r[1]
        if (is.na(grade[i]))  grade[i]  <- r[2]
      }
      if (!is.na(amount[i]) || !is.na(grade[i])) break
    }
  }
  list(amount = amount, grade = grade)
}

#' The amount and the grade written beside "cerosidade" in a part of a
#' horizon description: the words right after the term, as long as they are
#' amounts, grades or words that join them, or the one word right before it.
#' @noRd
.bdsolos_films_beside <- function(q) {
  none <- c(NA_character_, NA_character_)
  term <- .BDSOLOS_FILMS_TERM
  if (grepl(paste0("(sem|ausencia de|nao ha|nao apresenta|nao foi observada|nao se observ[a-z]*) [^,;]*(", term, ")"), q)) return(none)
  # the words right after the term, up to the first sign that is no letter
  # (a parenthesis, a figure, a dash) or the first word that is neither an
  # amount, a grade nor a word that joins them
  after  <- sub(paste0("^.*?(", term, ")"), "", q, perl = TRUE)
  after  <- sub("[^a-z ].*$", "", after)
  before <- sub(paste0("(", term, ").*$"), "", q)
  w  <- strsplit(trimws(after), " +")[[1]]; w <- w[nzchar(w)]
  wb <- strsplit(trimws(gsub("[^a-z ]", " ", before)), " +")[[1]]; wb <- wb[nzchar(wb)]
  is_amt <- function(z) grepl("^(pouc[ao]s?|rar[ao]s?|comum|comuns|abundantes?|muit[ao]s?)$", z)
  is_grd <- function(z) grepl("^(frac[ao]s?|moderad[ao]s?|fortes?)$", z)
  fill   <- function(z) z %in% c("e", "a", "ou") | grepl("^(des)?continu[ao]s?$", z)
  run <- character(0); j <- 1L
  while (j <= length(w) && (is_amt(w[j]) || is_grd(w[j]) || fill(w[j]))) {
    # "muito" counts when what follows is still of the description of the
    # cerosidade ("muita e moderada", "muito pouca"), not of something else
    # ("comum e moderada muito firme")
    if (grepl("^muit", w[j]) && j < length(w) && !(is_amt(w[j + 1L]) || is_grd(w[j + 1L]) || fill(w[j + 1L]))) break
    run <- c(run, w[j]); j <- j + 1L
  }
  if (!length(run) && length(wb) && (is_amt(wb[length(wb)]) || is_grd(wb[length(wb)]))) run <- wb[length(wb)]
  if (!length(run)) return(none)
  # "muito" before a grade or before "pouca" qualifies it; alone it is an amount
  amt <- character(0); grd <- character(0)
  for (m in seq_along(run)) { z <- run[m]; nx <- if (m < length(run)) run[m + 1L] else ""
    if (grepl("^muit", z)) { if (is_grd(nx) || grepl("^pouc", nx)) next else amt <- c(amt, "Abundante") }
    else if (grepl("^(pouc|rar)", z)) amt <- c(amt, "Pouca") else if (grepl("^comu", z)) amt <- c(amt, "Comum") else if (grepl("^abund", z)) amt <- c(amt, "Abundante")
    else if (grepl("^frac", z)) grd <- c(grd, "Fraca") else if (grepl("^moderad", z)) grd <- c(grd, "Moderada") else if (grepl("^fort", z)) grd <- c(grd, "Forte") }
  rng <- function(v, lv) { v <- unique(v); if (!length(v)) return(NA_character_); v <- v[order(match(v, lv))]; if (length(v) == 1L) v else paste0(v[1], " a ", tolower(v[length(v)])) }
  c(rng(amt, c("Pouca", "Comum", "Abundante")), rng(grd, c("Fraca", "Moderada", "Forte")))
}
