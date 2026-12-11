#' Default-value-for-NULL operator
#'
#' Returns the left-hand side if it is non-NULL, otherwise the right-hand side.
#' Re-exported so that downstream code can use the same idiom soilKey itself
#' uses internally.
#'
#' @param a The candidate value.
#' @param b The fallback used when \code{a} is NULL.
#' @return Either \code{a} or \code{b}.
#' @name grapes-or-or-grapes
#' @export
`%||%` <- function(a, b) if (is.null(a)) b else a

#' Canonical horizon column specification
#'
#' Returns the schema for the \code{horizons} \code{data.table} carried by a
#' \code{\link{PedonRecord}}: an ordered named list mapping column names to
#' their R type (\code{"numeric"} or \code{"character"}). Adding a new
#' attribute means editing this single function.
#'
#' @return Named list of column types in canonical order.
#' @examples
#' spec <- horizon_column_spec()
#' head(names(spec))
#' @export
horizon_column_spec <- function() {
  list(
    # ---- geometry & boundaries ----
    top_cm                  = "numeric",
    bottom_cm               = "numeric",
    designation             = "character",
    boundary_distinctness   = "character",
    boundary_topography     = "character",
    # ---- color (Munsell) ----
    munsell_hue_moist       = "character",
    munsell_value_moist     = "numeric",
    munsell_chroma_moist    = "numeric",
    munsell_hue_dry         = "character",
    munsell_value_dry       = "numeric",
    munsell_chroma_dry      = "numeric",
    # ---- structure & consistence ----
    structure_grade         = "character",
    structure_size          = "character",
    structure_type          = "character",
    consistence_moist       = "character",
    consistence_wet         = "character",
    clay_films_amount       = "character",
    clay_films_strength     = "character",
    coarse_fragments_pct    = "numeric",
    # ---- texture ----
    clay_pct                = "numeric",
    silt_pct                = "numeric",
    sand_pct                = "numeric",
    # ---- acidity ----
    ph_h2o                  = "numeric",
    ph_kcl                  = "numeric",
    ph_cacl2                = "numeric",
    # ---- organics ----
    oc_pct                  = "numeric",
    n_total_pct             = "numeric",
    # ---- exchange complex ----
    cec_cmol                = "numeric",
    ecec_cmol               = "numeric",
    bs_pct                  = "numeric",
    al_sat_pct              = "numeric",
    ca_cmol                 = "numeric",
    mg_cmol                 = "numeric",
    k_cmol                  = "numeric",
    na_cmol                 = "numeric",
    al_cmol                 = "numeric",
    # ---- carbonates / sulphates ----
    caco3_pct               = "numeric",
    secondary_carbonates_pct = "numeric",  # v0.9.142: identifiable SECONDARY carbonates by volume (soft masses / pseudomycelia / pendents / nodules). The morphological OR-path of the calcic horizon: WRB 2022 3.1.4 protocalcic / USDA KST >= 5% by-volume secondary carbonates, beside the +5%-vs-underlying enrichment
    caso4_pct               = "numeric",
    # ---- iron / aluminum oxides ----
    fe_dcb_pct              = "numeric",
    fe_ox_pct               = "numeric",
    al_ox_pct               = "numeric",
    si_ox_pct               = "numeric",
    # ---- physical ----
    bulk_density_g_cm3      = "numeric",
    water_content_33kpa     = "numeric",
    water_content_1500kpa   = "numeric",
    # ---- v0.2 additions: salinity, redoximorphism, vertic ----
    ec_dS_m                       = "numeric",   # electrical conductivity (saturated paste, 25C)
    plinthite_pct                 = "numeric",   # volume % of plinthite (Fe-rich nodules / mottles)
    redoximorphic_features_pct    = "numeric",   # volume % of Fe/Mn redox features
    slickensides                  = "character", # absent / few / common / many / continuous
    # ---- v0.3 additions: technic, duric ----
    artefacts_pct                 = "numeric",   # volume % of human artefacts (for Technosols)
    geomembrane_present           = "logical",   # WRB 2022 Ch 5 Technosols: continuous geomembrane within 100 cm
    technic_hardmaterial_pct      = "numeric",   # WRB 2022 Ch 5 Technosols: % concrete/asphalt/mine spoil at surface (>= 95% within 5 cm)
    duripan_pct                   = "numeric",   # volume % of Si-cemented duripan (for Durisols)
    # ---- v0.3.3 additions: completing WRB Ch 3.1 / 3.2 / 3.3 coverage ----
    cementation_class             = "character", # 'none' / 'weakly' / 'moderately' / 'strongly' / 'indurated' (for petric variants)
    p_mehlich3_mg_kg              = "numeric",   # plant-available P (anthric / hortic / pretic / ornithogenic)
    worm_holes_pct                = "numeric",   # volume % of worm holes / casts / coprolites (chernic / vermic / arenicolic)
    water_dispersible_clay_pct    = "numeric",   # water-dispersible clay, % of the fine earth (a clay content, WRB 2022 Annex 2 Ch 9.4; not a share of the total clay); Ferralsols argic exception
    sulfidic_s_pct                = "numeric",   # inorganic sulfidic S (hypersulfidic / hyposulfidic / thionic)
    volcanic_glass_pct            = "numeric",   # % volcanic glass in 0.02-2 mm fraction (vitric / tephric)
    phosphate_retention_pct       = "numeric",   # P retention (vitric / andic threshold)
    artefacts_industrial_pct      = "numeric",   # subset of artefacts: industrial-process glasses, slag, ash (organotechnic)
    artefacts_urbic_pct           = "numeric",   # subset of artefacts: rubble / refuse from human settlements (Technosols urbic)
    rock_origin                   = "character", # 'fluviatile' / 'marine' / 'lacustrine' / 'aeolian' / 'colluvial' / 'pyroclastic' / NA
    permafrost_temp_C             = "numeric",   # mean annual soil temp at this depth (gelic / cryic)
    cracks_width_cm               = "numeric",   # width of shrink-swell cracks when soil dry (vertic horizon / shrink_swell_cracks)
    cracks_depth_cm               = "numeric",   # depth to which the crack extends from the surface
    polygonal_cracks_spacing_cm   = "numeric",   # avg horizontal spacing of polygonal cracks (takyric properties)
    desert_pavement_pct           = "numeric",   # % surface coverage by coarse fragments (yermic properties)
    varnish_pct                   = "numeric",   # % of coarse fragments with desert varnish (yermic)
    ventifact_pct                 = "numeric",   # % of coarse fragments wind-shaped (yermic)
    vesicular_pores               = "character", # 'absent' / 'few' / 'common' / 'many' (yermic)
    rupture_resistance            = "character", # 'loose' / 'soft' / 'slightly hard' / 'hard' / 'very hard' / 'extremely hard'
    plasticity                    = "character", # 'non-plastic' / 'slightly plastic' / 'moderately plastic' / 'very plastic'
    al_kcl_cmol                   = "numeric",   # KCl-extractable Al (Alisols criterion)
    layer_origin                  = "character", # 'aeolic' / 'fluvic' / 'solimovic' / 'tephric' / 'organic' etc (for material gating)
    # ---- v0.7.2 additions: SiBCS pendentes (von Post, Ki/Kr, COLE, sulfuric attack) ----
    fiber_content_rubbed_pct      = "numeric",   # SiBCS Cap 14: % fibras apos esfregamento (Saprico < 17, Hemico 17-40, Fibrico >= 40)
    fiber_content_unrubbed_pct    = "numeric",   # SiBCS Cap 14: % fibras antes do esfregamento (auxiliar)
    von_post_index                = "integer",   # Indice de decomposicao von Post 1924 (H1-H10): H1-H4 Fibrico / H5-H6 Hemico / H7-H10 Saprico
    cole_value                    = "numeric",   # Coefficient of Linear Extensibility (1500 kPa moist -> oven dry); SiBCS retratil >= 0.06
    sio2_sulfuric_pct             = "numeric",   # SiO2 por ataque sulfurico-NaOH (Embrapa Manual de Metodos), para Ki/Kr
    al2o3_sulfuric_pct            = "numeric",   # Al2O3 por ataque sulfurico, para Ki = (SiO2/60.08)/(Al2O3/101.96) molar
    fe2o3_sulfuric_pct            = "numeric",   # Fe2O3 por ataque sulfurico, para Kr = SiO2/(Al2O3+Fe2O3) molar (Latossolos Acriferricos)
    # ---- v0.7.14.C additions: SiBCS Cap 18 mineralogia da fracao areia ----
    sand_mica_pct                 = "numeric",   # SiBCS Cap 18 p 286: % volume de micas na fracao areia (>= 15% -> Familia "micacea")
    sand_amphibole_pct            = "numeric",   # SiBCS Cap 18 p 286: % volume de anfibolios (>= 15% -> Familia "anfibolitica")
    sand_feldspar_pct             = "numeric",   # SiBCS Cap 18 p 286: % volume de feldspatos (>= 15% -> Familia "feldspatica")
    sand_mineralogy               = "character", # SiBCS Cap 18 p 286 fallback: 'micacea' / 'anfibolitica' / 'feldspatica' / 'quartzosa' / NA (atalho qualitativo)
    # ---- v0.7.14.D additions: SiBCS Cap 18 Organossolos -----------------
    woody_fragments_pct           = "numeric",   # SiBCS Cap 18 p 288: % volume de galhos/troncos >= 2 cm em horizontes organicos (Organossolos lenhosos / muito lenhosos / extremamente lenhosos)
    # ---- v0.9.65 additions: Tier-3 schema fields for WRB SQ qualifiers ---
    # These unlock the v0.9.64 Tier-3 stub functions that previously
    # returned NA-passed because the schema lacked the required field.
    surface_crust_type            = "character", # WRB Ch 5 (Biocrustic / Pelocrustic / Evapocrustic / Puffic): biological / clay / evaporite / puffed crust morphology
    bioturbation_density          = "character", # WRB Ch 5 (Arenicolic / Isopteric): faunal burrow density (none / few / common / many) -- proxy for invertebrate-driven mixing
    cordic_horizon                = "logical",   # WRB Ch 5 (Cordic): presence of cordic horizon (cemented but not duripan/petrocalcic)
    microrelief_form              = "character", # WRB Ch 5 (Dorsic / Gilgaic): microrelief form (gilgai / dorsal-ridge / hummocky / smooth)
    weathering_stage              = "character", # WRB Ch 5 (Saprolithic / Naramic / Lapiadic): weathering stage of parent material (fresh / moderately weathered / saprolite / completely weathered)
    salt_crust_pattern            = "character", # WRB Ch 5 (Naramic): salt crust morphology (efflorescent / crusty / hardpan)
    contamination_type            = "character", # WRB Ch 5 (Immissic): pollution / contamination class (heavy_metals / hydrocarbons / atmospheric_immission / NA)
    stratification_pattern        = "character", # WRB Ch 5 (Litholinic / Raptic): stratification description (continuous / interrupted / lithologic_break / NA)
    aeolian_morphology            = "character", # WRB Ch 5 (Nechic): aeolian / loess deposition pattern (loess / dune / sandsheet / NA)
    mottle_morphology             = "character", # WRB Ch 5 (Mochipic): mottle pattern qualitative (mochi / banded / patchy / NA)
    surface_puff_layer            = "logical",   # WRB Ch 5 (Kalaic / Puffic): seasonal puffed surface layer (TRUE / FALSE / NA)
    thixotropic_index             = "numeric",   # WRB Ch 5 (Thixotropic): thixotropic-behaviour index (0-100) from slurry test
    saprolite_pct                 = "numeric",   # WRB Ch 5 (Saprolithic): % by volume of in-situ weathered saprolite material
    water_regime_pattern          = "character", # WRB Ch 5 (Uterquic): bidirectional / single / aquic regime classification
    # ---- v0.9.128 additions: fields that unlock schema-blocked predicates ---
    # Each refines a predicate that previously used an air-dried-only / proxy
    # criterion; used only when present (absent => existing behaviour, so all
    # fixtures stay byte-identical).
    water_content_1500kpa_undried = "numeric",   # 1500 kPa water retention on UNDRIED samples; Vitrands/Vitrandic need < 30% undried beside < 15% air-dried (KST 13ed Ch 6)
    particles_002_2mm_pct         = "numeric",   # % of the FINE-EARTH fraction in the 0.02-2.0 mm size class; Vitrandic subgroup crit 2 needs >= 30% (KST 13ed Ch 9)
    cracks_top_cm                 = "numeric",   # depth (cm) of the UPPER boundary of shrink-swell cracks; Vertic subgroup needs cracks within 125 cm (KST 13ed)
    incubation_ph                 = "numeric",   # pH after the WRB 8-week aerobic incubation test; hypersulfidic drops < 4, hyposulfidic stays >= 4 (WRB 2022 Ch 3.3.8/3.3.9)
    # ---- v0.9.133 additions: unlock the remaining schema-blocked WRB qualifiers
    # (refine-when-present, byte-identical-when-absent, as in v0.9.128).
    ice_pct                       = "numeric",   # volume % ice (related to whole soil); WRB 2022 Glacic needs >= 75% (Ch 5)
    water_saturation_days         = "numeric",   # cumulative days/year water-saturated; WRB 2022 Mochipic needs >= 300 days (Ch 5)
    particles_630um_pct           = "numeric",   # % particles >= 630 um; WRB 2022 Isopteric needs < 5% (Ch 5)
    jarosite_present              = "logical",   # jarosite mineral present; WRB 2022 Aceric requires it beside pH 3.5-5 (Ch 5)
    # ---- v0.9.235 additions: the colours a horizon has beside its matrix colour ----
    # Munsell notations (moist), separated by ";", as the field sheet lists
    # them: "10YR 5/3; 2.5YR 4/6". Read only when present.
    variegated_colors             = "character", # Munsell notations (moist) of the colours of a variegated horizon (coloracao variegada), which has no single matrix colour, separated by ";" ("10YR 5/3; 2.5YR 4/6"); SiBCS Plintossolos (Cap 3, p. 104)
    mottle_colors                 = "character", # Munsell notations (moist) of the colours of the mottles (mosqueados) of the horizon, separated by ";" ("10YR 6/2; 5YR 5/8"); SiBCS Plintossolos (Cap 3, p. 104)
    # ---- v0.9.267 additions: the Canadian system (CSSC 3rd ed.) ----
    # Read only by the Canadian key; absent => the other keys are unchanged.
    fe_pyro_pct                   = "numeric",   # sodium-pyrophosphate-extractable Fe, % of the fine earth; CSSC podzolic B and Bh (Ch 2, p. 13-14, 17)
    al_pyro_pct                   = "numeric",   # sodium-pyrophosphate-extractable Al, % of the fine earth; CSSC podzolic B (Ch 2, p. 13, 17)
    mottle_contrast               = "character", # contrast of the mottles with the matrix: 'faint' / 'distinct' / 'prominent'; CSSC gleying (Ch 3 key E, p. 34)
    # ---- v0.9.277 additions: the Australian Soil Classification (ASC 3rd ed.) ----
    # Read only by the Australian key; absent => the other keys are unchanged.
    field_texture                 = "character", # field texture grade, NCST Field Handbook codes (S, LS, CS, SL, L, ZL, SCL, CL, CLS, ZCL, LC, LMC, MC, MHC, HC; sand-size prefixes F/M/K and '+'/'-' accepted); ASC textural B, Arenosols, Kandosols, Vertosols
    subplasticity                 = "character", # kneading test of clays: 'none' / 'subplastic' / 'strongly subplastic' / 'superplastic'; ASC Sodosols and Chromosols (glossary 'Strongly subplastic')
    carbonate_soft_pct            = "numeric",   # soft, finely divided pedogenic carbonate (segregations), visual %; ASC carbonate classes
    carbonate_hard_pct            = "numeric",   # hard pedogenic carbonate (nodules, concretions, calcrete fragments, coated gravel), visual %; ASC carbonate classes
    ec_1to5_dS_m                  = "numeric",   # electrical conductivity of a 1:5 soil:water extract, dS/m; ASC 'highly saline' (EC > 2)
    strength_dry                  = "character", # soil strength when dry (Field Handbook: loose / very weak / weak / firm / very firm / strong / very strong / rigid)
    strength_moist                = "character", # soil strength when moist, same classes
    ped_size_max_mm               = "numeric",   # upper limit (mm) of the size class of the most common peds (ASC melanic horizon: 10-20 mm or less)
    ferric_nodules_pct            = "numeric",   # ferruginous nodules or concretions, visual %; ASC ferric horizon (> 20 %)
    bauxitic_nodules_pct          = "numeric",   # bauxite nodules or concretions, visual %; ASC bauxitic horizon (> 20 %)
    manganiferous_nodules_pct     = "numeric",   # black manganiferous nodules or concretions, visual %; ASC manganic horizon (> 20 %)
    gypsum_visible_pct            = "numeric",   # visible gypsum (segregations, crystals), visual %; ASC gypsic horizon (> 20 %)
    halite_visible_pct            = "numeric",   # halite crystals, visual %; ASC Halic and Subhalic great groups (> 50 % / < 50 %)
    gritty                        = "logical",   # a distinct sharp gritty feel (coarse sand, fine gravel of hard angular fragments); ASC Gritty great groups
    heavy_minerals_pct            = "numeric",   # visible heavy or opaque minerals (wet panning), %; ASC Gravic Arenosols (> 3 %)
    pan_type                      = "character", # kind of pan in the horizon (Field Handbook: red-brown hardpan, calcrete, ferricrete, thin ironpan, silcrete ...; "none")
    esp_pct                       = "numeric",   # exchangeable sodium percentage as the laboratory reports it (read when Na or the CEC is not given); ASC sodic
    ph_saturation_extract         = "numeric",   # v0.9.502: pH of the saturation extract (pHe); SGP6 salinity and sodicity (pp. 51-52)
    sar                           = "numeric",   # v0.9.502: sodium adsorption ratio of the saturation extract (SARe); SGP6 salinity and sodicity (pp. 51-52)
    soil_water_status             = "character", # moisture of the horizon when described (Field Handbook): 'dry' / 'moderately moist' / 'moist' / 'wet'; ASC Vertosols ('unless too moist')
    effervescence_class           = "character", # field reaction of the fine earth with 1 M HCl: 'none' / 'slight' / 'moderate' / 'strong' / 'very strong' (NatSoil: non / slightly / moderately / highly / very highly calcareous); ASC calcareous
    # ---- v0.9.292: the ASC families ----
    gravel_pct                    = "numeric",   # gravel-sized (2-60 mm) coarse fragments, visual %; ASC family gravel (without it, coarse_fragments_pct)
    water_repellence              = "character", # Field Handbook ethanol test: 'non-repellent' / 'repellent' / 'strongly repellent'; ASC family water repellence
    # ---- v0.9.293: the New Zealand Soil Classification (NZSC 4th ed.) ----
    naf_test                      = "character", # reactive-aluminium (NaF) field test: 'none' / 'slight' / 'moderate' / 'strong' (NZ codes N, L, M, H); NZSC allophanic material, podzolic-B, Brown Soils
    childs_test                   = "character", # Childs' test (2,2'-bipyridine) for ferrous iron: 'positive' / 'negative'; NZSC Gley Soils
    sensitivity_class             = "character", # sensitivity (smeary feel): 'insensitive' / 'slightly sensitive' / 'moderately sensitive' / 'sensitive' / 'strongly sensitive'; NZSC allophanic material
    fluidity_class                = "character", # fluidity: 'non-fluid' / 'slightly fluid' / 'moderately fluid' / 'very fluid'; NZSC Gley and Recent Soils
    stickiness                    = "character", # stickiness: 'non-sticky' / 'slightly sticky' / 'moderately sticky' / 'very sticky'; NZSC allophanic material, Melanic Soils
    # ---- v0.9.298: the groups of the New Zealand Soil Classification ----
    packing_degree                = "character", # degree of packing: 'low' / 'moderate' / 'high' / 'very high' / 'extremely high'; NZSC slowly permeable layer
    ksat_mm_h                     = "numeric",   # vertical saturated hydraulic conductivity, mm/h; NZSC slowly permeable layer (< 4 mm/h)
    penetration_resistance_kpa    = "numeric",   # soil penetration resistance, kPa (moist); NZSC densipan, Pan Podzol Soils
    redox_segregations_location   = "character", # where the redox segregations mainly are: 'within peds' / 'matrix' / 'ped faces' / 'voids' / 'skeletans'; NZSC perch-gley features
    sulfate_s_pct                 = "numeric",   # sulfate sulfur, % (dry mass); NZSC sulfuric soil material (>= 0.05 %)
    roots_abundance               = "character", # roots: 'none' / 'very few' / 'few' / 'common' / 'many'; NZSC Impeded Pumice Soils (a compact layer with no roots)
    maori_cultural_layer          = "logical",   # a layer modified through Maori cultural practice (additions of rock, sand, shells, charcoal, ash, seaweed ...); NZSC Maori Anthropic Soils
    coatings_value_moist          = "numeric",   # moist Munsell value of the clay or clay-organic coatings on ped faces; NZSC Solonetzic Semiarid Soils
    # ---- v0.9.299: the subgroups of the New Zealand Soil Classification ----
    sphagnum_fibres_pct           = "numeric",   # share of the organic fibres that are Sphagnum, %; NZSC Sphagnic Fibric Organic Soils (more than 70 %)
    shelly_layer                  = "logical",   # a layer of shells (shell beds, shelly sand); NZSC Calcareous Recent Gley Soils
    # ---- v0.9.300: the Podzol, Allophanic, Pumice and Melanic subgroups ----
    pore_coatings_hue_moist       = "character", # moist Munsell hue of coatings on pores or gel-like masses; NZSC Acidic and Vitric-acidic Orthic Allophanic Soils
    pore_coatings_value_moist     = "numeric",   # moist Munsell value of the same coatings
    pore_coatings_chroma_moist    = "numeric",   # moist Munsell chroma of the same coatings
    # ---- v0.9.301: the Semiarid, Oxidic, Granular and Pallic subgroups ----
    weathered_fragments_pct       = "numeric",   # share of the coarse rock fragments weathered enough to break easily by hammer or spade, %; NZSC Weathered subgroups
    coarse_fragments_noted        = "character", # v0.9.495: a stony, gravelly or bouldery texture word, fragments of unknown amount (read_nsd_pedons()); NZSC order key
    # ---- v0.9.305: the Hungarian diagnostic system (HSCS 2024) ----
    soluble_salts_pct             = "numeric",   # total water-soluble salts, % by mass (Hungarian method, from the EC of the saturated paste); HSCS solonchak horizon
    # ---- v0.9.316: the HSCS 2024 subtype and variety properties ----
    soluble_salts_sulfate_pct     = "numeric",   # sulphate share of the total water-soluble salts, %; HSCS karbonat-szulfatos (>= 50)
    soluble_salts_chloride_pct    = "numeric",   # chloride share of the total water-soluble salts, %; HSCS karbonat-kloridos (>= 30)
    p2o5_al_mg_kg                 = "numeric",   # P2O5 by the ammonium-lactate (AL) method, mg/kg; HSCS hortikus (>= 500 in the upper 20 cm)
    digo_pct                      = "numeric",   # visible digo earth (applied ameliorant), % of the soil matrix; HSCS digozott (>= 5 within 50 cm)
    coarse_fragments_shape        = "character", # shape of the coarse fragments: rounded (gravel) or angular; HSCS kavicsos / kozettormelekes
    soluble_salts_carbonate_pct   = "numeric",   # carbonate + bicarbonate share of the total water-soluble salts, %; HSCS karbonat-szulfatos / -kloridos (>= 20)
    secondary_carbonates_form     = "character", # form of the secondary carbonates (FAO 2006): pseudomycelia, coatings, soft concretions, hard concretions, powdery, masses; HSCS meszlepedekes
    mottle_size_class             = "character", # size class of the mottles (FAO 2006): very fine < 2 mm, fine 2-6, medium 6-20, coarse > 20; HSCS vaskivalasos (> 20 mm)
    # ---- v0.9.308: the ISIS reader ----
    ec_max_dS_m                   = "numeric",   # upper bound of the saturated-paste EC (e.g. EC 1:2.5 x 12.5); read only by the salic test, to rule a layer out
    # ---- WRB 2022 andic properties: the NaF field test as a number ----
    ph_naf                        = "numeric",   # pH in 1 M NaF (Fieldes and Perrott test); WRB 2022 Ch 3.2.3 (p 73): >= 9.5 indicates allophane or Al-humus; read by andic_properties() where bulk density is not measured
    # ---- v0.9.317: the nitic horizon as WRB 2022 words it ----
    pressure_faces                = "character", # none / few / common / many: pressure faces (shiny aggregate surfaces, stress cutans that do not slide); WRB 2022 Ch 3.1.22 nitic horizon (>= 25% of the aggregate surfaces: common or more)
    structure_type_secondary      = "character", # type of the second-level structure the first-level units break into (e.g. blocky breaking into polyhedral); read by the WRB 2022 nitic horizon only
    # ---- a ped shape known only as one of several ----
    structure_type_one_of         = "character", # the ped shape when recorded as one of several, not known which, as words joined by "or" (the older New Zealand nut: "granular or polyhedral", NZ Soil Description Handbook 2024, Note 12.1); structure_type is then empty; read by the NZSC key, which reads a criterion under each shape
    # ---- v0.9.321: the Soil Classification System of Japan (SCSJ 2017) ----
    phosphate_absorption_coef     = "numeric",   # phosphate absorption coefficient, mg P2O5 per 100 g dry soil (the SCSJ writes mg/g: 15.00 = 1500); SCSJ kuroboku (>= 1500) and immature kuroboku (300 to < 1500) features
    active_al_test                = "character", # Japanese field active-aluminium test (NaF with phenolphthalein, JSP 1997): '-' / '+-' / '+' / '2+' / '3+'; SCSJ kuroboku feature in the field (vivid red within a minute, 2+ or more)
    n_value                       = "numeric",   # n value (Pons and Zonneveld): (field water % - 0.2 silt and sand %) / (clay % + 3 organic matter %); SCSJ physical immaturity (>= 1)
    # ---- v0.9.322: the groups of the SCSJ 2017 ----
    exchange_acidity_y1           = "numeric",   # exchange acidity y1 (Daikuhara): mL of 0.1 M NaOH to titrate the 1 M KCl extract of 100 g of dry soil; SCSJ non-allophanic kuroboku feature (>= 5)
    # ---- v0.9.323: the subgroups of the SCSJ 2017 ----
    ph_h2o2                       = "numeric",   # pH after oxidation with hydrogen peroxide; SCSJ potential sulfuric material (pH(H2O) >= 4.0 and pH(H2O2) < 3.0)
    peat_moor_type                = "character", # peat by its plants: 'high-moor' (Sphagnum ...), 'transitional', 'low-moor'; SCSJ Peat soils subgroups
    artefacts_organic             = "logical",   # the artificial material is mainly organic (household refuse ...); SCSJ Organic Artifactual soils
    # ---- v0.9.324: the SCSJ 2017 soil phases ----
    leached_spots                 = "logical",   # leached (bleached) spots in a podzolic B; SCSJ moderately developed forest phase of the Podzols
    # ---- v0.9.328: the CSCJ 2011 soil series groups ----
    texture_class_jp              = "character", # Japanese soil texture class (HC, SiC, LiC, SC, SiCL, CL, SCL, SiL, L, FSL, CoSL, LS, S); CSCJ series groups
    hardness_yamanaka_mm          = "numeric",   # soil hardness by the Yamanaka-type tester, mm; CSCJ pan layer (29 mm or more)
    # ---- v0.9.332: the CPCS 1967 groups ----
    ice_form                      = "character", # form of the ground ice (lenses, veins, wedges, none); CPCS permafrost groups
    # ---- v0.9.333: the CPCS 1967 subgroups ----
    caco3_active_pct              = "numeric",   # active carbonate (calcaire actif, Drouineau method), % of the fine earth; CPCS rendzinas V/112
    coarse_sand_pct               = "numeric",   # coarse sand (0.2-2 mm), % of the fine earth; CPCS ferrallitic subgroups (faiblement remanie, eluvie)
    fine_sand_pct                 = "numeric",   # fine sand (0.05-0.2 mm), % of the fine earth; CPCS ferrallitic subgroups (faiblement remanie)
    gibbsite_pct                  = "numeric",   # gibbsite, % of the clay fraction; CPCS X/322 (gibbsitiques)
    # ---- v0.9.335: the Russian Field Guide of 2008 ----
    phys_clay_pct                 = "numeric",   # physical clay (< 0.01 mm, Kachinsky), % of the fine earth; texture gradations (E vs EL, BT vs BI)
    texture_class_ru              = "character", # Kachinsky texture class: sand, loamy sand, light / medium / heavy loam, light / medium / heavy clay
    loi_pct                       = "numeric",   # loss on ignition, % of the dry mass; peat horizons > 35, H > 25, PTR < 35, AO 15-35, AH 10-25
    peat_decomposition_pct        = "numeric",   # degree of decomposition of peat, % (Russian method); H >= 50, peat horizons <= 50
    peat_botanical_composition    = "character", # plants whose remains make the peat, with their shares (sedge 50; wood 30); species of 5.1
    foreign_fragments_pct         = "numeric",   # fragments of other horizons, % of the section; TUR (>= 80), agr (> 25), tr, pb
    turbated_fragments            = "character", # horizons whose fragments make a turbated layer, Russian indices joined by ';' (SEL;ASN)
    contamination_hazard          = "character", # hazard category of the pollutants (Russian sanitary standards); X = extremely hazardous within 30 cm
    pollutants                    = "character", # the pollutants of the layer, as text; named in the name of a chemozem
    uncoated_grains_pct           = "numeric",   # sand and silt grains with no colouring film, %; key position 30 (films on < 20 % = none)
    effervescence_extent          = "character", # extent of the effervescence with HCl: none / local / continuous; key position 32
    plant_residues_pct            = "numeric",   # plant residues (live roots excluded), % by volume; key positions 10 (> 2/3) and 11 (< 1/3)
    sulfide_odour                 = "logical",   # smell of hydrogen sulfide; key position 3 (sulfidic solonchak SS)
    slickensides_size             = "character", # size of the slickensides: small / large / both; V vs v
    cryoturbation                 = "character", # cryoturbation in the layer: none / present; the feature @ and the CR horizon
    # ---- v0.9.341: the French Referentiel pedologique 2008 ----
    coarse_fragments_wt_pct       = "numeric",   # coarse elements, % by weight of the whole soil; RP X, peyrosols (> 60), qualifiers (> 40)
    gravel_wt_pct                 = "numeric",   # gravel (0.2-2 cm), % by weight; RP Xgr
    cobbles_wt_pct                = "numeric",   # cobbles (2-7.5 cm), % by weight; RP Xc
    stones_wt_pct                 = "numeric",   # stones (7.5-20 cm), % by weight; RP Xp
    boulders_wt_pct               = "numeric",   # boulders (> 20 cm), % by weight; RP Xp
    cec_method                    = "character", # method of the CEC: acetate_ph7 / cobaltihexammine / bacl2 / kcl / nh4cl / oxalate; RP S/CEC
    redox_relict                  = "logical",   # redox features relict (fossil), not functional; RP g, G and the redoxisol doubles
    anthropic_material            = "character", # kind of anthropic material: earthy / technological / holorganic / archaeological / transported; RP Z
    anthropic_material_pct        = "numeric",   # anthropic material, % by volume; RP anthroposols
    o_zoogenic                    = "character", # OF or OH zoogenic (zo) or not (noz); RP Annex 1 humus forms
    fine_organic_matter_pct       = "numeric",   # fine organic matter, % by volume of an O horizon; RP OL (< 10), OF, OH (> 70)
    biogenic_aggregates_pct       = "numeric",   # biogenic crumb aggregates, % by volume of an A; RP A kinds (> 25)
    biogenic_aggregate_size       = "character", # size of the biogenic aggregates: macro (> 3 mm) / meso (1-3 mm); RP A kinds
    effervescence_hot             = "logical",   # effervescence only with hot HCl (dolomite); RP Ado, Sdo
    mgco3_pct                     = "numeric",   # magnesium carbonate, % of the fine earth; RP molar CaCO3/MgCO3
    fe_total_pct                  = "numeric",   # total iron as Fe2O3, %; RP FE (<= 12), ND, OXm, FS, Sn
    fe_ffe_pct                    = "numeric",   # free iron by the Segalen method, %; RP FS (FFE/Fe total > 0.20)
    weatherable_minerals_pct      = "numeric",   # weatherable minerals, % of 20-200 um; RP OX (< 10)
    oxides_triacid_pct            = "numeric",   # sum of Fe, Al, Ti oxides, % of < 2 um; RP F (< 60), Fox, OX (> 60)
    clay_mineralogy               = "character", # dominant clay mineral; RP Sn, F, FS, vertic horizons
    halloysite_pct                = "numeric",   # halloysite, % of the clay; RP Sn (> 50), Fhy (10-50)
    kaolinite_pct                 = "numeric",   # kaolinite, % of the clay; RP F
    smectite_pct                  = "numeric",   # smectite, % of the clay; RP vertic horizons
    degradation_form              = "character", # degradation of a BT: diffuse / interdigitations / tongues / planosolic; RP BTd
    tongue_vol_pct                = "numeric",   # tongues of E in a BT, % by volume; RP BTd (> 15)
    tongue_width_mm               = "numeric",   # smallest width of the tongues, mm; RP BTd (5 to 15)
    lamellae_cumulative_cm        = "numeric",   # cumulative thickness of the clay bands, cm; RP BT in bands (> 15)
    c_pyro_pct                    = "numeric",   # pyrophosphate-extractable organic carbon, %; RP BP
    pyrophosphate_index           = "numeric",   # pyrophosphate index of a peat (Kaila); RP Hf, Hm, Hs, Ha
    s_total_pct                   = "numeric",   # total sulfur, %; RP TH (>= 0.75), U
    nodules_wt_pct                = "numeric",   # metal-oxide nodules, % by weight; RP ND (> 60), -nod (30-60)
    lateral_cover_pct             = "numeric",   # share of the ground the horizon covers, %; RP Annex 1 O horizons (hemimoder OH < 10)
    # ---- v0.9.355: the South African soil classification of 1991 ----
    diagnostic_za                 = "character", # name of the 1991 diagnostic horizon or material (orthic A, red apedal B ...); the notation reader
    plasticity_index              = "numeric",   # Atterberg plasticity index; vertic A (> 32 cup, > 36 cone), melanic A
    liquid_limit_method           = "character", # liquid limit method: casagrande_cup / bs_cone; picks 32 or 36
    bedrock_pct                   = "numeric",   # rock in place (fresh or partly weathered), % by volume; hard lithocutanic B or saprolite (> 70)
    coatings_hue_moist            = "character", # moist Munsell hue of the coatings on ped faces; black cutans (Estcourt families)
    coatings_chroma_moist         = "numeric",   # moist Munsell chroma of the coatings on ped faces; black cutans (<= 1)
    coatings_continuity           = "character", # continuity of the coatings: continuous / discontinuous / patchy; black cutans
    recent_deposit                = "logical",   # a recent aeolian, alluvial or man-made deposit over the soil; burial rule (500 mm)
    cross_bedding                 = "logical",   # cross bedding in the layer; regic sand (allowed), E horizon (not allowed)
    sand_grade                    = "character",  # grade of the sand: fine / medium / coarse; the texture in the South African name
    mottles_present               = "logical",   # mottles recorded as present (TRUE) or absent (FALSE), their amount and colours not; za1991 soft plinthic B and signs of wetness (undecided when TRUE)
    # ---- v0.9.360: the German KA5 (Bodenkundliche Kartieranleitung 2005) ----
    bleached_pct                  = "numeric",   # wet bleaching (rb), % area; KA5 Sw, Sd, Sg
    reduction_colours_pct         = "numeric",   # reduction colours (rg, rt, rs), % area; KA5 Go, Gro, Gor, Gr, Yr
    rh_value                      = "numeric",   # rH; KA5 Sw, Gr, Y (<= 19), Gyttja (>= 13)
    air_capacity_pct              = "numeric",   # air capacity, % vol; KA5 Sd, Sg (< 3)
    total_porosity_pct            = "numeric",   # total pore volume, % vol; KA5 Bfv (>= 60)
    muscovite_pct                 = "numeric",   # muscovite, % of the fine earth; KA5 Bv (>= 6, supporting)
    clay_coatings_thin_section_pct = "numeric",  # clay coatings in thin section, % area; KA5 Bt (> 1)
    clay_bridges                  = "logical",   # clay bridges between sand grains; KA5 Bt
    bands_area_pct                = "numeric",   # clay, humus or sesquioxide bands, % area; KA5 Bbt+Bv, Bv+Bbt, Cbtv
    schwertmannite_present        = "logical",   # schwertmannite present; KA5 the variety sf (with jarosite)
    kultotroph                    = "logical",   # base status changed by fertilising; KA5 Akh, Aka, Hk
    carbonate_whole_soil_pct      = "numeric",   # carbonate of the whole material, skeleton included, %; KA5 i, e, c
    rock_diggable                 = "logical",   # diggable with a spade when moist; KA5 l vs m, x
    parent_rock_ka5               = "character", # rock code of field 47a; KA5 P, T
    caco3_lithogenic              = "logical",   # lithogenic carbonate in the fine earth; KA5 B, T
    oc_lithogenic_pct             = "numeric",   # sedimentary organic carbon, %; KA5 prefix o
    knick_degree                  = "character", # strong / weak; KA5 Sq
    sand_ffs_pct                  = "numeric",   # finest sand 63-125 um, %; KA5 Sg
    soil_gas_ch4_co2_pct          = "numeric",   # CH4 and CO2 in the soil air, % vol; KA5 Y (>= 10)
    horizon_continuity            = "character", # continuous / patchy; KA5 Ai
    terra_material_pct            = "numeric",   # Terra material, % of the fine soil; KA5 CF-RR (>= 50)
    ec_soil_solution_dS_m         = "numeric",   # EC of the soil solution, dS/m; KA5 Watt (>= 15)
    humus_class_ka5               = "character", # h0-h7 (Tab. 15); KA5 Ah minimum, Aa, H
    carbonate_class_ka5           = "character", # c0-c7 (Tab. 40); KA5 i, e, c
    texture_class_ka5             = "character", # Bodenart (Tab. 30); KA5 Bv
    colour_ka5                    = "character", # colour words of Liste 18 (never converted to Munsell)
    hydromorphic_features_ka5     = "character", # field 30/31 code string (ed,fl,g3,f4;rb,f6)
    # ---- v0.9.370: the Chinese Soil Taxonomy (2001, English edition) ----
    fine_clay_pct                 = "numeric",   # fine clay (< 0.2 um), % of the fine earth; CST argic horizon item 2b
    clay_films_thickness_mm       = "numeric",   # thickness of the clay films, mm; CST argic (> 0.5), clay-pan (>= 0.5)
    humus_clay_films_pct          = "numeric",   # humus-clay films, % of the ped faces and pores; CST agric (>= 5), hydragric
    humus_clay_films_mm           = "numeric",   # thickness of the humus-clay films, mm; CST agric (>= 0.5)
    micromorph_argillans_pct      = "numeric",   # oriented clay (argillans) in thin section, % of the area; CST argic (>= 1), clay-pan
    micromorph_features           = "character", # thin-section features joined by ';' (clay_stripes, pseudomorphs, freeze_thaw_aggregates, vermiform_voids ...)
    tongue_depth_cm               = "numeric",   # depth of the tongues of albic material into the horizon below, cm; CST albic (< 5), glossic (>= 5)
    albic_materials_pct           = "numeric",   # albic materials, % by volume; CST albic horizon (>= 85)
    spodic_materials_pct          = "numeric",   # spodic materials, % by volume; CST spodic horizon (>= 85), evidence (50-85)
    cracked_coatings_pct          = "numeric",   # sand grains with cracked coatings, %; CST spodic materials
    odoe                          = "numeric",   # optical density of the oxalate extract; CST spodic materials (>= 0.25)
    pyrophosphate_color           = "character", # Munsell value/chroma of the sodium pyrophosphate extract on paper (7/2); CST fibric and sapric
    root_mat_pct                  = "numeric",   # woven live and dead roots, % by volume; CST mattic epipedon (>= 50), mattic material (>= 10)
    root_mat                      = "logical",   # an elastic mat of interwoven roots; CST mattic epipedon
    reduced_matrix_pct            = "numeric",   # matrix in the reduced (gley) colours, % by volume; CST gleyic (> 50), evidence (30-50), redoxic (< 30)
    ferricyanide_test             = "character", # potassium ferricyanide test for ferrous iron: positive / negative; CST gleyic features
    eh_mv                         = "numeric",   # field redox potential, mV; CST gleyic features (rH = Eh/29 + 2 pH <= 19)
    humic_infillings              = "logical",   # cracks or pores filled with humic material from above; CST humic property, vertic features
    humus_coatings                = "character", # humus coatings on ped faces or pore walls: none / few / common / many; CST humic property
    silting_sieve_test            = "character", # sieve test of irrigation silting: positive / negative; CST siltigic epipedon, anthro-silting materials
    puddled                       = "logical",   # puddled (wet-tilled) cultivated layer; CST anthrostagnic epipedon
    p_olsen_mg_kg                 = "numeric",   # Olsen P (0.5 M NaHCO3), mg P/kg; CST fimic epipedon (>= 35), phos-agric horizon (>= 18)
    p_total_pct                   = "numeric",   # total phosphorus as P, %; CST phosphipan (>= 3), phosphic property (1.5-13)
    k_total_pct                   = "numeric",   # total potassium as K, % of the fine earth; CST ferralic horizon (< 0.8)
    ec_1to1_dS_m                  = "numeric",   # electrical conductivity of the 1:1 water extract, dS/m; CST salic horizon (>= 30 arid, >= 15 other)
    sio2_al2o3_clay               = "numeric",   # SiO2/Al2O3 molar ratio of the clay (alkali fusion); CST allitic property (<= 2.0)
    sio2_al2o3_naoh               = "numeric",   # SiO2/Al2O3 molar ratio extracted by hot 0.5 M NaOH; CST allitic property (<= 1.0)
    trb_cmol                      = "numeric",   # total reserve in bases (exchangeable and mineral Ca, Mg, K, Na), cmol(+)/kg soil; CST alic property
    trb_clay_cmol                 = "numeric",   # the part of trb_cmol held in the clay fraction, cmol(+)/kg soil; CST alic property (>= 80 % of trb_cmol)
    gravel_carbonate_coating      = "character", # carbonate coating on gravel: none / partial / bottom / complete; CST argic horizon (secondary clayification)
    plinthite_hardens             = "logical",   # the plinthite hardens irreversibly on repeated wetting and drying; CST plinthic horizon
    rock_fragment_max_cm          = "numeric",   # largest rock fragments, cm; CST lithologic character of purplish rocks (< 4)
    shajiang_pct                  = "numeric",   # shajiang (irregular calcareous nodules), % by volume; CST Shajiang groups and subgroups
    fe_mn_nodules_pct             = "numeric",   # iron-manganese nodules and concretions, % by volume; CST Concretic subgroups (>= 30)
    pyroclastic_fragments_pct     = "numeric",   # cinders, scoria and pumice, % by volume; CST Histosols order, Cinderic (>= 35)
    soluble_salts_sodium_pct      = "numeric",   # sodium share of the cations of the water-soluble salts, %; CST Marinic
    # ---- v0.9.381: the FAO-Unesco legend (Revised Legend 1988, Legend 1974) ----
    p2o5_citric_mg_kg             = "numeric",   # P2O5 soluble in 1 % citric acid, mg/kg soil; FAO mollic and umbric A (< 250), fimic A
    extractable_acidity_ph82_cmol = "numeric",   # extractable acidity, BaCl2-TEA at pH 8.2, cmol(+)/kg; FAO natric B (Mg + Na path)
    cec_ph82_cmol                 = "numeric",   # CEC at pH 8.2, cmol(+)/kg soil; FAO spodic B index of accumulation, 1974 amorphous complex
    al_dcb_pct                    = "numeric",   # dithionite-citrate extractable Al, %; FAO spodic B item 3b
    exch_acidity_kcl_cmol         = "numeric",   # exchangeable acidity (H + Al) in 1 M KCl, cmol(+)/kg; FAO 1988 ferralic B ECEC, geric properties
    ph_h2o_1to1                   = "numeric",   # pH in water 1:1; FAO sulfuric horizon, salic properties, 1974 high salinity
    ph_h2o_1to5                   = "numeric",   # pH in water 1:5; FAO 1974 eutric and dystric histic H
    rock_structure_pct            = "numeric",   # rock structure, % by volume; FAO cambic B (half), ferralic B (< 5)
    smeary_consistence            = "logical",   # thixotropic, smeary consistence; FAO Andosols units
    bleached_ped_coatings         = "logical",   # bleached coatings (uncoated silt and sand) on ped surfaces; FAO Greyzems
    ignition_redder               = "logical",   # the sample turns redder on ignition; FAO PZc, 1974 Podzols
    spodic_pellets                = "logical",   # distinct dark pellets of coarse silt size or larger, or cracked coatings on sand; FAO spodic B item 2
    skeletans_pct                 = "numeric",   # skeletans (clean silt or sand ped coatings), % by volume; FAO interfingering (> 15)
    skeletan_thickness_mm         = "numeric",   # thickness of the skeletans on vertical ped faces, mm; FAO interfingering (> 1)
    carbonate_coatings_faces_pct  = "numeric",   # soft carbonate coatings, % of the structural faces; FAO soft powdery lime (>= 50)
    nodule_size_max_cm            = "numeric",   # diameter of the largest iron nodules, cm; FAO ferric properties (<= 2), Podzoluvisols (> 2)
    dta_low_endotherm             = "logical",   # differential thermal analysis shows a low-temperature endotherm; FAO 1974 amorphous complex
    munsell_hue_rubbed            = "character", # Munsell hue of the rubbed soil, moist; FAO Rhodic, Xanthic, Chromic units
    munsell_value_rubbed          = "numeric",   # Munsell value of the rubbed soil, moist
    munsell_chroma_rubbed         = "numeric",   # Munsell chroma of the rubbed soil, moist
    pitted_quartz_pct             = "numeric",   # pitted and rounded quartz grains, % of the sand >= 0.25 mm; FAO yermic phase (>= 10)
    palygorskite_pct              = "numeric",   # palygorskite, % of the clay fraction; FAO yermic phase (>= 2)
    aeolian_crack_infill          = "logical",   # surface cracks filled with in-blown sand or silt; FAO yermic phase
    # ---- v0.9.416: the field texture class ----
    texture_class_usda            = "character", # texture class of the fine earth, USDA names (FAO 2006 codes): S, LS, SL, L, SiL, Si, SCL, CL, SiCL, SC, SiC, C, with the sand grades; read only where clay and sand are not measured
    # ---- v0.9.431: USDA family particle-size classes (KST 13th ed., ch. 17) ----
    very_fine_sand_pct            = "numeric",   # very fine sand (0.05-0.1 mm), % of the fine earth; KST pp. 355, 360: sand grade, and sand 0.1-2 mm = sand - very fine sand
    artefacts_cohesive_persistent = "logical",   # the artifacts of 2 mm or more are cohesive and persistent (KST p. 356): they count as rock fragments; not recorded, they do not
    gypsum_lt20mm_pct             = "numeric",   # gypsum, % by weight of the fraction < 20 mm; KST p. 359, gypseous substitutes (>= 40)
    pumice_fragments_share_pct    = "numeric",   # pumice and pumicelike fragments, % by volume of the fragments >= 2 mm; KST pp. 358-359 (two-thirds or more: pumiceous)
    tephra_wt_pct                 = "numeric",   # volcanic ash, cinders, lapilli, pumice and pumicelike fragments, % by weight of the whole soil; KST p. 358, pumiceous and cindery (> 60)
    liquid_limit_pct              = "numeric",   # liquid limit (moist), water %; KST p. 359, diatomaceous (> 100)
    # ---- v0.9.432: USDA family mineralogy classes (KST 13th ed., pp. 363-366) ----
    mineralogy_analysed           = "logical",   # a mineralogical analysis of the layer was made: a mineral it does not list is a measured zero (reading F2)
    illite_pct                    = "numeric",   # illite (hydrous mica), % of the clay fraction; KST p. 366, illitic (> 50)
    vermiculite_pct               = "numeric",   # vermiculite, % of the clay fraction; KST p. 366, vermiculitic
    allophane_pct                 = "numeric",   # allophane, % of the clay fraction; KST pp. 364, 366, halloysitic
    kaolin_other_pct              = "numeric",   # dickite, nacrite and other 1:1 or nonexpanding 2:1 layer minerals (not illite), % of the clay; KST pp. 364, 366, kaolinitic
    anhydrite_pct                 = "numeric",   # anhydrite, % by weight, fine earth or fraction < 20 mm (the higher); KST p. 365, anhydritic (>= 15)
    opaline_pct                   = "numeric",   # diatoms, plant opal and sponge spicules, % by weight of the fine earth; KST p. 365, opaline (>= 30)
    glauconite_pct                = "numeric",   # glauconitic pellets, % by weight of the fine earth; KST p. 365, glauconitic (> 20)
    mg_silicates_pct              = "numeric",   # magnesium-silicate minerals (serpentines, talc, olivines, Mg-rich pyroxenes and amphiboles), % by weight of the fine earth; KST p. 365, magnesic (> 40)
    boehmite_pct                  = "numeric",   # boehmite, % by weight of the fine earth; KST p. 365, gibbsitic (gibbsite and boehmite > 40)
    mica_grains_pct               = "numeric",   # mica and stable mica pseudomorphs, % by grain count of the 0.02-0.25 mm fraction; KST p. 366, micaceous (> 45)
    resistant_minerals_pct        = "numeric",   # silica minerals (quartz, chalcedony, opal) and other resistant minerals, % by weight or grain count of the 0.02-2 mm fraction; KST p. 366, siliceous (> 90)
    # ---- v0.9.432: USDA human-altered and human-transported material classes (KST pp. 362-363) ----
    methanogenic_evidence         = "logical",   # methanethiol odour from decomposing nonpersistent artifacts, or evidence of methane collection or burning; KST p. 363, methanogenic
    artefacts_asphalt_pct         = "numeric",   # asphalt (bitumen) artifacts >= 2 mm, % by volume; KST p. 363, asphaltic (> 35)
    artefacts_concrete_pct        = "numeric",   # concrete artifacts >= 2 mm, % by volume; KST p. 363, concretic (> 35)
    artefacts_synthetic_gypsum_pct = "numeric",  # synthetic gypsum artifacts (FGD gypsum, phosphogypsum, drywall, plaster), % by weight of the fine earth; KST p. 363, gypsifactic (> 40)
    artefacts_coal_combustion_pct = "numeric",   # coal combustion byproduct artifacts >= 2 mm (bottom ash, slag), % by volume; KST p. 363, combustic (> 35)
    fly_ash_grains_pct            = "numeric",   # light-weight coal combustion byproducts (fly ash), % by grain count of the 0.02-0.25 mm fraction; KST p. 363, ashifactic (> 15)
    pyrolysis_grains_pct          = "numeric",   # pyrolysis artifacts (fuel coke, biochar), % by grain count of the 0.02-0.25 mm fraction; KST p. 363, pyrocarbonic (> 5)
    htm_finely_stratified         = "logical",   # finely stratified (5 cm or less) water-deposited human-transported material (dredge or irrigation sediment); KST p. 363, dredgic
    araric_fragments_pct          = "numeric",   # mechanically detached and re-oriented pieces of diagnostic horizons, % by volume; KST p. 363, araric (>= 3)
    # ---- v0.9.433: USDA family cation-exchange activity and permanent-cracks classes (KST pp. 366, 370) ----
    caco3_clay_pct                = "numeric",   # clay-size carbonate, % by weight of the fine earth; subtracted from the clay of the CEC activity classes (KST p. 366; reading F13)
    cracks_permanent              = "logical",   # the cracks are permanent (persist after drainage, polyhedrons of consolidated former Hydraquents); KST p. 370, cracked
    # ---- v0.9.434: USDA family mineralogy of organic soils (KST p. 371) ----
    ferrihumic_material           = "logical",   # the layer is ferrihumic soil material (bog iron); KST p. 371, ferrihumic (reading F40)
    # ---- v0.9.440: FAO soft powdery lime, carbonate recorded only in a form that is not soft ----
    carbonate_form_not_soft       = "character", # the secondary carbonates are recorded only as hard concretions or nodules or as crystals ("hard", "crystals"); read only by the FAO soft powdery lime (absent)
    # ---- v0.9.449: SiBCS, the BDsolos loader (audit L4, L9) ----
    ca_mg_cmol                    = "numeric",   # exchangeable Ca + Mg determined together, cmolc/kg (where Ca and Mg are not given apart); the SiBCS sum of bases (valor S)
    sum_bases_cmol                = "numeric",   # sum of exchangeable bases (valor S) as the laboratory reports it, cmolc/kg; the SiBCS sum of bases where the cations are not all given
    cobbles_stones_wt_pct         = "numeric",   # coarse fragments of 2 to 20 cm (calhaus), % by weight of the whole sample; read only when present
    # ---- v0.9.450: SiBCS horizons (audit A6) ----
    p_mehlich1_mg_kg              = "numeric",   # phosphorus extracted with Mehlich-1, mg/kg (the "P assimilavel" of the Embrapa laboratories); the SiBCS A antropico (>= 30 mg/kg, p. 53)
    # ---- v0.9.452: SiBCS attributes (audit B25, reading R20 a) ----
    retractile_present            = "logical",   # the SiBCS caracter retratil observed in the field: marked shrinkage of the soil mass on drying, with pronounced vertical cracks and large prisms (p. 38)
    # ---- v0.9.458: SiBCS intergrades (audit D11, reading R23 a) ----
    weatherable_minerals_visible_pct = "numeric", # weatherable primary minerals visible to the eye or with a 10x lens, % estimated in the description; the SiBCS cambissolicos (>= 4 %)
    rock_fragments_described_pct  = "numeric",   # fragments of rock the description records in the horizon, % by volume (not the gravel fraction of any material); the SiBCS cambissolicos (>= 5 %)
    # ---- v0.9.504: Dutch soil classification (De Bakker and Schelling 1989) ----
    organic_matter_class_nl       = "character", # Dutch organic-matter class (veen, venige klei, humusrijk, matig humeus ...; 89 fig. 16, 24 fig. 2.1)
    texture_class_nl              = "character", # Dutch texture class (zand, leemarm zand, zavel, lichte klei, leem ...; 89 figs 14-15, 24 figs 2.3-2.4)
    ripening_class_nl             = "character", # Dutch field ripening class (geheel ongerijpt ... gerijpt; 89 table 7, 24 table 2.9)
    iron_coatings_nl              = "logical",   # iron coatings on the sand grains (TRUE) or none (FALSE); the y and e of the notation
    podzol_b_humus_nl             = "character", # humus form of the podzol B: amorphous (humuspodzol-B) or moder (moderpodzol-B), 89 pp. 74-75
    disturbed_layer               = "logical"    # the horizon is a disturbed (vergraven, dug or deep-ploughed) layer; not recorded, not disturbed
  )
}

#' Build an empty horizons data.table with the canonical schema
#'
#' @param n Number of rows (default 0).
#' @return A \code{data.table} with all canonical horizon columns filled
#'         with NAs of the correct type.
#' @export
#' @examples
#' h <- make_empty_horizons(3)
#' nrow(h)
make_empty_horizons <- function(n = 0L) {
  n <- as.integer(n)
  spec <- horizon_column_spec()
  cols <- lapply(spec, function(type) {
    switch(type,
      numeric   = rep(NA_real_,      n),
      character = rep(NA_character_, n),
      integer   = rep(NA_integer_,   n),
      logical   = rep(NA,            n)
    )
  })
  data.table::as.data.table(cols)
}

#' Normalise a column-name string to a match key
#'
#' Lower-cases and collapses runs of \code{.}, \code{-} and whitespace to a
#' single underscore, so \code{"pH_H2O"}, \code{"pH.H2O"}, \code{"pH H2O"} and
#' \code{"PH-H2O"} all share one key (\code{"ph_h2o"}). Vectorised.
#'
#' @param x Character vector of names.
#' @return Character vector of normalised keys.
#' @noRd
.norm_name_key <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub("[[:space:].-]+", "_", x)
  gsub("_+", "_", x)
}

#' Common analytical-attribute aliases -> canonical horizon column names
#'
#' A small, deliberately conservative table of widely-used abbreviations and
#' alternate spellings for the analytical attributes soilKey reads, keyed by the
#' \code{\link{.norm_name_key}} form (lower-case, separators collapsed to
#' \code{_}). Values are exact canonical names from
#' \code{\link{horizon_column_spec}}. Ambiguous single letters (e.g. bare
#' \code{v}/\code{m}) are intentionally excluded so recognition never silently
#' mis-maps. Every entry here is reproduced in the user-facing attribute
#' reference (see \code{inst/ATTRIBUTES.md}).
#'
#' @return A named character vector: normalised alias -> canonical name.
#' @noRd
.horizon_name_aliases <- function() {
  c(
    # ---- geometry ----
    top = "top_cm", depth_top = "top_cm", top_depth = "top_cm",
    upper_depth = "top_cm",
    bottom = "bottom_cm", depth_bottom = "bottom_cm",
    bottom_depth = "bottom_cm", lower_depth = "bottom_cm",
    horizon = "designation", hzn = "designation",
    hzn_desgn = "designation", horizon_designation = "designation",
    # ---- texture ----
    clay = "clay_pct", silt = "silt_pct", sand = "sand_pct",
    coarse_fragments = "coarse_fragments_pct", gravel = "coarse_fragments_pct",
    cf = "coarse_fragments_pct", rock_fragments = "coarse_fragments_pct",
    # ---- acidity (pH in water is the soilKey default when unqualified) ----
    ph = "ph_h2o", ph_water = "ph_h2o", ph_h20 = "ph_h2o", phw = "ph_h2o",
    # ---- organics ----
    oc = "oc_pct", soc = "oc_pct", org_c = "oc_pct",
    organic_carbon = "oc_pct", corg = "oc_pct", c_org = "oc_pct",
    n_tot = "n_total_pct", total_n = "n_total_pct", n_total = "n_total_pct",
    tn = "n_total_pct", nitrogen = "n_total_pct",
    # ---- exchange complex ----
    cec = "cec_cmol", ctc = "cec_cmol",              # ctc = CEC (pt-BR / Embrapa)
    ecec = "ecec_cmol",
    bs = "bs_pct", base_saturation = "bs_pct", v_pct = "bs_pct",   # V% (SiBCS)
    al_sat = "al_sat_pct", al_saturation = "al_sat_pct",
    m_pct = "al_sat_pct",                             # m% (SiBCS)
    ca = "ca_cmol", mg = "mg_cmol", k = "k_cmol",
    na = "na_cmol", al = "al_cmol",
    exch_ca = "ca_cmol", exch_mg = "mg_cmol", exch_k = "k_cmol",
    exch_na = "na_cmol", exch_al = "al_cmol",
    # ---- carbonates / gypsum ----
    caco3 = "caco3_pct", carbonates = "caco3_pct", carbonate = "caco3_pct",
    caso4 = "caso4_pct", gypsum = "caso4_pct",
    # ---- physical ----
    bulk_density = "bulk_density_g_cm3", bd = "bulk_density_g_cm3",
    db = "bulk_density_g_cm3",
    # ---- salinity ----
    ec = "ec_dS_m", ece = "ec_dS_m", conductivity = "ec_dS_m"
  )
}

#' Canonicalise user-supplied horizon column names
#'
#' Maps provided column names onto the canonical schema
#' (\code{\link{horizon_column_spec}}) tolerantly, so that data prepared with
#' natural capitalisation or common abbreviations are recognised instead of
#' silently dropped. Matching is attempted in order:
#' \enumerate{
#'   \item exact canonical name (always wins, untouched);
#'   \item case- and separator-insensitive match to a canonical name
#'     (e.g. \code{pH_H2O}, \code{PH.H2O} -> \code{ph_h2o});
#'   \item a common alias (\code{\link{.horizon_name_aliases}}, e.g.
#'     \code{Clay} -> \code{clay_pct}, \code{SOC} -> \code{oc_pct}).
#' }
#' A column is never renamed onto a name that is already present, so an exact
#' canonical column is never clobbered and each canonical target receives at
#' most one source column (first match wins). Unrecognised columns are left
#' verbatim.
#'
#' @param h    A \code{data.table} of horizons (modified in place).
#' @param spec The canonical spec (defaults to \code{horizon_column_spec()}).
#' @return \code{h}, with recognised columns renamed to canonical form.
#' @noRd
.canonicalize_horizon_names <- function(h, spec = horizon_column_spec()) {
  canon    <- names(spec)
  lc_canon <- canon
  names(lc_canon) <- .norm_name_key(canon)
  aliases  <- .horizon_name_aliases()
  for (nm in names(h)) {
    if (nm %in% canon) next                    # already canonical -> keep as-is
    key    <- .norm_name_key(nm)
    target <- if (key %in% names(lc_canon)) lc_canon[[key]]
              else if (key %in% names(aliases)) aliases[[key]]
              else NULL
    if (is.null(target)) next                  # unrecognised -> preserve verbatim
    if (target %in% names(h)) next             # target already present -> don't clobber
    data.table::setnames(h, nm, target)
  }
  h
}

#' Coerce a horizons-like data.frame to the canonical schema
#'
#' Adds any missing canonical columns as NAs of the right type and reorders
#' canonical columns first. Extra user-supplied columns are preserved at the
#' end. Coerces character values to numeric where the schema requires it.
#'
#' Column names are recognised tolerantly before coercion: an exact canonical
#' name always wins, but names differing only in capitalisation or separators
#' (\code{pH_H2O}, \code{PH.H2O} -> \code{ph_h2o}) and a small table of common
#' analytical abbreviations (\code{Clay} -> \code{clay_pct}, \code{SOC} ->
#' \code{oc_pct}, \code{CEC} -> \code{cec_cmol}, ...) are mapped to their
#' canonical form rather than silently ignored. See \code{inst/ATTRIBUTES.md}
#' for the complete list of recognised names and accepted aliases.
#'
#' @param h Input data.frame or data.table.
#' @return A \code{data.table} with the canonical horizon columns present, in
#'   canonical order, with extra columns preserved at the end.
#' @examples
#' h <- ensure_horizon_schema(data.frame(top_cm = 0, bottom_cm = 20))
#' "designation" %in% names(h)
#' # capitalisation and common abbreviations are recognised:
#' h2 <- ensure_horizon_schema(data.frame(pH_H2O = 5.4, Clay = 32, SOC = 1.1))
#' h2$ph_h2o
#' @export
ensure_horizon_schema <- function(h) {
  if (is.null(h)) return(make_empty_horizons(0L))
  if (!data.table::is.data.table(h)) h <- data.table::as.data.table(h)
  spec <- horizon_column_spec()
  h <- .canonicalize_horizon_names(h, spec)
  n <- nrow(h)
  for (col in names(spec)) {
    if (!col %in% names(h)) {
      h[[col]] <- switch(spec[[col]],
        numeric   = rep(NA_real_,      n),
        character = rep(NA_character_, n),
        integer   = rep(NA_integer_,   n),
        logical   = rep(NA,            n)
      )
    } else if (spec[[col]] == "numeric" && !is.numeric(h[[col]])) {
      h[[col]] <- suppressWarnings(as.numeric(h[[col]]))
    } else if (spec[[col]] == "character" && !is.character(h[[col]])) {
      h[[col]] <- as.character(h[[col]])
    } else if (spec[[col]] == "logical" && !is.logical(h[[col]])) {
      # v0.9.298: yes / no (and y, n, 1, 0) read as TRUE / FALSE
      if (is.numeric(h[[col]])) {
        h[[col]] <- as.logical(h[[col]])
      } else {
        v <- tolower(trimws(as.character(h[[col]])))
        h[[col]] <- ifelse(v %in% c("true", "t", "yes", "y", "1"), TRUE,
                    ifelse(v %in% c("false", "f", "no", "n", "0"), FALSE, NA))
      }
    }
  }
  h <- .fill_neutral_munsell(h)
  data.table::setcolorder(h, intersect(c(names(spec), names(h)), names(h)))
  h
}

#' A neutral Munsell hue (N) has chroma 0 by definition, and the notation
#' often leaves it out ("N 2/") or writes the value with the hue ("N2/",
#' "N3,5"). Since v0.9.466, where a hue column holds a neutral hue and its
#' chroma column is empty, the chroma is 0; where its value column is empty
#' and the hue carries a value from 0 to 10, the value is read from it. A
#' chroma or value already recorded is kept. "NA", "ND", "N/D" and other words
#' that begin with N are not hues. Until v0.9.465 such a chroma stayed missing, so
#' a test of chroma 0 or of a low chroma (the glei colours, the colours of
#' the Neossolos Quartzarenicos Hidromorficos) left the horizon undecided or
#' failed it.
#' @param h A horizons \code{data.table}.
#' @noRd
.fill_neutral_munsell <- function(h) {
  sets <- list(
    c("munsell_hue_moist",       "munsell_value_moist",  "munsell_chroma_moist"),
    c("munsell_hue_dry",         "munsell_value_dry",    "munsell_chroma_dry"),
    c("munsell_hue_rubbed",      "munsell_value_rubbed", "munsell_chroma_rubbed"),
    c("pore_coatings_hue_moist", "pore_coatings_value_moist", "pore_coatings_chroma_moist"),
    c("coatings_hue_moist",      "coatings_value_moist", "coatings_chroma_moist"))
  for (s in sets) {
    if (!s[1] %in% names(h) || nrow(h) == 0L) next
    hue <- toupper(gsub("[[:space:]]+", "", as.character(h[[s[1]]])))
    neutral <- !is.na(hue) &
      grepl("^N([0-9]+([.,][0-9]+)?)?(/[0-9.,]*)?$", hue)
    if (!any(neutral)) next
    if (s[3] %in% names(h)) {
      ch <- h[[s[3]]]
      fill <- neutral & is.na(ch)
      if (any(fill)) { ch[fill] <- 0; h[[s[3]]] <- ch }
    }
    if (s[2] %in% names(h)) {
      v <- h[[s[2]]]
      num <- suppressWarnings(as.numeric(sub(",", ".",
               sub("^N([0-9]+(?:[.,][0-9]+)?)/?0?$", "\\1", hue, perl = TRUE),
               fixed = TRUE)))
      num[!grepl("^N[0-9]+(?:[.,][0-9]+)?/?0?$", hue, perl = TRUE)] <- NA_real_
      fill <- neutral & is.na(v) & !is.na(num) & num >= 0 & num <= 10
      if (any(fill)) { v[fill] <- num[fill]; h[[s[2]]] <- v }
    }
  }
  h
}

#' Empty provenance table
#'
#' @noRd
make_empty_provenance <- function() {
  data.table::data.table(
    horizon_idx = integer(),
    attribute   = character(),
    source      = character(),
    confidence  = numeric(),
    notes       = character()
  )
}

#' Format a numeric value with suffix, returning "NA" for NA/NULL
#'
#' @noRd
fmt_num <- function(x, suffix = "", digits = 1) {
  if (is.null(x)) return("NA")
  if (length(x) == 1 && is.na(x)) return("NA")
  paste0(formatC(x, format = "f", digits = digits), suffix)
}

#' Valid provenance source codes
#'
#' @noRd
valid_provenance_sources <- function() {
  c("measured", "extracted_vlm", "predicted_spectra",
    "inferred_prior", "user_assumed")
}

#' Authority order for provenance sources
#'
#' Higher value = more authoritative. Used when reconciling values from
#' multiple sources (e.g. measured beats predicted_spectra beats
#' extracted_vlm beats inferred_prior beats user_assumed).
#'
#' @noRd
provenance_authority <- function(source) {
  authority <- c(
    measured          = 5L,
    predicted_spectra = 4L,
    extracted_vlm     = 3L,
    inferred_prior    = 2L,
    user_assumed      = 1L
  )
  authority[source]
}
