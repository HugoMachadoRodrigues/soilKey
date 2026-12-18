# Package index

## Core data structures

The unified profile carrier. Every classification, every provenance tag,
every key-trace lives on one of these objects.

- [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  : PedonRecord: structured representation of a single pedon
- [`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md)
  : DiagnosticResult: structured outcome of a diagnostic test
- [`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
  : ClassificationResult: structured outcome of running a key
- [`FamilyAttribute`](https://hugomachadorodrigues.github.io/soilKey/reference/FamilyAttribute.md)
  : Classe S4-like para atributos de Familia (5o nivel SiBCS)
- [`horizon_column_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/horizon_column_spec.md)
  : Canonical horizon column specification
- [`horizon_attribute_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/horizon_attribute_spec.md)
  : Metadata of the horizon attributes
- [`site_attribute_spec()`](https://hugomachadorodrigues.github.io/soilKey/reference/site_attribute_spec.md)
  : Metadata of the site properties
- [`unrecognised_attributes()`](https://hugomachadorodrigues.github.io/soilKey/reference/unrecognised_attributes.md)
  : Attributes that soilKey does not recognise
- [`make_empty_horizons()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_empty_horizons.md)
  : Build an empty horizons data.table with the canonical schema
- [`ensure_horizon_schema()`](https://hugomachadorodrigues.github.io/soilKey/reference/ensure_horizon_schema.md)
  : Coerce a horizons-like data.frame to the canonical schema
- [`validate_horizon_geometry()`](https://hugomachadorodrigues.github.io/soilKey/reference/validate_horizon_geometry.md)
  : Validate horizon depth geometry

## Classification entry points

One function per system. Each returns a `ClassificationResult` with the
assigned name, the full key trace, the per-attribute provenance log, and
the evidence grade.

- [`classify_wrb2022()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
  : Classify a pedon under WRB 2022
- [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md)
  : Classifica um pedon segundo o SiBCS 5a edicao (1o + 2o + 3o + 4o
  niveis)
- [`classify_sibcs_familia()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs_familia.md)
  : Classifica um perfil no 5o nivel categorico do SiBCS (Familia)
- [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
  : Classify a pedon under USDA Soil Taxonomy (13th edition)
- [`classify_all()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_all.md)
  : Classify a pedon across all three taxonomic systems
- [`classify_profiles()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_profiles.md)
  : Classify many profiles from one horizon table
- [`soilkey_systems()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md)
  : Classification systems known to soilKey
- [`classify_csv()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_csv.md)
  : Classify a horizon spreadsheet in all three systems - one file, one
  line
- [`classify_from_documents()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_from_documents.md)
  : Build a fully-classified \`PedonRecord\` from documents in one call
- [`classify_from_photos()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_from_photos.md)
  : Classify a soil profile from field photographs alone
- [`classify_by_spectral_neighbours()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_by_spectral_neighbours.md)
  : Classify a soil by spectral similarity to OSSL reference profiles
- [`soil_classes_at_location()`](https://hugomachadorodrigues.github.io/soilKey/reference/soil_classes_at_location.md)
  : Likely soil classes at a geographic location (spatial classification
  aid)
- [`apply_soilgrids_depth_prior()`](https://hugomachadorodrigues.github.io/soilKey/reference/apply_soilgrids_depth_prior.md)
  : Fill missing horizon attributes from a SoilGrids depth prior
- [`gapfill_within_pedon()`](https://hugomachadorodrigues.github.io/soilKey/reference/gapfill_within_pedon.md)
  : Fill interior missing horizon attributes by within-pedon depth
  interpolation
- [`gapfill_derive_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/gapfill_derive_horizon.md)
  : Fill horizon attributes derivable BY DEFINITION from the same
  horizon
- [`build_taxon_profiles()`](https://hugomachadorodrigues.github.io/soilKey/reference/build_taxon_profiles.md)
  : Build per-taxon mean depth profiles for predicted-taxon gap-fill
- [`gapfill_by_predicted_taxon()`](https://hugomachadorodrigues.github.io/soilKey/reference/gapfill_by_predicted_taxon.md)
  : Fill missing horizon attributes from the predicted taxon's mean
  profile
- [`compute_per_attribute_evidence_grade()`](https://hugomachadorodrigues.github.io/soilKey/reference/compute_per_attribute_evidence_grade.md)
  : Per-attribute provenance-aware evidence grade

## Canadian System of Soil Classification (experimental)

The first national system on the registry: the ten orders, the 31 great
groups and the 231 subgroups of the 3rd edition (1998), read from
measured properties first and from the Canadian horizon designations
second.

- [`classify_cssc3()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cssc3.md)
  : Classify a pedon under the Canadian System of Soil Classification
- [`make_cssc3_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cssc3_example.md)
  : Example pedons for the Canadian orders

## Australian Soil Classification (experimental)

The 15 orders of the 3rd edition (2021, online version with errata),
read from field textures, the Australian horizon notation, the boundary
between the A and the B, pH, ESP, free iron, grade of pedality,
carbonates and the site drainage.

- [`classify_asc3()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_asc3.md)
  : Classify a pedon under the Australian Soil Classification
- [`classify_asc3_family()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_asc3_family.md)
  : Family of a soil under the Australian Soil Classification
- [`make_asc3_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_asc3_example.md)
  : Example pedons for the Australian orders

## New Zealand Soil Classification (experimental)

The 15 orders of the 4th edition (2026), read from the New Zealand
horizon notation, colours, texture, P retention, bulk density, volcanic
glass and the New Zealand field tests (reactive-aluminium, Childs’,
sensitivity, fluidity, stickiness, strength).

- [`classify_nzsc4()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_nzsc4.md)
  : Classify a pedon under the New Zealand Soil Classification
- [`make_nzsc4_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nzsc4_example.md)
  : Example pedons for the New Zealand orders

## Hungarian diagnostic soil classification (experimental)

Experimental, opt-in: the 15 soil types of the key of Micheli et
al. (2024, second approximation), named in Hungarian with an English
gloss. Reads the FAO (2006) horizon notation, the Hungarian texture
names of the USDA triangle, and the total water-soluble salts
(`soluble_salts_pct`).

- [`classify_hscs2024()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_hscs2024.md)
  : Classify a pedon under the Hungarian diagnostic soil classification
- [`make_hscs2024_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_hscs2024_example.md)
  : Example pedons for the Hungarian soil types

## Soil Classification System of Japan (experimental)

The ten great groups, 26 groups, 120 subgroups and the soil phases of
the 2017 system of the Japanese Society of Pedology, named in English
with the Japanese names beside them. Reads the Japanese horizon
notation, the phosphate absorption coefficient (or P retention, Alo +
1/2 Feo, the field active-aluminium test), colours, paddy land use and
the recorded origin of the layers.

- [`classify_scsj2017()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_scsj2017.md)
  : Classify a pedon under the Soil Classification System of Japan
- [`make_scsj2017_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_scsj2017_example.md)
  : Example pedons for the Japanese great groups

## Comprehensive Soil Classification System of Japan (experimental)

The ten great groups, 27 groups, 116 subgroups, 381 soil series groups
and the soil phases of the First Approximation (2011) of the National
Institute for Agro-Environmental Sciences, named in English with the
Japanese names beside them. Reads the diagnostics it shares with the
2017 system by its own limits (argic horizon, immature kuroboku
feature), and adds the Dark Red soils (dark red colour, limestone).

- [`classify_cscj2011()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cscj2011.md)
  : Classify a pedon under the Comprehensive Soil Classification System
  of Japan
- [`make_cscj2011_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cscj2011_example.md)
  : Example pedons for the CSCJ great groups

## French soil classification CPCS 1967 (experimental)

The twelve classes and 35 sub-classes of the 1967 classification of the
Commission de Pedologie et de Cartographie des Sols, named in French.
The text gives no key: the classes are keyed in an order built from its
statements of precedence. Reads the old French horizon notation, organic
matter (1.72 x C), the intensity of hydromorphy and halomorphy, Ki and
the CEC of the clay, the C/N of the B and the fall of organic matter
with depth.

- [`classify_cpcs1967()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cpcs1967.md)
  : Classify a pedon under the French soil classification (CPCS 1967)
- [`make_cpcs1967_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cpcs1967_example.md)
  : Example pedons for the CPCS 1967 classes

## Cuban soil classification 2015 (experimental)

The 15 agrupamientos, 40 genetic types and 193 subtypes of the
Clasificacion de los Suelos de Cuba 2015 (Ediciones INCA), named in
Spanish as printed, and the part of the genus the data decide (carbonate
leaching, eutric or dystric). The text gives no key: the agrupamientos
are keyed in an order built from its statements of precedence. Reads the
CEC of the clay, Al saturation, free and total iron, the colour and
structure of the B, and writes the diagnostic-profile formula of the
book.

- [`classify_cu2015()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cu2015.md)
  : Classify a pedon under the Cuban soil classification (2015)
- [`make_cu2015_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cu2015_example.md)
  : Example pedons for the Cuban soil classification (2015)

## Russian soil classification, Field Guide 2008 (experimental)

The five trunks and 27 divisions of the Field Guide of Russian soils
(Dokuchaev Soil Science Institute, 2008), its branching keys flattened
into ordered lists, named in English with the Russian names beside them.
Reads the Russian horizon notation, or identifies the diagnostic
horizons on the data by the Field Guide’s key to horizons.

- [`classify_kidpr2008()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_kidpr2008.md)
  : Classify a pedon under the Russian soil classification (Field Guide,
  2008)
- [`make_kidpr2008_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_kidpr2008_example.md)
  : Example pedons for the divisions of the Russian soil classification

## Romanian soil taxonomy, SRTS 2012 (experimental)

The 12 classes and 29 types of the Romanian soil taxonomy (SRTS 2012,
ICPA), named in Romanian as printed, with the subtype given as the set
of qualifiers of the type’s list that apply. Reads the Romanian horizon
notation when it is declared or shown by its own symbols.

- [`classify_ro_srts2012()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ro_srts2012.md)
  : Classify a profile in the Romanian soil taxonomy (SRTS 2012)
- [`make_ro_srts2012_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ro_srts2012_example.md)
  : Example pedons for the Romanian soil taxonomy (SRTS 2012)

## Irish Soil Classification, Irish SIS 2014 (experimental)

The 11 Great Soil Groups of the Irish Soil Information System (Simo et
al. 2014, Final Technical Report 10) and the subgroups of its Table 2,
keyed with the Irish thresholds (40 cm of peat within 80 cm, 30 cm to
rock, gleying within 40 cm, the humose line of Annex III). Reads the
Irish horizon notation when declared. Soil series are not keyed.

- [`classify_ie_sis2014()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ie_sis2014.md)
  : Classify a pedon in the Irish Soil Classification (Irish SIS, 2014)
- [`make_ie_sis2014_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ie_sis2014_example.md)
  : Example pedons for the Irish Great Soil Groups

## Czech Taxonomic Soil Classification System, TKSP 2011 (experimental)

The 15 reference classes and 26 soil types of the Czech TKSP (Nemecek et
al. 2011), built from the CZU teaching texts of 2020-2021 and the web
list of 2001 (the 2011 book was not in hand): provisional, evidence
grade C at most. Depths from the mineral surface, the 25 cm rule, and
the TKSP horizon notation read when declared or recognised. Subtypes are
not keyed.

- [`classify_cz_tksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cz_tksp.md)
  : Classify a pedon in the Czech Taxonomic Soil Classification System
  (TKSP)
- [`make_cz_tksp_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cz_tksp_example.md)
  : Example pedons for the Czech soil types (TKSP)

## Indonesian national soil classification, KTN 2014 (experimental)

The 20 Jenis Tanah and their Macam Tanah of the Klasifikasi Tanah
Nasional in its 2014 edition (Subardja et al. 2014, Petunjuk Teknis,
Edisi-1), read on the FAO-Unesco 1974 readers with the national numbers
(20 cm to rock, 50 cm of peat, a base saturation of 35 % between
Podsolik and Mediteran, a bulk density of 0.90 for the Andosol, 12 kg of
organic carbon per m2 for the Humik units).

- [`classify_id_ktn2014()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_id_ktn2014.md)
  : Classify a pedon in the Indonesian national soil classification (KTN
  2014)
- [`make_id_ktn2014_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_id_ktn2014_example.md)
  : Example pedons for the Indonesian Jenis Tanah (KTN 2014)

## Slovak MKSP (provisional, experimental)

The 24 soil types of the Morphogenetic Soil Classification System of
Slovakia in its 2014 edition, with the group derived from the type,
keyed with the criteria of the 2000 edition (Saly et al. 2000) because
the 2014 book is not in hand. Umbrizem, Hortizem and Technozem by
stand-ins; every result provisional, evidence grade C at most.

- [`classify_sk_mksp()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sk_mksp.md)
  : Classify a pedon in the Slovak MKSP (provisional key)
- [`make_sk_mksp_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_sk_mksp_example.md)
  : Example pedons for the Slovak soil types (MKSP)

## French Referentiel pedologique 2008 (experimental)

The references of the Referentiel pedologique 2008 (AFES), named in
French as printed: every reference is tested by its sequence of
reference horizons and the side tests of its chapter, strictly and with
the tolerances of p. 64, and the solum attaches simply, imperfectly,
doubly or not at all; one main name by the book’s precedence and the
rapid key, every candidate in the result. Reads the RP horizon notation,
or identifies the reference horizons on the data. This release tests the
29 references of the first nine groups of references.

- [`classify_rp2008()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_rp2008.md)
  : Attach a pedon to the references of the French Referentiel
  pedologique 2008
- [`make_rp2008_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_rp2008_example.md)
  : Example pedons for the references of the Referentiel pedologique
  2008
- [`humus_form_rp()`](https://hugomachadorodrigues.github.io/soilKey/reference/humus_form_rp.md)
  : The humus form of the Referentiel pedologique 2008
- [`rp2008_crosswalk()`](https://hugomachadorodrigues.github.io/soilKey/reference/rp2008_crosswalk.md)
  : Correspondence tables of the Referentiel pedologique 2008
- [`rp2008_from_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/rp2008_from_label.md)
  : Read French soil labels as references of the Referentiel pedologique
  2008

## South African soil classification 1991 (experimental)

The soil forms of the South African soil classification of 1991, read
without the book from its open pages, SASRI (1999) and van Huyssteen
(2020). Reads the South African horizon names, or identifies the 30
diagnostic horizons and materials on the data, with WRB stand-ins
flagged. This release keys the 73 forms; the families follow.

- [`classify_za1991()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_za1991.md)
  : Classify a pedon under the South African soil classification (1991)
- [`make_za1991_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_za1991_example.md)
  : Example pedons for the soil forms of the South African
  classification

## German soil systematics, KA5 2005 (experimental)

The German soil systematics of the Bodenkundliche Kartieranleitung (KA5,
2005), named in German as printed: divisions, classes and the 56 soil
types of Tab. 51, read on the KA5 horizon notation or on the horizons
identified from the data. Subtypes and varieties come later.

- [`classify_ka5()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ka5.md)
  : Classify a pedon under the German KA5 soil systematics (2005)
- [`make_ka5_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ka5_example.md)
  : Example pedons for the types of the German KA5 soil systematics

## Polish soil classification, SGP6 2019 (experimental)

The 9 orders and 30 types of the Systematyka gleb Polski (6th edition,
2019), named in Polish as printed, with up to two subtypes by the rules
of the book and the computable varieties. Reads the Polish horizon
notation when it is declared or shown by its own signs.

- [`classify_sgp6()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sgp6.md)
  : Classify a profile in the Polish soil classification (SGP6, 2019)
- [`make_sgp6_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_sgp6_example.md)
  : Example pedons for the Polish soil classification (SGP6)

## Austrian soil classification, OeBS 2011 (experimental)

The orders, classes and soil types of the Austrian soil classification
(Oesterreichische Bodensystematik 2000, revised 2011), named in German
as printed. Reads the Austrian horizon notation where it is declared.

- [`classify_oebs2011()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_oebs2011.md)
  : Classify a pedon in the Austrian soil classification (OeBS 2011)
- [`make_oebs2011_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_oebs2011_example.md)
  : Example profiles of the Austrian soil classification (OeBS 2011)

## Dutch soil classification, De Bakker and Schelling 1989 (experimental)

The orders, suborders, groups and subgroups of the Dutch soil
classification (Systeem van bodemclassificatie voor Nederland, 2nd
edition, 1989), named in Dutch as printed, and its correspondence with
other systems.

- [`classify_nlsc1989()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_nlsc1989.md)
  : Classify a pedon in the Dutch soil classification (De Bakker and
  Schelling 1989)
- [`make_nlsc1989_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nlsc1989_example.md)
  : Example pedons for the Dutch orders
- [`nlsc1989_correspondence()`](https://hugomachadorodrigues.github.io/soilKey/reference/nlsc1989_correspondence.md)
  : Correspondence of the Dutch subgroups with other codes

## Chinese Soil Taxonomy 2001 (experimental)

The 14 orders and 39 suborders of the Chinese Soil Taxonomy (Cooperative
Research Group on Chinese Soil Taxonomy, 2001, English edition), named
in English as printed, keyed on the 33 diagnostic horizons and the 25
diagnostic characteristics of chapter 3 read on the data, with the
approximate equivalents of Tables 4.2 and 4.3 as a note. The groups and
subgroups follow in later releases.

- [`classify_cst2001()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cst2001.md)
  : Classify a pedon under the Chinese Soil Taxonomy (2001)
- [`make_cst2001_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cst2001_example.md)
  : Example pedons for the suborders, groups and subgroups of the
  Chinese Soil Taxonomy (2001)
- [`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md)
  : Read a label of the genetic soil classification of China (GB/T
  17296)

## FAO-Unesco soil legend (experimental)

The legend of the FAO-Unesco Soil Map of the World, one module with two
editions: the Revised Legend (FAO 1988, World Soil Resources Report 60;
the text of the ISRIC reprint of 1997), its 28 major soil groupings, 153
soil units and 16 phases, and the Legend of 1974 (Unesco, Paris), its 26
major soil groups and 106 soil units, each in its key’s order, on the
diagnostic horizons and properties of its edition read on the data.

- [`classify_fao()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_fao.md)
  : Classify a pedon in the FAO-Unesco soil legend
- [`classify_fao1988()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_fao1988.md)
  : Classify a pedon in the FAO-Unesco Revised Legend (1988)
- [`classify_fao1974()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_fao1974.md)
  : Classify a pedon in the FAO-Unesco Legend of 1974
- [`make_fao_example()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_fao_example.md)
  : Example pedons for the FAO-Unesco legend
- [`fao_crosswalk()`](https://hugomachadorodrigues.github.io/soilKey/reference/fao_crosswalk.md)
  : The correspondence between the FAO-Unesco legends of 1974 and 1988

## Slovak soil classification MKSP 2014 (label reader)

Names and codes of the Morphogenetic Soil Classification System of
Slovakia (2014, and the 2000 edition), read to their class with the WRB
names proposed by Saksa and Fulajtar (2017), converted to WRB 2022. No
key: the 2014 criteria are not in hand.

- [`translate_sk_mksp_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)
  : Read a label of the Slovak soil classification (MKSP 2014 and 2000)

## Soviet soil classification of 1977 (label reader)

Names of the classification of the USSR of 1977 (Egorov et al. 1977),
read to their type and genetic subtype, with the types of the Russian
classification of 2008 from chapter 6 of the Field Guide of 2008. No key
and no WRB: the 1977 system is not in force.

- [`translate_ussr1977_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_ussr1977_label.md)
  : Read a name of the Soviet soil classification of 1977

## Interoperability

Conversion to / from the canonical R soil-data ecosystem:
[`aqp::SoilProfileCollection`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-class.html).
Round-trip preserving.

- [`as_aqp()`](https://hugomachadorodrigues.github.io/soilKey/reference/as_aqp.md)
  : Convert one or more PedonRecord objects to an aqp
  SoilProfileCollection
- [`from_aqp()`](https://hugomachadorodrigues.github.io/soilKey/reference/from_aqp.md)
  : Convert an aqp SoilProfileCollection back to a list of PedonRecord

## Interactive Shiny app

Drag-and-drop CSV web interface; renders all three classifications
side-by-side and exports a self-contained HTML report.

- [`run_classify_app()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_classify_app.md)
  : Launch the soilKey interactive classification Shiny app

## USDA Soil Taxonomy 13ed – diagnostic helpers

Soil Taxonomy diagnostic helpers used by the v0.9.27+ argillic /
clay-films logic.

- [`argillic_clay_films_test()`](https://hugomachadorodrigues.github.io/soilKey/reference/argillic_clay_films_test.md)
  : Test for clay-illuviation evidence (KST 13ed Ch 3 p 4)

## Benchmark utilities

Benchmark drivers and KSSL/NASIS label normalisers.

- [`canonicalise_kst13ed_gg()`](https://hugomachadorodrigues.github.io/soilKey/reference/canonicalise_kst13ed_gg.md)
  : Canonicalise a USDA Great Group label to a KST 13ed-compatible key
- [`normalise_kssl_subgroup()`](https://hugomachadorodrigues.github.io/soilKey/reference/normalise_kssl_subgroup.md)
  : Normalise KSSL USDA subgroup labels for benchmark comparison

## WRB 2022 – diagnostic horizons (Ch 3.1)

32/32 diagnostic horizons per IUSS Working Group WRB (2022) Ch 3.1.

- [`argic()`](https://hugomachadorodrigues.github.io/soilKey/reference/argic.md)
  : Argic horizon (WRB 2022)

- [`albic()`](https://hugomachadorodrigues.github.io/soilKey/reference/albic.md)
  : Albic horizon (WRB 2022)

- [`cambic()`](https://hugomachadorodrigues.github.io/soilKey/reference/cambic.md)
  : Cambic horizon (WRB 2022)

- [`calcic()`](https://hugomachadorodrigues.github.io/soilKey/reference/calcic.md)
  : Calcic horizon (WRB 2022)

- [`cohesic()`](https://hugomachadorodrigues.github.io/soilKey/reference/cohesic.md)
  : Cohesic horizon (WRB 2022, Chapter 3.1.7)

- [`cryic_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/cryic_horizon.md)
  : Cryic horizon (WRB 2022, Chapter 3.1.8)

- [`duric_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/duric_horizon.md)
  : Duric horizon (WRB 2022)

- [`ferralic()`](https://hugomachadorodrigues.github.io/soilKey/reference/ferralic.md)
  : Ferralic horizon (WRB 2022)

- [`ferric()`](https://hugomachadorodrigues.github.io/soilKey/reference/ferric.md)
  : Ferric horizon (WRB 2022)

- [`folic()`](https://hugomachadorodrigues.github.io/soilKey/reference/folic.md)
  : Folic horizon (WRB 2022, Chapter 3.1.12)

- [`fragic()`](https://hugomachadorodrigues.github.io/soilKey/reference/fragic.md)
  :

  Fragic horizon (WRB 2022): a high-bulk-density horizon with restricted
  rooting. v0.3.3: detects via bulk_density_g_cm3 \>= 1.65 AND structure
  grade massive/very firm OR designation pattern `x`/`Bx`.

- [`gypsic()`](https://hugomachadorodrigues.github.io/soilKey/reference/gypsic.md)
  : Gypsic horizon (WRB 2022)

- [`histic_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/histic_horizon.md)
  : Histic horizon (WRB 2022)

- [`mollic()`](https://hugomachadorodrigues.github.io/soilKey/reference/mollic.md)
  : Mollic horizon (WRB 2022)

- [`natric_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/natric_horizon.md)
  : Natric horizon (WRB 2022)

- [`nitic_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/nitic_horizon.md)
  : Nitic horizon (WRB 2022)

- [`petrocalcic()`](https://hugomachadorodrigues.github.io/soilKey/reference/petrocalcic.md)
  : Petrocalcic horizon (WRB 2022)

- [`petroduric()`](https://hugomachadorodrigues.github.io/soilKey/reference/petroduric.md)
  : Petroduric horizon (WRB 2022): cemented duric.

- [`petrogypsic()`](https://hugomachadorodrigues.github.io/soilKey/reference/petrogypsic.md)
  : Petrogypsic horizon (WRB 2022): cemented gypsic.

- [`petroplinthic()`](https://hugomachadorodrigues.github.io/soilKey/reference/petroplinthic.md)
  : Petroplinthic horizon (WRB 2022)

- [`pisoplinthic()`](https://hugomachadorodrigues.github.io/soilKey/reference/pisoplinthic.md)
  : Pisoplinthic horizon (WRB 2022)

- [`plinthic()`](https://hugomachadorodrigues.github.io/soilKey/reference/plinthic.md)
  : Plinthic horizon (WRB 2022)

- [`salic()`](https://hugomachadorodrigues.github.io/soilKey/reference/salic.md)
  : Salic horizon (WRB 2022)

- [`sombric()`](https://hugomachadorodrigues.github.io/soilKey/reference/sombric.md)
  : Sombric horizon (WRB 2022): subsurface accumulation of humus that
  qualified neither as spodic nor as a true mollic-like horizon
  (low-base-saturation cool tropical highlands). v0.3.3 detects via
  designation pattern + OC criteria (BS \< 50, OC \> 0.6, depth \> 25
  cm).

- [`spodic()`](https://hugomachadorodrigues.github.io/soilKey/reference/spodic.md)
  : Spodic horizon (WRB 2022)

- [`thionic()`](https://hugomachadorodrigues.github.io/soilKey/reference/thionic.md)
  : Thionic horizon (WRB 2022): post-oxidation acid sulfate horizon.
  Requires sulfidic_s_pct \>= 0.01 AND pH(H2O) \<= 4.

- [`umbric_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/umbric_horizon.md)
  : Umbric horizon (WRB 2022)

- [`vertic_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/vertic_horizon.md)
  : Vertic horizon (WRB 2022 Ch 3.1.40)

- [`chernic()`](https://hugomachadorodrigues.github.io/soilKey/reference/chernic.md)
  : Chernic horizon (WRB 2022 3.1.6)

- [`tsitelic()`](https://hugomachadorodrigues.github.io/soilKey/reference/tsitelic.md)
  : Tsitelic horizon (WRB 2022 Ch 3.1)

- [`panpaic()`](https://hugomachadorodrigues.github.io/soilKey/reference/panpaic.md)
  : Panpaic horizon (WRB 2022 Ch 3.1)

- [`limonic()`](https://hugomachadorodrigues.github.io/soilKey/reference/limonic.md)
  : Limonic horizon (WRB 2022 Ch 3.1)

- [`protovertic()`](https://hugomachadorodrigues.github.io/soilKey/reference/protovertic.md)
  : Protovertic horizon (WRB 2022 Ch 3.1)

- [`anthraquic()`](https://hugomachadorodrigues.github.io/soilKey/reference/anthraquic.md)
  : Anthraquic horizon (WRB 2022, Ch 3.1.2, p. 35)

- [`hydragric()`](https://hugomachadorodrigues.github.io/soilKey/reference/hydragric.md)
  : Hydragric horizon (WRB 2022, Ch 3.1.17, pp. 49-50)

- [`hortic()`](https://hugomachadorodrigues.github.io/soilKey/reference/hortic.md)
  : Hortic horizon (WRB 2022): garden / kitchen-midden topsoil.
  Diagnostic criteria: thickness \\= 20 cm, dark colour (mollic-like),
  high P (Mehlich-3 P \>= 100 mg/kg or P2O5_1pct_citric \>= 175 mg/kg),
  high SOC.

- [`irragric()`](https://hugomachadorodrigues.github.io/soilKey/reference/irragric.md)
  : Irragric horizon (WRB 2022): topsoil thickened by irrigation
  deposits.

- [`plaggic()`](https://hugomachadorodrigues.github.io/soilKey/reference/plaggic.md)
  : Plaggic horizon (WRB 2022): sod-derived topsoil \>= 20 cm with low
  BD AND independent evidence of human input.

- [`pretic()`](https://hugomachadorodrigues.github.io/soilKey/reference/pretic.md)
  : Pretic horizon (WRB 2022): "Amazonian Dark Earth" (terra preta de
  indio) horizon – thick anthropogenic surface with high P, SOC, and
  incorporated charcoal / pottery.

- [`terric()`](https://hugomachadorodrigues.github.io/soilKey/reference/terric.md)
  : Terric horizon (WRB 2022): topsoil thickened by long-term
  application of mineral material (sediment / sand additions). v0.3.3:
  thickness \>= 20 cm + designation Au / Apc.

## WRB 2022 – diagnostic properties (Ch 3.2)

- [`abrupt_textural_difference()`](https://hugomachadorodrigues.github.io/soilKey/reference/abrupt_textural_difference.md)
  : Abrupt textural difference (WRB 2022 Ch 3.2.1)

- [`albeluvic_glossae()`](https://hugomachadorodrigues.github.io/soilKey/reference/albeluvic_glossae.md)
  : Albeluvic glossae (WRB 2022 Ch 3.2.2)

- [`andic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/andic_properties.md)
  : Andic properties (WRB 2022)

- [`anthric_horizons()`](https://hugomachadorodrigues.github.io/soilKey/reference/anthric_horizons.md)
  : Anthric horizons (WRB 2022)

- [`continuous_rock()`](https://hugomachadorodrigues.github.io/soilKey/reference/continuous_rock.md)
  : Continuous rock (WRB 2022 Ch 3.2.5)

- [`gleyic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/gleyic_properties.md)
  : Gleyic properties (WRB 2022)

- [`lithic_discontinuity()`](https://hugomachadorodrigues.github.io/soilKey/reference/lithic_discontinuity.md)
  : Lithic discontinuity (WRB 2022 Ch 3.2.7)

- [`protocalcic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/protocalcic_properties.md)
  : Protocalcic properties (WRB 2022 Ch 3.2.8)

- [`protogypsic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/protogypsic_properties.md)
  : Protogypsic properties (WRB 2022 Ch 3.2.9): visible secondary gypsum
  \\= 1% but below the gypsic gate.

- [`reducing_conditions()`](https://hugomachadorodrigues.github.io/soilKey/reference/reducing_conditions.md)
  :

  Reducing conditions (WRB 2022 Ch 3.2.10) – per-pedon test wrapping
  `test_reducing_conditions`.

- [`retic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/retic_properties.md)
  : Retic properties (WRB 2022)

- [`shrink_swell_cracks()`](https://hugomachadorodrigues.github.io/soilKey/reference/shrink_swell_cracks.md)
  :

  Shrink-swell cracks (WRB 2022 Ch 3.2.12) – per-pedon test wrapping
  `test_shrink_swell_cracks`.

- [`sideralic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/sideralic_properties.md)
  : Sideralic properties (WRB 2022 Ch 3.2.13)

- [`stagnic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/stagnic_properties.md)
  : Stagnic properties (WRB 2022)

- [`takyric_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/takyric_properties.md)
  :

  Takyric properties (WRB 2022 Ch 3.2.15) – per-pedon test wrapping
  `test_takyric_surface`.

- [`vertic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/vertic_properties.md)
  : Vertic properties (WRB 2022)

- [`vitric_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/vitric_properties.md)
  : Vitric properties (WRB 2022 Ch 3.2.16)

- [`yermic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/yermic_properties.md)
  :

  Yermic properties (WRB 2022 Ch 3.2.17) – per-pedon test wrapping
  `test_yermic_surface`.

## WRB 2022 – diagnostic materials (Ch 3.3)

- [`aeolic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/aeolic_material.md)
  : Aeolic material (WRB 2022 Ch 3.3.1)

- [`artefacts()`](https://hugomachadorodrigues.github.io/soilKey/reference/artefacts.md)
  : Artefacts (WRB 2022 Ch 3.3.2)

- [`calcaric_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/calcaric_material.md)
  : Calcaric material (WRB 2022 Ch 3.3.3): \\= 2% CaCO3 throughout the
  fine earth, primary carbonates from the parent material.

- [`claric_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/claric_material.md)
  : Claric material (WRB 2022 Ch 3.3.4): light-coloured fine earth with
  Munsell criteria.

- [`dolomitic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/dolomitic_material.md)
  :

  Dolomitic material (WRB 2022 Ch 3.3.5): \\= 2% Mg-rich carbonate,
  CaCO3/MgCO3 \< 1.5. v0.3.3: detects via designation pattern
  `kdo|do|magn` as proxy when ratio data missing.

- [`fluvic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/fluvic_material.md)
  : Fluvic material (WRB 2022)

- [`gypsiric_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/gypsiric_material.md)
  : Gypsiric material (WRB 2022 Ch 3.3.7): \\= 5% gypsum that is primary
  (not secondary). Without a "secondary fraction" schema column, v0.3.3
  treats any layer with caso4_pct \>= 5 as gypsiric unless it explicitly
  carries gypsic-horizon designation.

- [`hypersulfidic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/hypersulfidic_material.md)
  : Hypersulfidic material (WRB 2022 Ch 3.3.8): \\= 0.01% inorganic
  sulfidic S, pH \\= 4, capable of severe acidification on aerobic
  incubation.

- [`hyposulfidic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/hyposulfidic_material.md)
  :

  Hyposulfidic material (WRB 2022 Ch 3.3.9): same inorganic sulfidic S
  and field pH as hypersulfidic but does NOT consist of hypersulfidic
  (criterion 3 – does not acidify to pH \< 4 on aerobic incubation,
  usually self-neutralised by carbonate). Reachable from v0.9.128: when
  `incubation_ph` is measured, a sulfidic + pH\>=4 layer that stays \>=
  4 on incubation is the set-complement of `hypersulfidic_material` and
  is reported here. Without an incubation pH the two cannot be told
  apart, so this returns empty (the layer is reported as potential
  hypersulfidic instead).

- [`limnic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/limnic_material.md)
  :

  Limnic material (WRB 2022 Ch 3.3.10): subaquatic deposits (coprogenous
  earth, diatomaceous earth, marl, gyttja). v0.3.3: detects via
  `rock_origin %in% c("lacustrine", "marine")` or designation pattern.

- [`mineral_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/mineral_material.md)
  : Mineral material (WRB 2022 Ch 3.3.11): \< 20% SOC AND \< 35% volume
  artefacts containing \>= 20% organic carbon. The complement of
  organic_material / organotechnic_material.

- [`mulmic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/mulmic_material.md)
  : Mulmic material (WRB 2022 Ch 3.3.12): mineral material developed
  from drained organic material; \\= 8% SOC, single grain or fine blocky
  structure, chroma \\= 2.

- [`organic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/organic_material.md)
  : Organic material (WRB 2022 Ch 3.3.13): \\= 20% SOC + recognisability
  criteria. v0.3.3: SOC threshold only.

- [`organotechnic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/organotechnic_material.md)
  : Organotechnic material (WRB 2022 Ch 3.3.14): \\= 35% volume of
  artefacts that themselves contain \\= 20% organic C. Soil itself has
  \< 20% SOC.

- [`ornithogenic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/ornithogenic_material.md)
  :

  Ornithogenic material (WRB 2022 Ch 3.3.15): bird-influenced topsoil.
  Mehlich-3 P \>= 750 mg/kg + designation pattern `Aornit|Bornit`.

- [`soil_organic_carbon()`](https://hugomachadorodrigues.github.io/soilKey/reference/soil_organic_carbon.md)
  : Soil organic carbon (WRB 2022 Ch 3.3.16): organic C that does NOT
  belong to artefacts. v0.3.3: any layer with oc_pct \>= 0.1 and
  artefacts_industrial_pct \< 35.

- [`solimovic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/solimovic_material.md)
  :

  Solimovic material (WRB 2022 Ch 3.3.17): hetero genous mass-movement
  material on slopes / footslopes (formerly "colluvic"). v0.3.3: detects
  via `rock_origin == "colluvial"` OR `layer_origin == "solimovic"`.

- [`technic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_features.md)
  : Technic features (WRB 2022): the Technosols key

- [`tephric_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/tephric_material.md)
  : Tephric material (WRB 2022 Ch 3.3.19): \\= 30% volcanic glass in
  0.02-2 mm fraction AND no andic / vitric properties.

## WRB 2022 – RSG-level gates

- [`acrisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/acrisol.md)
  : Acrisol RSG diagnostic (WRB 2022)
- [`alisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/alisol.md)
  : Alisol RSG diagnostic (WRB 2022)
- [`lixisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/lixisol.md)
  : Lixisol RSG diagnostic (WRB 2022)
- [`luvisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/luvisol.md)
  : Luvisol RSG diagnostic (WRB 2022)
- [`chernozem()`](https://hugomachadorodrigues.github.io/soilKey/reference/chernozem.md)
  : Chernozem RSG diagnostic (WRB 2022)
- [`kastanozem()`](https://hugomachadorodrigues.github.io/soilKey/reference/kastanozem.md)
  : Kastanozem RSG diagnostic (WRB 2022)
- [`phaeozem()`](https://hugomachadorodrigues.github.io/soilKey/reference/phaeozem.md)
  : Phaeozem RSG diagnostic (WRB 2022)
- [`andosol()`](https://hugomachadorodrigues.github.io/soilKey/reference/andosol.md)
  : Andosol RSG gate (WRB 2022 Ch 4, p 104)
- [`chernozem_strict()`](https://hugomachadorodrigues.github.io/soilKey/reference/chernozem_strict.md)
  : Chernozem RSG gate (strengthened, WRB 2022 Ch 4, p 111)
- [`kastanozem_strict()`](https://hugomachadorodrigues.github.io/soilKey/reference/kastanozem_strict.md)
  : Kastanozem RSG gate (strengthened, WRB 2022 Ch 4, p 112)

## SiBCS 5ª ed. – horizontes B diagnósticos (Cap 2)

Os gates de horizonte B públicos. As demais gates da chave SiBCS
(carater\_*, horizonte\_*, atributos, qualifiers WRB, e os dispatchers
por Ordem) são o motor determinístico interno, despachado por
[`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md)
/
[`classify_wrb2022()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md);
veja a seção “Internal – motor taxonômico” no fim da referência.

- [`B_textural()`](https://hugomachadorodrigues.github.io/soilKey/reference/B_textural.md)
  : Horizonte B textural (SiBCS Cap 2, p 54-57)
- [`B_latossolico()`](https://hugomachadorodrigues.github.io/soilKey/reference/B_latossolico.md)
  : Horizonte B latossolico (SiBCS Cap 2, p 57-59)
- [`B_nitico()`](https://hugomachadorodrigues.github.io/soilKey/reference/B_nitico.md)
  : Horizonte B nitico (SiBCS Cap 2, p 61-62; v0.7)
- [`B_espodico()`](https://hugomachadorodrigues.github.io/soilKey/reference/B_espodico.md)
  : Horizonte B espodico (SiBCS Cap 2, p 62-65; v0.7)
- [`B_incipiente()`](https://hugomachadorodrigues.github.io/soilKey/reference/B_incipiente.md)
  : Horizonte B incipiente (SiBCS Cap 2, p 59-61; v0.7)
- [`B_planico()`](https://hugomachadorodrigues.github.io/soilKey/reference/B_planico.md)
  : Horizonte B planico (SiBCS Cap 2, p 65-66)

## SiBCS 5ª ed. – Família (5º nível, Cap 18)

O 5º nível categórico (família), via
`classify_sibcs(include_familia = TRUE)`.

- [`classify_sibcs_familia()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs_familia.md)
  : Classifica um perfil no 5o nivel categorico do SiBCS (Familia)

## USDA Soil Taxonomy 13ed – Família (5º nível)

Os modificadores de família (particle-size, mineralogy, CEC-activity,
reaction, temperature, depth) via
`classify_usda(pedon, include_family = TRUE)`. Os gates de Ordem -\>
Subgrupo são internos (veja “Internal”).

- [`classify_usda_family()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda_family.md)
  : Classify the USDA family (5th level) of a pedon
- [`family_control_section_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/family_control_section_usda.md)
  : Control section for particle-size classes and their substitutes
  (USDA)

## Module 2 – VLM extraction

Schema-validated multimodal extraction via `ellmer`. The VLM never
classifies; every extracted value carries provenance = `extracted_vlm`.

- [`vlm_provider()`](https://hugomachadorodrigues.github.io/soilKey/reference/vlm_provider.md)
  : Construct a VLM provider chat object
- [`MockVLMProvider`](https://hugomachadorodrigues.github.io/soilKey/reference/MockVLMProvider.md)
  : Mock VLM provider for testing
- [`extract_horizons_from_pdf()`](https://hugomachadorodrigues.github.io/soilKey/reference/extract_horizons_from_pdf.md)
  : Extract horizons from a soil description PDF
- [`extract_munsell_from_photo()`](https://hugomachadorodrigues.github.io/soilKey/reference/extract_munsell_from_photo.md)
  : Extract Munsell color from a profile photo
- [`extract_site_from_fieldsheet()`](https://hugomachadorodrigues.github.io/soilKey/reference/extract_site_from_fieldsheet.md)
  : Extract site metadata from a field-sheet image

## Module 3 – Spatial prior

SoilGrids + Embrapa raster. Used as a sanity-check; never overrides the
deterministic key.

- [`spatial_prior()`](https://hugomachadorodrigues.github.io/soilKey/reference/spatial_prior.md)
  : Spatial prior over RSGs (or Orders) at a pedon's location
- [`spatial_prior_soilgrids()`](https://hugomachadorodrigues.github.io/soilKey/reference/spatial_prior_soilgrids.md)
  : SoilGrids spatial prior
- [`spatial_prior_embrapa()`](https://hugomachadorodrigues.github.io/soilKey/reference/spatial_prior_embrapa.md)
  : Embrapa national soil-class spatial prior (Brazil only)
- [`prior_consistency_check()`](https://hugomachadorodrigues.github.io/soilKey/reference/prior_consistency_check.md)
  : Check consistency between a deterministic RSG assignment and a
  spatial prior

## Module 4 – OSSL spectroscopy

Vis-NIR / MIR gap-fill. Predicted attributes carry provenance =
`predicted_spectra`, which downgrades the evidence grade from A to B.

- [`preprocess_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/preprocess_spectra.md)
  : Pre-process Vis-NIR or MIR spectra
- [`predict_ossl_mbl()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_mbl.md)
  : Memory-based learning prediction against the OSSL library
- [`predict_ossl_plsr_local()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_plsr_local.md)
  : Local PLSR prediction against the OSSL library
- [`predict_ossl_pretrained()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_pretrained.md)
  : Pre-trained OSSL prediction
- [`fill_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md)
  : Fill missing soil attributes from spectra via OSSL
- [`read_spectral_library()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_spectral_library.md)
  : Read a Vis-NIR / MIR reflectance + lab table into an OSSL-shaped
  library
- [`pedons_from_spectral_table()`](https://hugomachadorodrigues.github.io/soilKey/reference/pedons_from_spectral_table.md)
  : Build PedonRecords with attached Vis-NIR/MIR spectra from a table
- [`benchmark_spectral_fill()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_spectral_fill.md)
  : Benchmark the accuracy lift of spectral gap-fill (ON vs OFF), k-fold
- [`pi_to_confidence()`](https://hugomachadorodrigues.github.io/soilKey/reference/pi_to_confidence.md)
  : Map a 95% prediction interval to a \[0, 1\] confidence score

## Reporting

Render a complete pedologist-facing report from one or more
`ClassificationResult` objects.

- [`report()`](https://hugomachadorodrigues.github.io/soilKey/reference/report.md)
  : Render a soilKey classification report
- [`report_html()`](https://hugomachadorodrigues.github.io/soilKey/reference/report_html.md)
  : Render a soilKey classification report as self-contained HTML
- [`report_pdf()`](https://hugomachadorodrigues.github.io/soilKey/reference/report_pdf.md)
  : Render a soilKey classification report as PDF
- [`report_to_qgis()`](https://hugomachadorodrigues.github.io/soilKey/reference/report_to_qgis.md)
  : Export a classification result + pedon to a QGIS GeoPackage
- [`key_trace_table()`](https://hugomachadorodrigues.github.io/soilKey/reference/key_trace_table.md)
  : Flatten a classification key trace into a tabular form
- [`plot_key_path()`](https://hugomachadorodrigues.github.io/soilKey/reference/plot_key_path.md)
  : Draw the path a key took through a profile
- [`plot_profile()`](https://hugomachadorodrigues.github.io/soilKey/reference/plot_profile.md)
  : Draw a profile to depth in its Munsell colours

## Layperson on-ramp

Zero-code Shiny GUI plus auto-detect helpers that remove the friction
non-coders hit on a fresh install.

- [`run_demo()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_demo.md)
  : Launch the soilKey Shiny demo (one-screen GUI)
- [`read_pedon_csv()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_pedon_csv.md)
  : Read a horizon spreadsheet (CSV/TSV) into a PedonRecord
- [`auto_set_proj_env()`](https://hugomachadorodrigues.github.io/soilKey/reference/auto_set_proj_env.md)
  : Auto-detect PROJ_LIB and GDAL_DATA directories
- [`vlm_pick_provider()`](https://hugomachadorodrigues.github.io/soilKey/reference/vlm_pick_provider.md)
  : Pick the best available VLM provider
- [`ollama_is_running()`](https://hugomachadorodrigues.github.io/soilKey/reference/ollama_is_running.md)
  : Is the local Ollama HTTP API reachable?

## Real-data benchmarks (v0.9.15+)

Loaders for the three external validation sets soilKey is benchmarked
against in the v1.0 methods paper, plus FEBR / BDsolos
label-normalisation helpers (v0.9.16).

- [`load_kssl_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons.md)
  : Load NCSS / KSSL pedons with reference USDA Soil Taxonomy
  classification
- [`load_kssl_pedons_gpkg()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_gpkg.md)
  : Load KSSL / NCSS pedons from the ncss_labdata GeoPackage
- [`load_kssl_pedons_with_nasis()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_with_nasis.md)
  : Load KSSL pedons enriched with NASIS morphology
- [`load_lucas_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_lucas_pedons.md)
  : Load EU-LUCAS / ESDB pedons with reference WRB classification
- [`load_embrapa_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_embrapa_pedons.md)
  : Load Embrapa dadosolos pedons with reference SiBCS classification
- [`load_febr_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_febr_pedons.md)
  : Load the Embrapa FEBR superconjunto into a list of PedonRecords
- [`normalise_febr_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/normalise_febr_sibcs.md)
  : Canonicalise FEBR SiBCS names to match soilKey rule outputs.
- [`normalise_febr_wrb()`](https://hugomachadorodrigues.github.io/soilKey/reference/normalise_febr_wrb.md)
  : Normalise FEBR WRB taxon strings to RSG-only
- [`normalise_febr_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/normalise_febr_usda.md)
  : Normalise FEBR USDA taxon strings to USDA Soil Taxonomy Order
- [`benchmark_run_classification()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_run_classification.md)
  : Run a benchmark across one of the loaded pedon lists

## Canonical fixtures

One-call constructors for the 31 canonical fixtures (one per WRB RSG,
plus auxiliaries) used in the test suite.

- [`make_acrisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_acrisol_canonical.md)
  : Build the canonical Acrisol fixture
- [`make_alisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_alisol_canonical.md)
  : Build the canonical Alisol fixture
- [`make_andosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_andosol_canonical.md)
  : Build the canonical Andosol fixture
- [`make_anthrosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_anthrosol_canonical.md)
  : Build the canonical Anthrosol fixture
- [`make_arenosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_arenosol_canonical.md)
  : Build the canonical Arenosol fixture
- [`make_argissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_argissolo_canonical.md)
  : Perfil canonico de Argissolo (SiBCS 5a ed., Cap 5)
- [`make_calcisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_calcisol_canonical.md)
  : Build the canonical Calcisol fixture
- [`make_cambisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cambisol_canonical.md)
  : Build the canonical Cambisol fixture
- [`make_cambissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cambissolo_canonical.md)
  : Perfil canonico de Cambissolo (SiBCS 5a ed., Cap 6)
- [`make_chernossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_chernossolo_canonical.md)
  : Perfil canonico de Chernossolo (SiBCS 5a ed., Cap 7)
- [`make_chernozem_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_chernozem_canonical.md)
  : Build the canonical Chernozem fixture
- [`make_cryosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cryosol_canonical.md)
  : Build the canonical Cryosol fixture
- [`make_durisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_durisol_canonical.md)
  : Build the canonical Durisol fixture
- [`make_espodossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_espodossolo_canonical.md)
  : Perfil canonico de Espodossolo (SiBCS 5a ed., Cap 8)
- [`make_ferralsol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ferralsol_canonical.md)
  : Build the canonical Ferralsol fixture
- [`make_fluvisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_fluvisol_canonical.md)
  : Build the canonical Fluvisol fixture
- [`make_gleissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_gleissolo_canonical.md)
  : Perfil canonico de Gleissolo (SiBCS 5a ed., Cap 9)
- [`make_gleysol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_gleysol_canonical.md)
  : Build the canonical Gleysol fixture
- [`make_gypsisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_gypsisol_canonical.md)
  : Build the canonical Gypsisol fixture
- [`make_histosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_histosol_canonical.md)
  : Build the canonical Histosol fixture
- [`make_kastanozem_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_kastanozem_canonical.md)
  : Build the canonical Kastanozem fixture
- [`make_latossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_latossolo_canonical.md)
  : Perfil canonico de Latossolo (SiBCS 5a ed., Cap 10)
- [`make_leptosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_leptosol_canonical.md)
  : Build the canonical Leptosol fixture
- [`make_lixisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_lixisol_canonical.md)
  : Build the canonical Lixisol fixture
- [`make_luvisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_luvisol_canonical.md)
  : Build the canonical Luvisol fixture
- [`make_luvissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_luvissolo_canonical.md)
  : Perfil canonico de Luvissolo (SiBCS 5a ed., Cap 11)
- [`make_neossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_neossolo_canonical.md)
  : Perfil canonico de Neossolo Litolico (SiBCS 5a ed., Cap 12)
- [`make_nitisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nitisol_canonical.md)
  : Build the canonical Nitisol fixture
- [`make_nitossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nitossolo_canonical.md)
  : Perfil canonico de Nitossolo Vermelho (SiBCS 5a ed., Cap 13)
- [`make_organossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_organossolo_canonical.md)
  : Perfil canonico de Organossolo (SiBCS 5a ed., Cap 14)
- [`make_phaeozem_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_phaeozem_canonical.md)
  : Build the canonical Phaeozem fixture
- [`make_planosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_planosol_canonical.md)
  : Build the canonical Planosol fixture
- [`make_planossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_planossolo_canonical.md)
  : Perfil canonico de Planossolo (SiBCS 5a ed., Cap 15)
- [`make_plinthosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_plinthosol_canonical.md)
  : Build the canonical Plinthosol fixture
- [`make_plintossolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_plintossolo_canonical.md)
  : Perfil canonico de Plintossolo (SiBCS 5a ed., Cap 16)
- [`make_podzol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_podzol_canonical.md)
  : Build the canonical Podzol fixture
- [`make_retisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_retisol_canonical.md)
  : Build the canonical Retisol fixture
- [`make_solonchak_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_solonchak_canonical.md)
  : Build the canonical Solonchak fixture
- [`make_solonetz_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_solonetz_canonical.md)
  : Build the canonical Solonetz fixture
- [`make_stagnosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_stagnosol_canonical.md)
  : Build the canonical Stagnosol fixture
- [`make_technosol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_technosol_canonical.md)
  : Build the canonical Technosol fixture
- [`make_umbrisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_umbrisol_canonical.md)
  : Build the canonical Umbrisol fixture
- [`make_vertisol_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_vertisol_canonical.md)
  : Build the canonical Vertisol fixture
- [`make_vertissolo_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_vertissolo_canonical.md)
  : Perfil canonico de Vertissolo (SiBCS 5a ed., Cap 17)

## Helpers and miscellaneous

- [`run_all_benchmarks()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_all_benchmarks.md)
  : Run the full soilKey benchmark suite and (optionally) write a report

- [`run_classify_app()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_classify_app.md)
  : Launch the soilKey interactive classification Shiny app

- [`run_demo()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_demo.md)
  : Launch the soilKey Shiny demo (one-screen GUI)

- [`run_sibcs_grande_grupo()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_sibcs_grande_grupo.md)
  : Resolve o grande grupo (3o nivel) de um pedon classificado em uma
  subordem SiBCS

- [`run_sibcs_key()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_sibcs_key.md)
  : Roda a chave SiBCS 5a edicao sobre um pedon

- [`run_sibcs_subgrupo()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_sibcs_subgrupo.md)
  : Resolve o subgrupo (4o nivel) de um pedon classificado em um Grande
  Grupo SiBCS

- [`run_sibcs_subordem()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_sibcs_subordem.md)
  : Resolve a subordem de um pedon ja classificado em uma ordem SiBCS

- [`run_taxa_list()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_taxa_list.md)
  : Iterate a flat taxa list and evaluate tests in canonical order

- [`run_taxonomic_key()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_taxonomic_key.md)
  : Run a taxonomic key (system-agnostic engine)

- [`run_usda_great_group()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_usda_great_group.md)
  : Run the USDA Great Group key for a given Suborder

- [`run_usda_key()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_usda_key.md)
  : Run the USDA Soil Taxonomy Order key over a pedon

- [`run_usda_subgroup()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_usda_subgroup.md)
  : Run the USDA Subgroup key for a given Great Group

- [`run_usda_suborder()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_usda_suborder.md)
  : Run the USDA Suborder key for a given Order

- [`run_wrb_key()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_wrb_key.md)
  : Run the WRB 2022 key over a pedon

- [`compute_ki()`](https://hugomachadorodrigues.github.io/soilKey/reference/compute_ki.md)
  : Ki (silica:alumina molar) – SiBCS Cap 1, p 32

- [`compute_kr()`](https://hugomachadorodrigues.github.io/soilKey/reference/compute_kr.md)
  : Kr (silica:sesquioxidos molar) – SiBCS Cap 1, p 32

- [`compute_per_attribute_evidence_grade()`](https://hugomachadorodrigues.github.io/soilKey/reference/compute_per_attribute_evidence_grade.md)
  : Per-attribute provenance-aware evidence grade

- [`load_afsp_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_afsp_pedons.md)
  : Load Africa Soil Profiles (AfSP) v1.2 as PedonRecord objects

- [`load_afsp_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_afsp_sample.md)
  : Load the bundled AfSP stratified sample (v0.9.77)

- [`load_bdsolos_csv()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_bdsolos_csv.md)
  : Load a BDsolos CSV export as a list of PedonRecord objects

- [`load_embrapa_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_embrapa_pedons.md)
  : Load Embrapa dadosolos pedons with reference SiBCS classification

- [`load_febr_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_febr_pedons.md)
  : Load the Embrapa FEBR superconjunto into a list of PedonRecords

- [`load_kssl_nasis_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_nasis_sample.md)
  : Load the bundled KSSL + NASIS morphological-enriched sample
  (v0.9.75)

- [`load_kssl_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons.md)
  : Load NCSS / KSSL pedons with reference USDA Soil Taxonomy
  classification

- [`load_kssl_pedons_gpkg()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_gpkg.md)
  : Load KSSL / NCSS pedons from the ncss_labdata GeoPackage

- [`load_kssl_pedons_with_nasis()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_pedons_with_nasis.md)
  : Load KSSL pedons enriched with NASIS morphology

- [`load_kssl_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_sample.md)
  : Load the bundled KSSL/NCSS lab-data sample (v0.9.74)

- [`load_lucas_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_lucas_pedons.md)
  : Load EU-LUCAS / ESDB pedons with reference WRB classification

- [`load_lucas_soil_2018()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_lucas_soil_2018.md)
  : Load the LUCAS Soil 2018 Topsoil release as a list of PedonRecord
  objects

- [`load_natsoil_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_natsoil_pedons.md)
  : Read NatSoil profiles as pedons

- [`load_npdb_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_npdb_pedons.md)
  : Read the National Pedon Database of Canada

- [`load_redape_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_redape_pedons.md)
  : Load curated soil profiles from the Embrapa Redape GeoTab dataset

- [`load_rules()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_rules.md)
  : Load a soilKey rule set (YAML)

- [`load_wosis_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_wosis_sample.md)
  : Load the bundled WoSIS South-America sample

- [`load_wosis_stratified_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_wosis_stratified_sample.md)
  : Load the bundled WoSIS stratified RSG-balanced sample (v0.9.73)

- [`save_ossl_models()`](https://hugomachadorodrigues.github.io/soilKey/reference/save_ossl_models.md)
  [`load_ossl_models()`](https://hugomachadorodrigues.github.io/soilKey/reference/save_ossl_models.md)
  : Save / load trained OSSL-backed PLSR models

- [`apply_soilgrids_depth_prior()`](https://hugomachadorodrigues.github.io/soilKey/reference/apply_soilgrids_depth_prior.md)
  : Fill missing horizon attributes from a SoilGrids depth prior

- [`apply_spectral_preprocessing()`](https://hugomachadorodrigues.github.io/soilKey/reference/apply_spectral_preprocessing.md)
  : Apply a step-by-step Vis-NIR / MIR preprocessing pipeline

- [`format_wrb_name()`](https://hugomachadorodrigues.github.io/soilKey/reference/format_wrb_name.md)
  : Format a WRB 2022 soil name with qualifiers

- [`validate_horizon_geometry()`](https://hugomachadorodrigues.github.io/soilKey/reference/validate_horizon_geometry.md)
  : Validate horizon depth geometry

- [`validate_pedon_json()`](https://hugomachadorodrigues.github.io/soilKey/reference/validate_pedon_json.md)
  : Validate a PedonRecord against the JSON schema

- [`leptic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/leptic_features.md)
  : Leptic features (WRB 2022)

- [`planic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/planic_features.md)
  : Planic features (WRB 2022)

- [`technic_features()`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_features.md)
  : Technic features (WRB 2022): the Technosols key

- [`andic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/andic_properties.md)
  : Andic properties (WRB 2022)

- [`gleyic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/gleyic_properties.md)
  : Gleyic properties (WRB 2022)

- [`protocalcic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/protocalcic_properties.md)
  : Protocalcic properties (WRB 2022 Ch 3.2.8)

- [`protogypsic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/protogypsic_properties.md)
  : Protogypsic properties (WRB 2022 Ch 3.2.9): visible secondary gypsum
  \\= 1% but below the gypsic gate.

- [`retic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/retic_properties.md)
  : Retic properties (WRB 2022)

- [`sideralic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/sideralic_properties.md)
  : Sideralic properties (WRB 2022 Ch 3.2.13)

- [`stagnic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/stagnic_properties.md)
  : Stagnic properties (WRB 2022)

- [`takyric_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/takyric_properties.md)
  :

  Takyric properties (WRB 2022 Ch 3.2.15) – per-pedon test wrapping
  `test_takyric_surface`.

- [`vertic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/vertic_properties.md)
  : Vertic properties (WRB 2022)

- [`vitric_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/vitric_properties.md)
  : Vitric properties (WRB 2022 Ch 3.2.16)

- [`yermic_properties()`](https://hugomachadorodrigues.github.io/soilKey/reference/yermic_properties.md)
  :

  Yermic properties (WRB 2022 Ch 3.2.17) – per-pedon test wrapping
  `test_yermic_surface`.

- [`` `%||%` ``](https://hugomachadorodrigues.github.io/soilKey/reference/grapes-or-or-grapes.md)
  : Default-value-for-NULL operator

- [`arenic_texture()`](https://hugomachadorodrigues.github.io/soilKey/reference/arenic_texture.md)
  : Arenic texture (WRB 2022)

- [`cerosidade()`](https://hugomachadorodrigues.github.io/soilKey/reference/cerosidade.md)
  : Cerosidade quantitativa (SiBCS Cap 13, p 207; Cap 1)

- [`combine_priors()`](https://hugomachadorodrigues.github.io/soilKey/reference/combine_priors.md)
  : Combine multiple spatial priors via weighted geometric mean

- [`cryic_conditions()`](https://hugomachadorodrigues.github.io/soilKey/reference/cryic_conditions.md)
  : Cryic conditions (WRB 2022)

- [`distrofico()`](https://hugomachadorodrigues.github.io/soilKey/reference/distrofico.md)
  : Solo distrofico (SiBCS Cap 1, p 30)

- [`duripa()`](https://hugomachadorodrigues.github.io/soilKey/reference/duripa.md)
  : Duripa (SiBCS Cap 2, p 74; v0.7)

- [`eutrofico()`](https://hugomachadorodrigues.github.io/soilKey/reference/eutrofico.md)
  : Solo eutrofico (SiBCS Cap 1, p 30)

- [`evaluate_rsg_tests()`](https://hugomachadorodrigues.github.io/soilKey/reference/evaluate_rsg_tests.md)
  : Evaluate the test block of a single RSG

- [`within_tolerance()`](https://hugomachadorodrigues.github.io/soilKey/reference/within_tolerance.md)
  : Compare a value with a threshold that has a tolerance

- [`fibrico()`](https://hugomachadorodrigues.github.io/soilKey/reference/fibrico.md)
  : Material organico fibrico (SiBCS Cap 14)

- [`fragipa()`](https://hugomachadorodrigues.github.io/soilKey/reference/fragipa.md)
  : Fragipa (SiBCS Cap 2, p 73-74; v0.7)

- [`hemico()`](https://hugomachadorodrigues.github.io/soilKey/reference/hemico.md)
  : Material organico hemico (SiBCS Cap 14)

- [`oxic_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/oxic_usda.md)
  : Oxic horizon (USDA Soil Taxonomy)

- [`vertic_horizon()`](https://hugomachadorodrigues.github.io/soilKey/reference/vertic_horizon.md)
  : Vertic horizon (WRB 2022 Ch 3.1.40)

- [`protovertic()`](https://hugomachadorodrigues.github.io/soilKey/reference/protovertic.md)
  : Protovertic horizon (WRB 2022 Ch 3.1)

- [`panpaic()`](https://hugomachadorodrigues.github.io/soilKey/reference/panpaic.md)
  : Panpaic horizon (WRB 2022 Ch 3.1)

- [`tsitelic()`](https://hugomachadorodrigues.github.io/soilKey/reference/tsitelic.md)
  : Tsitelic horizon (WRB 2022 Ch 3.1)

- [`limonic()`](https://hugomachadorodrigues.github.io/soilKey/reference/limonic.md)
  : Limonic horizon (WRB 2022 Ch 3.1)

- [`make_synthetic_pedon_with_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/make_synthetic_pedon_with_spectra.md)
  : Build a synthetic PedonRecord with attached spectra (testing aid)

- [`mudanca_textural_abrupta()`](https://hugomachadorodrigues.github.io/soilKey/reference/mudanca_textural_abrupta.md)
  : Mudanca textural abrupta (SiBCS Cap 1, p 30-31)

- [`ossl_library_template()`](https://hugomachadorodrigues.github.io/soilKey/reference/ossl_library_template.md)
  : Canonical schema for an \`ossl_library\` object

- [`clear_ossl_cache()`](https://hugomachadorodrigues.github.io/soilKey/reference/clear_ossl_cache.md)
  : Clear the soilKey OSSL cache

- [`download_ossl_subset()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_ossl_subset.md)
  : Download an OSSL subset and return an \`ossl_library\` artefact

- [`download_ossl_subset_with_labels()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_ossl_subset_with_labels.md)
  : Download an OSSL subset and attach WRB / SiBCS / USDA labels

- [`familia_mineralogia_argila_geral()`](https://hugomachadorodrigues.github.io/soilKey/reference/familia_mineralogia_argila_geral.md)
  : Familia: mineralogia da fracao argila (geral, nao-Latossolos)

- [`ossl_demo_sa`](https://hugomachadorodrigues.github.io/soilKey/reference/ossl_demo_sa.md)
  : Synthetic OSSL South America demo subset

- [`planosol()`](https://hugomachadorodrigues.github.io/soilKey/reference/planosol.md)
  : Planosol RSG gate (WRB 2022 Ch 4, p 107)

- [`posterior_classify()`](https://hugomachadorodrigues.github.io/soilKey/reference/posterior_classify.md)
  : Bayesian posterior classifier (optional)

- [`resolve_wrb_qualifiers()`](https://hugomachadorodrigues.github.io/soilKey/reference/resolve_wrb_qualifiers.md)
  : Resolve WRB 2022 qualifiers for a Reference Soil Group

- [`saprico()`](https://hugomachadorodrigues.github.io/soilKey/reference/saprico.md)
  : Material organico saprico (SiBCS Cap 14)

- [`soilgrids_usda_lut()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilgrids_usda_lut.md)
  : SoilGrids -\> USDA Soil Order lookup table (placeholder)

- [`soilgrids_wrb_lut()`](https://hugomachadorodrigues.github.io/soilKey/reference/soilgrids_wrb_lut.md)
  : SoilGrids -\> WRB code lookup table

- [`subgrupo_planossolo_espessos()`](https://hugomachadorodrigues.github.io/soilKey/reference/subgrupo_planossolo_espessos.md)
  : Subgrupo "espessos" de Planossolos (B planico profundo, \> 100 cm)

- [`subgrupo_planossolo_mesicos()`](https://hugomachadorodrigues.github.io/soilKey/reference/subgrupo_planossolo_mesicos.md)
  : Subgrupo "mesicos" de Planossolos (B planico topo em \[50, 100\] cm)

- [`subgrupo_plintossolo_endico_concrecionario()`](https://hugomachadorodrigues.github.io/soilKey/reference/subgrupo_plintossolo_endico_concrecionario.md)
  : Subgrupo "endico" de Plintossolos Concrecionarios (topo de horizonte
  concrecionario \>= 40 cm)

- [`subgrupo_plintossolo_endico_litoplintico()`](https://hugomachadorodrigues.github.io/soilKey/reference/subgrupo_plintossolo_endico_litoplintico.md)
  : Subgrupo "endico" de Plintossolos Litoplinticos (topo de horizonte
  litoplintico \>= 40 cm)

- [`subgrupo_plintossolo_espessos()`](https://hugomachadorodrigues.github.io/soilKey/reference/subgrupo_plintossolo_espessos.md)
  : Subgrupo "espessos" de Plintossolos (horizonte plintico topo \> 100
  cm)

## RSG-level gates and other materials

- [`ferralsol()`](https://hugomachadorodrigues.github.io/soilKey/reference/ferralsol.md)
  : Ferralsol RSG gate (WRB 2022 Ch 4, p 110)

- [`nitisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/nitisol.md)
  : Nitisol RSG gate (WRB 2022)

- [`gleysol()`](https://hugomachadorodrigues.github.io/soilKey/reference/gleysol.md)
  : Gleysol RSG gate (WRB 2022 Ch 4, p 103)

- [`vertisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/vertisol.md)
  : Vertisol RSG gate (WRB 2022 Ch 4, p 101)

- [`acrisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/acrisol.md)
  : Acrisol RSG diagnostic (WRB 2022)

- [`alisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/alisol.md)
  : Alisol RSG diagnostic (WRB 2022)

- [`lixisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/lixisol.md)
  : Lixisol RSG diagnostic (WRB 2022)

- [`luvisol()`](https://hugomachadorodrigues.github.io/soilKey/reference/luvisol.md)
  : Luvisol RSG diagnostic (WRB 2022)

- [`chernozem()`](https://hugomachadorodrigues.github.io/soilKey/reference/chernozem.md)
  : Chernozem RSG diagnostic (WRB 2022)

- [`chernozem_strict()`](https://hugomachadorodrigues.github.io/soilKey/reference/chernozem_strict.md)
  : Chernozem RSG gate (strengthened, WRB 2022 Ch 4, p 111)

- [`kastanozem()`](https://hugomachadorodrigues.github.io/soilKey/reference/kastanozem.md)
  : Kastanozem RSG diagnostic (WRB 2022)

- [`kastanozem_strict()`](https://hugomachadorodrigues.github.io/soilKey/reference/kastanozem_strict.md)
  : Kastanozem RSG gate (strengthened, WRB 2022 Ch 4, p 112)

- [`phaeozem()`](https://hugomachadorodrigues.github.io/soilKey/reference/phaeozem.md)
  : Phaeozem RSG diagnostic (WRB 2022)

- [`andosol()`](https://hugomachadorodrigues.github.io/soilKey/reference/andosol.md)
  : Andosol RSG gate (WRB 2022 Ch 4, p 104)

- [`calcaric_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/calcaric_material.md)
  : Calcaric material (WRB 2022 Ch 3.3.3): \\= 2% CaCO3 throughout the
  fine earth, primary carbonates from the parent material.

- [`dolomitic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/dolomitic_material.md)
  :

  Dolomitic material (WRB 2022 Ch 3.3.5): \\= 2% Mg-rich carbonate,
  CaCO3/MgCO3 \< 1.5. v0.3.3: detects via designation pattern
  `kdo|do|magn` as proxy when ratio data missing.

- [`hypersulfidic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/hypersulfidic_material.md)
  : Hypersulfidic material (WRB 2022 Ch 3.3.8): \\= 0.01% inorganic
  sulfidic S, pH \\= 4, capable of severe acidification on aerobic
  incubation.

- [`hyposulfidic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/hyposulfidic_material.md)
  :

  Hyposulfidic material (WRB 2022 Ch 3.3.9): same inorganic sulfidic S
  and field pH as hypersulfidic but does NOT consist of hypersulfidic
  (criterion 3 – does not acidify to pH \< 4 on aerobic incubation,
  usually self-neutralised by carbonate). Reachable from v0.9.128: when
  `incubation_ph` is measured, a sulfidic + pH\>=4 layer that stays \>=
  4 on incubation is the set-complement of `hypersulfidic_material` and
  is reported here. Without an incubation pH the two cannot be told
  apart, so this returns empty (the layer is reported as potential
  hypersulfidic instead).

- [`solimovic_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/solimovic_material.md)
  :

  Solimovic material (WRB 2022 Ch 3.3.17): hetero genous mass-movement
  material on slopes / footslopes (formerly "colluvic"). v0.3.3: detects
  via `rock_origin == "colluvial"` OR `layer_origin == "solimovic"`.

- [`technic_hard_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_hard_material.md)
  : Technic hard material (WRB 2022 Ch 3.3.18): consolidated human-made
  material (asphalt, concrete, worked stones).

- [`tephric_material()`](https://hugomachadorodrigues.github.io/soilKey/reference/tephric_material.md)
  : Tephric material (WRB 2022 Ch 3.3.19): \\= 30% volcanic glass in
  0.02-2 mm fraction AND no andic / vitric properties.

## Engine selection and dispatch (v0.9.65)

Per-pedon engine-selection heuristic, engine-aware dispatch (soilKey vs
aqp), and side-by-side comparators.

- [`pick_engine()`](https://hugomachadorodrigues.github.io/soilKey/reference/pick_engine.md)
  : Choose the best diagnostic engine for a single pedon
- [`pick_engine_batch()`](https://hugomachadorodrigues.github.io/soilKey/reference/pick_engine_batch.md)
  : Per-pedon batch engine recommendation
- [`classify_with_engine_heuristic()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_with_engine_heuristic.md)
  : Classify a pedon with the engine chosen by \`pick_engine()\`
- [`compare_engines()`](https://hugomachadorodrigues.github.io/soilKey/reference/compare_engines.md)
  : Side-by-side comparison of soilKey vs aqp diagnostic engines
- [`argic_aqp()`](https://hugomachadorodrigues.github.io/soilKey/reference/argic_aqp.md)
  : Argic / argillic horizon via aqp::getArgillicBounds()
- [`cambic_aqp()`](https://hugomachadorodrigues.github.io/soilKey/reference/cambic_aqp.md)
  : Cambic horizon via aqp::getCambicBounds()

## Canonical references (v0.9.62 – v0.9.65)

Vendored WRB 2022 / KST 13 / Soil Taxonomy criteria and shared lookup
helpers for pkg vs vendored data sources.

- [`canonical_reference()`](https://hugomachadorodrigues.github.io/soilKey/reference/canonical_reference.md)
  : Load a canonical reference dataset from the SoilTaxonomy package
- [`wrb2022_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/wrb2022_canonical.md)
  : WRB 2022 canonical reference (parsed IUSS Working Group WRB 2022)
- [`kst13_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/kst13_canonical.md)
  : Keys to Soil Taxonomy 13th edition canonical reference
- [`kst13_codes()`](https://hugomachadorodrigues.github.io/soilKey/reference/kst13_codes.md)
  : Load the canonical KST 13ed code -\> taxon-name lookup table
- [`kst13_criteria()`](https://hugomachadorodrigues.github.io/soilKey/reference/kst13_criteria.md)
  : Load the canonical KST 13ed criteria for a single taxon code
- [`st_features_canonical()`](https://hugomachadorodrigues.github.io/soilKey/reference/st_features_canonical.md)
  : USDA Soil Taxonomy diagnostic features canonical table
- [`clear_kst13_cache()`](https://hugomachadorodrigues.github.io/soilKey/reference/clear_kst13_cache.md)
  : Clear the in-memory KST13 cache
- [`coverage_report()`](https://hugomachadorodrigues.github.io/soilKey/reference/coverage_report.md)
  : Honest taxonomic-completeness report

## SmartSolos / Embrapa AgroAPI integration (v0.9.54)

Cross-validation against Embrapa’s PROLOG SiBCS classifier.

- [`classify_via_smartsolos_api()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_via_smartsolos_api.md)
  : Classify a PedonRecord via Embrapa's SmartSolosExpert REST API
- [`compare_smartsolos()`](https://hugomachadorodrigues.github.io/soilKey/reference/compare_smartsolos.md)
  : Cross-validate the local SiBCS classifier against the
  SmartSolosExpert API

## BDsolos loader and benchmarks (v0.9.55 – v0.9.60)

- [`benchmark_bdsolos()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_bdsolos.md)
  : Benchmark soilKey classifiers against BDsolos national reference
  labels
- [`download_bdsolos()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_bdsolos.md)
  : Download the BDsolos consulta-publica CSV (experimental, requires
  chromote)
- [`inspect_bdsolos_csv()`](https://hugomachadorodrigues.github.io/soilKey/reference/inspect_bdsolos_csv.md)
  : Diagnostic inspection of a BDsolos CSV before loading

## Argic strong-films audit (v0.9.83)

Empirical audit of the SiBCS Cap 18 latossolic-vs-argic precedence rule.
Extracts the strong-clay-films decision into a reusable helper so the
rule can be validated on any benchmark dataset (BDsolos RJ: 0.9%
Latossolo false-positive exclusion rate, 37.6% Argissolo correct
retention rate).

- [`argic_with_strong_clay_films()`](https://hugomachadorodrigues.github.io/soilKey/reference/argic_with_strong_clay_films.md)
  : Test whether a pedon's argic horizon has strong clay films
- [`audit_argic_strong_films()`](https://hugomachadorodrigues.github.io/soilKey/reference/audit_argic_strong_films.md)
  : Audit the strong-clay-films exclusion across a list of pedons

## Lazy-fetch benchmark caches (v0.9.94)

The four large benchmark caches (AfSP, KSSL, KSSL+NASIS, WoSIS
stratified, ~1 MB each) are no longer bundled in the CRAN source
tarball. They are downloaded on demand from a versioned GitHub Release
into the user cache (~/Library/Application Support/…/soilKey/data on
macOS) on first call.

- [`download_extdata_cache()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_extdata_cache.md)
  : Download one or more soilKey lazy-fetch caches from GitHub Release

## FEBR loader (v0.9.57)

UFSM Free Brazilian Repository readers (~249 datasets, ~36k horizons).

- [`read_febr_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_febr_pedons.md)
  : Load FEBR datasets as a list of PedonRecord objects
- [`febr_index_munsell()`](https://hugomachadorodrigues.github.io/soilKey/reference/febr_index_munsell.md)
  : Curated index of FEBR datasets that carry Munsell colors

## Redape curated GeoTab dataset (v0.9.71)

Embrapa Redape repository (DOI 10.48432/PYKKA7) – 96 hand- reviewed
Brazilian soil profiles, suitable as a gold-standard benchmark for SiBCS
classification.

- [`download_redape_dataset()`](https://hugomachadorodrigues.github.io/soilKey/reference/download_redape_dataset.md)
  : Download the curated Redape GeoTab dataset (Vaz et al 2023)
- [`load_redape_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_redape_pedons.md)
  : Load curated soil profiles from the Embrapa Redape GeoTab dataset
- [`benchmark_redape()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_redape.md)
  : Benchmark soilKey SiBCS predictions against the Redape gold standard

## National Pedon Database of Canada (v0.9.273)

The NPDB of Agriculture and Agri-Food Canada (Open Government Licence -
Canada), read into pedon records with the survey’s Canadian
classification, as a benchmark for classify_cssc3(). The data are not
shipped: download the CSV files from the Open Government Portal.

- [`load_npdb_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_npdb_pedons.md)
  : Read the National Pedon Database of Canada
- [`benchmark_npdb()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_npdb.md)
  : Benchmark the Canadian key against the National Pedon Database
- [`npdb_scenario()`](https://hugomachadorodrigues.github.io/soilKey/reference/npdb_scenario.md)
  : A scenario for the NPDB: estimated dry colour and soil climate
- [`npdb_dry_colour_model()`](https://hugomachadorodrigues.github.io/soilKey/reference/npdb_dry_colour_model.md)
  : Dry colour of A horizons from their moist colour
- [`npdb_soil_climate()`](https://hugomachadorodrigues.github.io/soilKey/reference/npdb_soil_climate.md)
  : Soil climate of the Canadian system from climate normals
- [`fetch_aafc_normals()`](https://hugomachadorodrigues.github.io/soilKey/reference/fetch_aafc_normals.md)
  : Climate normals of Agriculture and Agri-Food Canada at given points

## NatSoil benchmark (Australia, experimental)

NatSoil, the national soil site database of CSIRO, read through its
public API, as a benchmark for classify_asc3() against the orders the
surveyors gave. The data are licensed per site (most under CC BY 4.0)
and are not shipped.

- [`fetch_natsoil()`](https://hugomachadorodrigues.github.io/soilKey/reference/fetch_natsoil.md)
  : Download NatSoil sites and profiles (CSIRO)
- [`load_natsoil_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_natsoil_pedons.md)
  : Read NatSoil profiles as pedons
- [`benchmark_natsoil()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_natsoil.md)
  : Benchmark the Australian order key on NatSoil

## Queensland SALI benchmark (Australia, v0.9.320)

Queensland’s Soil and Land Information system (SALI): the site layer,
the per-site report (a PDF, the only place its morphology is published)
and the soil chemistry API, read by the NatSoil conventions, as a
benchmark for classify_asc3(). The data are licensed CC BY 4.0 (State of
Queensland) and are not shipped.

- [`fetch_sali()`](https://hugomachadorodrigues.github.io/soilKey/reference/fetch_sali.md)
  : Download Queensland SALI sites, reports and laboratory data
- [`read_sali_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_sali_pedons.md)
  : Read Queensland SALI sites as pedons
- [`benchmark_sali()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_sali.md)
  : Benchmark the Australian key on Queensland SALI
- [`sali_citation()`](https://hugomachadorodrigues.github.io/soilKey/reference/sali_citation.md)
  : Citation for data read from Queensland's SALI

## National Soils Database of New Zealand (NSD, v0.9.317)

The survey exports of Manaaki Whenua’s National Soils Database read into
pedon records with the surveyor’s NZSC class and Soil Taxonomy name, as
a benchmark for classify_nzsc4(). The data are licensed CC BY-ND 4.0 and
are not shipped: download the survey exports from the NSDR.

- [`read_nsd_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_nsd_pedons.md)
  : Read New Zealand National Soils Database survey exports
- [`benchmark_nsd()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_nsd.md)
  : Benchmark the New Zealand key against the National Soils Database
- [`nsd_citation()`](https://hugomachadorodrigues.github.io/soilKey/reference/nsd_citation.md)
  : Citation for data read from the New Zealand National Soils Database

## WoSIS stratified WRB benchmark (v0.9.73)

ISRIC WoSIS bundled cache, 130 profiles balanced across 26 WRB Reference
Soil Groups (5 per RSG). The first WRB benchmark with profile depth
(analog of Redape but for WRB), pulled via RSG-filtered GraphQL queries.

- [`load_wosis_stratified_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_wosis_stratified_sample.md)
  : Load the bundled WoSIS stratified RSG-balanced sample (v0.9.73)
- [`read_wosis_profiles_graphql()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_wosis_profiles_graphql.md)
  : Query WoSIS profiles live from ISRIC
- [`read_wosis_layers_graphql()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_wosis_layers_graphql.md)
  : Read one WoSIS profile's layers live from ISRIC
- [`wosis_profile_to_pedon()`](https://hugomachadorodrigues.github.io/soilKey/reference/wosis_profile_to_pedon.md)
  : Turn one WoSIS profile into a PedonRecord, with its horizons
- [`wosis_citation()`](https://hugomachadorodrigues.github.io/soilKey/reference/wosis_citation.md)
  : Citation for data read from WoSIS-latest

## ISRIC World Soil Reference Collection (ISIS, v0.9.308)

Profiles of ISRIC’s World Soil Reference Collection read live from the
ISIS GraphQL service, translated to soilKey pedons with ISRIC’s own WRB
and USDA names, and compared with soilKey’s.

- [`read_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/read_isis.md)
  : Read profiles of the ISRIC World Soil Reference Collection (ISIS)
- [`isis_profile_to_pedon()`](https://hugomachadorodrigues.github.io/soilKey/reference/isis_profile_to_pedon.md)
  : Turn one ISIS profile into a PedonRecord
- [`isis_citation()`](https://hugomachadorodrigues.github.io/soilKey/reference/isis_citation.md)
  : Citation for data read from ISIS
- [`benchmark_isis()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_isis.md)
  : Compare soilKey with ISRIC's names for ISIS profiles

## USDA Soil Taxonomy \<-\> WRB cross-walk (v0.9.74)

KSSL/NCSS Lab Data Mart benchmark via IUSS WRB 2022 Annex 6 USDA
Order/Suborder -\> WRB RSG correlation. Provides the richest WRB
benchmark to date (CEC 65%, Ca/Mg/K/Na 40-56% vs WoSIS-stratified ~30%).

- [`usda_to_wrb_rsg()`](https://hugomachadorodrigues.github.io/soilKey/reference/usda_to_wrb_rsg.md)
  : USDA Soil Taxonomy \<-\> WRB Reference Soil Group correlation table
- [`annotate_wrb_from_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/annotate_wrb_from_usda.md)
  : Annotate KSSL/NASIS pedons with a derived WRB Reference Soil Group
- [`benchmark_wrb_vs_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_wrb_vs_usda.md)
  : Benchmark soilKey WRB predictions against a USDA-derived ground
  truth
- [`load_kssl_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_sample.md)
  : Load the bundled KSSL/NCSS lab-data sample (v0.9.74)

## KSSL + NASIS morphological-enriched sample (v0.9.75)

Joins KSSL lab gpkg with NASIS Morphological sqlite – adds Munsell
colours, structure, clay films, slickensides (Munsell 0% -\> 89.6% vs
lab-only).

- [`load_kssl_nasis_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_kssl_nasis_sample.md)
  : Load the bundled KSSL + NASIS morphological-enriched sample
  (v0.9.75)

## Africa Soil Profiles (AfSP) WRB benchmark (v0.9.77)

ISRIC AfSP v1.2 (Leenaars et al. 2014) – 18,533 georeferenced African
profiles, ~7000 with WRB 2006 RSG. Loader + bundled 120-pedon stratified
sample (5 per RSG x 24 RSGs). Achieves 28% Order accuracy with strong
Cambisol/Histosol (100%) and Ferralsol/Solonetz (80%) recall.

- [`load_afsp_pedons()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_afsp_pedons.md)
  : Load Africa Soil Profiles (AfSP) v1.2 as PedonRecord objects
- [`load_afsp_sample()`](https://hugomachadorodrigues.github.io/soilKey/reference/load_afsp_sample.md)
  : Load the bundled AfSP stratified sample (v0.9.77)
- [`benchmark_afsp()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_afsp.md)
  : Benchmark soilKey WRB predictions against AfSP ground truth
- [`wrb06_code_to_rsg()`](https://hugomachadorodrigues.github.io/soilKey/reference/wrb06_code_to_rsg.md)
  : WRB 2006 RSG code -\> 2022 RSG name
- [`translate_wrb_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md)
  : Translate a WRB label of an older edition into WRB 2022

## LUCAS Soil 2018 (v0.9.49 – v0.9.50)

- [`benchmark_lucas_2018()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_lucas_2018.md)
  : Run the LUCAS Soil 2018 / ESDB WRB benchmark
- [`attach_lucas_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/attach_lucas_spectra.md)
  : Attach LUCAS 2018 Vis-NIR spectra to a list of PedonRecord objects

## Unified benchmark and robustness (v0.9.61)

- [`benchmark_unified()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_unified.md)
  : Unified cross-dataset benchmark across SiBCS / WRB / USDA
- [`run_all_benchmarks()`](https://hugomachadorodrigues.github.io/soilKey/reference/run_all_benchmarks.md)
  : Run the full soilKey benchmark suite and (optionally) write a report
- [`benchmark_performance()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_performance.md)
  : Run the soilKey performance benchmark
- [`batch_robustness()`](https://hugomachadorodrigues.github.io/soilKey/reference/batch_robustness.md)
  : Batch robustness across many pedons
- [`classification_robustness()`](https://hugomachadorodrigues.github.io/soilKey/reference/classification_robustness.md)
  : Robustness of classification under input perturbation
- [`classify_with_uncertainty()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_with_uncertainty.md)
  : Posterior distribution over classification outcomes
- [`get_perturbation_scale()`](https://hugomachadorodrigues.github.io/soilKey/reference/get_perturbation_scale.md)
  : Monte-Carlo perturbation scale for an evidence grade

## OSSL spectra: PLS training and prediction

Build PLS regressors from OSSL Vis-NIR/SWIR spectra and predict lab
properties / Munsell / XYZ / generic targets.

- [`train_pls_from_ossl()`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
  : Train pre-trained PLSR models from an OSSL library
- [`predict_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_from_spectra.md)
  : Predict soil properties from spectra
- [`predict_lab_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_lab_from_spectra.md)
  : Predict CIE Lab from Vis-NIR reflectance spectra
- [`predict_munsell_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_munsell_from_spectra.md)
  : Predict Munsell hue / value / chroma from Vis-NIR reflectance
  spectra
- [`predict_xyz_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_xyz_from_spectra.md)
  : Predict CIE XYZ tristimulus values from Vis-NIR reflectance spectra
- [`predict(`*`<soilKey_pls_model>`*`)`](https://hugomachadorodrigues.github.io/soilKey/reference/predict.soilKey_pls_model.md)
  : Predict from a soilKey_pls_model
- [`print(`*`<soilKey_pls_model>`*`)`](https://hugomachadorodrigues.github.io/soilKey/reference/print.soilKey_pls_model.md)
  : Print method for soilKey_pls_model
- [`fill_munsell_from_spectra()`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_munsell_from_spectra.md)
  : Fill missing Munsell colors on a PedonRecord from Vis-NIR spectra

## Spatial / database lookups

ESDB attributes, SoilGrids and MapBiomas-Solos pulls.

- [`available_esdb_attributes()`](https://hugomachadorodrigues.github.io/soilKey/reference/available_esdb_attributes.md)
  : List ESDB Raster Library attributes available at a given root
- [`lookup_esdb()`](https://hugomachadorodrigues.github.io/soilKey/reference/lookup_esdb.md)
  : Look up an ESDB raster value at WGS84 coordinates
- [`lookup_soilgrids()`](https://hugomachadorodrigues.github.io/soilKey/reference/lookup_soilgrids.md)
  : Look up a SoilGrids 250m soil property at WGS84 coordinates
- [`lookup_mapbiomas_solos()`](https://hugomachadorodrigues.github.io/soilKey/reference/lookup_mapbiomas_solos.md)
  : Look up a MapBiomas Solos raster value at WGS84 coordinates

## GlobalSoilMap depth harmonisation and aqp helpers

- [`GSM_DEPTHS`](https://hugomachadorodrigues.github.io/soilKey/reference/GSM_DEPTHS.md)
  : Default GlobalSoilMap depth intervals (cm)
- [`harmonize_to_gsm()`](https://hugomachadorodrigues.github.io/soilKey/reference/harmonize_to_gsm.md)
  : Harmonise pedons to GlobalSoilMap depth intervals
- [`pedon_to_spc()`](https://hugomachadorodrigues.github.io/soilKey/reference/pedon_to_spc.md)
  : Convert a soilKey PedonRecord to an aqp SoilProfileCollection
- [`pedon_json_schema()`](https://hugomachadorodrigues.github.io/soilKey/reference/pedon_json_schema.md)
  : JSON Schema for a soilKey PedonRecord
- [`texture_class_from_pct()`](https://hugomachadorodrigues.github.io/soilKey/reference/texture_class_from_pct.md)
  : NRCS texture-class shorthand from clay / silt / sand percent

## Internal – motor taxonômico

Os preditores atômicos do motor determinístico – qualifiers WRB
(`qual_*`), gates de Subgrupo/Grande-Grupo USDA (`*_usda`), atributos e
horizontes diagnósticos SiBCS (`carater_*`, `horizonte_*`), e os
dispatchers por Ordem. Continuam exportados e chamáveis, mas são
despachados por nome pela chave (`classify_*`); não fazem parte da API
pública curada.

- [`MockVLMProvider`](https://hugomachadorodrigues.github.io/soilKey/reference/MockVLMProvider.md)
  : Mock VLM provider for testing
- [`raw_mineral_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`weakly_developed_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`vertisols_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`sodic_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`andosols_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`podzolised_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`ferrallitic_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`sesquioxide_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`hydromorphic_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`isohumic_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`calcimagnesic_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  [`brunified_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_classes.md)
  : CPCS 1967 class gates (internal)
- [`deposit_origin_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`rock_near_surface_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`patterned_ground_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`yermic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`takyric_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`aeolian_sands_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ice_segregation_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`allophanic_weakly_developed_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`lithocalcic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`subdesert_grey_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`rounded_surface_structure_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`saturated_andosol_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`cryptorendzina_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`rendzina_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`carbonated_humic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`melanised_calcic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`gypseous_rendziniform_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`isohumic_om20_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`textural_b_leached_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`sod_podzolic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`podzol_ashy_a2_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`podzolic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ochre_podzolic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`crypto_podzolic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`boreal_podzol_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`alpine_podzol_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`molken_podzol_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`tropical_groundwater_podzol_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ferruginous_leached_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ferruginous_impoverished_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`fersiallitic_calcium_reserve_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ferrallitic_humic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ferrallitic_impoverished_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ferrallitic_reworked_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`ferrallitic_rejuvenated_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`peat_fibre_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`humic_gley_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`iron_pan_hydromorphic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`calcium_redistribution_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`amphigley_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`gley_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`stagnogley_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`solodised_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  [`solonetz_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_groups.md)
  : CPCS 1967 group gates (internal)
- [`cold_desert_raw_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`hot_desert_raw_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`permafrost_weakly_developed_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`humic_weakly_developed_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`xeric_weakly_developed_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`vertisols_reduced_external_drainage_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`cold_country_andosols_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`gypseous_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`carbonated_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`isohumic_humid_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`isohumic_very_cold_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`isohumic_cool_rainy_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`isohumic_hot_rainy_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`brunified_tropical_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`brunified_boreal_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`brunified_continental_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`brunified_temperate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`podzolised_hydromorphic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`podzols_cold_climate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`podzolised_temperate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`ferruginous_tropical_soils_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`ferrallitic_weakly_desaturated_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`ferrallitic_moderately_desaturated_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`ferrallitic_strongly_desaturated_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`hydromorphic_organic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`hydromorphic_moderately_organic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  [`sodic_degraded_structure_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subclasses.md)
  : CPCS 1967 sub-class gates (internal)
- [`hydromorphic_signs_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`deep_hydromorphy_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`frost_form_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`humus_form_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`alpine_belt_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`salt_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`sodium_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`vertic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`slickensides_moderate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`self_mulching_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`calcareous_crust_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`carbonate_nodules_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`recalcified_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`rendzina_carbonate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`hard_rock_contact_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`solum_depth_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`a1_thickness_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`organic_matter_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`climate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`clay_index_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`b_colour_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`b_ph_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`allophane_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`tongues_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`reworked_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`weatherable_minerals_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`aeolian_addition_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`eluviated_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`indurated_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`concretions_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`saturated_poor_sand_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`humic_horizon_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`gibbsitic_dark_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`podzol_b_kind_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`no_b_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`podzolic_path_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`stagnogley_a2_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`podzol_gley_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`peat_trophic_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`anmoor_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`gley_depth_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`pseudogley_kind_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`amphigley_kind_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`solonchak_surface_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`acid_sulphate_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`solod_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`solonetz_structure_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  [`solonchak_solonetz_cpcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/cpcs1967_subgroups.md)
  : CPCS 1967 subgroup gates (internal)
- [`.BDSOLOS_COLUMN_PATTERNS`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-BDSOLOS_COLUMN_PATTERNS.md)
  : Canonical mapping from BDsolos column-name variants to soilKey
  schema
- [`.BDSOLOS_SITE_PATTERNS`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-BDSOLOS_SITE_PATTERNS.md)
  : Site-level columns (BDsolos full export). Mapped at the site, not
  horizon, level.
- [`.FEBR_TO_HORIZON_MAP`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-FEBR_TO_HORIZON_MAP.md)
  : Map FEBR layer-table columns to soilKey horizon attributes
- [`.GLEYIC_HUE_REGEX`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-GLEYIC_HUE_REGEX.md)
  : Gleyic Munsell hue patterns (WRB 2022, Ch 3.2.6 gleyic properties)
- [`.KST13_CACHE`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-KST13_CACHE.md)
  : Package-level cache for the parsed KST 13ed JSON files
- [`.REDAPE_API_BASE`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-REDAPE_API_BASE.md)
  : Embrapa Redape Dataverse API endpoint
- [`.REDAPE_GEOTAB_DOI`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-REDAPE_GEOTAB_DOI.md)
  : Default DOI for the Vaz et al. 2023 curated GeoTab dataset
- [`.SIBCS_LEGACY_ORDER_MAP`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SIBCS_LEGACY_ORDER_MAP.md)
  : Pre-2018 SiBCS Order names -\> SiBCS 5a edicao plural Title Case map
- [`.SIBCS_LEGACY_TWO_WORD_MAP`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SIBCS_LEGACY_TWO_WORD_MAP.md)
  : Old soil names that take two words to tell apart
- [`.SIBCS_ORDERS`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SIBCS_ORDERS.md)
  : The orders of SiBCS 5 (2018)
- [`.SMARTSOLOS_DRAINAGE_SCALE`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SMARTSOLOS_DRAINAGE_SCALE.md)
  : SmartSolos drainage class scale (DRENAGEM, 1-8)
- [`.SOILGRIDS_TO_HORIZON_MAP`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SOILGRIDS_TO_HORIZON_MAP.md)
  : Mapping of SoilGrids 250m property names to soilKey horizon columns
- [`.SOILKEY_LAZY_FETCH_CACHES`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SOILKEY_LAZY_FETCH_CACHES.md)
  : Caches managed by the v0.9.94 lazy-fetch system
- [`.SOILKEY_LAZY_FETCH_RELEASE`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-SOILKEY_LAZY_FETCH_RELEASE.md)
  : Versioned GitHub Release tag where the lazy-fetch caches are pinned
- [`.WRB_LV1_NAME_BY_CODE`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-WRB_LV1_NAME_BY_CODE.md)
  : WRB Reference Soil Group code-to-name table
- [`.sibcs_stated_order()`](https://hugomachadorodrigues.github.io/soilKey/reference/dot-sibcs_stated_order.md)
  : The order a SiBCS label states, when it is not the order of its name
- [`identify_horizons()`](https://hugomachadorodrigues.github.io/soilKey/reference/identify_horizons.md)
  : Identify the diagnostic horizons of a pedon
- [`has_horizon_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`starts_at_surface_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`surface_horizon_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`directly_over_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`below_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`only_horizons_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`rock_within_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`turbated_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`peat_body_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`surface_deposit_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`stratified_body_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`soil_horizon_within_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`floodplain_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`volcanic_ash_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  [`contaminated_x_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_divisions.md)
  : Trunks and divisions of the Russian soil classification (internal)
- [`type_formula_kidpr()`](https://hugomachadorodrigues.github.io/soilKey/reference/kidpr2008_types.md)
  : Types of the Russian soil classification (internal)
- [`match_horizon_sequence()`](https://hugomachadorodrigues.github.io/soilKey/reference/match_horizon_sequence.md)
  : Match a profile against a profile formula
- [`print(`*`<npdb_dry_colour_model>`*`)`](https://hugomachadorodrigues.github.io/soilKey/reference/print.npdb_dry_colour_model.md)
  : print method for npdb_dry_colour_model
- [`soilKey`](https://hugomachadorodrigues.github.io/soilKey/reference/soilKey-package.md)
  [`soilKey-package`](https://hugomachadorodrigues.github.io/soilKey/reference/soilKey-package.md)
  : soilKey: Soil Profile Classification under WRB 2022, USDA, SiBCS and
  23 Other Systems
