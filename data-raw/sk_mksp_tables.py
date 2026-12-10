# -*- coding: utf-8 -*-
"""Build the tables of inst/extdata/sk_mksp/ (soilKey 0.9.508).

Transcription, by hand, of:

* SF 2017: Saksa M., Fulajtar E. (2017). Porovnanie Morfogenetickeho
  klasifikacneho systemu pod Slovenska (2014) a Svetovej referencnej bazy pre
  podne zdroje (2015). Vedecke prace VUPOP 39: 53-73. Table 1 (pp. 65-71):
  groups, types, subtypes and the mandatory variety of MKSP 2014 with the
  WRB 2015 names the authors propose; the prose (pp. 57-64) gives the
  conditions of some alternatives. Names are facts; conditions are
  paraphrased.
* MKSP 2000: Saly R. et al. (2000). Morfogeneticky klasifikacny system pod
  Slovenska. Bazalna referencna taxonomia. VUPOP, Bratislava. Section 5.1
  (pp. 31-32, groups) and 5.2 (pp. 33-37, systematic list with the codes of
  types and subtypes). Its text layer drops s-caron, z-caron and t-caron;
  every name below was checked against an OCR of the page images (macOS
  Vision, 2026-12-09).

Writes mksp2014.csv, mksp2014_wrb.csv (hand columns; the WRB 2022 columns
are filled by data-raw/sk_mksp_wrb2022.R) and mksp2000.csv.
Run from the package root:  python3 data-raw/sk_mksp_tables.py
"""
import csv
import os
import unicodedata

OUT = os.path.join("inst", "extdata", "sk_mksp")


def ascii_key(s):
    s = unicodedata.normalize("NFKD", s)
    return "".join(c for c in s if not unicodedata.combining(c)).lower().replace(" ", "_").replace("–", "-")


# ---------------------------------------------------------------------------
# MKSP 2014 after SF 2017 Table 1. Each type: (type, code_2000, page,
# wrb_type_printed, [type alternatives], [subtypes], [varieties]).
# Subtype: (name, code_2000 or "", wrb_printed, [alternatives] or None,
# condition, read_note). None = the printed text is the only alternative;
# [] = printed "-", no proposal.
# ---------------------------------------------------------------------------
P57 = "SF 2017 p. 57"

GROUPS = [
    # (no, name as printed in Table 1, wrb printed, alternatives, page)
    (1, "iniciálnych", "Leptosols, Arenosols, Regosols, Fluvisols",
     ["Leptosols", "Arenosols", "Regosols", "Fluvisols"], 65),
    (2, "rendzinových", "Leptosols", ["Leptosols"], 66),
    (3, "molických", "Chernozems, Phaeozems, Kastanozems",
     ["Chernozems", "Phaeozems", "Kastanozems"], 66),
    (4, "vertických", "Vertisols", ["Vertisols"], 67),
    (5, "umbrických", "Umbrisols", ["Umbrisols"], 67),
    (6, "ilimerických", "Luvisols", ["Luvisols"], 68),
    (7, "kambických", "Cambisols", ["Cambisols"], 68),
    (8, "andických", "Andosols", ["Andosols"], 68),
    (9, "podzolových", "Podzols", ["Podzols"], 69),
    (10, "hygromorfných", "Planosols, Stagnosols, Gleysols",
     ["Planosols", "Stagnosols", "Gleysols"], 69),
    (11, "organických", "Histosols", ["Histosols"], 70),
    (12, "salinických", "Solonchaks, Solonetzs", ["Solonchaks", "Solonetz"], 70),
    (13, "kultivačných", "Anthrosols", ["Anthrosols"], 70),
    (14, "technogénnych", "Technosols", ["Technosols"], 71),
]

C_CHERNIC = "Chernic if the horizon meets the chernic criteria, Mollic if it meets only the mollic ones (SF 2017 p. 60, p. 61)"
C_DOLO = "Dolomitic or Calcaric by the carbonate of the material (dolomite or calcite)"

TYPES = {
    1: [
        ("Litozem", "LI", 65, "Lithic Leptosol", ["Lithic Leptosol"],
         [("modálna", "m", "Nudilithic/Lithic Leptosol", ["Nudilithic Leptosol", "Lithic Leptosol"],
           "Nudilithic if continuous rock is at the surface, Lithic if it starts within 10 cm (SF 2017 p. 57)", ""),
          ("organogénna", "o", "Histic Lithic Leptosol", None, "", "")],
         [("nasýtená", "Eutric Lithic Leptosol", None), ("nenasýtená", "Dystric Lithic Leptosol", None),
          ("karbonátová", "Calcaric Lithic Leptosol", None)]),
        ("Ranker", "RN", 65, "Skeletic Leptosol, Skeletic Leptic Podzol",
         ["Skeletic Leptosol", "Skeletic Leptic Podzol"],
         [("modálny", "m", "Hyperskeltic/Skeletic Leptosol", ["Hyperskeletic Leptosol", "Skeletic Leptosol"],
           "Hyperskeletic if fine earth is less than 20 %, Skeletic with 40 % or more coarse fragments (SF 2017 pp. 57-58)",
           "'Hyperskeltic' printed, read as Hyperskeletic (misprint)"),
          ("umbrizemný", "", "Umbric Skeletic Leptosol", None, "", ""),
          ("kambizemný", "k", "Cambic Skeletic Leptosol", None, "", ""),
          ("andozemný", "n", "Skeletic Leptosol (Andic)", None, "", ""),
          ("podzolový", "p", "Skeletic Leptic Podzol", None, "", ""),
          ("organogénny", "o", "Histic Skeletic Leptosol", None, "", ""),
          ("kultizemný", "a", "Skeletic Leptosol (Aric)", None, "", "")],
         [("nasýtená", "Eutric Skeletic Leptosol", None), ("nenasýtená", "Dystric Skeletic Leptosol", None)]),
        ("Regozem", "RM", 65, "Arenosol/Regosol", ["Arenosol", "Regosol"],
         [("modálna", "m", "Arenosol/Regosol (Ochric)", ["Arenosol (Ochric)", "Regosol (Ochric)"],
           "Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)", ""),
          ("umbrizemná", "", "Umbrisol (Arenic)", None, "", ""),
          ("podzolová", "p", "Dystric Arenosol/Regosol", ["Dystric Arenosol", "Dystric Regosol"],
           "Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)", ""),
          ("pseudoglejová", "g", "Stagnic Regosol/Arenosol (Stagnic)", ["Stagnic Regosol", "Arenosol (Stagnic)"],
           "Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)",
           "Stagnic printed before Regosol and in brackets after Arenosol"),
          ("glejová", "G", "Endogleyic Arenosol/Regosol", ["Endogleyic Arenosol", "Endogleyic Regosol"],
           "Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)", ""),
          ("kultizemná", "a", "Arenosol/Regosol (Aric)", ["Arenosol (Aric)", "Regosol (Aric)"],
           "Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)", "")],
         [("nasýtená", "Eutric Arenosol/Regosol", ["Eutric Arenosol", "Eutric Regosol"]),
          ("nenasýtená", "Dystric Arenosol/Regosol", ["Dystric Arenosol", "Dystric Regosol"]),
          ("karbonátová", "Calcaric Arenosol/Regosol", ["Calcaric Arenosol", "Calcaric Regosol"])]),
        ("Fluvizem", "FM", 65, "Fluvisol, Fluvic Solonchak, Solonetz (Fluvic)",
         ["Fluvisol", "Fluvic Solonchak", "Solonetz (Fluvic)"],
         [("modálna", "m", "Fluvisol (Ochric)", None, "", ""),
          ("glejová", "G", "Gleyic Fluvisol", None, "", ""),
          ("slanisková", "s", "Fluvic Solonchak", None, "", ""),
          ("slancová", "c", "Solonetz (Fluvic)", None, "", ""),
          ("kultizemná", "a", "Fluvisol (Aric)", None, "", "")],
         [("nasýtená", "Eutric Fluvisol", None), ("nenasýtená", "Dystric Fluvisol", None),
          ("karbonátová", "Calcaric Fluvisol", None)]),
    ],
    2: [
        ("Rendzina", "RA", 66, "Rendzic Skeletic Leptosol, Umbric Leptosol",
         ["Rendzic Skeletic Leptosol", "Umbric Leptosol"],
         [("modálna", "m", "Rendzic Skeletic Leptosol", None, "", ""),
          ("litozemná", "q", "Somerirendzic Nudilithic/Lithic Leptosol",
           ["Somerirendzic Nudilithic Leptosol", "Somerirendzic Lithic Leptosol"],
           "Nudilithic if continuous rock is at the surface, Lithic if it starts within 10 cm (SF 2017 pp. 57, 59)", ""),
          ("sutinová", "j", "Rendzic Hyperskeletic/Skeletic Leptosol",
           ["Rendzic Hyperskeletic Leptosol", "Rendzic Skeletic Leptosol"],
           "Hyperskeletic if fine earth is less than 20 %, Skeletic with 40 % or more coarse fragments (SF 2017 p. 58)", ""),
          ("umbrizemná", "", "Umbric Leptosol", None, "", ""),
          ("kambizemná", "k", "Cambic Rendzic Leptosol", None, "", ""),
          ("organogénna", "o", "Rendzic Histic Leptosol", None, "", ""),
          ("kultizemná", "a", "Rendzic Leptosol (Aric)", None, "", "")],
         [("nasýtená", "Eutric Rendzic Leptosol", None), ("nenasýtená", "Dystric Rendzic Leptosol", None),
          ("karbonátová", "Dolomitic/Calcaric Rendzic Leptosol",
           ["Dolomitic Rendzic Leptosol", "Calcaric Rendzic Leptosol"])]),
        ("Pararendzina", "PR", 66, "Rendzic Leptosol/Leptosol (Ochric), Umbric Leptosol",
         ["Rendzic Leptosol", "Leptosol (Ochric)", "Umbric Leptosol"],
         [("modálna", "m", "Rendzic Leptosol/Leptosol (Ochric)", ["Rendzic Leptosol", "Leptosol (Ochric)"],
           "Rendzic Leptosol with a mollic horizon, Leptosol (Ochric) with only an ochric A horizon (SF 2017 p. 59)", ""),
          ("umbrizemná", "", "Umbric Leptosol", None, "", ""),
          ("kambizemná", "k", "Calcaric Leptic Cambisol", None, "", ""),
          ("pseudoglejová", "g", "Rendzic Leptosol (Stagnic)", None, "", ""),
          ("kultizemná", "a", "Rendzic Leptosol (Aric)", None, "", "")],
         [("nasýtená", "Eutric Rendzic Leptosol", None), ("nenasýtená", "Dystric Rendzic Leptosol", None),
          ("karbonátová", "Dolomitic/Calcaric Rendzic Leptosol",
           ["Dolomitic Rendzic Leptosol", "Calcaric Rendzic Leptosol"])]),
    ],
    3: [
        ("Černozem", "ČM", 66, "Chernozem, Phaeozem, Chernic/Mollic Solonchak, Chernic/Mollic Solonetz",
         ["Chernozem", "Phaeozem", "Chernic Solonchak", "Mollic Solonchak", "Chernic Solonetz", "Mollic Solonetz"],
         [("modálna", "m", "Haplic Chernozem Haplic Phaeozem (Bathycalcic) Haplic Kastanozem [1]",
           ["Haplic Chernozem", "Haplic Phaeozem (Bathycalcic)", "Haplic Kastanozem"],
           "Chernozem with a chernic horizon and secondary carbonates within 50 cm; Phaeozem (Bathycalcic) when the secondary carbonates are deeper than 100 cm; Kastanozem when the horizon meets only the mollic criteria (footnote 1, SF 2017 p. 66; prose p. 60)",
           "three names on separate lines; '(Bathycalcic)' read with the Phaeozem, as the prose of p. 60 says"),
          ("hnedozemná", "h", "Luvic Phaeozem", None, "", ""),
          ("slanisková", "s", "Chernic/Mollic Solonchak", ["Chernic Solonchak", "Mollic Solonchak"], C_CHERNIC, ""),
          ("slancová", "", "Chernozem (Sodic) Chernic/Mollic Solonetz",
           ["Chernozem (Sodic)", "Chernic Solonetz", "Mollic Solonetz"], C_CHERNIC, "two names on separate lines"),
          ("kultizemná", "a", "Chernozem (Aric)", None, "", "")],
         [("nasýtená", "–", []), ("nenasýtená", "–", []), ("karbonátová", "Calcic Chernozem", None)]),
    ],
}

TYPES[3].append(
    ("Čiernica", "ČA", 67, "Fluvic Gleyic Chernozem, Chernic/Mollic Gleysol, Histic Gleysol, Fluvic Mollic Gleyic Solonchak",
     ["Fluvic Gleyic Chernozem", "Chernic Gleysol", "Mollic Gleysol", "Histic Gleysol", "Fluvic Mollic Gleyic Solonchak"],
     [("modálna", "m", "Fluvic Gleyic Chernozem", None,
       "with a chernic horizon and secondary carbonates within 50 cm (SF 2017 p. 61)", ""),
      ("černozemná", "b", "Fluvic Gleyic Chernozem", None, "", ""),
      ("glejová", "G", "Fluvic Gleyic Chernozem Chernic/Mollic Gleysol",
       ["Fluvic Gleyic Chernozem", "Chernic Gleysol", "Mollic Gleysol"],
       "Gleysol when gleyic properties occur in a layer 25 cm or more thick starting within 40 cm; " + C_CHERNIC,
       "two names on separate lines"),
      ("organozemná", "t", "Histic Gleysol Fluvic Gleyic Chernozem (Hyperhumic)",
       ["Histic Gleysol", "Fluvic Gleyic Chernozem (Hyperhumic)"],
       "Histic Gleysol under the conditions of the glejova subtype (SF 2017 p. 61)", "two names on separate lines"),
      ("slanisková", "s", "Fluvic Mollic Gleyic Solonchak", None, "", ""),
      ("slancová", "c", "Fluvic Gleyic Chernozem (Sodic)", None, "", ""),
      ("kultizemná", "a", "Fluvic Gleyic Chernozem (Aric)", None, "", "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", []), ("karbonátová", "Fluvic Calcic Gleyic Chernozem", None)]))

TYPES[4] = [
    ("Smonica", "SA", 67, "Vertisol", ["Vertisol"],
     [("modálna", "m", "Haplic Vertisol (Chernic/Mollic)", ["Haplic Vertisol (Chernic)", "Haplic Vertisol (Mollic)"], C_CHERNIC, ""),
      ("pseudoglejová", "g", "Vertisol (Chernic/Mollic, Stagnic)", ["Vertisol (Chernic, Stagnic)", "Vertisol (Mollic, Stagnic)"], C_CHERNIC, ""),
      ("kultizemná", "a", "Vertisol (Aric, Chernic/Mollic)", ["Vertisol (Aric, Chernic)", "Vertisol (Aric, Mollic)"], C_CHERNIC, "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", []),
      ("karbonátová", "Calcic Vertisol (Chernic/Mollic)", ["Calcic Vertisol (Chernic)", "Calcic Vertisol (Mollic)"])]),
]
TYPES[5] = [
    ("Umbrizem", "", 67, "Umbrisol, Podzol", ["Umbrisol", "Podzol"],
     [("modálna", "", "Haplic Umbrisol", None, "", ""),
      ("rendzinová", "", "Leptic (Skeletic) Umbrisol", ["Leptic Umbrisol (Skeletic)"], "",
       "'(Skeletic)' printed between the qualifier and the group; read as a supplementary qualifier"),
      ("pararendzinová", "", "Leptic Umbrisol", None, "", ""),
      ("kambizemná", "", "Cambic/Brunic Umbrisol", ["Cambic Umbrisol", "Brunic Umbrisol"],
       "Cambic with a cambic horizon starting within 50 cm; Brunic with a cambic-like layer of coarser texture (SF 2017 p. 62)", ""),
      ("podzolová", "", "Umbric Podzol", None, "", ""),
      ("glejová", "", "Gleyic Umbrisol", None, "", ""),
      ("kultizemná", "", "Umbrisol (Aric)", None, "", "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", []), ("dystrická", "–", [])]),
]
TYPES[6] = [
    ("Hnedozem", "HM", 68, "Luvisol, Alisol", ["Luvisol", "Alisol"],
     [("modálna", "m", "Haplic Luvisol (Ochric)", None, "", ""),
      ("luvizemná", "l", "Albic Luvisol", None, "", ""),
      ("pseudoglejová", "g", "Stagnic Luvisol", None, "", ""),
      ("kultizemná", "a", "Luvisol (Aric)", None, "", "")],
     [("nasýtená", "Haplic Luvisol", None),
      ("nenasýtená", "Haplic Alisol (Ochric)", None)]),
    ("Luvizem", "LM", 68, "Luvisol, Alisol", ["Luvisol", "Alisol"],
     [("modálna", "m", "Albic Luvisol (Ochric)", None, "", ""),
      ("podzolová", "p", "Albic Luvisol (Epidystric)", None, "", ""),
      ("pseudoglejová", "g", "Albic Stagnic Fragic Luvisol", None, "", ""),
      ("kultizemná", "a", "Albic Luvisol (Aric)", None, "", "")],
     [("nasýtená", "Albic Luvisol", None),
      ("nenasýtená", "Albic Alisol (Ochric)", None)]),
]
TYPES[7] = [
    ("Kambizem", "KM", 68, "Cambisol, Umbrisol, Luvisol", ["Cambisol", "Umbrisol", "Luvisol"],
     [("modálna", "m", "Haplic Cambisol", None, "", ""),
      ("sutinová", "", "Skeletic Leptic Cambisol", None, "", ""),
      ("rendzinová", "v", "Dolomitic/Calcaric (Chromic) Leptic Cambisol",
       ["Dolomitic Leptic Cambisol (Chromic)", "Calcaric Leptic Cambisol (Chromic)"], C_DOLO,
       "'(Chromic)' printed between the qualifiers and the group; read as a supplementary qualifier"),
      ("pararendzinová", "i", "Dolomitic/Calcaric Leptic Cambisol",
       ["Dolomitic Leptic Cambisol", "Calcaric Leptic Cambisol"], C_DOLO, ""),
      ("umbrizemná", "", "Cambic/Brunic Umbrisol", ["Cambic Umbrisol", "Brunic Umbrisol"],
       "Cambic with a cambic horizon starting within 50 cm; Brunic with a cambic-like layer of coarser texture (SF 2017 p. 62)", ""),
      ("luvizemná", "l", "Leptic Luvisol", None, "", ""),
      ("andozemná", "n", "Vitric/Andic Cambisol", ["Vitric Cambisol", "Andic Cambisol"],
       "Vitric with vitric properties, Andic with andic properties (SF 2017 p. 62)", ""),
      ("pseudoglejová", "g", "Stagnic Cambisol", None, "", ""),
      ("glejová", "G", "Gleyic Cambisol", None, "", ""),
      ("kultizemná", "a", "Cambisol (Aric)", None, "", "")],
     [("nasýtená", "Eutric Cambisol", None),
      ("nenasýtená", "Dytric Cambisol", ["Dystric Cambisol"]),
      ("dystrická", "Dytric Cambisol", ["Dystric Cambisol"])]),
]
TYPES[8] = [
    ("Andozem", "AM", 68, "Andosol", ["Andosol"],
     [("modálna", "m", "Haplic Andosol (Fulvic/Melanic)", ["Haplic Andosol (Fulvic)", "Haplic Andosol (Melanic)"],
       "Fulvic or Melanic by the A horizon (fulvic or melanic, SF 2017 p. 62)", ""),
      ("rankrová", "u", "Skeletic Andosol", None, "", ""),
      ("umbrizemná", "", "Umbric Andosol", None, "", ""),
      ("kultizemná", "a", "Andosol (Aric)", None, "", "")],
     [("nasýtená", "Eutric Andosol", None), ("nenasýtená", "Dystric Andosol", None)]),
]
TYPES[9] = [
    ("Podzol", "PZ", 69, "Podzol", ["Podzol"],
     [("modálny", "m", "Albic Podzol", None, "", ""),
      ("umbrizemný", "", "Umbric Albic Podzol", None, "", ""),
      ("kambizemný", "k", "Entic Podzol", None, "", ""),
      ("humusovo–železitý", "z", "Albic Rustic Podzol", None, "", ""),
      ("glejový", "G", "Gleyic Albic Podzol", None, "", ""),
      ("organozemný", "t", "Histic Albic Podzol", None, "", ""),
      ("kultizemný", "a", "Albic Podzol (Aric)", None, "", "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", [])]),
]
C_PG = ("Planosol with an abrupt textural difference within 100 cm and a stagnic layer of 5 cm or more next to it; "
        "Stagnosol with a stagnic layer 50 cm or more thick starting within 25 cm; Retisol with an argic horizon "
        "within 100 cm and retic properties at its top (SF 2017 p. 63)")
TYPES[10] = [
    ("Pseudoglej", "PG", 69, "Planosol, Stagnosol, Retisol, Cambisol", ["Planosol", "Stagnosol", "Retisol", "Cambisol"],
     [("modálny", "m", "Fragic Planosol/Fragic Stagnosol/Fragic Retisol",
       ["Fragic Planosol", "Fragic Stagnosol", "Fragic Retisol"], C_PG, ""),
      ("umbrizemný", "", "Umbric Fragic Planosol/Stagnosol", ["Umbric Fragic Planosol", "Umbric Fragic Stagnosol"], C_PG, ""),
      ("luvizemný", "l", "Luvic Albic Fragic Planosol/Stagnosol",
       ["Luvic Albic Fragic Planosol", "Luvic Albic Fragic Stagnosol"], C_PG, ""),
      ("kambizemný", "", "Stagnic Fragic Cambisol", None, "", ""),
      ("glejový", "G", "Gleyic Fragic Planosol/Stagnosol", ["Gleyic Fragic Planosol", "Gleyic Fragic Stagnosol"], C_PG, ""),
      ("stagnoglejový", "x", "Fragic Stagnosol", None, "", ""),
      ("organozemný", "t", "Histic Fragic Planosol/Stagnosol", ["Histic Fragic Planosol", "Histic Fragic Stagnosol"], C_PG, ""),
      ("kultizemný", "a", "Fragic Planosol/Stagnosol (Aric)", ["Fragic Planosol (Aric)", "Fragic Stagnosol (Aric)"], C_PG, "")],
     [("nasýtená", "Eutric Fragic Planosol/Stagnosol", ["Eutric Fragic Planosol", "Eutric Fragic Stagnosol"]),
      ("nenasýtená", "Dystric Fragic Planosol/Stagnosol", ["Dystric Fragic Planosol", "Dystric Fragic Stagnosol"]),
      ("karbonátová", "Calcaric Fragic Planosol/Stagnosol", ["Calcaric Fragic Planosol", "Calcaric Fragic Stagnosol"])]),
    ("Glej", "GL", 69, "Gleysol", ["Gleysol"],
     [("modálny", "m", "Gleysol", None, "", ""),
      ("umbrizemný", "", "Umbric Gleysol", None, "", ""),
      ("močiarový", "y", "Folic Gleysol (Humic)", None, "", ""),
      ("organozemný", "t", "Histic Gleysol (Humic)", None, "", ""),
      ("kultizemný", "a", "Gleysol (Aric)", None, "", "")],
     [("nasýtená", "Eutric Gleysol", None), ("nenasýtená", "Dystric Gleysol", None),
      ("karbonátová", "Calcaric Gleysol", None)]),
]
TYPES[11] = [
    ("Organozem", "OM", 70, "Histosol, Planosol, Gleysol", ["Histosol", "Planosol", "Gleysol"],
     [("modálna", "m", "Histosol", None, "", ""),
      ("litozemná", "q", "Leptic Histosol", None, "", ""),
      ("pseudoglejová", "", "Histic Planosol", None, "", ""),
      ("glejová", "G", "Folic/Histic Gleysol", ["Folic Gleysol", "Histic Gleysol"], "", ""),
      ("slatinná", "e", "Folic Histosol", None, "", ""),
      ("kultizemná", "a", "–", [], "", "")],
     [("nasýtená", "Eutric Histosol", None), ("nenasýtená", "Dystric Histosol", None)]),
]
TYPES[12] = [
    ("Slanisko", "SK", 70, "Solonchak", ["Solonchak"],
     [("modálne", "m", "Haplic Solonchak", None, "", ""),
      ("čiernicové", "č", "Mollic Solonchak", None, "", ""),
      ("glejové", "G", "Gleyic Solonchak", None, "", ""),
      ("slancové", "c", "Sodic Solonchak", None, "", ""),
      ("kultizemné", "a", "–", [], "", "")],
     [("nasýtená", "–", []), ("karbonátová", "Calcic Solonchak", None)]),
    ("Slanec", "SC", 70, "Solonetz", ["Solonetz"],
     [("modálny", "m", "Haplic Solonetz", None, "", ""),
      ("fluvizemný", "f", "Solonetz (Fluvic)", None, "", ""),
      ("čiernicový", "č", "Mollic Solonetz", None, "", ""),
      ("soloďový", "d", "Salic Solonetz", None, "", ""),
      ("kultizemný", "a", "–", [], "", "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", []), ("karbonátová", "Calcic Solonetz", None)]),
]
TYPES[13] = [
    ("Kultizem", "KT", 70, "Anthrosol", ["Anthrosol"],
     [("modálna", "m", "Anthrosol", None, "", ""),
      ("regozemná", "", "Anthrosol (Arenic/Clayic/Loamic/Siltic)",
       ["Anthrosol (Arenic)", "Anthrosol (Clayic)", "Anthrosol (Loamic)", "Anthrosol (Siltic)"],
       "by the texture of the material", ""),
      ("fluvizemná", "", "Anthrosol (Fluvic)", None, "", ""),
      ("černozemná", "b", "Anthrosol", None, "", ""),
      ("čiernicová", "č", "Anthrosol", None, "", ""),
      ("hnedozemná", "h", "Anthrosol (Luvic)", None, "", ""),
      ("luvizemná", "l", "Anthrosol (Luvic)", None, "", ""),
      ("kambizemná", "k", "Anthrosol (Dystric)", None, "", ""),
      ("pseudoglejová", "g", "Anthrosol (Stagnic)", None, "", ""),
      ("glejová", "G", "Anthrosol (Gleyic)", None, "", ""),
      ("slanisková", "s", "Anthrosol (Salic)", None, "", ""),
      ("slancová", "c", "Anthrosol (Sodic)", None, "", "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", []), ("karbonátová", "Anthrosol (Calcaric)", None)]),
    ("Hortizem", "", 71, "Anthrosol", ["Anthrosol"],
     [("modálna", "", "Hortic Anthrosol", None, "", ""),
      ("fluvizemná", "", "Hortic Anthrosol (Fluvic)", None, "", ""),
      ("černozemná", "", "Hortic Anthrosol", None, "", ""),
      ("čiernicová", "", "Hortic Anthrosol", None, "", ""),
      ("hnedozemná", "", "Hortic Anthrosol (Luvic)", None, "", ""),
      ("luvizemná", "", "Hortic Anthrosol (Luvic)", None, "", ""),
      ("kambizemná", "", "Hortic Anthrosol (Dystric)", None, "", ""),
      ("pseudoglejová", "", "Hortic Anthrosol (Stagnic)", None, "", ""),
      ("glejová", "", "Hortic Anthrosol (Gleyic)", None, "", "")],
     [("nasýtená", "–", []), ("nenasýtená", "–", []), ("karbonátová", "Hortic Anthrosol (Calcaric)", None)]),
]
C_REK = ("Transportic for displaced material without artefacts, Technic with more than 10 % artefacts "
         "(SF 2017 p. 64, for both Antrozem and Technozem)")
TYPES[14] = [
    ("Antrozem", "AN", 71, "Regosol", ["Regosol"],
     [("iniciálna", "ä", "Regosol", None, "", ""),
      ("pseudoglejová", "", "Stagnic Regosol", None, "", ""),
      ("glejová", "", "Gleyic Regosol", None, "", ""),
      ("rekultivačná", "ô", "Regosol (Transportic)", None, C_REK, "")],
     [("dystrická", "Dystric Regosol", None), ("nasýtená", "Eutric Regosol", None),
      ("nenasýtená", "Dystric Regosol", None), ("karbonátová", "Calcaric Regosol", None)]),
    ("Technozem", "", 71, "Technosol", ["Technosol"],
     [("iniciálna", "", "Technosol", None, "", ""),
      ("pseudoglejová", "", "Technosol (Stagnic)", None, "", ""),
      ("glejová", "", "Technosol (Gleyic)", None, "", ""),
      ("rekultivačná", "", "Technosol (Technic)", None, C_REK, "")],
     [("dystrická", "–", []), ("nasýtená", "–", []), ("nenasýtená", "–", []),
      ("karbonátová", "Technosol (Calcaric)", None)]),
]

# Candidates the prose adds to those of the table (type level).
PROSE = {
    "fluvizem": [("Calcisol", "many Slovak Fluvizems lack the WRB fluvic material and key out as Calcisols when they hold secondary carbonates (SF 2017 p. 58)", 58),
                 ("Regosol", "many Slovak Fluvizems lack the WRB fluvic material and key out as Regosols without secondary carbonates (SF 2017 p. 58)", 58)],
    "pararendzina": [("Cambisol", "Pararendzinas mainly on silicate rocks belong to the Cambisols (SF 2017 p. 59)", 59)],
}

# ---------------------------------------------------------------------------
# MKSP 2000, sections 5.1-5.2 (pp. 31-37). Group letter, name, page;
# types: (no, name, code, page, [(subtype, letter)]).
# ---------------------------------------------------------------------------
G2000 = [
    ("A", "iniciálnych", 31, [(1, "Litozem", "LI", 33, [("modálna", "m"), ("organogénna", "o")]),
                              (2, "Regozem", "RM", 33, [("modálna", "m"), ("kultizemná", "a"), ("podzolová", "p"), ("pseudoglejová", "g"), ("glejová", "G")]),
                              (3, "Fluvizem", "FM", 33, [("modálna", "m"), ("kultizemná", "a"), ("glejová", "G"), ("slanisková", "s"), ("slancová", "c")]),
                              (4, "Ranker", "RN", 33, [("modálny", "m"), ("kultizemný", "a"), ("organogénny", "o"), ("kambizemný", "k"), ("andozemný", "n"), ("podzolový", "p")])]),
    ("B", "rendzinových", 31, [(5, "Rendzina", "RA", 34, [("modálna", "m"), ("kultizemná", "a"), ("organogénna", "o"), ("litozemná", "q"), ("kambizemná", "k"), ("sutinová", "j"), ("rubifikovaná", "r")]),
                               (6, "Pararendzina", "PR", 34, [("modálna", "m"), ("kultizemná", "a"), ("kambizemná", "k"), ("pseudoglejová", "g"), ("rubifikovaná", "r")])]),
    ("C", "molických", 31, [(7, "Smonica", "SA", 34, [("modálna", "m"), ("kultizemná", "a"), ("pseudoglejová", "g")]),
                            (8, "Černozem", "ČM", 34, [("modálna", "m"), ("kultizemná", "a"), ("hnedozemná", "h"), ("luvizemná", "l"), ("kambizemná", "k"), ("čiernicová", "č"), ("slanisková", "s")]),
                            (9, "Čiernica", "ČA", 34, [("modálna", "m"), ("kultizemná", "a"), ("černozemná", "b"), ("glejová", "G"), ("organozemná", "t"), ("slancová", "c"), ("slanisková", "s")])]),
    ("D", "ilimerických", 31, [(10, "Hnedozem", "HM", 35, [("modálna", "m"), ("kultizemná", "a"), ("luvizemná", "l"), ("pseudoglejová", "g"), ("rubifikovaná", "r")]),
                               (11, "Luvizem", "LM", 35, [("modálna", "m"), ("kultizemná", "a"), ("podzolová", "p"), ("pseudoglejová", "g"), ("rubifikovaná", "r")])]),
    ("E", "hnedých", 31, [(12, "Kambizem", "KM", 35, [("modálna", "m"), ("kultizemná", "a"), ("rendzinová", "v"), ("pararendzinová", "i"), ("podzolová", "p"), ("andozemná", "n"), ("luvizemná", "l"), ("pseudoglejová", "g"), ("glejová", "G"), ("rubifikovaná", "r")])]),
    ("F", "andozemných", 32, [(13, "Andozem", "AM", 35, [("modálna", "m"), ("kultizemná", "a"), ("rankrová", "u")])]),
    ("G", "podzolových", 32, [(14, "Podzol", "PZ", 35, [("modálny", "m"), ("kultizemný", "a"), ("kambizemný", "k"), ("glejový", "G"), ("organozemný", "t"), ("humusovo-železitý", "z")])]),
    ("H", "hydromorfných", 32, [(15, "Pseudoglej", "PG", 36, [("modálny", "m"), ("kultizemný", "a"), ("luvizemný", "l"), ("stagnoglejový", "x"), ("glejový", "G"), ("organozemný", "t"), ("rubifikovaný", "r")]),
                                (16, "Glej", "GL", 36, [("modálny", "m"), ("kultizemný", "a"), ("močiarový", "y"), ("organozemný", "t")]),
                                (17, "Organozem", "OM", 36, [("modálna", "m"), ("slatinná", "e"), ("kultizemná", "a"), ("litozemná", "q"), ("glejová", "G")])]),
    ("I", "salinických", 32, [(18, "Slanisko", "SK", 36, [("modálne", "m"), ("kultizemné", "a"), ("slancové", "c"), ("glejové", "G"), ("čiernicové", "č")]),
                              (19, "Slanec", "SC", 36, [("modálny", "m"), ("kultizemný", "a"), ("soloďový", "d"), ("fluvizemný", "f"), ("čiernicový", "č")])]),
    ("J", "antropických", 32, [(20, "Kultizem", "KT", 37, [("modálna", "m"), ("černozemná", "b"), ("čiernicová", "č"), ("hnedozemná", "h"), ("luvizemná", "l"), ("kambizemná", "k"), ("pseudoglejová", "g"), ("glejová", "G"), ("slanisková", "s"), ("slancová", "c")]),
                               (21, "Antrozem", "AN", 37, [("modálna", "m"), ("iniciálna", "ä"), ("rekultivačná", "ô"), ("prekryvná", "w")])]),
]


def stem(s):
    """Subtype name without its gender ending (modalna/modalny/modalne)."""
    k = ascii_key(s).replace("humusovo-", "humusovo_")
    return k[:-1] if k[-1] in "aye" else k


def main():
    os.makedirs(OUT, exist_ok=True)
    cls, wrb = [], []
    type_index = {}
    # the 2000 letters, to check the hand-entered ones of the 2014 list
    stem_index = {}
    pages00 = {ascii_key(t[1]): t[3] for g in G2000 for t in g[3]}
    letters00 = {(ascii_key(t[1]), stem(sn)): l for g in G2000 for t in g[3] for (sn, l) in t[4]}

    def add_wrb(cid, src, page, printed, alts, cond="", note=""):
        if alts is None:
            alts = [printed]
        if not alts:
            wrb.append(dict(class_id=cid, alt_no=0, source=src, page=page, wrb2015_printed=printed,
                            wrb2015="", read_note="no WRB 2015 name proposed (printed '-')", condition=cond))
            return
        for i, a in enumerate(alts, 1):
            wrb.append(dict(class_id=cid, alt_no=i, source=src, page=page, wrb2015_printed=printed,
                            wrb2015=a, read_note=note if (note or len(alts) == 1) else
                            ("alternatives separated by '/' or line breaks, one row each" if printed != a else ""),
                            condition=cond))

    for no, gname, gw, galts, gpage in GROUPS:
        gid = "G%02d" % no
        flags = "name_variant:hydromorfných" if no == 10 else ""
        note = ("Table 1 prints 'hygromorfných'; the 2000 edition and the heading of SF 2017 p. 63 say 'hydromorfných'; both are read"
                if no == 10 else "")
        cls.append(dict(class_id=gid, level="group", group_no=no, group_sk=gname, type_sk="", subtype_sk="",
                        variety_sk="", code_2000="", type_code_2000="", new_in_2014=str(no in (4, 5, 11, 13, 14)).upper(),
                        page_sf2017=gpage, page_mksp2000="", flags=flags, note=note))
        add_wrb(gid, "sf2017_table1", gpage, gw, galts, note="" if len(galts) == 1 else "groups listed by the table, one row each")
        for (tname, tcode, tpage, tw, talts, subs, vars_) in TYPES[no]:
            tid = ascii_key(tname)
            type_index[tid] = (gid, tname)
            cls.append(dict(class_id=tid, level="type", group_no=no, group_sk=gname, type_sk=tname, subtype_sk="",
                            variety_sk="", code_2000=tcode, type_code_2000=tcode,
                            new_in_2014=str(tcode == "").upper(), page_sf2017=tpage,
                            page_mksp2000=pages00.get(tid, ""),
                            flags="" if tcode else "no_code", note=""))
            add_wrb(tid, "sf2017_table1", tpage, tw, talts,
                    note="" if len(talts) == 1 else "names listed by the table, one row each")
            for (pn, pcond, ppage) in PROSE.get(tid, []):
                wrb.append(dict(class_id=tid, alt_no=len([w for w in wrb if w["class_id"] == tid]) + 1,
                                source="sf2017_prose", page=ppage, wrb2015_printed="", wrb2015=pn,
                                read_note="candidate named in the prose, not in Table 1", condition=pcond))
            for (sname, letter, sw, salts, cond, rnote) in subs:
                sid = tid + "." + ascii_key(sname)
                stem_index[(tid, stem(sname))] = sid
                assert letters00.get((tid, stem(sname)), "") == letter, (sid, letter)
                cls.append(dict(class_id=sid, level="subtype", group_no=no, group_sk=gname, type_sk=tname,
                                subtype_sk=sname, variety_sk="", code_2000=(tcode + letter) if (tcode and letter) else "",
                                type_code_2000=tcode, new_in_2014=str(letter == "").upper(), page_sf2017=tpage,
                                page_mksp2000=pages00.get(tid, "") if letter else "",
                                flags="" if letter else "no_code", note=""))
                add_wrb(sid, "sf2017_table1", tpage, sw, salts, cond, rnote)
            for (vname, vw, valts) in vars_:
                vid = tid + ".v." + ascii_key(vname)
                cls.append(dict(class_id=vid, level="variety", group_no=no, group_sk=gname, type_sk=tname,
                                subtype_sk="", variety_sk=vname, code_2000="", type_code_2000=tcode,
                                new_in_2014="", page_sf2017=tpage, page_mksp2000="",
                                flags="mandatory_variety;no_code", note=""))
                rn = "'Dytric' printed, read as Dystric (misprint)" if vw.startswith("Dytric") else ""
                add_wrb(vid, "sf2017_table1", tpage, vw, valts, "", rn)
    # Kultizem and Hortizem pages: the Kultizem rows continue on p. 71
    for c in cls:
        if c["class_id"] in ("kultizem.v.nenasytena", "kultizem.v.karbonatova"):
            c["page_sf2017"] = 71
    for w in wrb:
        if w["class_id"] in ("kultizem.v.nenasytena", "kultizem.v.karbonatova"):
            w["page"] = 71

    # 2000 -> 2014
    rows00 = []
    gmap = {"A": ("G01", "same", ""), "B": ("G02", "same", ""),
            "C": ("G03", "split", "Smonica moved to the new group of vertic soils (G04)"),
            "D": ("G06", "same", ""), "E": ("G07", "renamed", "renamed kambických; its single type Kambizem continues"),
            "F": ("G08", "renamed", "renamed andických; its single type Andozem continues"),
            "G": ("G09", "same", ""),
            "H": ("G10", "split", "Organozem moved to the new group of organic soils (G11)"),
            "I": ("G12", "same", ""),
            "J": ("", "split", "split into kultivačných (G13: Kultizem, Hortizem) and technogénnych (G14: Antrozem, Technozem); no single 2014 group")}
    for (gl, gname, gpage, types) in G2000:
        tgt, ch, nt = gmap[gl]
        cand = "G13;G14" if gl == "J" else tgt
        rows00.append(dict(code_2000=gl, level="group", group_letter=gl, group_sk=gname, type_no="", type_sk="",
                           subtype_sk="", page=gpage, target_2014=tgt, candidates_2014=cand, change=ch,
                           basis="MKSP 2000 pp. 31-32; SF 2017 Table 1", note=nt))
        for (tno, tname, tcode, tpage, subs) in types:
            tid = ascii_key(tname)
            g14 = type_index[tid][0]
            moved = g14 != tgt
            rows00.append(dict(code_2000=tcode, level="type", group_letter=gl, group_sk=gname, type_no=tno,
                               type_sk=tname, subtype_sk="", page=tpage, target_2014=tid, candidates_2014=tid,
                               change="moved_group" if moved else "same_name",
                               basis="same type name in MKSP 2000 p. %d and SF 2017 Table 1" % tpage,
                               note=("now in group %s" % g14) if moved else ""))
            for (sname, letter) in subs:
                sid = stem_index.get((tid, stem(sname)))
                if sid:
                    rows00.append(dict(code_2000=tcode + letter, level="subtype", group_letter=gl, group_sk=gname,
                                       type_no=tno, type_sk=tname, subtype_sk=sname, page=tpage, target_2014=sid,
                                       candidates_2014=sid, change="same_name",
                                       basis="same subtype name in MKSP 2000 p. %d and SF 2017 Table 1" % tpage, note=""))
                else:
                    why = ("rubified subtypes are not in the 2014 list of SF 2017 Table 1" if stem(sname) == "rubifikovan"
                           else "not in the 2014 list of SF 2017 Table 1")
                    rows00.append(dict(code_2000=tcode + letter, level="subtype", group_letter=gl, group_sk=gname,
                                       type_no=tno, type_sk=tname, subtype_sk=sname, page=tpage, target_2014="",
                                       candidates_2014=tid, change="subtype_not_in_2014",
                                       basis="SF 2017 Table 1 (absence)", note=why + "; read to the type"))
    with open(os.path.join(OUT, "mksp2014.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(cls[0].keys()))
        w.writeheader(); w.writerows(cls)
    comp = ["wrb2022_name", "wrb2022_rsg", "wrb2022_rsg_candidates", "wrb2022_ambiguous", "wrb2022_inferred",
            "wrb2022_unresolved", "wrb2022_notes"]
    path = os.path.join(OUT, "mksp2014_wrb.csv")
    old = {}
    if os.path.exists(path):
        with open(path, encoding="utf-8") as f:
            for r in csv.DictReader(f):
                old[(r["class_id"], r["alt_no"], r["wrb2015"])] = r
    for r in wrb:
        o = old.get((r["class_id"], str(r["alt_no"]), r["wrb2015"]), {})
        for k in comp:
            r[k] = o.get(k, "")
    with open(path, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(wrb[0].keys()))
        w.writeheader(); w.writerows(wrb)
    with open(os.path.join(OUT, "mksp2000.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(rows00[0].keys()))
        w.writeheader(); w.writerows(rows00)
    print(len(cls), "classes 2014;", len(wrb), "WRB rows;", len(rows00), "rows 2000")
    for lv in ("group", "type", "subtype", "variety"):
        print(" ", lv, sum(1 for c in cls if c["level"] == lv))


if __name__ == "__main__":
    main()
