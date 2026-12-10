# Slovak soil classification MKSP: label tables (soilKey 0.9.508)

These tables let `translate_sk_mksp_label()` read the names and codes of the
Morphogenetic Soil Classification System of Slovakia (Morfogenetický
klasifikačný systém pôd Slovenska, MKSP). The edition in force is

> SPS (Societas pedologica slovaca) (2014). *Morfogenetický klasifikačný
> systém pôd Slovenska. Bazálna referenčná taxonómia.* 2nd revised edition.
> NPPC-VÚPOP, Bratislava. ISBN 978-80-8163-005-7.

Its book is not in hand, so soilKey has no key for MKSP 2014 (decision of
Hugo Rodrigues, 2026-12-09): it reads labels. The tables record facts
(names, codes, pages, the WRB names proposed for each class) and short
paraphrases of the conditions the sources give; no text is copied.

## Sources

| Short name | Text |
|---|---|
| SF 2017 | Saksa M., Fulajtár E. (2017). Porovnanie Morfogenetického klasifikačného systému pôd Slovenska (2014) a Svetovej referenčnej bázy pre pôdne zdroje (2015). *Vedecké práce VÚPOP* 39: 53-73. Table 1 (pp. 65-71) lists the groups, types, subtypes and mandatory variety of MKSP 2014 with proposed WRB 2015 names; the prose (pp. 57-64) gives conditions. |
| MKSP 2000 | Šály R., Bedrna Z., Bublinec E., Čurlík J., Fulajtár E., Gregor J., Hanes J., Juráni B., Kukla J., Račko J., Sobocká J., Šurina B. (2000). *Morfogenetický klasifikačný systém pôd Slovenska. Bazálna referenčná taxonómia.* VÚPOP, Bratislava. ISBN 80-85361-70-1. Sections 5.1 (pp. 31-32, groups) and 5.2 (pp. 33-37, systematic list with codes). |
| WRB tables | soilKey 0.9.501, `inst/extdata/wrb_correspondence/` (branch feat/wrb-correspondence-0501, commit 41b21647d): the WRB 2015 names are converted to WRB 2022 as `translate_wrb_label(..., from = "2015")` does. |

SF 2017 is a paper by two authors of the Slovak soil institute. It is not
the official comparison table, which the 2014 book itself contains (SF 2017
p. 56), and the authors say it gives only the most representative analogies
(p. 64). Its WRB names are therefore kept as candidates with their source.

Pages are printed pages (for MKSP 2000 the printed page is the PDF page).

## Files

Comma separated, UTF-8, header row. Built by `data-raw/sk_mksp_tables.py`
(hand transcription) and `data-raw/sk_mksp_wrb2022.R` (WRB 2022 columns).

### mksp2014.csv (246 rows)

One row per class of MKSP 2014 as listed by SF 2017 Table 1: 14 groups, 24
types, 141 subtypes and 67 mandatory varieties (the variety rows belong to
their type; each type lists its own: nasýtená, nenasýtená, karbonátová,
dystrická).

| Column | Content |
|---|---|
| `class_id` | `G01`..`G14` for groups (table order); the type name without diacritics (`kambizem`); type + subtype (`kambizem.modalna`); type + `.v.` + variety |
| `level` | group, type, subtype, variety |
| `group_no`, `group_sk`, `type_sk`, `subtype_sk`, `variety_sk` | names as printed in Table 1 |
| `code_2000`, `type_code_2000` | the MKSP 2000 code of the class of the same name (pp. 33-37); empty for the classes new in 2014. SF 2017 gives no codes |
| `new_in_2014` | the class has no namesake in MKSP 2000 |
| `page_sf2017`, `page_mksp2000` | pages |
| `flags`, `note` | `no_code`, `mandatory_variety`, `name_variant` (the group printed "hygromorfných" in Table 1, "hydromorfných" in MKSP 2000 and SF 2017 p. 63) |

New in 2014: the groups vertických, umbrických, organických, kultivačných
and technogénnych; the types Umbrizem, Hortizem and Technozem; 37 subtypes.

### mksp2014_wrb.csv (330 rows)

One row per class and WRB 2015 alternative: 306 names, 24 classes with no
proposal (printed "–"), 3 candidates from the prose.

| Column | Content |
|---|---|
| `class_id`, `alt_no` | the class and the alternative (0: no proposal) |
| `source` | `sf2017_table1` or `sf2017_prose` (Fluvizem: Calcisol, Regosol, p. 58; Pararendzina: Cambisol, p. 59) |
| `page`, `wrb2015_printed` | the cell as printed |
| `wrb2015` | the alternative as read (alternatives separated by "/" or written on separate lines become one row each) |
| `read_note` | how it was read: misprints "Hyperskeltic" (p. 65) and "Dytric" (p. 68); "(Bathycalcic)" read with the Phaeozem as the prose of p. 60 says; bracketed qualifiers printed inside a name read as supplementary |
| `condition` | what decides between alternatives, paraphrased from the prose with its page |
| `wrb2022_name`, `wrb2022_rsg`, `wrb2022_rsg_candidates` | the default WRB 2022 name, its Reference Soil Group, and every 2022 group the 2015 name can stand for (from the 0.9.501 tables) |
| `wrb2022_ambiguous`, `wrb2022_inferred`, `wrb2022_unresolved`, `wrb2022_notes` | the flags and notes of the conversion (e.g. Fulvic and Melanic have no 2022 reading; Somerirendzic and Bathycalcic are not in the 2022 lists of their groups) |

### mksp2000.csv (147 rows)

One row per class of MKSP 2000 (10 groups A-J, 21 types, 116 subtypes) with
its code and its 2014 reading.

| Column | Content |
|---|---|
| `code_2000` | group letter, type code (LI, RM, ..., ČM, ČA, ...) or type code + subtype letter (case sensitive: g pseudoglejová, G glejová) |
| `level`, `group_letter`, `group_sk`, `type_no`, `type_sk`, `subtype_sk`, `page` | as printed in sections 5.1-5.2 |
| `target_2014`, `candidates_2014` | the 2014 `class_id` (empty when there is none) and the classes the label is read to |
| `change` | `same`, `same_name` (same name in the same type), `renamed` (groups E and F, whose single type continues), `moved_group` (Smonica, Organozem, Kultizem, Antrozem), `split` (groups C, H and J), `subtype_not_in_2014` |
| `basis`, `note` | the texts that support the reading |

The 12 subtypes of 2000 that are not in the 2014 list (rubifikovaný in six
types, Kambizem podzolová, Černozem luvizemná, kambizemná and čiernicová,
Antrozem modálna and prekryvná) get no 2014 target; they are read to their
type. Same name is taken for same class: the 2014 criteria cannot be
compared. The text layer of the MKSP 2000 PDF drops š, ž and ť; every name
was checked against an OCR of the page images (macOS Vision).
