# WRB edition correspondence tables (soilKey 0.9.501)

These tables translate a soil name written in an older edition of the World
Reference Base for Soil Resources (WRB) into the WRB 2022 (4th edition) names
it can correspond to. They are not keys: a translated name says which 2022
classes an old label can stand for, and under what conditions, not which one
a given soil is. `translate_wrb_label()` reads them; with a profile it also
classifies the profile with `classify_wrb2022()` and says whether the result
is among the candidates.

Files are comma separated, ASCII, with a header row. Logical columns are
`TRUE` / `FALSE`.

## Sources

Built by comparing the texts of each pair of consecutive editions (their
change lists first, then the keys and definitions themselves):

| Edition | Text |
|---|---|
| 1998 | FAO/ISRIC/ISSS (1998). World Reference Base for Soil Resources. World Soil Resources Reports 84. FAO, Rome. |
| 2006 | IUSS Working Group WRB (2006). World Reference Base for Soil Resources 2006. World Soil Resources Reports 103. FAO, Rome. |
| 2007 | IUSS Working Group WRB (2007). World Reference Base for Soil Resources 2006, first update 2007. World Soil Resources Reports 103. FAO, Rome. |
| 2014 | IUSS Working Group WRB (2014). World Reference Base for Soil Resources 2014. World Soil Resources Reports 106. FAO, Rome. |
| 2015 | IUSS Working Group WRB (2015). World Reference Base for Soil Resources 2014, update 2015. World Soil Resources Reports 106. FAO, Rome. |
| 2022 | IUSS Working Group WRB (2022). World Reference Base for Soil Resources. International soil classification system for naming soils and creating legends for soil maps. 4th edition. IUSS, Vienna. |

Only facts and paraphrases are recorded; no definition is copied. The texts
themselves are not shipped.

**Page convention.** Pages are the page numbers of the PDF files of the
editions above (the PDF page, counted from the first page of the file, not
the number printed on the page; for the 2022 text the two coincide). In the
direct tables, `pages` lists the page of the class in each edition along the
path, e.g. `2006 p73 > 2007 p74 > 2014 p111 > 2015 p118 > 2022 p118`; `p-`
means the class has no page in that edition (removed).

Decisions taken by Hugo Rodrigues on 2026-12-09 (all recommendations of the
decision sheet accepted) and applied when the tables were built
(`data-raw/wrb_correspondence_build.py`):

1. Codes. Reference Soil Group codes are stable and always read (AB becomes
   RT with the conditions of item 2). A qualifier code is read only with the
   edition and only when it names a single qualifier in that edition;
   otherwise the label is ambiguous and the candidates are listed
   (`codes.csv`).
2. A class that splits keeps every target with its condition and a default
   (the target the text indicates; Retisols for Albeluvisols). The full old
   name resolves a split where it can (`resolvers.csv`: an Abruptic Stagnic
   Albeluvisol points to Planosols). A resolver changes only the default; the
   other candidates, the old group among them, stay listed. Stagnic alone
   does not resolve the Albeluvisols: the default stays Retisols and
   Stagnosols stay a candidate (Hugo, 2026-12-09; ISRIC named all 3 Stagnic
   Albeluvisols of ISIS Retisols in 2022).
3. No invented equivalents: Hyperochric, Hyperferric, Solodic (not Columnic)
   and Ecotoxic have no 2022 name; 1998 Dystric and Eutric (some part of
   20-100 cm) against 2006 (the major part) are not resolved without data.
4. Ombric and Rheic of 1998 are read with the 2006 meaning and flagged.
5. Misprints read as: 2006 Lixic CEC "24 or more" as less than 24; 2007
   Laxic "0.89" as 0.9; 2007 repeated qualifiers ignored; 2015 Oligeoeutric
   and Calcifractc as Oligoeutric and Calcifractic; 2022 Hypergypsic code jg
   and Pelocrustic code pq; 1998 Aricic = Aric, Hypogyspic = Hypogypsic,
   Petroferric = Petroplinthic, Thaptic = Thaptandic or Thaptovitric; 1998
   Hypoduric and Endoduric not resolved (`aliases.csv`).
6. A qualifier whose own text is unchanged but whose diagnostic changed is
   `same_name_changed_criteria`, with a note naming the diagnostic, as the
   Reference Soil Groups are.
7. AfSP "WRB06" labels are read as 2006 and go through the 2006-2007 step.
8. Targets inferred from the order of the keys and their exclusion lists
   (not stated by the texts) are candidates marked `inferred`. Two sets of
   2015-2022 rows were added after a check against the ISIS profiles that
   ISRIC named in an older edition and in 2022 (2026-12-09): every group
   keyed after the Plinthosols may become a Plinthosol (the 2022 Plinthosols
   take any plinthic, pisoplinthic or petroplinthic horizon starting
   <= 100 cm), and Ferralsols may become Acrisols, Lixisols, Alisols or
   Luvisols (the argic exception now tests delta pH instead of geric
   properties). These rows are flagged `inferred_from_isis`, apart from
   `inferred` (from the texts), and the Plinthic, Pisoplinthic and
   Petroplinthic resolvers of the groups other than the Cambisols rest on
   them. Because they were added after the check, the independent result of
   the check is the one before them: ISRIC's 2022 group among the candidates
   for 741 of 756 older labels (98.0 %); after them 754 (99.7 %), an
   in-sample figure.

## Files

`steps_rsg.csv`, `steps_qualifier.csv`: one row per (from, to) pair of a
step between consecutive editions (`step` = `1998-2006`, `2006-2007`,
`2007-2014`, `2014-2015`, `2015-2022`). Columns: `from_name`, `from_code`,
`to_name`, `to_code`, `relation`, `condition` (what decides the target, for
splits and moved parts), `from_page`, `to_page`, `note` (paraphrase),
`inferred` (the target comes from comparing the keys, not from a stated
change), `inferred_from_isis` (a row added after the ISIS check, item 8),
`flag` (`inferred_from_isis`, `misprint_read`, `undefined_name`, `meaning_read_as_2006`,
`unresolved_without_data`, `no_equivalent`).

`relation`: `same` (same name, criteria materially unchanged),
`same_name_changed_criteria`, `renamed`, `split` (one row per target),
`merged`, `moved_part` (part of the class goes to another class, the rest
stays), `removed` (no successor), `unresolved` (a name printed without a
definition), `new` (no old name). Specifier rows (Epi-, Endo-, Bathy-, ...)
are in the qualifier file.

`direct_rsg.csv`, `direct_qualifier.csv`: the steps composed into a direct
translation to WRB 2022 for each source edition (1998, 2006, 2007, 2014,
2015). One row per old name and 2022 candidate. Columns: `from_edition`,
`from_name`, `from_code` (`from_codes` lists every code the edition gives
the qualifier), `kind` (qualifier or specifier), `to_name` (empty: no 2022
name), `to_code`, `is_default`, `n_candidates`, `ambiguous` (more than one
candidate), `inferred` (a step of the path is inferred from the texts),
`inferred_from_isis` (a step of the path is a row added after the ISIS
check), `unresolved` (no
2022 name, an undefined old name, or a step that needs data), `flags`,
`path` (one letter per step: S same, C same name with changed criteria, R
renamed, X split, M merged, P moved part, D removed, U unresolved),
`conditions` (the conditions of the steps that are not identities, prefixed
by the step), `changed_criteria` (the steps where the name stays but its
criteria change), `pages`, `n_paths` (paths that reach the same target; the
row shows the default one, else the one with fewest inferred and non-identity
steps).

`resolvers.csv`: qualifiers of the old name that point to one 2022
candidate of the old Reference Soil Group (`edition`, `from_codes`,
`qualifiers` joined by `+` when all are needed, `to_code`, `basis`). When
several apply, the first 2022 group of the key wins.

`aliases.csv`: misprinted names of the texts and the names they are read as.

`codes.csv`: codes per edition (`level` rsg or qualifier), the names that
carry each code and whether the code is unique in that edition.
