# Read a label of the Slovak soil classification (MKSP 2014 and 2000)

Reads a name or a code of the Morphogenetic Soil Classification System
of Slovakia (*Morfogeneticky klasifikacny system pod Slovenska*, MKSP)
and gives the class (group, type, subtype, mandatory variety) of the
edition in force, MKSP 2014 (SPS, 2nd revised edition), with the WRB
names proposed for it. The criteria of MKSP 2014 are not in hand, so
soilKey has no key and no `classify_` function for it: it reads labels,
as
[`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md)
and the WRB edition reader do.

## Usage

``` r
translate_sk_mksp_label(
  label,
  edition = c("2014", "2000", "unknown"),
  pedon = NULL
)
```

## Arguments

- label:

  Character vector of names or codes. If missing and `pedon` is given,
  the site column `reference_sk_mksp` of each pedon is read.

- edition:

  Edition of the labels: `"2014"` (default), `"2000"` or `"unknown"`
  (read as 2014, then as 2000; flagged `edition_not_given`); one value
  or one per label. With `pedon` and no `edition`, the site column
  `reference_sk_mksp_edition` is used when set.

- pedon:

  Optional
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  (one label) or list of them, one per label.

## Value

A data frame, one row per label: `label`, `edition`, `status` (`"read"`,
`"read_2000"`, `"subtype_not_in_2014"`, `"ambiguous"`, `"not_read"`),
`level` (`"group"`, `"type"`, `"subtype"`), `class_id`, `group_sk`,
`type_sk`, `subtype_sk`, `variety_sk`, `code_2000`, `new_in_2014`,
`page_sf2017`, `correspondence_level`, `wrb2015` (the proposals as
printed), `wrb2022_names` (the WRB 2022 names of the alternatives, ";
"), `wrb2022_rsg` (their groups), `wrb2022_rsg_candidates` (every 2022
group the old names can stand for), `n_alternatives`,
`correspondence_source`, `flags` and `notes`. With `pedon` also
`soilkey_wrb2022` and `compatible_wrb2022`. The attribute
`"correspondence"` holds, for each label, the rows of the correspondence
table used (one per WRB alternative, with its condition, page and
conversion notes).

## Details

**Classes**: the 14 groups, 24 types, their subtypes and the "mandatory
(one) variety" of MKSP 2014 as listed by Saksa and Fulajtar (2017, Table
1, pp. 65-71). A name is written as in Slovak: the type, then the
subtype and the variety (`"Kambizem modalna nasytena"`), with or without
diacritics; the gender ending of a subtype does not matter; a subtype
written before the type, as ordinary Slovak does
(`"hnedozemna cernozem"`), is read too, flagged `word_order`. A group
may be named alone (`"kambickych"`).

**MKSP 2000** (`edition = "2000"`): names and codes of the previous
edition (Saly et al. 2000, sections 5.1-5.2, pp. 31-37) are read and
mapped to the 2014 class of the same name. A 2000 subtype that the 2014
list no longer has (the rubified subtypes, Kambizem podzolova, three
Cernozem subtypes, Antrozem modalna and prekryvna) gets no invented
target: it is read to its type, status `"subtype_not_in_2014"`. The 2000
group of anthropic soils, split in 2014, gives both 2014 groups, status
`"ambiguous"`. Varieties and forms of 2000 are not mapped.

**Codes**: two letters for the type (`"KM"`; the C-caron of Cernozem and
Ciernica may be written C, `"CM"`) and one letter for the subtype, case
sensitive (`"PGg"` is not `"PGG"`). Only the MKSP 2000 codes are in hand
(SF 2017 prints none): a code is always read with the 2000 list, flagged
`code_read_as_2000` when the edition is 2014. The three types new in
2014 (Umbrizem, Hortizem, Technozem) and the new subtypes have no code.
Letters after the subtype (variety, form or a combined subtype) and the
substrate and texture after a space or "/" are not read, with a note.

**Correspondence**: the WRB 2015 names of Saksa and Fulajtar (2017), a
paper by two authors of the Slovak soil institute, not the official
table of MKSP 2014, which the 2014 book itself holds (p. 56); the
authors say it gives only the most representative analogies (p. 64).
Names printed as alternatives ("Arenosol/Regosol") are kept as
alternatives, each with the condition the prose gives (pp. 57-64); two
candidates named in the prose only (Fluvizem: Calcisols, Regosols;
Pararendzina: Cambisols) are flagged `prose`. Each name is converted to
WRB 2022 with the edition correspondence of soilKey 0.9.501 (as
`translate_wrb_label(..., from = "2015")`), stored in the table. The
correspondence comes from the deepest level read that has a proposal:
the variety, else the subtype, else the type, else the group (a "-" in
the table means the authors found no WRB equivalent).

With `pedon`, the profile is classified in WRB 2022 and
`compatible_wrb2022` says whether its group is among the candidates;
with no candidate or no group from the key the answer is `"not tested"`,
never `"not compatible"`.

Since v0.9.508 (decisions of 2026-12-09).

## References

Saksa, M., Fulajtar, E. (2017). Porovnanie Morfogenetickeho
klasifikacneho systemu pod Slovenska (2014) a Svetovej referencnej bazy
pre podne zdroje (2015). *Vedecke prace VUPOP* 39: 53-73.

Saly, R. et al. (2000). *Morfogeneticky klasifikacny system pod
Slovenska. Bazalna referencna taxonomia.* VUPOP, Bratislava.

## See also

[`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md);
the tables and their sources in
`system.file("extdata", "sk_mksp", "README.md", package = "soilKey")`.

## Examples

``` r
x <- translate_sk_mksp_label(c("Kambizem modalna", "Pseudoglej", "Umbrizem"))
x[, c("label", "status", "level", "type_sk", "wrb2022_rsg")]
#>              label status   level    type_sk
#> 1 Kambizem modalna   read subtype   Kambizem
#> 2       Pseudoglej   read    type Pseudoglej
#> 3         Umbrizem   read    type   Umbrizem
#>                                  wrb2022_rsg
#> 1                                  Cambisols
#> 2 Planosols; Stagnosols; Retisols; Cambisols
#> 3                         Umbrisols; Podzols
# an MKSP 2000 code and a 2000 subtype the 2014 list no longer has
translate_sk_mksp_label(c("KMg", "KMr"), edition = "2000")[, c("status", "class_id")]
#>                status               class_id
#> 1           read_2000 kambizem.pseudoglejova
#> 2 subtype_not_in_2014               kambizem
# the alternatives and their conditions
y <- translate_sk_mksp_label("Regozem modalna")
attr(y, "correspondence")[[1]][, c("wrb2015", "wrb2022_name", "condition")]
#>              wrb2015      wrb2022_name
#> 26 Arenosol (Ochric) Arenosol (Ochric)
#> 27  Regosol (Ochric)  Regosol (Ochric)
#>                                                                      condition
#> 26 Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)
#> 27 Arenosol with sand or loamy sand texture, otherwise Regosol (SF 2017 p. 58)
```
