# Read a label of the genetic soil classification of China (GB/T 17296)

Reads a code or a Chinese name of the genetic soil classification of
China as fixed by the national standard GB/T 17296-2009 (*Classification
and codes for Chinese soil*) and gives the class at all six levels
(order, suborder, great group, subgroup, family, soil species). The
standard defines no class (no horizon, property or threshold): it is a
code table, not a key, so soilKey has no `classify_` function for it. It
reads its labels, as
[`translate_wrb_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md)
reads those of the older WRB editions.

## Usage

``` r
translate_cn_genetic_label(
  label,
  edition = c("2009", "2000", "unknown"),
  level = NULL,
  pedon = NULL
)
```

## Arguments

- label:

  Character vector of codes or Chinese names. If missing and `pedon` is
  given, the site columns `reference_cn_genetic_code` or
  `reference_cn_genetic` of each pedon are read.

- edition:

  Edition of the labels: `"2009"` (default), `"2000"`, or `"unknown"`
  (labels of 1998 or of the survey volumes: names read as 2009 ones,
  flagged `edition_not_given`); one value or one per label. With `pedon`
  and no `edition`, the site column `reference_cn_genetic_edition` is
  used when set.

- level:

  Optional level of the labels (`"order"`, `"suborder"`,
  `"great_group"`, `"subgroup"`, `"family"`, `"species"`), to resolve a
  name used at two levels.

- pedon:

  Optional
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  (one label) or list of them, one per label.

## Value

A data frame, one row per label: `label`, `edition`, `status` (`"read"`,
`"read_variant"`, `"read_alias"`, `"ambiguous"`, `"user_extension"`,
`"deleted_in_2009"`, `"code_cancelled"`, `"not_read"`), `code` (the 2009
code, candidates separated by "; "), `level`, `name_zh`, `name_en`,
`page` (printed page of the standard), `n_candidates`, `ambiguous`, then
for each level `<level>_code`, `<level>_zh` and, to the subgroup,
`<level>_en`; `wrb2022_candidates`, `wrb2022_default`,
`cst2001_candidates`, `cst2001_default`, `correspondence_source`
(`"none yet"` until filled), `name_hints`, `flags` and `notes`. With
`pedon` also `soilkey_cst2001`, `soilkey_wrb2022`, `compatible_cst2001`
and `compatible_wrb2022`. The attribute `"candidates"` holds, for each
label, the data frame of its candidates with their full lineage.

## Details

**Codes** (pp. 1-2): a letter A to M (no I) for the order and one digit
each for suborder, great group and subgroup, two for family and soil
species (`"L1111111"`). A code may be cut at any level (`"L111"`, read
to the subgroup). Digit 0 marks a class not subdivided (`"K20"`, flag
`not_subdivided`); a species code ending in 99 is the "other" catch-all
of its family, read even where the standard prints none. A species code
after the listed ones is a user extension (p. II, 3.3.3): it is read to
its family, status `"user_extension"`. A code whose family is not in the
standard is not read. Codes of the 2000 edition are read through Annex A
(`edition = "2000"`): a species moved to another great group, subgroup
or family gets its 2009 code; a class deleted in 2009, or a code
cancelled because the class was subdivided, gets no target, only the
classes above it (status `"deleted_in_2009"` or `"code_cancelled"`).

**Names**: the Chinese name at any level, in simplified characters, as
Table 1 prints it; full-width letters, digits and brackets and spaces
are normalised. Names of the 2000 edition renamed in 2009 (Annex A
Tables A.11, A.12) are read and flagged `name_2000`. Spelling variants
are read only from an explicit list (`variants.csv`: traditional
characters, the great group `G21` written without its bracket), status
`"read_variant"`; there is no generic tolerance of misspellings. A name
used at two levels (a homonym, such as the subgroup C112 and the soil
species C2111411) gives every candidate, status `"ambiguous"`, unless
`level` is given; the lineage columns are then filled only where the
candidates agree, the candidates being in the attribute `"candidates"`.
The code C2131122, printed twice in the standard (p. 30), gives both
species, flagged `duplicate_code`.

**Second Survey names**: an old county-level name that the Third
National Soil Survey's norm for calibrating soil-type names maps to a
GB/T 17296-2009 name (its Tables 1 to 5, partial examples; e.g. the old
alpine meadow soil to the felty soils M11) is read through the table
`second_survey_aliases.csv`, status `"read_alias"`, flagged
`alias_third_survey`, the note naming the table and page. An alias whose
target depends on the profile or the region gives its candidates without
a default (status `"ambiguous"`); one assigned from the profile alone is
not read. With `level`, only old names of that level (in the old
classification) are read as aliases.

**English names** are given for orders, suborders and great groups
(working translations, to be replaced by those of a published source)
and for the subgroups composed from them (`"Typic red earths"`);
families and soil species keep their Chinese names, which are local
vernacular names.

**Correspondence**: the great group has columns for its WRB 2022 and CST
2001 candidates (`greatgroup_correspondence.csv`). They are empty until
a published source is in hand (Shi et al. 2010 for WRB; a CST
cross-reference table): no candidate is guessed. `name_hints` names what
the subgroup name itself says (salinity, gleying, a bleached horizon
...), inferred from the name. With `pedon`, the profile is classified in
CST 2001 and WRB 2022 and `compatible_cst2001` and `compatible_wrb2022`
say whether the result is among the candidates; with no candidate, or a
result the key leaves undecided, the answer is `"not tested"`, never
`"not compatible"`.

Since v0.9.507 (decisions of 2026-12-09).

## See also

[`translate_wrb_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md),
[`classify_cst2001`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_cst2001.md);
the tables and their sources in
`system.file("extdata", "cn_genetic", "README.md", package = "soilKey")`.

## Examples

``` r
x <- translate_cn_genetic_label(c("L1111111", "L111", "K20", "A11"))
x[, c("label", "status", "level", "name_zh", "great_group_en", "subgroup_en")]
#>      label status       level    name_zh great_group_en
#> 1 L1111111   read     species   黄松土田    Paddy soils
#> 2     L111   read    subgroup 潴育水稻土    Paddy soils
#> 3      K20   read great_group       碱土     Solonetzes
#> 4      A11   read great_group     砖红壤       Latosols
#>                   subgroup_en
#> 1 Waterloggogenic paddy soils
#> 2 Waterloggogenic paddy soils
#> 3                        <NA>
#> 4                        <NA>
# a homonym: the subgroup C112 and the soil species C2111411
h <- translate_cn_genetic_label("\u8910\u7ea2\u571f")
h[, c("status", "code", "n_candidates")]
#>      status           code n_candidates
#> 1 ambiguous C112; C2111411            2
attr(h, "candidates")[[1]][, c("code", "level", "great_group_zh")]
#>       code    level great_group_zh
#> 1     C112 subgroup         燥红土
#> 2 C2111411  species           褐土
# a 2000 code moved to another great group in 2009 (Annex A, Table A.8)
translate_cn_genetic_label("H2121519", edition = "2000")[, c("code", "notes")]
#>       code
#> 1 G1311316
#>                                                                         notes
#> 1 2000 code H2121519 (砂泥基) is G1311316 in 2009 (Annex A Table A.8, p. 119)
```
