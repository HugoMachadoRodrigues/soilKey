# Read a name of the Soviet soil classification of 1977

Reads a soil name of the classification of the USSR of 1977
(*Klassifikatsiya i diagnostika pochv SSSR*, Egorov et al. 1977) and
gives its type and genetic subtype, with the types of the Russian
classification of 2004/2008 that correspond to it. The 1977 system has
no key in soilKey (it is not in force); its names are read, as
[`translate_sk_mksp_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)
reads the Slovak ones.

## Usage

``` r
translate_ussr1977_label(label, pedon = NULL)
```

## Arguments

- label:

  Character vector of names (Russian, Cyrillic). If missing and `pedon`
  is given, the site column `reference_ussr1977` of each pedon is read.

- pedon:

  Optional
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  or list of them.

## Value

A data frame, one row per label: `label`, `status` (`"read"`,
`"read_synonym"`, `"read_2008"`, `"ambiguous"`, `"not_read"`), `level`
(`"group"`, `"type"`, `"subtype"`, `"type_2008"`), `group_1977`,
`type_1977`, `subtype_1977`, `page_1977`, `genus_1977`, `facies`, `use`,
`other_words`, `kidpr2008_types` (codes), `kidpr2008_extent` (each code
with the extent the table gives), `kidpr2008_names` (English) and
`kidpr2008_names_native`, `correspondence_level`, `flags` and `notes`.
The attribute `"correspondence"` holds, for each label, the rows of the
table of chapter 6 used.

## Details

**Classes**: the 72 types and 185 genetic subtypes of the book, as
printed (names and pages in
`system.file("rules", "ussr1977", "classes.yaml", package = "soilKey")`).
A name is written in Russian, the type and then the subtype
(`"chernozemy tipichnye"` in Cyrillic), or the subtype alone when the
book prints it so (`"dernovo-podzolistye"`). Case, the letter yo,
hyphens and the word "pochvy" do not matter; words in parentheses are
not read. The thermal facies words
(`"umerenno kholodnye promerzayushchie"`), the use words (`"osvoennye"`,
`"oroshaemye"`), the genera of the type and the terms of the appendices
(texture, stoniness, salinity, gypsum, carbonates) are read and
reported; other words are returned in `other_words`, not read.

**Other names**: a synonym the book prints (`"burozemy"` for the brown
forest soils) is read, status `"read_synonym"`; a name written with or
without a hyphen where the book writes it otherwise is flagged
`spelling_variant`; the floodplain soils of later maps (`"poimennye"`)
are read as the alluvial soils of 1977, soilKey's reading, flagged
`synonym_soilkey`. A name that is not of 1977 but is a type of the Field
Guide of 2008 (podzols, podburs, palevye soils of the 1988 map legend)
is read as that type, status `"read_2008"`.

**Correspondence**: the types of 2008 come from the correlation of
chapter 6 of the Field Guide of 2008 (pp. 139-161), which gives for each
type of 2004 the units of 1977 it stands for; it is read the other way
round: the rows that name the subtype, or the type when the subtype is
not named (`correspondence_level`), with the extent the table gives
(full, mostly, partly, approximately). A subtype the table writes short
inside its type (without some words of the type) is found, and a label
with a use word also takes the rows that name its unit in that use form
(since v0.9.520). The table covers the soils of Russia only: a type of
1977 of Central Asia, the Caucasus or the subtropics (sierozems, takyrs,
zheltozems, krasnozems, the irrigated soils) is read with no type of
2008. No WRB name is given: there is no published correlation of 1977 or
2008 with WRB in hand (Hugo, 2026-12-14).

Since v0.9.514 (decisions of 2026-12-14).

## References

Egorov, V. V., Fridland, V. M., Ivanova, E. N., Rozov, N. N., Nosin, V.
A., Friev, T. A. (1977). *Klassifikatsiya i diagnostika pochv SSSR*.
Kolos, Moscow.

Shishov, L. L., Tonkonogov, V. D., Lebedeva, I. I., Gerasimova, M. I.
(2008). *Polevoi opredelitel' pochv Rossii*. Pochvennyi institut im. V.
V. Dokuchaeva, Moscow. Chapter 6.

## See also

[`classify_kidpr2008()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_kidpr2008.md),
[`translate_sk_mksp_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md),
[`translate_cn_genetic_label()`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_cn_genetic_label.md).

## Examples

``` r
# typical chernozems; podzolic soils of the sod-podzolic subtype, with a
# facies and a use word; a sierozem (no type of 2008). Each label is
# written word by word to keep the lines short.
u <- function(...) paste0(...)
x <- translate_ussr1977_label(c(
  u("\u0447\u0435\u0440\u043d\u043e\u0437\u0435\u043c\u044b ",
    "\u0442\u0438\u043f\u0438\u0447\u043d\u044b\u0435"),
  u("\u0434\u0435\u0440\u043d\u043e\u0432\u043e-",
    "\u043f\u043e\u0434\u0437\u043e\u043b\u0438\u0441\u0442\u044b\u0435 ",
    "\u0443\u043c\u0435\u0440\u0435\u043d\u043d\u043e ",
    "\u0445\u043e\u043b\u043e\u0434\u043d\u044b\u0435 ",
    "\u043f\u0440\u043e\u043c\u0435\u0440\u0437\u0430\u044e\u0449\u0438\u0435 ",
    "\u043e\u0441\u0432\u043e\u0435\u043d\u043d\u044b\u0435"),
  u("\u0441\u0435\u0440\u043e\u0437\u0435\u043c\u044b ",
    "\u0442\u0435\u043c\u043d\u044b\u0435")))
x[, c("status", "level", "kidpr2008_extent", "correspondence_level")]
#>   status   level
#> 1   read subtype
#> 2   read subtype
#> 3   read subtype
#>                                                                                                                kidpr2008_extent
#> 1                                                                                                    [CI01] full; [CI11] partly
#> 2 [CA04] full; [CB10] full; [CD07] partly; [CO03] partly; [CO07] partly; [CO09] partly; [CA17] full; [CB15] full; [CD10] partly
#> 3                                                                                                                          <NA>
#>       correspondence_level
#> 1                  subtype
#> 2 subtype and its use form
#> 3                     <NA>
```
