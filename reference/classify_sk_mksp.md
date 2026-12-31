# Classify a pedon in the Slovak MKSP (provisional key)

Keys a pedon to the 24 soil types of the Morphogenetic Soil
Classification System of Slovakia in its edition in force (MKSP 2014,
Societas pedologica slovaca), and gives the group (one of 14) that the
type belongs to. Subtypes and varieties are not keyed.

## Usage

``` r
classify_sk_mksp(
  pedon,
  rules = NULL,
  on_missing = c("warn", "silent", "error"),
  gapfill = FALSE
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- rules:

  Optional pre-loaded rule set (`load_rules("sk_mksp")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with `system_id` `"sk_mksp"`, the type in `name`, the group in
`rsg_or_order`, the group and the type in `levels` (levels `"groups"`
and `"types"`; the codes of MKSP 2000, G01-G14 for the groups, UZ, HZ
and TZ for the three new types, which have no printed code; these
soilKey codes are result codes only, which
[`translate_sk_mksp_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)
does not read back), the key trace and `provisional_because`.

## Details

**A provisional key.** The 2014 book is not in hand. As Hugo Rodrigues
decided on 2026-12-15, the key uses the class names of MKSP 2014, as
Saksa and Fulajtar (2017) list them, with the criteria of the first
edition (Saly et al. 2000): its diagnostic horizons (pp. 11-23) and its
type definitions (pp. 39-61). The three types new in 2014 have no
criterion in hand and are read by stand-ins: Umbrizem by an umbric Au
over 30 cm (Jurani 2011), Hortizem by the hortic horizon of WRB 2022,
and Technozem by the Technosols of WRB 2022 or a technogenic transported
material. Every result is provisional: the evidence grade is C at most,
and the warnings say so and carry the readings the result rests on.

MKSP 2000 numbers its types but gives no first-match rule. The types are
tested in an explicit precedence, from the most specific to the most
general: Technozem, Antrozem, Hortizem, Kultizem, Organozem, Slanisko,
Slanec, Smonica, Ciernica, Andozem, Podzol, Pseudoglej, Litozem, Ranker,
Umbrizem, Glej, Cernozem, Luvizem, Hnedozem, Rendzina, Pararendzina,
Kambizem, Fluvizem, Regozem (reading sheet item 4). There is no residual
type: a profile that fits none gets none. Depths are counted from the
mineral surface. The readings are recorded in
`system.file("rules", "sk_mksp", "readings.yaml", package = "soilKey")`.

Horizons are read from data first and from the designation where the
data are not recorded. The MKSP notation (Bv, Bg marbled, Gr, Gro, Go,
Amc-caron, Akm, Adi, Ot, Oh ...) is read when `site$designation_system`
is `"mksp"` (or `"mksp2000"`, `"mksp2014"`, `"sk_mksp"`, `"sk"`,
`"slovak"`) or a designation carries a sign only the MKSP writes;
otherwise designations are read as the FAO Guidelines.

Where a type is assigned, the warnings also give the WRB 2022 groups
that correspond to it. The correspondence is unofficial and has two
steps: Saksa and Fulajtar (2017) propose WRB 2015 names, and soilKey
carries these to WRB 2022
([`translate_sk_mksp_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)).

## References

Saly, R. et al. (2000). Morfogeneticky klasifikacny system pod
Slovenska. Bazalna referencna taxonomia. VUPOP, Bratislava.

Saksa, M. and Fulajtar, E. (2017). Porovnanie Morfogenetickeho
klasifikacneho systemu pod Slovenska (2014) a Svetovej referencnej bazy
pre podne zdroje (2015). *Vedecke prace VUPOP* 39: 53-73.

Societas pedologica slovaca (2014). Morfogeneticky klasifikacny system
pod Slovenska. Bazalna referencna taxonomia. 2nd ed. NPPC-VUPOP,
Bratislava.

## See also

[`make_sk_mksp_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_sk_mksp_example.md),
[`translate_sk_mksp_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_sk_mksp_label.md)

## Examples

``` r
res <- classify_sk_mksp(make_sk_mksp_example("kambizem"), on_missing = "silent")
res$name
#> [1] "Kambizem"
res$levels
#>    level code       name
#> 1 groups  G07 kambických
#> 2  types   KM   Kambizem
```
