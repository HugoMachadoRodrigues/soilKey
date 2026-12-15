# Classify a pedon in the Czech Taxonomic Soil Classification System (TKSP)

Keys a pedon through the Czech Taxonomic Soil Classification System
(Taxonomicky klasifikacni system pud Ceske republiky, 2nd ed., Nemecek
et al. 2011) down to the soil type: the 15 reference classes (Organosoly
to Regosoly) and their 26 types (Organozem to Regozem). Subtypes,
varieties and phases are not keyed.

## Usage

``` r
classify_cz_tksp(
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

  Optional pre-loaded rule set (`load_rules("cz_tksp")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with `system_id` `"cz_tksp"`, the type in `name` (the class where no
type is decided), the class in `rsg_or_order`, the classes of each level
in `levels` (codes as the texts print them: CE, LU, KA ...), the key
trace and `provisional_because`.

## Details

**Built from teaching texts.** The 2011 book was not in hand. The key is
built from the CZU teaching texts (Zadorova and Penizek 2020, Zaklady
pudni klasifikace I and II; Penizek and Zadorova 2021, Klasifikace pud:
cvicebnice I) and the web list of the first edition (2001); Andozem and
Slanec follow the 2001 definitions. Every result is provisional: the
evidence grade is C at most, and a warning says so. The key will be
revised when the book arrives.

The texts describe types and give no key. The types are tested in an
explicit precedence, from the most specific to the most general
(Organozem, Antropozem, Kultizem, Soloncak, Slanec, Glej, Stagnoglej,
Pseudoglej, Smonice, Podzol, Kryptopodzol, Cernice, Cernozem, Sedozem,
Luvizem, Hnedozem, Andozem, Fluvizem, Koluvizem, Litozem, Rendzina,
Pararendzina, Ranker, Pelozem, Kambizem, Regozem). There is no residual
class: a profile that fits no type gets none. Depths are counted from
the mineral surface, and a horizon counts when it reaches below 25 cm.
Where the texts are silent or informal, the readings decided on
2026-12-09 apply, as recorded in
`system.file("rules", "cz_tksp", "readings.yaml", package = "soilKey")`.

Horizons are read from data first and from the designation where the
data are not recorded. The TKSP notation (Bv, Bm, Ac, Aza, Gr, Gro, Cr
as rock debris, T as peat) is read when `site$designation_system` is
`"tksp"` (or `"tksp2011"`, `"cz"`, `"czech"`) or a designation carries a
sign only the TKSP writes (Ev, El, Ep, Bvs, Bth, Aza, Gro and others);
otherwise designations are read as the FAO Guidelines.

## References

Nemecek, J., Muhlhanselova, M., Macku, J., Vokoun, J., Vavricek, D. and
Novak, P. (2011). Taxonomicky klasifikacni system pud Ceske republiky.
2nd ed. CZU, Praha.

Zadorova, T. and Penizek, V. (2020). Zaklady pudni klasifikace I and II.
Ceska zemedelska univerzita v Praze.

Penizek, V. and Zadorova, T. (2021). Klasifikace pud: cvicebnice I.
Ceska zemedelska univerzita v Praze.

## See also

[`make_cz_tksp_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cz_tksp_example.md)

## Examples

``` r
res <- classify_cz_tksp(make_cz_tksp_example("cernozem"), on_missing = "silent")
res$name
#> [1] "Černozem"
```
