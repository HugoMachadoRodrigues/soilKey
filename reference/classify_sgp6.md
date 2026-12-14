# Classify a profile in the Polish soil classification (SGP6, 2019)

Keys a profile through the Polish soil classification, 6th edition
(Systematyka gleb Polski, Polskie Towarzystwo Gleboznawcze, 2019): the 9
orders and 30 types of the key (chapter 4, pp. 55-70), then the subtypes
of the type with the naming rules of pp. 15-16 (at most two subtypes,
"typowe" never combined, priority subtypes replace the type name, a
third subtype goes to the varieties) and the computable varieties
(chapter 5). The genus and species are not given.

## Usage

``` r
classify_sgp6(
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

  Optional rule set (default `load_rules("sgp6")`).

- on_missing:

  What to do when a test lacks data: `"warn"`, `"silent"` or `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md):
the order and type in `levels`, then the subtypes and varieties; `name`
is the full Polish name; `qualifiers` holds the subtypes, the varieties
and their status (TRUE, FALSE or NA for every subtype of the type).

## Details

The diagnostics are the Polish ones (chapter 3), written for soilKey
with its WRB layer readers; depths are counted from the mineral soil
surface, except in the test of the organic order (from the soil surface)
and in organic soils (from the organic surface). The Polish horizon
notation is read when `site$designation_system` declares it
(`"pl_sgp6"`, `"sgp"`, `"ptg"`) or a designation carries a sign only it
writes (gg, Lc, Ll, Lm, Au, Bo, Ofh, @, ^, \#). Every reading of the
text is listed in `inst/rules/sgp6/readings.yaml`; readings that take
something not recorded as met are reported in the warnings.

## References

Polskie Towarzystwo Gleboznawcze (2019). Systematyka gleb Polski,
wydanie 6. Polskie Towarzystwo Gleboznawcze and Wydawnictwo Uniwersytetu
Przyrodniczego we Wroclawiu, Wroclaw - Warszawa. ISBN 978-83-7717-321-3.

Kabala C. et al. (2019). Polish Soil Classification, 6th edition. Soil
Science Annual 70(2): 71-97.
[doi:10.2478/ssa-2019-0009](https://doi.org/10.2478/ssa-2019-0009) .

## Examples

``` r
res <- classify_sgp6(make_sgp6_example("plowoziemne"), on_missing = "silent")
res$name
#> [1] "Gleby płowe typowe (głęboko węglanowe)"
```
