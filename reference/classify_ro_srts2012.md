# Classify a profile in the Romanian soil taxonomy (SRTS 2012)

Keys a profile through the Romanian soil taxonomy (Sistemul Roman de
Taxonomie a Solurilor, SRTS 2012; Florea and Munteanu, coord.): the 12
classes of the key (Table 6.1, pp. 78-79) and the 29 types (Tables
6.2.1-6.2.12, pp. 80-88), then the subtype, reported as the set of
qualifiers of the type's list that apply (Table 5.3, pp. 69-75), in the
printed order, with "tipic" only when no other applies. The SRTS lets
the user choose 1 to 3 of them (pp. 77, 199-200); soilKey gives them all
and leaves the choice. Species, family, variant and the quantitative
varieties are not given. The text read is the pre-editorial version of
2012; its page numbers may differ from the printed book.

## Usage

``` r
classify_ro_srts2012(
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

  Optional rule set (default `load_rules("ro_srts2012")`).

- on_missing:

  What to do when a test lacks data: `"warn"`, `"silent"` or `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md):
the class and type in `levels`, then one row per qualifier of the
subtype; `name` is the Romanian name (type and qualifiers); `qualifiers`
holds the qualifiers, the subtype code (as CZcb-gc) and the status of
every qualifier of the type (TRUE, FALSE or NA).

## Details

The diagnostics are the SRTS ones (chapter 3), with organic matter taken
as organic carbon x 1.724, base saturation at pH 8.3 where it is
recorded, and depths from the mineral surface. The Romanian horizon
notation is read when `site$designation_system` declares it (`"ro"`,
`"srts"`, `"srts2012"`, `"romanian"`) or the designations hold two
symbols only it writes (Gox, Elv, Bcp, Amf, Ame, Bpp, Btna, Cca, sc,
ac); never from the country. Every reading of the text is in
`inst/rules/ro_srts2012/readings.yaml`; readings that take something not
recorded as met are reported in the warnings.

## References

Florea N., Munteanu I. (coord.) (2012). Sistemul Roman de Taxonomie a
Solurilor (SRTS). ICPA Bucuresti; Editura Sitech, Craiova.

## Examples

``` r
res <- classify_ro_srts2012(make_ro_srts2012_example("luvisoluri"), on_missing = "silent")
res$name
#> [1] "Luvosol tipic"
```
