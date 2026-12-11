# Classify a pedon in the Austrian soil classification (OeBS 2011)

Keys a profile in the Austrian soil classification, the Oesterreichische
Bodensystematik 2000 in its revision of 2011 (Heft 79 of the
Mitteilungen der Oesterreichischen Bodenkundlichen Gesellschaft). The
revision prints no key: the order of tests is that of the couplets of
the key of 2002 (Heft 67), each rewired to the classes, types and
thresholds of 2011 (the 35 differences and the decisions on them are in
`inst/rules/oebs2011/readings.yaml`). The key returns the type, and with
it the class and the order; the subtype follows where its criterion is
measured or recorded. The varieties are open lists in the text and are
not keyed; the qualifiers the key itself sends profiles to (`vergleyt`,
`pseudovergleyt`, `anmoorig`) are in `qualifiers$oebs_qualifiers`.

## Usage

``` r
classify_oebs2011(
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

  Optional rule set (`load_rules("oebs2011")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md):
`name` the subtype (or the type), `rsg_or_order` the order, `levels` the
order, class, type and subtype, the key trace, and
`qualifiers$oebs_horizons` (the horizon read for each layer, with its
depth from the mineral top).

## Details

Depths count from the top of the mineral soil (the forest floor above it
is shifted up; a peat soil counts from the top of its first T). The
horizons are read from the OeBS notation when `site$designation_system`
declares it (`"oebs"`, `"OeBS 2011"`, `"AT"`,
`"Oesterreichische Bodensystematik"`); other profiles are read through
the KA5 horizon recogniser, whose numbers stand in where the OeBS prints
none, and such verdicts are provisional. A test the data leave undecided
is never read as failed: the name is then reached by elimination
(evidence grade C at most), or, when no type passes, the result names
the candidates.

## References

Nestroy O. et al. (2011). Systematische Gliederung der Boeden
Oesterreichs. Oesterreichische Bodensystematik 2000 in der revidierten
Fassung von 2011. Mitt. Oesterr. Bodenkundl. Ges. 79, Wien. Wagner J. et
al. (2002). Schluessel zur Bestimmung der Boeden Oesterreichs. Mitt.
Oesterr. Bodenkundl. Ges. 67, Wien.

## See also

[`make_oebs2011_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_oebs2011_example.md),
[`classify_ka5`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_ka5.md),
[`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md).

## Examples

``` r
res <- classify_oebs2011(make_oebs2011_example("braunerde"), on_missing = "silent")
res$name
#> [1] "Typische Braunerde"
res$levels
#>      level              code                name
#> 1   orders      terrestrisch Terrestrische Böden
#> 2  classes        braunerden          Braunerden
#> 3    types         braunerde           Braunerde
#> 4 subtypes braunerde_typisch  Typische Braunerde
```
