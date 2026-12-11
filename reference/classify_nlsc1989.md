# Classify a pedon in the Dutch soil classification (De Bakker and Schelling 1989)

Keys a pedon through the key of chapter 6 of De Bakker and Schelling
(1989), *Systeem van bodemclassificatie voor Nederland*, 2nd ed.: 5
orders (veen-, podzol-, brik-, eerd- and vaaggronden), 13 suborders, 23
groups and 59 subgroups (the 58 of 1989 and the beekvaaggronden of the
2024 field handbook). Each change of the 2024 key (WOt-technical report
273, table 2.11) is taken or refused as recorded in
`system.file("rules", "nlsc1989", "readings.yaml", package = "soilKey")`.
Class names are the Dutch plurals, with an English gloss in
`levels$name_en`; `levels$point_code` gives the subgroup part of the
standard point code (e.g. `"5p"` for the poldervaaggronden); the deposit
prefix of a full point code (M, R ..., as in R5p) and its other parts
are deferred and not built.

## Usage

``` r
classify_nlsc1989(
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

  Optional pre-loaded rule set (`load_rules("nlsc1989")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with `system_id` `"nlsc1989"`, the deepest class decided in `name`, the
order in `rsg_or_order`, the classes of each level in `levels` (with
`name_en` and `point_code`), the key trace, and `provisional_because`.
The name stops at the last class decided: the last class of each list is
the negation of those before it, so an undecided criterion stops the
name. `missing_data` carries an attribute `"by_class"`: for each
undecided class, the attributes its test names as missing.

## Details

The key reads depths, the designations in the Dutch notation, moist
Munsell colour, clay, silt and sand (or `texture_class_nl`), organic
matter (`loi_pct`, else `oc_pct` x 1.724, or `organic_matter_class_nl`),
`ripening_class_nl`, rust mottles (`redoximorphic_features_pct`,
`mottles_present`), manganese concretions (`manganiferous_nodules_pct`),
iron coatings on the sand grains (`iron_coatings_nl`), the humus form of
the podzol B (`podzol_b_humus_nl`), disturbed layers
(`disturbed_layer`), clay films and structure (brick layer), clay bands
(`lamellae_cumulative_cm`, `bands_area_pct`), plant remains
(`plant_residues_pct`), CaCO3 of the rock (`caco3_pct`) and the origin
of the layers (`layer_origin`, dune and drift sand).

**Horizon letters as evidence (grade C).** For this system only, as a
documented exception to soilKey's general rule (a missing colour leaves
a class undecided), the horizon letters of a boring stand in for colour
when it is not recorded (nl_bodem item 18), and for the ripening class
(item 15) and the humus form of the podzol B (item 19): a Bh or Bs below
20 cm is a distinct podzol B, a g is rust, an Eg a grey E, a Bw a
vorstvaag, a C with i unripe; and, for the iron coatings on the sand
grains (item 17), y present and e absent. A measured value always beats
the letter. Whenever a decision of the key rests on such a letter, the
evidence grade is capped at C and a warning names the reading. A and B
horizons are read as ripe (the i marks unripe C horizons only): a note
in the warnings, without capping the grade.

## References

De Bakker, H. and Schelling, J. (1989). Systeem van bodemclassificatie
voor Nederland. De hogere niveaus. 2nd ed. Pudoc, Wageningen. Assinck,
F.B.T., Brouwer, F., De Groot, W.J.M. and Harkema, T.T.L. (2024).
Handboek voor veldbodemkundig onderzoek. WOt-technical report 273.
[doi:10.18174/683470](https://doi.org/10.18174/683470) .

## See also

[`make_nlsc1989_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_nlsc1989_example.md),
[`nlsc1989_correspondence`](https://hugomachadorodrigues.github.io/soilKey/reference/nlsc1989_correspondence.md),
[`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md).

## Examples

``` r
res <- classify_nlsc1989(make_nlsc1989_example("vaag"), on_missing = "silent")
res$name
#> [1] "Poldervaaggronden"
res$levels
#>       level    code                 name                 name_en point_code
#> 1    orders       5          Vaaggronden             Vague soils       <NA>
#> 2 suborders     5.2     Hydrovaaggronden        Hydrovague soils       <NA>
#> 3    groups   5.2.2 Hydrokleivaaggronden Clayey hydrovague soils       <NA>
#> 4 subgroups 5.2.2.3    Poldervaaggronden    'Polder' vague soils         5p
```
