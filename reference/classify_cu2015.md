# Classify a pedon under the Cuban soil classification (2015)

Keys a
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
through the Clasificacion de los Suelos de Cuba 2015 (Hernandez Jimenez
et al., Ediciones INCA). **Experimental**: this release keys the 15
agrupamientos, their 40 genetic types (tipos geneticos), the 193
subtypes of the type tables and of the summary table, and the part of
the genus (genero) that the profile data decide: the leaching of
carbonates (carbonatado, medianamente lavado, lavado, sin carbonatos)
and eutric or dystric. The genera by parent material, the species
(especie) and the variety are left out. The names are Spanish, as the
text writes them.

## Usage

``` r
classify_cu2015(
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

  Optional pre-loaded rule set (`load_rules("cu2015")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with `system_id` `"cu2015"`, the deepest class assigned in `name`, the
agrupamiento in `rsg_or_order`, the classes of each level in `levels`
(groupings, types, subtypes, genera), the adjectives tested in
`qualifiers$adjectives`, the key trace with the diagnostic-profile
formula in `trace$perfil_diagnostico`, and `provisional_because`.

## Details

The text gives no key. soilKey keys the agrupamientos in an order built
from the text's own statements of precedence: Tecnosoles, Antrosoles,
Histosoles, Halomorficos, Gleysoles, Vertisoles, Fluvisoles, then the
soils by their main B horizon (Aliticos, Ferriticos, Ferraliticos,
Ferralicos, Fersialiticos, Pardos Sialiticos), the Humico Sialiticos and
the Poco Evolucionados last. Within an agrupamiento the types are keyed
in the printed order (the Gleysoles: GV, GNF, GH, GFL). A profile that
fits no type listed stops at its agrupamiento, and a profile whose
adjectives are not a subtype listed stops at its type: no residual class
is invented.

The main B horizons are read from the CEC of the clay (CEC x 100 / clay,
no organic-matter correction), the Al saturation and pH KCl, the iron
(free Fe by dithionite, total Fe), the colour of the B and its
structure. Where free iron is not measured, the colour of the B stands
in for it to separate the fersialitico from the sialico horizon (5YR or
redder with a chroma above 3, or 7.5YR and yellower), and the evidence
grade is then C at most. The horizon designations are read as hints to
place the A, B and C; a diagnostic code written in a designation (fral,
frs, sial) is never read as proof. The diagnostic-profile formula of the
text (for example `Ah-Bfral-Cfral`) is written from the data, in
`trace$perfil_diagnostico`. The choices where the text is silent are
listed in
`system.file("rules", "cu2015", "readings.yaml", package = "soilKey")`.

## References

Hernandez Jimenez, A., Perez Jimenez, J. M., Bosch Infante, D. and
Castro Speck, N. (2015). Clasificacion de los suelos de Cuba 2015.
Ediciones INCA, San Jose de las Lajas. ISBN 978-959-7023-77-7.

## See also

[`make_cu2015_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_cu2015_example.md),
[`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md).

## Examples

``` r
res <- classify_cu2015(make_cu2015_example("ferralitico"), on_missing = "silent")
res$name
#> [1] "FRR húmico, éutrico"
res$levels
#>       level    code                name         name_native
#> 1 groupings       3        Ferralíticos        Ferralíticos
#> 2     types     FRR    Ferralítico Rojo    Ferralítico Rojo
#> 3  subtypes    FRRh          FRR húmico          FRR húmico
#> 4    genera éutrico FRR húmico, éutrico FRR húmico, éutrico
```
