# Classify a pedon in the Irish Soil Classification (Irish SIS, 2014)

Keys a pedon through the Irish Soil Classification of the Irish Soil
Information System (Simo et al. 2014, EPA STRIVE Final Technical Report
10): the 11 Great Soil Groups of the key of Figure 5, in the order of
Table 1 (01 Ombrotrophic Peat to 11 Brown Earth), and the subgroups of
Table 2, coded great group, dominant feature and secondary feature
(`"11.5.6"`: Humic Calcareous Brown Earths). The eight codes of Table 2
with no text are composed from their features. Soil series are not
keyed. Where the text is silent or informal, the readings decided on
2026-12-09 apply, as recorded in
`system.file("rules", "ie_sis2014", "readings.yaml", package = "soilKey")`.

## Usage

``` r
classify_ie_sis2014(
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

  Optional pre-loaded rule set (`load_rules("ie_sis2014")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with `system_id` `"ie_sis2014"`, the deepest class decided in `name`,
the great group in `rsg_or_order`, the classes of each level in `levels`
(codes as in Table 2), the key trace and `provisional_because`. Each
class asks its own features and the absence of those keyed before it, so
a question left undecided stops the name at the level above.

## Details

The thresholds are the Irish ones, not those of the WRB: 40 cm of peat
within 80 cm for the peat soils, pH 4.0 in CaCl2 (4.5 in water) between
ombrotrophic and minerotrophic peat, 30 cm to rock or to 80 % coarse
fragments for the shallow soils, 2.0 % CaCO3, gleying within 40 cm for
the soils influenced by water, pyrophosphate Fe + Al for the Bs, a 7.5
cm histic layer and the humose line of Annex III (OC 3.5 + 0.05 x clay).

**Provisional readings (grade C).** The decisions allow some stand-ins
only provisionally: oxalate Al + 1/2 Fe, or failing that the designation
(Bs, Bh, Bf), in place of pyrophosphate for the Fe and Al accumulation;
an O horizon with no organic carbon read as peat; a floodplain landform
in place of the parent material. When the name rests on one, the
evidence grade is capped at C and a warning names it. The management
features of the peat soils (drained, cut-over, industrial extraction)
are read from the site (`artificially_drained`, `peat_extraction`,
`land_use`) and are undecided when not recorded. Declare the Irish
horizon notation with `site$designation_system = "ie_sis"` to have T
(terric), CG and Bf (thin iron pan) read; a letter in brackets, as in
Bw(g), is never read as the suffix.

## References

Simo, I., Creamer, R.E., Reidy, B., Jahns, G., Massey, P., Hamilton, B.,
Hannam, J.A., McDonald, E., Sills, P. and Spaargaren, O. (2014). Irish
Soil Information System. Final Technical Report 10. EPA STRIVE Programme
2007-2013. Environmental Protection Agency, Johnstown Castle, Wexford.

## See also

[`make_ie_sis2014_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_ie_sis2014_example.md),
[`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md).

## Examples

``` r
res <- classify_ie_sis2014(make_ie_sis2014_example("brown_earth"),
                           on_missing = "silent")
res$name
#> [1] "Typical Brown Earths"
res$levels
#>          level   code                 name
#> 1 great_groups     11          Brown Earth
#> 2    subgroups 11.0.0 Typical Brown Earths
```
