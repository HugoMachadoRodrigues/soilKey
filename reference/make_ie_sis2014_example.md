# Example pedons for the Irish Great Soil Groups

Small, plausible profiles written for the tests and examples, one per
Great Soil Group of the Irish Soil Classification (Simo et al. 2014),
with designations in the Irish notation and the properties the key
reads, modelled on the group descriptions of the text (pp. 34-43): a
natural ombrotrophic blanket peat (01.1.0), a drained minerotrophic fen
peat (02.7.0), a humic rendzina on limestone (03.6.0), a histic lithosol
(04.1.0), a typical alluvial soil (05.0.0), a humic groundwater gley
(06.6.0), a typical surface-water gley in till (07.0.0), a humic podzol
(08.6.0), a typical brown podzolic soil (09.0.0), a typical luvisol
(10.0.0) and a typical brown earth (11.0.0). They are not real profiles.

## Usage

``` r
make_ie_sis2014_example(
  group = c("ombrotrophic", "minerotrophic", "rendzina", "lithosol", "alluvial",
    "groundwater_gley", "surface_water_gley", "podzol", "brown_podzolic", "luvisol",
    "brown_earth")
)
```

## Arguments

- group:

  One of `"ombrotrophic"`, `"minerotrophic"`, `"rendzina"`,
  `"lithosol"`, `"alluvial"`, `"groundwater_gley"`,
  `"surface_water_gley"`, `"podzol"`, `"brown_podzolic"`, `"luvisol"`,
  `"brown_earth"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_ie_sis2014_example("podzol")
p$horizons[, c("designation", "top_cm", "bottom_cm")]
#>    designation top_cm bottom_cm
#>         <char>  <num>     <num>
#> 1:          Ah      0        10
#> 2:          Ea     10        25
#> 3:          Bh     25        28
#> 4:          Bs     28        55
#> 5:           C     55       100
```
