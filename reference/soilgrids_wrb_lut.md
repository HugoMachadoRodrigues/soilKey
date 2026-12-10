# SoilGrids -\> WRB code lookup table

Maps the integer codes of the SoilGrids 2.0 "MostProbable" WRB layer to
soilKey's two-letter RSG codes (the codes used in
`inst/rules/wrb2022/key.yaml`). The layer has 30 classes, coded 0 to 29
in alphabetical order of their WRB 2006 names, as its own category table
gives them. Since v0.9.501 each WRB 2006 group is read as the default
WRB 2022 target of the correspondence table
([`translate_wrb_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md)):
Albeluvisols as Retisols (they may also be Stagnosols, Planosols,
Umbrisols or Gleysols), every other group as itself. WRB 2022 groups
that the layer does not map (Anthrosols, Technosols, Retisols under that
name) have no code.

## Usage

``` r
soilgrids_wrb_lut()
```

## Value

Named character vector: names are the raster codes (`"0"` to `"29"`),
values the RSG codes.

## Details

[`spatial_prior_soilgrids`](https://hugomachadorodrigues.github.io/soilKey/reference/spatial_prior_soilgrids.md)
reads the names in a raster's category table when it has one, and uses
this table only for a raster without one. Up to v0.9.477 this table
numbered the 32 WRB 2022 groups from 1, so a SoilGrids code read through
it fell on the wrong group.
