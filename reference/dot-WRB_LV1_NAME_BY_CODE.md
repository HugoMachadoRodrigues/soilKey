# WRB Reference Soil Group code-to-name table

The ESDB `WRBLV1.tif` raster encodes RSGs as 2-letter codes (e.g. `"FL"`
for Fluvisols).
[`classify_wrb2022`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
returns the English plural name (e.g. `"Fluvisols"`). This table maps
between the two. Codes follow IUSS Working Group WRB (2022); the legacy
`"AB"` (Albeluvisols) has no 2022 name here. Since v0.9.501
[`benchmark_lucas_2018()`](https://hugomachadorodrigues.github.io/soilKey/reference/benchmark_lucas_2018.md)
reads AB, and any code the table lacks, through the WRB 1998
correspondence table (the ESDB names follow WRB 1998): AB is read as its
default target, the Retisols.

## Usage

``` r
.WRB_LV1_NAME_BY_CODE
```
