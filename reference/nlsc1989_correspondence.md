# Correspondence of the Dutch subgroups with other codes

The documented correspondence of the 59 subgroups of the Dutch soil
classification with the codes used elsewhere (nl_bodem item 24): the
point code of the subgroup (WOt-technical report 273, 2024, pp. 63-75),
the main units of the 1:50 000 soil map legend that name the subgroup
(sec. 4.3.1, pp. 97-110) and the WRB Reference Soil Groups of table 2.12
(pp. 42-43). The map units also use criteria outside the key
(groundwater class, lime, texture, the amendments of the map), so a unit
is a hint, not an equivalence; the table is never used to classify.

## Usage

``` r
nlsc1989_correspondence()
```

## Value

A data.frame with columns `subgroup` (class number), `name`,
`point_code`, `map_units` and `wrb`.

## Examples

``` r
head(nlsc1989_correspondence())
#>   subgroup             name point_code map_units       wrb
#> 1  1.1.1.1   Aarveengronden         1c       hEV Histosols
#> 2  1.1.1.2  Koopveengronden         1d        hV Histosols
#> 3  1.1.2.1    Boveengronden         1g       aEV Histosols
#> 4  1.1.2.2  Madeveengronden         1h    aV, iV Histosols
#> 5  1.2.1.1 Vlietveengronden         1k        Vo Histosols
#> 6  1.2.2.1 Weideveengronden         1r        pV Histosols
```
