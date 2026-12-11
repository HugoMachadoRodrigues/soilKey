# Example pedons for the Romanian soil taxonomy (SRTS 2012)

Small, plausible profiles written from the definitions of the Romanian
soil taxonomy (SRTS 2012), one per class of the key, with designations
in the Romanian notation (declared in `site$designation_system`) and the
properties the key reads, so that the classes before each one are
decided. They are not real profiles and hold no third-party data.

## Usage

``` r
make_ro_srts2012_example(
  class = c("histisoluri", "antrisoluri", "vertisoluri", "protisoluri", "salsodisoluri",
    "spodisoluri", "andisoluri", "hidrisoluri", "cernisoluri", "umbrisoluri",
    "luvisoluri", "cambisoluri")
)
```

## Arguments

- class:

  One of `"histisoluri"` (a Histosol), `"antrisoluri"` (an eroded
  Antrosol), `"vertisoluri"` (a Vertosol), `"protisoluri"` (an
  Aluviosol), `"salsodisoluri"` (a Solonceac), `"spodisoluri"` (a
  Podzol), `"andisoluri"` (an Andosol), `"hidrisoluri"` (a Gleiosol),
  `"cernisoluri"` (a Cernoziom), `"umbrisoluri"` (a Nigrosol),
  `"luvisoluri"` (a Luvosol), `"cambisoluri"` (an Eutricambosol).

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_ro_srts2012_example("cernisoluri")
p$horizons[, c("designation", "top_cm", "bottom_cm")]
#>    designation top_cm bottom_cm
#>         <char>  <num>     <num>
#> 1:          Am      0        40
#> 2:          AC     40        65
#> 3:         Cca     65       120
#> 4:           C    120       200
```
