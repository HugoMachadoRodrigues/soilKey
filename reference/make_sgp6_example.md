# Example pedons for the Polish soil classification (SGP6)

Small, plausible profiles written from the definitions of the Polish
soil classification, 6th edition (2019), one per order of the key and
one more for the rusty soils (gleby rdzawe), with designations in the
Polish notation (declared in `site$designation_system`) and the
properties the key reads, so that the orders and types before each one
are decided. They are not real profiles and hold no third-party data.

## Usage

``` r
make_sgp6_example(
  type = c("organiczne", "antropogeniczne", "peczniejace", "czarnoziemne", "plowoziemne",
    "bielicoziemne", "glejoziemne", "brunatnoziemne", "slabo_uksztaltowane", "rdzawe")
)
```

## Arguments

- type:

  One of `"organiczne"` (a peat soil), `"antropogeniczne"` (an urbisol),
  `"peczniejace"` (a vertisol), `"czarnoziemne"` (a chernozem),
  `"plowoziemne"` (a lessive soil), `"bielicoziemne"` (a podzol),
  `"glejoziemne"` (a groundwater gley soil), `"brunatnoziemne"` (a brown
  soil), `"slabo_uksztaltowane"` (an arenosol), `"rdzawe"` (a rusty
  soil).

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_sgp6_example("bielicoziemne")
p$horizons[, c("designation", "top_cm", "bottom_cm")]
#>    designation top_cm bottom_cm
#>         <char>  <num>     <num>
#> 1:         Ofh      0         6
#> 2:          Es      6        20
#> 3:         Bhs     20        30
#> 4:          Bs     30        55
#> 5:           C     55       150
```
