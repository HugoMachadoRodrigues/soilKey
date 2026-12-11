# Example pedons for the Dutch orders

Small, plausible profiles written for the tests and examples, one per
order of the Dutch soil classification, with designations in the Dutch
notation and the properties the key reads, modelled on the class
descriptions of De Bakker and Schelling (1989): a koopveengrond (veen,
1d), a haarpodzolgrond (podzol, 2z), a radebrikgrond in loess (brik,
3i), a bruine enkeerdgrond (eerd, 4r) and a poldervaaggrond in marine
clay (vaag, 5p). Ten more show other subgroups: `"meer"` (1t), `"moer"`
(2n), `"veld"` (2r), `"beemd"` (3b), `"tuin"` (4w), `"akker"` (4t),
`"slik"` (5f), `"duin"` (5t), `"vorst"` (5v, read from its Bw: grade C)
and `"ooi"` (5x). They are not real profiles.

## Usage

``` r
make_nlsc1989_example(
  order = c("veen", "podzol", "brik", "eerd", "vaag", "meer", "moer", "veld", "beemd",
    "tuin", "akker", "slik", "duin", "vorst", "ooi")
)
```

## Arguments

- order:

  One of the orders `"veen"`, `"podzol"`, `"brik"`, `"eerd"`, `"vaag"`,
  or one of the subgroup examples `"meer"`, `"moer"`, `"veld"`,
  `"beemd"`, `"tuin"`, `"akker"`, `"slik"`, `"duin"`, `"vorst"`,
  `"ooi"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_nlsc1989_example("podzol")
p$horizons[, c("designation", "top_cm", "bottom_cm")]
#>    designation top_cm bottom_cm
#>         <char>  <num>     <num>
#> 1:          Ah      0        10
#> 2:           E     10        22
#> 3:          Bh     22        32
#> 4:          Bs     32        55
#> 5:           C     55       120
```
