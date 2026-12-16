# Example pedons for the Slovak soil types (MKSP)

Small, plausible profiles written for the tests and examples, one per
soil type of MKSP 2014 (so at least one per group), with designations in
the MKSP notation and the properties the provisional key reads, modelled
on the type definitions and the typical horizon sequences of MKSP 2000.
They are not real profiles.

## Usage

``` r
make_sk_mksp_example(
  type = c("technozem", "antrozem", "hortizem", "kultizem", "organozem", "slanisko",
    "slanec", "smonica", "ciernica", "andozem", "podzol", "pseudoglej", "litozem",
    "ranker", "umbrizem", "glej", "cernozem", "luvizem", "hnedozem", "rendzina",
    "pararendzina", "kambizem", "fluvizem", "regozem")
)
```

## Arguments

- type:

  One of the 24 type names in ASCII and lower case: `"technozem"`,
  `"antrozem"`, `"hortizem"`, `"kultizem"`, `"organozem"`, `"slanisko"`,
  `"slanec"`, `"smonica"`, `"ciernica"`, `"andozem"`, `"podzol"`,
  `"pseudoglej"`, `"litozem"`, `"ranker"`, `"umbrizem"`, `"glej"`,
  `"cernozem"`, `"luvizem"`, `"hnedozem"`, `"rendzina"`,
  `"pararendzina"`, `"kambizem"`, `"fluvizem"`, `"regozem"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_sk_mksp_example("luvizem")
p$horizons[, c("designation", "top_cm", "bottom_cm", "clay_pct")]
#>    designation top_cm bottom_cm clay_pct
#>         <char>  <num>     <num>    <num>
#> 1:          Ao      0        25       16
#> 2:          El     25        40       15
#> 3:          Bt     40        90       30
#> 4:           C     90       130       22
```
