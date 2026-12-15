# Example pedons for the Czech soil types (TKSP)

Small, plausible profiles written for the tests and examples, one per
soil type of the Czech Taxonomic Soil Classification System, with
designations in the TKSP notation and the properties the key reads,
modelled on the type descriptions of the CZU teaching texts. They are
not real profiles.

## Usage

``` r
make_cz_tksp_example(
  type = c("organozem", "antropozem", "kultizem", "soloncak", "slanec", "glej",
    "stagnoglej", "pseudoglej", "smonice", "podzol", "kryptopodzol", "cernice",
    "cernozem", "sedozem", "luvizem", "hnedozem", "andozem", "fluvizem", "koluvizem",
    "litozem", "rendzina", "pararendzina", "ranker", "pelozem", "kambizem", "regozem")
)
```

## Arguments

- type:

  One of the 26 type names in ASCII and lower case: `"organozem"`,
  `"antropozem"`, `"kultizem"`, `"soloncak"`, `"slanec"`, `"glej"`,
  `"stagnoglej"`, `"pseudoglej"`, `"smonice"`, `"podzol"`,
  `"kryptopodzol"`, `"cernice"`, `"cernozem"`, `"sedozem"`, `"luvizem"`,
  `"hnedozem"`, `"andozem"`, `"fluvizem"`, `"koluvizem"`, `"litozem"`,
  `"rendzina"`, `"pararendzina"`, `"ranker"`, `"pelozem"`, `"kambizem"`,
  `"regozem"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_cz_tksp_example("luvizem")
p$horizons[, c("designation", "top_cm", "bottom_cm", "clay_pct")]
#>    designation top_cm bottom_cm clay_pct
#>         <char>  <num>     <num>    <num>
#> 1:          Ap      0        25       16
#> 2:          El     25        45       14
#> 3:          Bt     45        95       30
#> 4:           C     95       130       22
```
