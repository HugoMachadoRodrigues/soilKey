# Example pedons for the Cuban soil classification (2015)

Small, plausible profiles written for the tests and examples, one per
agrupamiento of the Cuban soil classification of 2015, with designations
and the properties the key reads. They are not real profiles.

## Usage

``` r
make_cu2015_example(
  grouping = c("tecnosol", "antrosol", "histosol", "halomorfico", "gleysol", "vertisol",
    "fluvisol", "alitico", "ferritico", "ferralitico", "ferralico", "fersialitico",
    "pardo", "humico_sialitico", "poco_evolucionado")
)
```

## Arguments

- grouping:

  One of `"tecnosol"`, `"antrosol"`, `"histosol"`, `"halomorfico"`,
  `"gleysol"`, `"vertisol"`, `"fluvisol"`, `"alitico"`, `"ferritico"`,
  `"ferralitico"`, `"ferralico"`, `"fersialitico"`, `"pardo"`,
  `"humico_sialitico"`, `"poco_evolucionado"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
classify_cu2015(make_cu2015_example("vertisol"), on_missing = "silent")$name
#> [1] "VP cálcico, medianamente lavado"
```
