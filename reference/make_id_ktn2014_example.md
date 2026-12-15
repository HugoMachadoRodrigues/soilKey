# Example pedons for the Indonesian Jenis Tanah (KTN 2014)

Small, plausible profiles written for the tests and examples, one per
Jenis Tanah of the Indonesian national soil classification in its 2014
edition (Subardja et al. 2014), each built from the criteria of its
Jenis in Lampiran 2 with the properties the key reads. They are not real
profiles.

## Usage

``` r
make_id_ktn2014_example(
  jenis = c("organosol", "litosol", "umbrisol", "renzina", "aluvial", "regosol",
    "grumusol", "arenosol", "andosol", "latosol", "molisol", "kambisol", "gleisol",
    "nitosol", "podsolik", "mediteran", "planosol", "podsol", "oksisol", "lateritik")
)
```

## Arguments

- jenis:

  One of `"organosol"`, `"litosol"`, `"umbrisol"`, `"renzina"`,
  `"aluvial"`, `"regosol"`, `"grumusol"`, `"arenosol"`, `"andosol"`,
  `"latosol"`, `"molisol"`, `"kambisol"`, `"gleisol"`, `"nitosol"`,
  `"podsolik"`, `"mediteran"`, `"planosol"`, `"podsol"`, `"oksisol"`,
  `"lateritik"`.

## Value

A
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
p <- make_id_ktn2014_example("latosol")
p$horizons[, c("designation", "top_cm", "bottom_cm", "clay_pct")]
#>    designation top_cm bottom_cm clay_pct
#>         <char>  <num>     <num>    <num>
#> 1:           A      0        20       50
#> 2:         Bw1     20        70       56
#> 3:         Bw2     70       130       58
#> 4:         Bw3    130       180       58
```
