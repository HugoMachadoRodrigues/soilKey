# WRB 2006 RSG code -\> 2022 RSG name

AfSP ships WRB 2006 RSG codes (2-letter, e.g.\\ LV, AC, AR). The
two-letter codes of the Reference Soil Groups are stable across WRB
editions; what a group covers is not. This helper gives, for each code,
the default WRB 2022 group of the correspondence tables
([`translate_wrb_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md)),
in the singular, as `classify_wrb2022` names them.

## Usage

``` r
wrb06_code_to_rsg(code)
```

## Arguments

- code:

  Character vector of WRB 2006 codes.

## Value

Character vector of singular WRB 2022 RSG names (the default target);
`NA` for unrecognised codes.

## Details

Since v0.9.501 the answer comes from the WRB 2006 table of
`inst/extdata/wrb_correspondence/` (the 2006 code read as 2006, then the
2006-2007 step and the later ones). The return is unchanged for every
code, but a default is not the only possibility: AB (Albeluvisols) has
conditional targets in WRB 2014 and later. Its default is the Retisols;
it may also become a Stagnosol, Planosol, Umbrisol or Gleysol, and many
other groups have candidates too. Use
`translate_wrb_label(code, from = "2006")` for the candidates, their
conditions and the flags.

## See also

[`translate_wrb_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md)

## Examples

``` r
wrb06_code_to_rsg(c("AB", "LV", "vr", "XX"))
#> [1] "Retisol"  "Luvisol"  "Vertisol" NA        
translate_wrb_label("AB", from = "2006")$rsg_candidates
#> [1] "Retisols; Gleysols; Plinthosols; Planosols; Stagnosols; Umbrisols"
```
