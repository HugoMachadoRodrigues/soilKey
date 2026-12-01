# Draw a profile to depth in its Munsell colours

Draws the horizons of one profile to depth, each in its moist Munsell
colour (grey when the colour is not recorded), with the designations on
the right and a depth axis. It is a base-graphics figure, drawn with
[`aqp::plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.html).

## Usage

``` r
plot_profile(pedon, label = NULL, ...)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- label:

  Optional title of the figure.

- ...:

  Further arguments passed to
  [`aqp::plotSPC()`](https://ncss-tech.github.io/aqp/reference/SoilProfileCollection-plotting-methods.html).

## Value

`NULL`, invisibly. Called for the figure it draws.

## Details

Requires the suggested package aqp.

## See also

[`plot_key_path`](https://hugomachadorodrigues.github.io/soilKey/reference/plot_key_path.md),
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

## Examples

``` r
plot_profile(make_ferralsol_canonical(), label = "Ferralsol")
```
