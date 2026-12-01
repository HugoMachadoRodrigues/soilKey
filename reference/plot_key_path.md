# Draw the path a key took through a profile

Draws the trace of a classification as a column read from top to bottom:
the classes the key tested, in order, coloured by what it decided about
each. A class it could not rule out is amber, with the attributes that
were missing beside it. Long runs of classes that failed are folded into
one row.

## Usage

``` r
plot_key_path(result, title = NULL, fold_after = 4L)
```

## Arguments

- result:

  A
  [`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md),
  from any of the `classify_*()` functions.

- title:

  Optional title of the figure.

- fold_after:

  A run of more than this many consecutive failed classes of the same
  level is folded into one row that counts them.

## Value

A `ggplot` object.

## Details

Requires the suggested package ggplot2.

## See also

[`key_trace_table`](https://hugomachadorodrigues.github.io/soilKey/reference/key_trace_table.md)
for the same path as a table,
[`plot_profile`](https://hugomachadorodrigues.github.io/soilKey/reference/plot_profile.md).

## Examples

``` r
res <- classify_wrb2022(make_ferralsol_canonical(), on_missing = "silent")
plot_key_path(res)
```
