# Benchmark soilKey WRB predictions against AfSP ground truth

Benchmark soilKey WRB predictions against AfSP ground truth

## Usage

``` r
benchmark_afsp(pedons, verbose = TRUE)
```

## Arguments

- pedons:

  A list of
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  objects, as
  [`load_afsp_pedons`](https://hugomachadorodrigues.github.io/soilKey/reference/load_afsp_pedons.md)
  returns, or the list that
  [`load_afsp_sample`](https://hugomachadorodrigues.github.io/soilKey/reference/load_afsp_sample.md)
  returns (the profiles are then taken from its `$pedons`; until
  v0.9.222 that list stopped with "\$ operator is invalid for atomic
  vectors").

- verbose:

  Print progress.

## Value

List with `accuracy`, `n_compared`, `confusion`, `per_class_recall`.
Since v0.9.501 also `edition` (`"2006"`, the edition of the AfSP labels)
and `disagreement`, one value per profile: `"agree"`;
`"edition_change"`, soilKey's group differs from the reference (the
default WRB 2022 group of the 2006 code) but is among the WRB 2022
candidates of the AfSP label
([`translate_wrb_label`](https://hugomachadorodrigues.github.io/soilKey/reference/translate_wrb_label.md),
the full name where it can be read, else the code); `"key_or_data"`, it
is not among them; `NA`, not compared. `n_edition_change` counts the
second kind.
