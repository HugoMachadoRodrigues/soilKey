# Duripa (SiBCS Cap 2, p 74; v0.7)

A subsurface horizon cemented by silica, continuous or in 50 % or more
of the volume of another horizon, very firm or extremely firm and
brittle when moist (p. 74).

## Usage

``` r
duripa(pedon, ...)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- ...:

  Ignored.

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md)
recording whether the diagnostic is present, the qualifying layers, and
the supporting evidence.

## Details

Since v0.9.450 (audit A24) the horizon of the book: a layer with a
duripan of 50 % or more of its volume (`duripan_pct`), or one the survey
designates as cemented by silica ("qm": Bqm, Cqm), or one strongly
cemented or indurated (`cementation_class`) whose designation names
silica ("q"). Until v0.9.449 the WRB duric horizon (10 % of durinodes),
which is not a pan. The cementation is a field observation, absent where
not recorded.
