# Fragipa (SiBCS Cap 2, p 73-74; v0.7)

Reuso de
[`fragic`](https://hugomachadorodrigues.github.io/soilKey/reference/fragic.md)
(WRB v0.3.3): horizonte subsuperficial endurecido quando seco, baixa MO,
BD elevada, quebradicidade.

## Usage

``` r
fragipa(pedon, ...)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- ...:

  Passed to
  [`fragic()`](https://hugomachadorodrigues.github.io/soilKey/reference/fragic.md).

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md)
recording whether the diagnostic is present, the qualifying layers, and
the supporting evidence.

## Details

Since v0.9.450 (audit A16, reading R14 a) a horizon the survey
designates with "x" (Bx, Btx, Cx) is a fragipa, of 15 cm or more of
adjoining layers, unless its dry consistence is recorded and is not
hard, very hard or extremely hard (p. 73). The book gives no
bulk-density limit; the WRB fragic horizon (1.65 g/cm3) still counts
where it holds. The fragipa is a field observation: where neither shows
it, it is absent.
