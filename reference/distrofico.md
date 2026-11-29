# Solo distrofico (SiBCS Cap 1, p 30)

V \< 50% no horizonte diagnostico subsuperficial.

## Usage

``` r
distrofico(pedon, max_v = 50, section = NULL)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- max_v:

  Numeric threshold or option (see Details).

- section:

  NULL (default), the section of the function; else the name of a
  section of the great groups, read by `.sibcs_named_section()` (since
  v0.9.458).

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md)
recording whether the diagnostic is present, the qualifying layers, and
the supporting evidence.

## Details

Since v0.9.452 (audit R21 a), in a profile with a B the base saturation
under `max_v` is tested in the maior parte of the first 100 cm of the B
(inclusive BA), as
[`eutrofico`](https://hugomachadorodrigues.github.io/soilKey/reference/eutrofico.md)
tests the high one, and no longer as its negation: where the layers of
high and of low V are exactly half and half, neither holds. A profile
with no B is read as before, as the negation of
[`eutrofico`](https://hugomachadorodrigues.github.io/soilKey/reference/eutrofico.md).
