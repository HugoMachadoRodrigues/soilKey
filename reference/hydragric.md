# Hydragric horizon (WRB 2022, Ch 3.1.17, pp. 49-50)

A subsurface horizon of mineral material, from wet-field cultivation,
directly under an anthraquic horizon
([`anthraquic`](https://hugomachadorodrigues.github.io/soilKey/reference/anthraquic.md)),
each of whose subhorizons has (a) grey reductimorphic features (moist
value 4 or more, chroma 2 or less) around the biopore walls, (b) 15 % or
more oximorphic features inside the aggregates, (c) 15 % or more on the
biopore walls (both 2.5 hue units redder and 1 chroma unit higher than
the matrix), or (d) a dithionite Fe 1.5 times or more the weighted
average of the puddled layer; 10 cm or more thick.

## Usage

``` r
hydragric(pedon, min_thickness = 10, paddy_site = TRUE)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- min_thickness:

  Minimum thickness, cm (10, criterion 3).

- paddy_site:

  Passed to the anthraquic reading (see
  [`anthraquic`](https://hugomachadorodrigues.github.io/soilKey/reference/anthraquic.md)).

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md)
recording whether the diagnostic is present, the qualifying layers, and
the supporting evidence.

## Details

Since v0.9.496 the items are read from mottle_colors,
redoximorphic_features_pct, redox_segregations_location and fe_dcb_pct
(Mn-dith has no column, so a lower Fe leaves item d undecided). The
designations Bg, Brg and Bdg decide a layer only where its data leave it
undecided (flagged in `evidence$stand_in`).
