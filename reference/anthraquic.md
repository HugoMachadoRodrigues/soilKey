# Anthraquic horizon (WRB 2022, Ch 3.1.2, p. 35)

A surface horizon of mineral material, from wet-field cultivation, made
of a puddled layer and a plough pan: (1) the puddled layer has moist
colours of a hue of 7.5YR or yellower with a value of 4 or less and a
chroma of 2 or less, or of a hue of GY, B or BG with a value of 4 or
less; (2) the plough pan below it has a platy or massive structure, a
bulk density 10 % (relative) or more higher than the puddled layer, and
5 % or more oximorphic features on the biopore walls, 2.5 hue units
redder and 1 chroma unit higher than the matrix; (3) 15 cm or more in
all.

## Usage

``` r
anthraquic(pedon, min_thickness = 15, max_top_cm = 50, paddy_site = TRUE)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- min_thickness:

  Minimum thickness of the horizon, cm (15, criterion 3).

- max_top_cm:

  The layers read as the puddled layer start above this depth (cm).

- paddy_site:

  Read a recorded paddy site as standing in for the plough-pan items
  that are missing (TRUE, Hugo's decision D1). The CST key, which reads
  the paddy record itself, calls it with FALSE.

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md)
recording whether the diagnostic is present, the qualifying layers, and
the supporting evidence.

## Details

Since v0.9.496 the criteria are read from the colours, structure_type,
bulk_density_g_cm3, redoximorphic_features_pct, mottle_colors and
redox_segregations_location; a criterion whose data are not recorded is
undecided. The designations Apl, Apg and Hh (the reading of v0.3.3 to
v0.9.495) decide a criterion only where its data are missing (flagged in
`evidence$stand_in`); a layer recorded as not puddled
(`puddled = FALSE`) is no puddled layer. On a recorded paddy site
(`site$flood_irrigated`, or a `site$land_use` naming paddy or irrigated
rice) the plough-pan items whose data are missing are read as met, never
over a measured value (flagged `"paddy_site"`; Hugo, 2026-12-08, D1).
