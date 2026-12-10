# Technic features (WRB 2022): the Technosols key

The key to the Technosols of WRB 2022 Chapter 4 (p. 97), as worded since
v0.9.500. A soil passes with item 1 (1.a, 1.b and 1.c together) or item
2:

- 1.a:

  one or both of: (i) \\\ge\\ `artefacts_min_pct` (20%) artefacts by
  volume, weighted average, in the upper `max_top_cm` (100 cm) or to a
  limiting layer, whichever is shallower; (ii) a layer \\\ge\\
  `layer_min_thickness_cm` (10 cm) thick starting \\\le\\
  `layer_max_top_cm` (50 cm) with \\\ge\\ `layer_min_pct` (80%)
  artefacts, weighted average;

- 1.b:

  no layer containing artefacts that qualifies as an argic, duric,
  ferralic, ferric, fragic, hydragric, natric, nitic, petrocalcic,
  petroduric, petrogypsic, petroplinthic, pisoplinthic, plinthic, spodic
  or vertic horizon starting \\\le\\ 100 cm, unless buried (designation
  suffix `b`);

- 1.c:

  no limiting layer starting \\\le\\ `limiting_max_top_cm` (10 cm),
  unless it consists of artefacts (technic hard material);

- 2:

  a continuous geomembrane (`geomembrane_present`) or technic hard
  material (`technic_hardmaterial_pct` \\\ge\\ `hardmaterial_min_pct`,
  95%, or an asphalt or concrete designation,
  [`technic_hard_material`](https://hugomachadorodrigues.github.io/soilKey/reference/technic_hard_material.md))
  starting \\\le\\ `hardmaterial_max_top_cm` (100 cm).

Artefacts, technic hard material and geomembranes are field
observations: where they are not recorded they are read as absent, and
`notes` says so. Until v0.9.499 only 1.a.i, the geomembrane and technic
hard material starting \\\le\\ 5 cm (the WRB 2014/2015 rule) were
tested.

## Usage

``` r
technic_features(
  pedon,
  artefacts_min_pct = 20,
  max_top_cm = 100,
  hardmaterial_min_pct = 95,
  hardmaterial_max_top_cm = 100,
  layer_min_pct = 80,
  layer_min_thickness_cm = 10,
  layer_max_top_cm = 50,
  limiting_max_top_cm = 10
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- artefacts_min_pct:

  Minimum weighted-average artefacts of criterion 1.a.i (default 20).

- max_top_cm:

  Depth (cm) of the window of criterion 1.a.i and of the geomembrane
  (default 100).

- hardmaterial_min_pct:

  Minimum cover (%) of technic hard material (default 95: continuous, or
  free space \< 5% of its horizontal extension, Ch 3.3.18).

- hardmaterial_max_top_cm:

  Maximum upper limit (cm) of technic hard material (default 100; 5
  until v0.9.499).

- layer_min_pct, layer_min_thickness_cm, layer_max_top_cm:

  Criterion 1.a.ii: artefacts (default 80%), thickness (10 cm) and upper
  limit (50 cm) of the layer.

- limiting_max_top_cm:

  Criterion 1.c: upper limit (cm) of a limiting layer that excludes the
  soil (default 10).

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md);
`evidence$criteria` holds the answer of each criterion (`NA` where not
evaluated because the outcome was already settled).

## References

IUSS Working Group WRB (2022), Chapter 4, Technosols (p. 97).
