# Ferralic horizon (WRB 2022)

Tests whether any horizon meets the ferralic horizon criteria. The
ferralic horizon is a subsurface horizon resulting from long and intense
weathering, characterized by very low cation exchange capacity per unit
clay – the canonical "low-activity clay" signal that defines the
Ferralsol RSG.

## Usage

``` r
ferralic(
  pedon,
  min_thickness = 30,
  max_cec = NULL,
  engine = NULL,
  cec_inclusive = FALSE
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- min_thickness:

  Minimum thickness in cm (default 30).

- max_cec:

  CEC (1M NH4OAc, pH 7) per kg clay that a ferralic horizon must stay
  below (default `NULL` = 16 in soilkey engine, 20 in aqp engine; see
  `engine`).

- engine:

  One of `"soilkey"` (default; strict 16 cmol_c/kg-clay threshold per
  WRB 2022) or `"aqp"` (relaxed 20 cmol_c/kg-clay – a regional tolerance
  that accommodates Brazilian / SOTERLAC Latossolos data, where
  Embrapa-style Mehlich/Ca+Mg+K+Al sum often reads ~17-20 on profiles
  that the canonical NRCS / WRB definition would accept as ferralic).
  `NULL` reads `getOption("soilKey.diagnostic_engine")`. The numeric
  threshold can also be overridden directly via
  `options(soilKey.ferralic_max_cec = ...)`.

- cec_inclusive:

  `FALSE` (default): the CEC must be below `max_cec`, as WRB 2022 writes
  it ("\< 16 cmolc kg-1 clay"). `TRUE` accepts a value equal to the
  limit, as USDA's oxic horizon does ("16 cmol(+) or less");
  [`oxic_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/oxic_usda.md)
  uses it.

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md).

## Details

Sub-tests called:

- `test_ferralic_texture` – texture sandy loam or finer.

- `test_cec_per_clay` – CEC / clay \< 16 (or \< 20 under
  `engine = "aqp"`) cmol_c/kg clay. Until v0.9.212 a value equal to the
  limit passed; WRB 2022 Ch 3.1.10 criterion 3 is "\< 16 cmolc kg-1
  clay".

- `test_ferralic_thickness` – thickness \>= 30 cm (of the horizon since
  v0.9.310).

v0.3.1 alignment with WRB 2022 Ch 3.1.10 (p. 44): the older "ECEC \<= 12
cmol_c/kg clay" gate was removed because it is not in the canonical text
– only CEC (1M NH4OAc, pH 7) \< 16 is required.

v0.9.67 regional tolerance: BDsolos RJ benchmark (n=722 perfis) showed
88/115 Latossolos failing the strict 16-cmol gate because Embrapa lab
methodology often reads CEC at 17-20 on profiles that are unambiguously
Latossolos by every other criterion. The `engine = "aqp"` threshold of
20 closes that gap without redefining the WRB threshold itself; users
targeting strict WRB 2022 fidelity should keep `engine = "soilkey"`.

v0.9.499 (Hugo, 2026-12-09): the other criteria of WRB 2022 Ch 3.1.10
(p. 44) are read in each layer: \\\ge\\ 8% clay (criterion 1; a
measurement, undecided when not recorded unless the field texture class
is a clay-rich one); \< 80% coarse fragments (criterion 2; a field
observation, absent when not recorded); \< 10% weatherable minerals in
the 0.05-0.2 mm fraction (criterion 4; `weatherable_minerals_pct`, which
hardly any data set records: not recorded is read as met, as the USDA
oxic horizon reads it, and the notes say so); no andic or vitric
properties (criterion 5; a layer that
[`andic_properties`](https://hugomachadorodrigues.github.io/soilKey/reference/andic_properties.md)
or the vitric test finds so is not ferralic, an undecided one is not
excluded). The thickness is that of the run of adjoining layers that
meet them all. Water-dispersible clay is not a criterion of the ferralic
horizon: the Ferralsols key reads it (Ch 4, p. 110, in
[`ferralsol`](https://hugomachadorodrigues.github.io/soilKey/reference/ferralsol.md)),
and the horizon normally has \< 10% of it (additional information). Rock
structure is not a criterion of the WRB 2022 ferralic horizon at all.

## References

IUSS Working Group WRB (2022). *World Reference Base for Soil
Resources*, 4th edition. International Union of Soil Sciences, Vienna.
Chapter 3.1.10 – Ferralic horizon (p. 44).
