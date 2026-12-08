# Andic properties (WRB 2022)

Tests for the andic property complex – volcanic-ash-derived allophanic /
imogolitic / Al-humus material. Diagnostic of Andosols. WRB 2022 Ch
3.2.3 (p. 73), in the same layer: (Al_ox + 0.5\*Fe_ox) \>= `min_alfe`
(default 2.0%), bulk_density \<= `max_bd` (default 0.9 g/cm^3) and
phosphate_retention_pct \>= `min_p_retention` (default 85%). Since
v0.9.495 the three are required together; phosphate retention alone (\>=
70%) no longer qualifies. The volcanic-glass criterion is the separate
[`vitric_properties`](https://hugomachadorodrigues.github.io/soilKey/reference/vitric_properties.md)
diagnostic; Andosols key on (andic OR vitric) at the RSG-gate level
([`andosol`](https://hugomachadorodrigues.github.io/soilKey/reference/andosol.md)).

## Usage

``` r
andic_properties(
  pedon,
  min_alfe = 2,
  max_bd = 0.9,
  min_p_retention = 85,
  min_oc_proxy = 4,
  max_bd_proxy = 0.9
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- min_alfe:

  Minimum (Al_ox + 0.5\*Fe_ox) percent for the Al-Fe path (default 2.0).

- max_bd:

  Maximum bulk density g/cm^3 for the Al-Fe path (default 0.9).

- min_p_retention:

  Minimum phosphate retention % (default 85).

- min_oc_proxy:

  Minimum SOC % for the v0.9.80 OC+BD proxy path (default 4.0). Only
  consulted when the proxy is enabled via
  `options(soilKey.andic_oc_bd_proxy = TRUE)`.

- max_bd_proxy:

  Maximum bulk density g/cm^3 for the v0.9.80 OC+BD proxy path (default
  0.9). Only consulted when the proxy is enabled.

## Value

A
[`DiagnosticResult`](https://hugomachadorodrigues.github.io/soilKey/reference/DiagnosticResult.md).

## v0.9.313

The answer is read layer by layer and is `NA` when a value it needs is
not recorded (until v0.9.312 an undecided profile returned `FALSE`);
`evidence$layer_status` holds the answer per layer. A layer fails when
Al_ox + 0.5\*Fe_ox \< `min_alfe`, the bulk density \> `max_bd` or the
phosphate retention \< `min_p_retention` is measured. Where bulk density
is not measured, Al_ox + 0.5\*Fe_ox \>= `min_alfe` together with a pH in
NaF (`ph_naf`) \>= 9.5 in a carbonate-free layer passes, read from the
field test of WRB 2022 Ch 3.2.3; this is a proxy, named in `notes`,
`reference` and `evidence$naf_field_test`.

## v0.9.80 OC + BD proxy (opt-in)

Field-described volcanic-ash soils (e.g.\\ AfSP, KSSL/NASIS, SOTER)
routinely lack oxalate Al/Fe and phosphate retention measurements, so
the canonical paths return `NA` and Andosols cascade to other RSGs. The
genetic signature is still detectable from coarser data: very high SOC
(\>= 4-5%) plus low bulk density (\<= 0.9 g/cm^3) typical of allophanic
/ Al-humus complexation.

With `options(soilKey.andic_oc_bd_proxy = TRUE)` the function adds a
third path that fires when both canonical paths fail and the surface
horizon shows `oc_pct >= min_oc_proxy` AND
`bulk_density_g_cm3 <= max_bd_proxy` (or OC alone \>= 5% when BD is
missing). Default is `FALSE` (canonical behaviour preserved).

## v0.9.85 proxy contiguous-layer extension (opt-in)

When `options(soilKey.andic_oc_bd_proxy_extend = TRUE)` (only meaningful
with `soilKey.andic_oc_bd_proxy = TRUE`), iteratively extend the proxy
layers to include contiguous deeper layers whose
`oc_pct >= min_oc_proxy / 2` AND whose `bulk_density_g_cm3` is missing
OR `<= max_bd_proxy + 0.15`. The extension stops at the first horizon
failing either constraint, so a ferralic / argic subsoil cannot
accidentally inflate the andic thickness. Default is `FALSE` – canonical
proxy behaviour preserved.

## References

IUSS Working Group WRB (2022), Chapter 3, Andic properties.
