# Classify a pedon in the Indonesian national soil classification (KTN 2014)

Keys a pedon through the Indonesian national soil classification,
*Klasifikasi Tanah Nasional*, as published in its 2014 edition (Subardja
et al. 2014, *Petunjuk Teknis Klasifikasi Tanah Nasional, Edisi-1*): the
20 Jenis Tanah (soil kinds) of the key of Lampiran 2, in its order
(Organosol, Litosol, Umbrisol, Renzina, Aluvial, Regosol, Grumusol,
Arenosol, Andosol, Latosol, Molisol, Kambisol, Gleisol, Nitosol,
Podsolik, Mediteran, Planosol, Podsol, Oksisol, Lateritik), and under
each its Macam Tanah (113 in all, 116 names with the Litosol, Umbrisol
and Renzina, which have none), coded with the symbols of Lampiran 3
(`"Bd"`: Kambisol Distrik). The key follows the 2014 edition, not the
second edition of 2016, which soilKey does not hold.

## Usage

``` r
classify_id_ktn2014(
  pedon,
  rules = NULL,
  on_missing = c("warn", "silent", "error"),
  gapfill = FALSE
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- rules:

  Optional pre-loaded rule set (`load_rules("id_ktn2014")`).

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`.

- gapfill:

  Opt-in within-pedon gap-fill, as in
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Value

A
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with `system_id` `"id_ktn2014"`, the deepest class decided in `name`,
the Jenis in `rsg_or_order`, the classes of each level in `levels`
(codes of Lampiran 3), the key trace and `provisional_because`.

## Details

The key of 2014 copies the FAO-Unesco Legend of 1974 with some numbers
of the Keys to Soil Taxonomy, so its criteria are read with soilKey's
FAO 1974 readers and the readings Hugo decided for that legend, with the
national numbers: 50 cm of organic material for the Organosol, 20 cm to
rock for the Litosol, B horizons 25 cm thick (the oxic B 30 cm, its CEC
of the clay by NH4OAc), a bulk density below 0.90 for the Andosol, a
base saturation of 35 % between the Podsolik and the Mediteran, the
Latosol and Molisol of the national key, and an organic-carbon stock of
12 kg per m2 to 1 m for the Humik units. The decisions taken on
2026-12-09 and 2026-12-14 are recorded in
`system.file("rules", "id_ktn2014", "readings.yaml", package = "soilKey")`.

**Where the name stops.** Each Jenis asks its own criteria; the key has
no residual Jenis, so a soil no Jenis takes is
`"[Not classified in the KTN 2014 (Edisi-1)]"`. A class the data leave
undecided stops the name (sheet item 31): an undecided Macam keyed
before the one that passed leaves the name at the Jenis; an undecided
Jenis keyed before the one that passed leaves the name undecided between
them (`"[Undecided in the ...: ...]"`). A decision resting on a reader
of another system that stands in for an undecided FAO 1974 criterion
(the USDA or WRB horizons, the WRB andic properties, the rubbed fibre)
caps the evidence grade at C.

## References

Subardja, D.S., Ritung, S., Anda, M., Sukarman, Suryani, E. and
Subandiono, R.E. (2014). Petunjuk Teknis Klasifikasi Tanah Nasional.
Edisi-1. Balai Besar Penelitian dan Pengembangan Sumberdaya Lahan
Pertanian, Badan Penelitian dan Pengembangan Pertanian, Bogor.

## See also

[`make_id_ktn2014_example`](https://hugomachadorodrigues.github.io/soilKey/reference/make_id_ktn2014_example.md),
[`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md).

## Examples

``` r
res <- classify_id_ktn2014(make_id_ktn2014_example("kambisol"),
                           on_missing = "silent")
res$name
#> [1] "Kambisol Kromik"
res$levels
#>   level code            name
#> 1 jenis    B        Kambisol
#> 2 macam   Bc Kambisol Kromik
```
