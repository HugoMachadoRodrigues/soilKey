# Classify a pedon across all three taxonomic systems

Convenience wrapper that runs
[`classify_wrb2022`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md),
[`classify_sibcs`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md),
and
[`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
on the same
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
and returns a single named list with one entry per system (plus a
`summary` table that's handy for reports).

## Usage

``` r
classify_all(
  pedon,
  systems = "all",
  on_missing = c("warn", "silent", "error"),
  include_familia = TRUE,
  include_family = FALSE,
  specifiers = FALSE,
  gapfill = FALSE,
  rules = NULL,
  ...
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- systems:

  Character vector. Any subset of the registered systems (`"wrb2022"`,
  `"sibcs"`, `"usda"`; ids and aliases as listed by
  [`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md)),
  or the literal `"all"` (default) to run every default system.

- on_missing:

  One of `"warn"` (default), `"silent"`, `"error"`. Forwarded verbatim
  to each classifier.

- include_familia:

  Forwarded to
  [`classify_sibcs`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md)
  (default `TRUE`). Has no effect on the other systems.

- include_family:

  Forwarded to
  [`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md)
  (default `FALSE`) to derive the USDA 5th-level family, and to
  [`classify_asc3`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_asc3.md)
  when it is run (the Australian family, since 0.9.292). No effect on
  the other systems.

- specifiers:

  Forwarded to
  [`classify_wrb2022`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
  (default `FALSE`) to auto-attach WRB depth specifiers. No effect on
  the other systems.

- gapfill:

  Forwarded to all three classifiers (default `FALSE` =\>
  byte-identical). Opt-in within-pedon depth gap-fill; see
  [`gapfill_within_pedon`](https://hugomachadorodrigues.github.io/soilKey/reference/gapfill_within_pedon.md).
  Applied independently per system on a deep copy, so the caller's pedon
  is never mutated.

- rules:

  v0.9.494. Rule sets to use instead of the bundled ones, as
  [`load_rules`](https://hugomachadorodrigues.github.io/soilKey/reference/load_rules.md)
  returns them: a list named by system id (`list(cssc3 = r)`), or one
  rule set when a single system is run. Forwarded to the classifiers
  that take a `rules` argument. `NULL` (default): the bundled rules.

- ...:

  Other named arguments are not used; since v0.9.494 they raise a
  warning naming them (they were silently ignored).

## Value

A named list with elements:

- `wrb` –
  [`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
  from
  [`classify_wrb2022()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
  (or `NULL` if the system was skipped or errored).

- `sibcs` – as above, from
  [`classify_sibcs()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md).

- `usda` – as above, from
  [`classify_usda()`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

- `summary` – a 1-row `data.frame` with one column per system, holding
  the resulting `$name` (or `NA` when the system was skipped / errored).
  Useful for tabulating many pedons in one shot.

## Details

Each classifier still produces its own
[`ClassificationResult`](https://hugomachadorodrigues.github.io/soilKey/reference/ClassificationResult.md)
with the full key trace and evidence grade – nothing is collapsed or
homogenised. The wrapper exists for ergonomics, not abstraction.

## Selecting a subset of systems

Pass `systems = c("wrb2022", "sibcs")` (or any other subset) to skip
systems you don't need. Default `systems = "all"` runs all three. The
systems and their aliases come from
[`soilkey_systems`](https://hugomachadorodrigues.github.io/soilKey/reference/soilkey_systems.md).

## Errors and partial results

If a single classifier raises an error, the corresponding slot of the
returned list is set to `NULL` and a one-line warning is emitted (so you
can rerun the offender on its own to see the full traceback). The other
classifiers still run and their results are returned. This matches the
spirit of `on_missing = "warn"` on the individual classifiers.

## Side effects

None. The classifiers do not mutate `pedon`; the wrapper does not attach
any side-channel state.

## See also

[`classify_wrb2022`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md),
[`classify_sibcs`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_sibcs.md),
[`classify_usda`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_usda.md).

## Examples

``` r
pr <- make_ferralsol_canonical()
all_three <- classify_all(pr)
all_three$summary
#>                                                         wrb
#> 1 Geric Rhodic Ferralsol (Clayic, Epic, Oligoeutric, Humic)
#>                                                                          sibcs
#> 1 Latossolos Vermelhos Distróficos típicos, textura argilosa, A moderado, Tmob
#>             usda
#> 1 Typic Hapludox

# WRB + USDA only (skip SiBCS):
classify_all(pr, systems = c("wrb2022", "usda"))$summary
#>                                                         wrb sibcs
#> 1 Geric Rhodic Ferralsol (Clayic, Epic, Oligoeutric, Humic)  <NA>
#>             usda
#> 1 Typic Hapludox
```
