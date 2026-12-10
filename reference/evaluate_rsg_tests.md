# Evaluate the test block of a single RSG

Given a parsed `tests` block from a YAML key entry, evaluates the
appropriate combinator and returns a list with `passed`, `evidence`,
`missing`, and (optionally) `notes`. A block names one combinator
(`all_of`, `any_of`, `none_of`, `default` or `not_implemented_v01`), and
each entry of its list names one test; a block or an entry that names
more than one is an error (since v0.9.499).

## Usage

``` r
evaluate_rsg_tests(pedon, tests)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md).

- tests:

  A `tests` block from the YAML.

## Value

A list summarising the test outcome.
