# Translate a WRB label of an older edition into WRB 2022

Reads a soil name written in WRB 1998, 2006 (with its 2007 update), 2014
or 2015 and gives the WRB 2022 (4th edition) Reference Soil Groups it
can stand for, a default among them, the 2022 readings of its qualifiers
and flags that say how far the translation can be trusted. The
translation follows the correspondence tables of
`inst/extdata/wrb_correspondence/`, built from the texts of each pair of
consecutive editions; they are not keys. A name translated from an older
edition is not a WRB 2022 classification: with `pedon`, the profile is
classified with
[`classify_wrb2022`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_wrb2022.md)
and the result is set against the candidates.

## Usage

``` r
translate_wrb_label(
  label,
  from = c("1998", "2006", "2007", "2014", "2015"),
  pedon = NULL
)
```

## Arguments

- label:

  Character vector of WRB names.

- from:

  The edition of the labels: one of `"1998"`, `"2006"`, `"2007"`,
  `"2014"`, `"2015"` (also `"WRB06"` or `2006`), one value or one per
  label. It must be given. AfSP "WRB06" labels are read as 2006.

- pedon:

  Optional
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  (one label) or list of them, one per label.

## Value

A data frame, one row per label: `label`, `edition`, `rsg_read` (the
group as read, in its edition), `rsg_default`, `rsg_candidates` (the
2022 candidates, default first, separated by "; "), `n_candidates`,
`resolved_by` (the qualifier(s) of the old name that chose the default),
`name_default` (a 2022 name built from the default group and the 2022
readings of the old qualifiers that its lists hold; a provisional name,
since 2022 qualifiers that need data are not added), `qualifiers_2022`
(the default reading of each old qualifier, "-" for none), `ambiguous`,
`inferred`, `inferred_from_isis`, `unresolved`, `notes`; with `pedon`
also `soilkey_rsg` and `compatible` (`"compatible"`, the 2022 group of
the profile is among the candidates; `"not compatible"`; `"undecided"`,
no group from the key or no group read from the label). The attribute
`"details"` holds, for each label, the candidate groups with their
conditions, paths and pages, and the candidates of each qualifier.

## Details

The label may be written in the syntax of its edition: 1998 qualifiers
before the group name (with the combining forms "Calcari-", "Eutri-"),
2006 and 2007 prefix qualifiers before it and suffix qualifiers in
brackets, 2014 and 2015 principal qualifiers before it and supplementary
ones in brackets, with specifiers (Epi-, Endo-, Bathy-, ...). The group
may be singular or plural, or its two-letter code ("AB"), which is read
in any edition; a qualifier code ("cr") is read only when it names a
single qualifier of that edition, otherwise the label is ambiguous and
the candidates are named. A name of another edition is read in the
nearest edition that has it, with a note.

The full old name resolves a group that splits where it can: an Abruptic
Stagnic Albeluvisol points to the Planosols, an Umbric one to the
Umbrisols, a Technolithic Leptosol of 2015 to the Technosols
(`resolvers.csv`). A resolver changes only the default: the other
candidates, the old group among them, stay listed. Without such a
qualifier the default is the target the texts indicate (the Retisols for
the Albeluvisols, Stagnic ones included: ISRIC named all three Stagnic
Albeluvisols of ISIS Retisols in 2022).

Flags: `ambiguous`, the group has more than one 2022 candidate (which
one needs the profile data); `inferred`, the default rests on a target
the texts do not state (inferred from the order of the keys and their
exclusion lists); `inferred_from_isis`, the default rests on a 2015-2022
row added after a check against ISIS profiles that ISRIC named in an
older edition and in 2022 (the Plinthosols that take a plinthic,
pisoplinthic or petroplinthic horizon of any group keyed after them; the
Ferralsols that become argic groups), so not an independent result;
`unresolved`, the group could not be read, or a qualifier has no 2022
reading (a qualifier dropped without equivalent, such as Hyperochric or
Solodic, a name printed without a definition, or the 1998 Dystric and
Eutric, which need the base saturation by depth). Since v0.9.501
(decisions of 2026-12-09).

## See also

[`wrb06_code_to_rsg`](https://hugomachadorodrigues.github.io/soilKey/reference/wrb06_code_to_rsg.md);
the tables and their sources in
`system.file("extdata", "wrb_correspondence", "README.md", package = "soilKey")`.

## Examples

``` r
translate_wrb_label("Haplic Albeluvisol (Ferric)", from = "2006")
#>                         label edition     rsg_read rsg_default
#> 1 Haplic Albeluvisol (Ferric)    2006 Albeluvisols    Retisols
#>                                                      rsg_candidates
#> 1 Retisols; Gleysols; Plinthosols; Planosols; Stagnosols; Umbrisols
#>   n_candidates resolved_by name_default qualifiers_2022 ambiguous inferred
#> 1            6        <NA>      Retisol  Haplic; Ferric      TRUE    FALSE
#>   inferred_from_isis unresolved
#> 1              FALSE      FALSE
#>                                                                                                                            notes
#> 1 Albeluvisols (WRB 2006) has 6 WRB 2022 candidates; which one needs the data; not in the WRB 2022 lists of the Retisols: Ferric
tr <- translate_wrb_label("Abruptic Stagnic Albeluvisol", from = "2006")
tr[, c("rsg_default", "resolved_by")]
#>   rsg_default      resolved_by
#> 1   Planosols Abruptic+Stagnic
x <- translate_wrb_label(c("Calcari-Gleyic Luvisols", "Hyperochric Calcisol", "AB"),
                         from = c("1998", "2006", "2007"))
x[, c("label", "rsg_default", "n_candidates", "ambiguous", "unresolved")]
#>                     label rsg_default n_candidates ambiguous unresolved
#> 1 Calcari-Gleyic Luvisols    Luvisols           24      TRUE      FALSE
#> 2    Hyperochric Calcisol   Calcisols            5      TRUE       TRUE
#> 3                      AB    Retisols            6      TRUE      FALSE
attr(x, "details")[[3]]$rsg[, c("to_name", "is_default", "conditions")]
#>         to_name is_default
#> 622    Retisols       TRUE
#> 625    Gleysols      FALSE
#> 627 Plinthosols      FALSE
#> 623   Planosols      FALSE
#> 624  Stagnosols      FALSE
#> 626   Umbrisols      FALSE
#>                                                                                                                                                                                                                                                                                                             conditions
#> 622                                                                                                                                                           2007>2014: argic horizon starting within 100 cm with retic properties at its upper boundary and no earlier 2014 RSG met -> Retisols (the default target)
#> 625                                                                                                                                                                                              2007>2014: layer 25 cm or more thick starting within 40 cm with gleyic properties and reducing conditions -> Gleysols
#> 627 2007>2014: argic horizon starting within 100 cm with retic properties at its upper boundary and no earlier 2014 RSG met -> Retisols (the default target) | 2015>2022: plinthic, pisoplinthic or petroplinthic horizon starting > 50 and <= 100 cm (a plinthic one without a stagnic layer above it) -> Plinthosols
#> 623                                                                                                                                                                                         2007>2014: abrupt textural difference within 100 cm with a stagnic layer 5 cm or more thick above or below it -> Planosols
#> 624                                                                                                                                                         2007>2014: stagnic properties (reductimorphic plus oximorphic colours 50 percent or more) and reducing conditions throughout the upper 50 cm -> Stagnosols
#> 626                                                                                                                                                                                                                                              2007>2014: umbric (or mollic, or hortic) horizon present -> Umbrisols
# \donttest{
translate_wrb_label("Haplic Ferralsol (Rhodic)", from = "2006",
                    pedon = make_ferralsol_canonical())$compatible
#> [1] "compatible"
# }
```
