# cran-comments.md -- soilKey 0.10.0

## Submission summary

This is an update to soilKey 0.9.403 (on CRAN since 2026-11-12).

The version number moves to 0.10.0 because the keys of five systems were
audited against their published texts and now give different names on
some profiles: WRB 2022, USDA Soil Taxonomy (13th edition), the FAO-Unesco
legends of 1974 and 1988, the Brazilian SiBCS (5th edition) and the
Canadian System of Soil Classification (3rd edition). NEWS.md lists every
change, 0.9.404 to 0.9.480, with the page or section of the text it
follows. The other changes are:

* Two figures of a classification, `plot_key_path()` and `plot_profile()`,
  which use 'ggplot2' (now in Suggests, checked with `requireNamespace()`).
* `family_control_section_usda()`, the control section of the USDA family.
* Fixes to the readers of SoilGrids and OSSL data, to the reader of the
  Canadian National Pedon Database and to the vision-language extraction.

As for earlier versions, every key is read from its published text and no
data of these systems is shipped.

### Changes users may notice

No exported function was removed. Eight exported functions gained
arguments, always after the existing ones and with a default:
`benchmark_isis()`, `classify_usda()`, `classify_usda_family()`,
`distrofico()`, `download_ossl_subset()`, `eutrofico()`,
`histic_horizon()` and `read_isis()`.

One default changed: `classify_usda()` and `classify_usda_family()` now
have `infer_temperature = FALSE` (it was `TRUE`). The soil temperature
regime of the USDA family is no longer inferred from the location unless
the user asks for it, so a call that relied on the old default returns
the family without its temperature class.

The evidence grade of a WRB result is now at most C when a test of the
Reference Soil Group key could not be decided from the data, as the
grades of the USDA, FAO, SiBCS and Canadian keys already were.

In DESCRIPTION, the Title and Description now name the seventeen systems
and Suggests gains 'ggplot2'; otherwise only Version and Date change.

### Check time

The check takes longer than ten minutes on some machines, and most of it
is the step "checking R code for possible problems". That step grows with
the amount of R code: the package keys seventeen systems in 177,000 lines
and 5,940 functions (156,000 and 5,237 in 0.9.403). Measured on the same
machine, the code-usage check went from 47 s for 0.9.403 to 54 s for this
version, 15 % more.

On win-builder R-devel, two uploads of nearly the same code took 781 s
(0.9.480; R code 407 s, installation 478 s) and 852 s (0.9.483; R code
517 s, installation 176 s). The rest of the check is short: examples 66 s,
manuals 67 s, tests 19 s, vignettes 15 s. For comparison, the CRAN checks
of 0.9.403 report 604 s on r-devel-windows-x86_64, 609 s on
r-release-windows-x86_64 and 707 s on r-release-linux-x86_64.

What the package does to keep the check short, as for 0.9.403:

* On CRAN (`NOT_CRAN` unset) `tests/testthat.R` runs a smoke set: one
  profile through each of the seventeen keys, the fixture tests of the WRB
  2022, SiBCS, USDA, CSSC and ASC keys, the `PedonRecord` class, the
  registry of systems and `classify_all()`. The full suite runs off CRAN.
* The vignettes run their code only off CRAN. The vignettes in the tarball
  were built with every chunk run.
* Examples that take more than a second are in `\donttest{}`.

## Test environments

* macOS 27 (arm64), R 4.6.2: `R CMD check --as-cran` on the built tarball
  of 0.9.479.
* win-builder, R-devel (2026-11-17 r90926 ucrt): 0.9.480 and 0.9.483.
* GitHub Actions, `R CMD check` with the full test suite: ubuntu-latest
  R-devel, R-release and R-oldrel-1; macos-latest and windows-latest
  R-release.

## R CMD check --as-cran results

On macOS: **0 errors | 0 warnings | 2 notes** on 0.9.479. One note was a
partial argument match in `switch()` (an argument `E` read as `EXPR`),
fixed in 0.9.480. The other is local only:

    * checking HTML version of manual ... NOTE
      Skipping checking HTML validation: 'tidy' doesn't look like recent
      enough HTML Tidy.

macOS ships an old `tidy`; win-builder does not give this note.

On win-builder R-devel: **Status: OK** for 0.9.480 and **1 NOTE** for
0.9.483, on the words of the new Description:

    Possibly misspelled words in DESCRIPTION:
      FAO (14:24)
      Unesco (14:28)

Both are spelled correctly: they name the FAO-Unesco soil map legends of
1974 and 1988, which the package implements.
The tarball is 9.4 MB; the installed size, 26 MB, is reported as INFO
(R code 11 MB, the rule files of the keys 5.6 MB).

## Notes for the CRAN team

* Long-running benchmark, simulation, spectral, vision-language and network
  tests run only off CRAN. Tests that need optional packages use
  `skip_if_not_installed()`.
* **No third-party data in the tarball.** No real soil observations and no
  GPL-3 material are shipped. The SoilTaxonomy datasets are read from the
  installed SoilTaxonomy package (Suggests); two KST 13th-edition JSON files
  are downloaded on first use from a pinned commit, checked by MD5 and cached
  under `tools::R_user_dir("soilKey", "cache")`, and the classification keys
  never read them. `inst/DATA-PROVENANCE.md` accounts for every data file.
* `Authors@R` declares the copyright holder (`cph`), matching LICENSE.

## Reverse dependencies

There are no reverse dependencies.

## Citation

Zenodo concept-DOI [10.5281/zenodo.19930112](https://doi.org/10.5281/zenodo.19930112)
(always resolves to the latest version); `citation("soilKey")` renders the
BibTeX entry.
