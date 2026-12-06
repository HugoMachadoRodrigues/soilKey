# How to submit a soilKey update to CRAN

The submission goes through the CRAN web form, which the maintainer fills
in and confirms by an email link. Nothing in this repository submits
anything. This folder is in `.Rbuildignore` and does not ship.

soilKey is already on CRAN (0.9.403, 2026-11-12), so every submission is
an update. The plan for 0.10.0 is in `cran-comments.md`, which is the text
that goes in the form's comment box.

## 1. The release commit

On a branch from `main`, in one commit:

- `DESCRIPTION`: `Version` set to the release number and `Date` to the
  day of the commit.
- `NEWS.md`: a heading for the release number above the development
  entries, with a short summary of what changed since the CRAN version.
- `cran-comments.md`: the version in its title, the check times and the
  results of the checks below.

Merge it with the GitHub checks green: Ubuntu with R-devel, R-release and
R-oldrel-1; macOS and Windows with R-release; pkgdown.

## 2. Build the tarball

From a clean clone of `main`, never from a git worktree:

```bash
git clone https://github.com/HugoMachadoRodrigues/soilKey.git soilKey
NOT_CRAN=true R CMD build soilKey
```

The vignettes run their code only when `NOT_CRAN` is `"true"`. Without it
the HTML vignettes in the tarball have the code and no output, while
`cran-comments.md` says they were built with every chunk run.

Check the size of `soilKey_<version>.tar.gz`. CRAN asks for about 10 MB at
most; 0.9.479 was 9.4 MB.

## 3. Check the tarball

```bash
R CMD check --as-cran soilKey_<version>.tar.gz
```

The expected result is 0 errors and 0 warnings. On macOS a NOTE on HTML
validation comes from the old `tidy` the system ships; it does not appear
on CRAN. Any other NOTE goes in `cran-comments.md` with its reason, or is
fixed.

A local `--as-cran` run checks the examples twice, once plainly and once
with `--run-donttest`. Win-builder (0.9.480) ran them once, without the
`\donttest{}` parts, so slow examples placed there do not count in its
check time.

## 4. Win-builder

Upload the same tarball to R-devel and R-release:

```bash
curl -T soilKey_<version>.tar.gz ftp://win-builder.r-project.org/R-devel/
curl -T soilKey_<version>.tar.gz ftp://win-builder.r-project.org/R-release/
```

The results come by email to the maintainer, usually within the hour.
CRAN's incoming check must finish in about 10 minutes; 0.9.403 took 479 s
on R-devel and 527 s on R-release, and 0.9.480 took 781 s on R-devel, most
of it in "checking R code for possible problems" (407 s). That step grows
with the amount of R code, and win-builder's times vary from run to run. Put the times and any NOTE in `cran-comments.md`.

## 5. Submit

At <https://cran.r-project.org/submit.html>: the maintainer's name and the
address in `DESCRIPTION`, the tarball, and the text of `cran-comments.md`
in the comment box. CRAN then sends a confirmation link to that address.

## 6. After acceptance

- Tag the release commit `v<version>` and publish a GitHub release.
  Zenodo's GitHub integration archives it under the concept DOI
  10.5281/zenodo.19930112; if it does not, run the `zenodo.yaml` workflow
  by hand from the Actions tab.
- Update the README, which gives the CRAN version in its status table and
  in the note at its foot.
- Keep at least one to two months before the next update, as the CRAN
  policy asks.

If CRAN asks for changes, fix them on `main`, raise the version by one
patch number and go through steps 2 to 5 again, answering each point in
the comment box.
