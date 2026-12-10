# Download an OSSL subset and return an \`ossl_library\` artefact

Builds a region-filtered subset of the Vis-NIR part of the Open Soil
Spectral Library (Sanderman et al. 2024), version 1.2, and returns it in
the \`list(Xr, Yr, metadata)\` shape consumed by
[`predict_ossl_mbl`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_mbl.md),
[`predict_ossl_plsr_local`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_plsr_local.md)
and
[`train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md).

## Usage

``` r
download_ossl_subset(
  region = c("global", "south_america", "north_america", "europe", "africa", "asia",
    "oceania"),
  properties = c("clay_pct", "sand_pct", "silt_pct", "cec_cmol", "bs_pct", "ph_h2o",
    "oc_pct", "fe_dcb_pct", "caco3_pct"),
  wavelengths = 350:2500,
  endpoint = NULL,
  cache_dir = NULL,
  force = FALSE,
  verbose = TRUE,
  base_url = NULL,
  open_licence_only = TRUE
)
```

## Arguments

- region:

  One of `"global"`, `"south_america"`, `"north_america"`, `"europe"`,
  `"africa"`, `"asia"`, `"oceania"`. Filters the OSSL training rows by
  their site coordinates' continent.

- properties:

  Character vector of OSSL property names to keep in \`Yr\` (drops other
  reference columns to keep the artefact small). Defaults to the
  WRB-relevant set used by
  [`fill_from_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md).

- wavelengths:

  Integer vector of wavelengths (nm) the returned `Xr` matrix will be
  interpolated to. Defaults to Vis-NIR/SWIR (350-2500 nm at 1-nm
  resolution, 2151 columns).

- endpoint:

  Optional URL of a mirror serving prebuilt subsets, with `%s` where the
  region goes (e.g. `"https://my.mirror/ossl_%s.rds"`); also read from
  `options(soilKey.ossl_endpoint = ...)`. When neither is set, the
  subset is built from the OSSL v1.2 files.

- cache_dir:

  Cache directory; defaults to `tools::R_user_dir("soilKey", "cache")`.

- force:

  If `TRUE`, re-fetches even when a cached subset exists.

- verbose:

  If `TRUE`, emits a \`cli\` summary of the fetch.

- base_url:

  Where the OSSL v1.2 files are served; defaults to
  `getOption("soilKey.ossl_base_url")` or the public Soil Spectroscopy
  for Global Good bucket.

- open_licence_only:

  If `TRUE` (default), keeps only the datasets released under a Creative
  Commons licence (the LUCAS spectra, under the JRC licence agreement,
  are left out); the subset is then cached as `ossl_<region>.rds`, and
  as `ossl_<region>_all.rds` otherwise.

## Value

A list with elements `Xr` (numeric matrix, rows = training profiles,
columns = wavelengths in nm), `Yr` (data.frame with the requested
property columns, rows aligned to `Xr`), and `metadata` (snapshot date,
region, n profiles, source URL, and the SHA-256 of the cache file; its
`source`, `"OSSL v1.2"`, and region are written in the provenance note
of every value predicted with the library). Pass it as the
`ossl_library` argument to
[`fill_from_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md)
or
[`predict_ossl_mbl`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_mbl.md).

## Details

Since 0.9.475 the subset is built from the three public files of the
library (site, laboratory and Vis-NIR spectra: about 200 MB, downloaded
once): the prebuilt regional files the function used to fetch were never
published. The laboratory columns are mapped to the package's names
(`clay_pct`, `oc_pct`, `cec_cmol` ...), the base saturation is the sum
of the exchangeable bases over the CEC (at most 100 %), rows without a
spectrum are dropped, and the region is the continent of the site
coordinates, read from approximate continental boxes (rows without
coordinates are kept only in `"global"`). `Yr` also carries `lat`,
`lon`, `dataset`, `site_id`, `top_cm` and `bottom_cm`. The downloaded
files are kept in an `ossl_v1.2` folder of the cache, and the built
subset in `ossl_<region>.rds`, so later calls skip both the network and
the build. A mirror serving prebuilt subsets can still be used through
`endpoint`.

This function intentionally does **not** fall back to the synthetic
predictor on network failure – a missing OSSL artefact is a real
condition that the caller must handle, and silent fallback would make
benchmarks meaningless.

## References

Sanderman, J., Savage, K., Dangal, S.R.S., Duran, G., Rivard, C.,
Cardona, M.T., Sandzhieva, A., Aramian, A. & Safanelli, J.L. (2024).
Soil Spectroscopy for Global Good – the Open Soil Spectral Library
(OSSL). `https://soilspectroscopy.org/`.
