# Fill missing soil attributes from spectra via OSSL

Given a
[`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
carrying a `spectra$vnir` matrix (rows = horizons, columns = wavelengths
in nm), pre-processes the spectra, predicts the requested soil
properties using the chosen OSSL-backed method, and writes the
predictions into the pedon's horizons table via
`pedon$add_measurement(..., source = "predicted_spectra")`. Each call
updates the pedon's provenance log so that downstream classification can
derive an evidence grade.

## Usage

``` r
fill_from_spectra(
  pedon,
  library = "ossl",
  region = c("global", "south_america", "north_america", "europe", "africa"),
  properties = c("clay_pct", "sand_pct", "silt_pct", "cec_cmol", "bs_pct", "ph_h2o",
    "oc_pct", "fe_dcb_pct", "caco3_pct"),
  method = c("mbl", "plsr_local", "pretrained"),
  preprocess = "snv+sg1",
  k_neighbors = 100L,
  overwrite = FALSE,
  ossl_library = getOption("soilKey.ossl_library"),
  ossl_models = getOption("soilKey.ossl_models"),
  verbose = TRUE
)
```

## Arguments

- pedon:

  A
  [`PedonRecord`](https://hugomachadorodrigues.github.io/soilKey/reference/PedonRecord.md)
  with a `spectra$vnir` matrix.

- library:

  Currently only `"ossl"` is supported.

- region:

  One of `"global"`, `"south_america"`, `"north_america"`, `"europe"`,
  `"africa"`. Used only by the synthetic placeholder (and written in its
  note); the real backends use the library or models they are given,
  whose own region, if any, is the one written in the note.

- properties:

  Character vector of OSSL-supported property names to predict. Default
  covers the most-requested WRB/SiBCS-relevant attributes.

- method:

  One of `"mbl"`, `"plsr_local"`, `"pretrained"`.

- preprocess:

  Pre-processing pipeline; passed to
  [`preprocess_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/preprocess_spectra.md).

- k_neighbors:

  Number of neighbours for memory-based methods.

- overwrite:

  If `FALSE` (default), only fill cells whose existing provenance is
  weaker than `predicted_spectra`.

- ossl_library:

  Optional OSSL library object (see
  [`predict_ossl_mbl`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_mbl.md)).
  Defaults to `getOption("soilKey.ossl_library")`, so a library set once
  reaches every call, including gap-fill from
  [`classify_all`](https://hugomachadorodrigues.github.io/soilKey/reference/classify_all.md)`(gapfill = list(method = "spectra"))`.
  Without one the predictions are synthetic placeholders.

- ossl_models:

  Optional named list of pretrained models (see
  [`predict_ossl_pretrained`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_pretrained.md)).
  Defaults to `getOption("soilKey.ossl_models")`.

- verbose:

  If `TRUE`, prints a cli summary.

## Value

The mutated pedon, invisibly. Provenance entries with
`source = "predicted_spectra"` are added per (horizon, property).

## Details

By default, predicted values do **not** overwrite measured values (the
`add_measurement()` authority logic protects them). Setting
`overwrite = TRUE` forces overwrite of any non-measured value.

Each value written carries a provenance note
`"<source>/<method>; PI95=[low, high]"` (plus `"; k=<n>"` for the
memory-based methods). `<source>` names what produced the number: the
library passed as `ossl_library` (its `metadata$source`, e.g.
`"OSSL v1.2"` from
[`download_ossl_subset`](https://hugomachadorodrigues.github.io/soilKey/reference/download_ossl_subset.md)
or the `source_label` of
[`read_spectral_library`](https://hugomachadorodrigues.github.io/soilKey/reference/read_spectral_library.md),
followed by the library's region when it records one), or, for
`method = "pretrained"`, the user's model:
`"user model trained on <library>"` when the model records the library
it was trained on
([`train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
does), and `"user model"` otherwise. Every model of the pretrained path
is the user's (passed as `ossl_models`); soilKey ships none. Without a
library or models the note reads `"SYNTHETIC/<method>/<region>"`.

The 95% interval is the backend's. For the pretrained PLS models of
[`train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
it is not specific to each sample: it is a normal interval of fixed
width, the prediction plus or minus 1.96 times the cross-validated RMSE
(RMSE_CV) of the model, the same width for every horizon and every
spectrum, narrowed only where it is clipped to the physical limits of
the property (see
[`predict.soilKey_pls_model`](https://hugomachadorodrigues.github.io/soilKey/reference/predict.soilKey_pls_model.md)).
The memory-based backends (`"mbl"`, `"plsr_local"`) build theirs from
the standard deviation
[`resemble::mbl()`](https://l-ramirez-lopez.github.io/resemble/reference/mbl.html)
gives for each sample.
[`pi_to_confidence`](https://hugomachadorodrigues.github.io/soilKey/reference/pi_to_confidence.md)
turns the interval into the confidence stored beside the value.

## See also

[`preprocess_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/preprocess_spectra.md),
[`predict_ossl_mbl`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_mbl.md),
[`predict_ossl_plsr_local`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_plsr_local.md),
[`predict_ossl_pretrained`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_pretrained.md),
[`pi_to_confidence`](https://hugomachadorodrigues.github.io/soilKey/reference/pi_to_confidence.md).
