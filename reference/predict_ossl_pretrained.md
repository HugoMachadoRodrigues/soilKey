# Pre-trained OSSL prediction

Applies pre-trained models for a set of soil properties to pre-processed
spectra. The models are the user's: `ossl_models`, a named list of
property models (from
[`train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md),
or any model) that each must implement a `predict(model, X)` interface
returning a data.frame with columns `value`, `pi95_low`, `pi95_high`.
soilKey ships no models. When `ossl_models` is `NULL`, the synthetic
predictor is used.
[`fill_from_spectra`](https://hugomachadorodrigues.github.io/soilKey/reference/fill_from_spectra.md)
labels the predictions `"user model"` in the provenance note, with the
library the model was trained on when it records one.

## Usage

``` r
predict_ossl_pretrained(
  X,
  properties,
  region = "global",
  ossl_models = NULL,
  ...
)
```

## Arguments

- X:

  A pre-processed numeric matrix (rows = horizons, columns =
  wavelengths).

- properties:

  Character vector of OSSL-supported property names.

- region:

  One of `"global"`, `"south_america"`, `"north_america"`, `"europe"`,
  `"africa"`.

- ossl_models:

  Optional named list of pre-trained models, keyed by property name.

- ...:

  Reserved.

## Value

A data.table with columns
`horizon_idx, property, value, pi95_low, pi95_high, n_neighbors`.
`n_neighbors` is `NA_integer_` for pre-trained models. The `"backend"`
attribute records which path was taken.

## Details

The interval is the one the model gives, clipped with the value to the
physical limits of the property. For a
[`train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
model it is a normal interval of fixed width, the prediction plus or
minus 1.96 times the cross-validated RMSE (RMSE_CV) of the model, the
same for every horizon and every spectrum, not an interval specific to
each sample (see
[`predict.soilKey_pls_model`](https://hugomachadorodrigues.github.io/soilKey/reference/predict.soilKey_pls_model.md)).
