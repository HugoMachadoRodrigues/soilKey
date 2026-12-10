# Predict from a soilKey_pls_model

S3 method that applies a trained PLSR model from
[`train_pls_from_ossl`](https://hugomachadorodrigues.github.io/soilKey/reference/train_pls_from_ossl.md)
to a (pre-processed) numeric matrix and returns predictions plus a 95%
prediction interval built from the cross-validated training RMSE.

## Usage

``` r
# S3 method for class 'soilKey_pls_model'
predict(object, X, ...)
```

## Arguments

- object:

  A `soilKey_pls_model` object.

- X:

  A pre-processed numeric matrix (rows = samples, columns =
  wavelengths). Must have the same column count used at training time.

- ...:

  Reserved.

## Value

A data.frame with columns `value`, `pi95_low`, `pi95_high`, one row per
sample.

## Details

The interval is a normal one of fixed width: \\\hat{y} \pm
1.96\\\mathrm{RMSE\_{CV}}\\, where \\\mathrm{RMSE\_{CV}}\\ is the
cross-validated error of the model at its chosen number of components
(`rmse_train`). It is the same for every sample and every horizon: it
does not depend on how far a spectrum lies from the training library or
on the predicted value. Its coverage is therefore about right on average
but not for each sample: on held-out profiles (the soilKey book, ISIS
profiles) it was near 95% overall, at or above it for the middle half of
the values, and 80 to 93% for the highest quarter of values, depending
on the property.
[`predict_ossl_pretrained`](https://hugomachadorodrigues.github.io/soilKey/reference/predict_ossl_pretrained.md)
then clips the value and both ends to the physical limits of the
property, which is the only thing that narrows it. A model trained with
`validation = "none"` has no `rmse_train`, and the interval is `NA`.
