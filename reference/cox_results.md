# Precomputed results for the `cox` vignette

The centralized `glmnet` fit, the two fits in the clear and the
encrypted single-decrypter fit of the study-stratified Cox elastic net
on [OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md) and
[OTTA_gex](https://bnaras.github.io/homomorpheR/reference/otta_gex.md).

## Usage

``` r
cox_results
```

## Format

A list with

- alpha, lambda:

  the elastic net mixing weight and the penalty weight `lambda.min`
  chosen by
  [`glmnet::cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html)
  on all records.

- cv:

  the cross-validation curve of that call: `lambda`, `cvm`, `cvsd`,
  `nzero`, and `lambda_1se`.

- beta_default, beta_glmnet:

  coefficients of the `glmnet` fit at `lambda`, at the default tolerance
  and at the tight tolerance the vignette compares with; one per column
  of
  [OTTA_gex](https://bnaras.github.io/homomorpheR/reference/otta_gex.md).

- glmnet_seconds:

  elapsed seconds of the tight fit.

- fit_pooled, fit_plain:

  the fits in the clear, with the sums formed on all records at once and
  by adding the sites' replies: `beta`, `rounds`, `residual`, and
  `step`.

- fit_enc:

  the encrypted fit, with the same four items.

- enc_seconds:

  elapsed seconds of the encrypted fit.

- versions:

  versions of `glmnet`, `openfhe.R` and `homomorpheR` that produced the
  object.

## Source

`data-raw/cox_results.R`, from `vignettes/cox.Rmd`.
