# Precomputed results for the `cox-cv` vignette

Cross-validation of the study-stratified Cox elastic net on
[OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md) and
[OTTA_gex](https://bnaras.github.io/homomorpheR/reference/otta_gex.md),
carried out across the sites and, for comparison, on all records with
[`glmnet::cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html).

## Usage

``` r
cox_cv_results
```

## Format

A list with

- lambda, lambda_enc:

  the sequence of penalty weights derived from the sites' sums in the
  clear and under encryption.

- cv_clear, cv_enc:

  the federated cross-validation in the clear and under threshold keys:
  `lambda` (the weights visited), `cvm`, `cvsd`, `rounds` (a folds by
  weights matrix), and `index_min`.

- cv_default, cv_tight:

  `cv.glmnet()` on the same weights and folds, at the default and at a
  tight tolerance: `lambda`, `cvm`, `cvsd`, and `index_min`.

- clear_seconds, enc_seconds, glmnet_seconds:

  elapsed seconds of `cv_clear`, `cv_enc`, and `cv_tight`.

- enc_rounds:

  the number of encrypted sums that `lambda_enc` and `cv_enc` took.

- versions:

  versions of `glmnet`, `openfhe.R` and `homomorpheR` that produced the
  object.

## Source

`data-raw/cox_cv_results.R`, from `vignettes/cox-cv.Rmd`.
