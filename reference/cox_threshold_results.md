# Precomputed results for the `cox-threshold` vignette

Precomputed results for the `cox-threshold` vignette

## Usage

``` r
cox_threshold_results
```

## Format

A list with `fit_enc` (`beta`, `rounds`, and `residual` of the fit under
threshold keys, as in
[cox_results](https://bnaras.github.io/homomorpheR/reference/cox_results.md)),
`enc_seconds` and `keygen_seconds` (elapsed seconds of that fit and of
key generation across the sites), `share_check` (a logical vector
recording that the master holds no key share and that every site holds
its own), and `versions`.

## Source

`data-raw/cox_threshold_results.R`, from `vignettes/cox-threshold.Rmd`.
