# Precomputed encrypted Cox elastic net consensus-ADMM results

Result objects from the encrypted stratified Cox elastic net
consensus-ADMM demonstration on the
[OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md) /
[OTTA_gex](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
data: the centralized `glmnet` fit of
[cox_results](https://bnaras.github.io/homomorpheR/reference/cox_results.md)
on the standardized scale, the same fit recovered by consensus ADMM in
the clear with
[CVXR](https://www.cvxgrp.org/CVXR/reference/CVXR-package.html) local
solves, and the encrypted threshold-FHE fit, whose standardization and
consensus rounds run under encryption. The iterated ADMM runs are
expensive, so they are computed once and shipped here; the manuscript
and the `cvxr-cox-enet` vignette load this object instead of recomputing
(see Details).

## Usage

``` r
cvxr_consensus
```

## Format

A named list with components

- params:

  list of the run constants: `ALPHA` and `LAMBDA` (the elastic net
  weights, from
  [cox_results](https://bnaras.github.io/homomorpheR/reference/cox_results.md)),
  `RHO` (ADMM penalty), `MAX_ITER`, `TOL`, and `CORES` (cores used for
  the sites' local solves).

- sigma:

  numeric vector, one per gene; pooled standard deviations, for the
  back-transform to the original scale.

- gamma_glmnet:

  numeric vector, one per gene; the centralized `glmnet` coefficients on
  the standardized scale.

- z_ref:

  consensus-ADMM coefficients computed in the clear (cleartext
  reference), standardized scale.

- z_enc:

  consensus-ADMM coefficients under threshold FHE, standardized scale.

- top8:

  indices of the eight largest coefficients of `z_enc`.

- trajectory_top:

  matrix, iterations by 8; the encrypted consensus iterate \\z^t\\ of
  those eight genes at each ADMM iteration.

- n_iter_ref, n_iter_enc:

  iterations to convergence for the cleartext and encrypted runs.

- pool_agree:

  list `n`, `mu`, `sigma`: max absolute disagreement between the
  encrypted and cleartext pooled standardization moments.

- seconds_ref, seconds_enc:

  elapsed seconds of the two runs.

- versions:

  versions of `CVXR`, `clarabel`, `openfhe.R` and `homomorpheR` that
  produced the object.

## Details

The `cvxr-cox-enet` vignette is the single source of truth.
`data-raw/cvxr_consensus.R` extracts its code chunks with
[`knitr::purl()`](https://rdrr.io/pkg/knitr/man/knit.html) into
`inst/scripts/cvxr-consensus.R`, runs that script, and saves the result.
The openfhe-jss manuscript reads the labeled chunks of the generated
script with
[`knitr::read_chunk()`](https://rdrr.io/pkg/knitr/man/read_chunk.html),
so the code displayed there is exactly the code that produced these
results. Find the installed copy with
`system.file("scripts", "cvxr-consensus.R", package = "homomorpheR")`.

## See also

[OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md),
[OTTA_gex](https://bnaras.github.io/homomorpheR/reference/otta_gex.md),
[cox_results](https://bnaras.github.io/homomorpheR/reference/cox_results.md)
