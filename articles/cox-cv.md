# Federated Cross-Validation for the Cox Elastic Net

## The statistical problem

[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
and
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md)
fit a study-stratified Cox model with the elastic net penalty across the
sites of the ovarian cancer data, at a penalty weight \\\lambda\\ that
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html)
chose on all records. This vignette chooses \\\lambda\\ across the
sites.

In \\K\\-fold cross-validation the patients are divided into \\K\\
folds. For each fold \\k\\ the model is fitted to the patients outside
the fold, along a decreasing sequence \\\lambda_1 \> \lambda_2 \>
\dots\\, and each fit \\\hat\beta\_{-k}(\lambda_j)\\ is scored on the
patients in the fold. For the Cox model
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html)
scores a fit by the difference between its deviance on all patients and
its deviance on the patients outside the fold,

\\ \mathrm{cv}\_k(\lambda_j) \\=\\ \frac{1}{n_k} \Bigl\[
D\bigl(\hat\beta\_{-k}(\lambda_j)\bigr) -
D\_{-k}\bigl(\hat\beta\_{-k}(\lambda_j)\bigr) \Bigr\], \\

where \\n_k\\ is the number of patients in fold \\k\\. The
cross-validation curve is the mean of the \\\mathrm{cv}\_k\\ over the
folds, weighted by \\n_k\\, and \\\lambda\\ is the value that minimizes
it.

With one baseline hazard per site, \\D\\ and \\D\_{-k}\\ are sums over
the sites, and so are the \\n_k\\. Each fit is the fit of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
on a subset of every site’s records. So the whole procedure runs on sums
over the sites, provided each site knows which of its own patients are
in which fold.

## The data and the folds

``` r

library(homomorpheR)
library(survival)
library(glmnet)
data(OTTA)
OTTA_gex <- otta_gex()
data(cox_results)

n <- nrow(OTTA_gex)
p <- ncol(OTTA_gex)
alpha  <- cox_results$alpha
nfolds <- 5
```

The data are the 3,769 women with high-grade serous ovarian cancer of
Millstein et al. (2020), from 20 contributing studies, with overall
survival and the expression of 513 genes;
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
describes them. The mixing weight is \\\alpha\\ = 0.5, as there.

As in
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
reads the expression matrix from the deposit, and the chunks that use it
are shown as they were run. Their results are stored in
`cox_cv_results`.

Each site assigns its own patients to the 5 folds, within survival
status, and tells no one. In this vignette the assignments are drawn in
one pass over the sites with one seed, the code of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
so that
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html)
can be run on the same folds.

``` r

set.seed(42)
foldid <- integer(n)
for (i in split(seq_len(n), interaction(OTTA$site, OTTA$status, drop = TRUE)))
    foldid[i] <- rep_len(sample.int(nfolds), length(i))

site_data <- lapply(split(seq_len(n), OTTA$site), function(i)
    list(x = OTTA_gex[i, , drop = FALSE],
         y = Surv(OTTA$time[i], OTTA$status[i]),
         fold = foldid[i]))
```

## The protocol

Keys are generated as in
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md):
each site holds a share of the secret key, and the aggregator holds
none. Every reply below is encrypted under the joint public key, the
aggregator adds the replies, and the sum is decrypted with a partial
decryption from every site.

1.  The aggregator obtains the sequence of penalty weights from two
    rounds on all records: the moments query of
    [`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
    and the deviance and gradient at \\\beta = 0\\. The largest weight
    is the smallest at which no gene enters the model, and the sequence
    decreases from it as `glmnet`’s does.
2.  For each fold \\k\\ and each \\\lambda_j\\ in turn, the aggregator
    runs the fit of
    [`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
    with each site computing on its patients outside fold \\k\\. The fit
    at \\\lambda_j\\ starts from the fit at \\\lambda\_{j-1}\\.
3.  After each fit, one more round returns the deviance at
    \\\hat\beta\_{-k}(\lambda_j)\\ on all patients, the deviance on the
    patients outside fold \\k\\, and \\n_k\\.
4.  The aggregator stops going down the sequence when the minimum of the
    curve lies `patience` values back.

Besides what it sees in
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md),
the aggregator sees the same sums restricted to the patients outside
each fold, and the three numbers of step 3 for every fold and
\\\lambda_j\\. All are sums over all the sites.

## What a site computes

The site function and the loop of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
are installed with the package as a script.

``` r

source(system.file("scripts", "cox-enet.R", package = "homomorpheR"))
```

A query now names a fold. The site answers the two queries of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
on its patients outside that fold; fold 0 stands for no fold, that is,
all of its patients. The third kind of query is step 3 of the protocol.

``` r

local_summary_cv <- function(data, query) {
    outside <- data$fold != query$fold
    rows    <- list(x = data$x[outside, , drop = FALSE], y = data$y[outside])
    deviance_at <- function(d)
        local_summary(d, list(kind = "deviance", beta = query$beta))[1]
    switch(query$kind,
        moments  = ,
        deviance = local_summary(rows, query),
        heldout  = c(deviance_at(data), deviance_at(rows), sum(!outside)))
}
```

## What the aggregator computes

`lambda_sequence()` is step 1 of the protocol. The constants are
`glmnet`’s defaults for these data: `nlambda = 60` values, the last
\\10^{-4}\\ times the first.

``` r

lambda_sequence <- function(total, alpha, nlambda = 60, ratio = 1e-4) {
    m <- total(list(kind = "moments", fold = 0))
    p <- (length(m) - 1) / 2
    n <- m[1]
    sigma <- sqrt(m[p + 1 + seq_len(p)] / n - (m[1 + seq_len(p)] / n)^2)
    at_zero <- total(list(kind = "deviance", beta = numeric(p), fold = 0))
    lambda_max <- max(abs(at_zero[-1] / (2 * n * sigma))) / alpha
    lambda_max * ratio^(seq(0, nlambda - 1) / (nlambda - 1))
}
```

`cv_path()` is steps 2 to 4. It calls `enet_fit()` of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
with a `total` that adds the fold to every query.

``` r

cv_path <- function(total, lambda, alpha, nfolds, tol = 1e-5, patience = 5) {
    in_fold <- function(k) function(query) total(c(query, list(fold = k)))
    fits   <- vector("list", nfolds)        # the latest fit of each fold
    cvraw  <- matrix(NA_real_, nfolds, length(lambda))
    rounds <- matrix(0L, nfolds, length(lambda))
    n_k    <- numeric(nfolds)
    cvm    <- cvsd <- rep(NA_real_, length(lambda))
    for (j in seq_along(lambda)) {
        for (k in seq_len(nfolds)) {
            fits[[k]] <- enet_fit(in_fold(k), lambda[j], alpha,
                                  start = fits[[k]], tol = tol)
            h <- in_fold(k)(list(kind = "heldout", beta = fits[[k]]$beta))
            cvraw[k, j]  <- (h[1] - h[2]) / h[3]
            n_k[k]       <- h[3]
            rounds[k, j] <- fits[[k]]$rounds + 1L
        }
        cvm[j]  <- weighted.mean(cvraw[, j], n_k)
        cvsd[j] <- sqrt(weighted.mean((cvraw[, j] - cvm[j])^2, n_k) /
                        (nfolds - 1))
        if (j - which.min(cvm[seq_len(j)]) >= patience) break
    }
    done <- seq_len(j)
    list(lambda = lambda[done], cvm = cvm[done], cvsd = cvsd[done],
         rounds = rounds[, done, drop = FALSE], index_min = which.min(cvm[done]))
}
```

The fits inside the cross-validation stop at `tol = 1e-5`, a looser
tolerance than that of the final fit.

## The cross-validation in the clear

First the procedure runs on the sums of the sites’ replies in the clear.

``` r

plain_total <- function(query)
    Reduce(`+`, lapply(site_data, local_summary_cv, query = query))

lambda <- lambda_sequence(plain_total, alpha)
clear_seconds <- system.time(
    cv_clear <- cv_path(plain_total, lambda, alpha, nfolds)
)[["elapsed"]]
```

## The cross-validation under threshold keys

A reply has \\2p + 1\\, \\p + 1\\ or 3 numbers, according to the kind of
query.

``` r

cc <- openfhe.R::fhe_context("CKKS",
                             multiplicative_depth = 1L,
                             scaling_mod_size     = 59L,
                             first_mod_size       = 60L,
                             batch_size           = 2048L,
                             features             = c(openfhe.R::Feature$MULTIPARTY))
workers <- lapply(names(site_data), function(s)
    make_worker(name = s, data = site_data[[s]],
                contribution_fn = local_summary_cv))
master <- make_threshold_master("Aggregator", crypto_context = cc,
                                sites = workers)

enc_rounds <- 0L
encrypted_total <- function(query) {
    enc_rounds <<- enc_rounds + 1L
    master_aggregate(master, query,
                     len = switch(query$kind,
                                  moments = 2 * p + 1, deviance = p + 1,
                                  heldout = 3))
}

enc_seconds <- system.time({
    lambda_enc <- lambda_sequence(encrypted_total, alpha)
    cv_enc     <- cv_path(encrypted_total, lambda_enc, alpha, nfolds)
})[["elapsed"]]
```

## Cross-validation on all records

[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html) on
all records, with the same folds, is run twice on the penalty weights
that the federated procedure visited: at its default convergence
tolerance, and at the tight tolerance of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).

``` r

y_all <- stratifySurv(Surv(OTTA$time, OTTA$status), OTTA$site)
cv_glmnet <- function(...)
    cv.glmnet(OTTA_gex, y_all, family = "cox", alpha = alpha,
              foldid = foldid, lambda = cv_enc$lambda,
              cox.ties = "breslow", ...)

cv_default <- cv_glmnet()

tight_control <- list(thresh = 1e-15, maxit = 1e7,
                      epsnr = 1e-13, mxitnr = 200)
glmnet_seconds <- system.time(
    cv_tight <- cv_glmnet(control = tight_control)
)[["elapsed"]]
```

## Comparison

| Cross-validation | Index of the minimum | \\\lambda\\ at the minimum | Curve at the minimum | Standard error there | Largest difference from the tight [`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html) curve |
|:---|---:|---:|---:|---:|---:|
| federated, in the clear | 18 | 0.02304 | 6.85695 | 0.01511 | \\2.6 \times 10^{-5}\\ |
| federated, under threshold keys | 18 | 0.02304 | 6.85695 | 0.01511 | \\2.6 \times 10^{-5}\\ |
| [`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html), default tolerance | 18 | 0.02304 | 6.85693 | 0.01507 | \\7.4 \times 10^{-3}\\ |
| [`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html), tight tolerance | 18 | 0.02304 | 6.85695 | 0.01511 | \\0\\ |

Cross-validation of the elastic net fit on the ovarian cancer data over
the first 23 penalty weights: across the sites, in the clear and under
threshold keys, and on all records with
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html).
{.table .table .table-striped .table-condensed
style="margin-left: auto; margin-right: auto;"}

The federated procedure visited 23 penalty weights before it stopped.
The four curves have their minimum at the same weight, which is the
\\\lambda\\ = 0.02304 used in
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).
The weights that the aggregator derived under encryption differ from
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html)’s
own sequence by at most 2.6^{-14} in relative terms.

![Cross-validation curves on the ovarian cancer data. Points with bars:
the federated cross-validation under threshold keys, with one standard
error either side. Solid line: \`cv.glmnet()\` at the tight tolerance.
Dashed line: \`cv.glmnet()\` at its default tolerance. The vertical line
marks the minimum.](cox-cv_files/figure-html/cox-cv-fig-1.png)

Cross-validation curves on the ovarian cancer data. Points with bars:
the federated cross-validation under threshold keys, with one standard
error either side. Solid line:
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html) at
the tight tolerance. Dashed line:
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html) at
its default tolerance. The vertical line marks the minimum.

The cross-validation under threshold keys took 19,554 rounds and 49
minutes, 0.15 seconds per round. In the clear it took 91 seconds, and
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html) at
the tight tolerance took 7128 seconds.

## References

Millstein, Joshua et al. 2020. “Prognostic Gene Expression Signature for
High-Grade Serous Ovarian Cancer.” *Annals of Oncology* 31 (9): 1240–50.
<https://doi.org/10.1016/j.annonc.2020.05.019>.
