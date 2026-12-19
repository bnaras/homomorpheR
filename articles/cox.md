# Distributed Stratified Cox Regression

## The statistical problem

The Cox proportional hazards model relates the hazard of a patient with
covariates \\x_i\\ to an unspecified baseline hazard \\h_0(t)\\,

\\ h(t \mid x_i) \\=\\ h_0(t) \\ \exp(\beta^\top x_i), \\

and \\\beta\\ is estimated from the partial log-likelihood

\\ \ell(\beta) \\=\\ \sum\_{i: \delta_i = 1} \left\[\\ \beta^\top x_i
\\-\\ \log\\\\\sum\_{j \in R_i} \exp(\beta^\top x_j) \\\right\], \\

where \\\delta_i\\ is the event indicator and \\R_i\\ is the set of
patients at risk at the event time \\t_i\\.

In a *stratified* Cox model each site \\s\\ has its own baseline hazard
and all sites share \\\beta\\. A risk set then holds patients of one
site only, and the partial log-likelihood is a sum over sites,

\\ \ell(\beta) \\=\\ \sum\_{s=1}^{S} \ell_s(\beta), \\

in which \\\ell_s\\ depends on the records of site \\s\\ alone. The same
holds for the deviance \\D(\beta) = \sum_s D_s(\beta)\\, where
\\D_s(\beta) = 2\\(\ell_s^{\text{sat}} - \ell_s(\beta))\\ and
\\\ell_s^{\text{sat}}\\ does not depend on \\\beta\\, and for its
gradient.

With many covariates the fit is penalized. The elastic net (Zou and
Hastie 2005), as `glmnet` defines it for the Cox model (Friedman et al.
2010; Simon et al. 2011), minimizes

\\ \frac{1}{2n}\\ D(\beta) \\+\\ \lambda \sum\_{j=1}^{p} \left\[\\
\alpha\\ \lvert \gamma_j \rvert + \tfrac{1}{2}(1-\alpha)\\ \gamma_j^2
\\\right\], \qquad \gamma_j = \sigma_j \beta_j , \\

where \\n\\ is the number of patients and \\\sigma_j\\ is the standard
deviation of covariate \\j\\ over all patients (with divisor \\n\\). The
penalty is a function of \\\beta\\ and of the \\\sigma_j\\ only. So a
party that knows \\n\\, the \\\sigma_j\\, and, at any \\\beta\\ it
chooses, the sums \\D(\beta)\\ and \\\nabla D(\beta)\\ over the sites
can carry out the fit. In this vignette the sites send their terms of
those sums encrypted under CKKS, and the party running the fit, the
master, decrypts the sums only.

## The data

`OTTA` and the matrix that
[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
returns hold the public deposit of the study of Millstein et al. (2020)
(GEO series GSE132342): 3,769 women with high-grade serous ovarian
cancer, with overall survival in days (2,475 deaths; follow-up is
censored at 3,650 days) and the expression of 513 genes measured in the
tumor on the NanoString platform, on the \\\log_2\\ scale. The samples
come from 20 contributing studies, and each study is a site here. A
study may itself span several hospitals. The sites have from 11 to 660
patients.

`OTTA` is part of the package. The expression matrix is too large for
it; on first use
[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
downloads the deposit from NCBI GEO, reads the matrix from it, and keeps
a copy. The chunks below that use the matrix are shown as they were run.
Their results are stored in `cox_results`, and the tables of this
vignette are made from them.

``` r

library(homomorpheR)
library(survival)
library(glmnet)
data(OTTA)
OTTA_gex <- otta_gex()

n <- nrow(OTTA_gex)
p <- ncol(OTTA_gex)
site_data <- lapply(split(seq_len(n), OTTA$site), function(i)
    list(x = OTTA_gex[i, , drop = FALSE],
         y = Surv(OTTA$time[i], OTTA$status[i])))
```

| Site | Patients | Deaths |
|:-----|---------:|-------:|
| AOC  |      572 |    451 |
| AOV  |       71 |     34 |
| BRO  |       73 |     39 |
| CNI  |       65 |     26 |
| DOV  |      660 |    497 |
| GER  |       11 |     10 |
| HAW  |       64 |     45 |
| LAX  |       28 |     24 |
| MAY  |      365 |    234 |
| NCO  |      421 |    306 |
| POC  |       77 |     43 |
| POL  |       44 |     31 |
| RTR  |       82 |     61 |
| SEA  |      238 |    144 |
| SRF  |      137 |     56 |
| TRI  |      143 |     25 |
| UKO  |      123 |     79 |
| USC  |       43 |     30 |
| VAN  |      424 |    242 |
| WMH  |      128 |     98 |

The 20 contributing studies of the ovarian cancer data. {.table .table
.table-striped .table-condensed
style="margin-left: auto; margin-right: auto;"}

``` r

alpha <- 0.5
```

The model is the Cox model with one baseline hazard per site, all 513
genes as covariates, the elastic net penalty with \\\alpha\\ = 0.5, and
Breslow’s treatment of tied death times. The models of Millstein et al.
(2020) also include age and stage and allow for delayed entry of
patients into the risk sets; the deposit has no entry times, and the
fits here use the genes only.

## The centralized fit

If all records were in one place,
[`cv.glmnet()`](https://glmnet.stanford.edu/reference/cv.glmnet.html)
would choose \\\lambda\\ by cross-validation and
[`glmnet()`](https://glmnet.stanford.edu/reference/glmnet.html) would
fit the model. The folds are drawn within site and survival status, so
each fold has its share of every site’s deaths.

``` r

y_all <- stratifySurv(Surv(OTTA$time, OTTA$status), OTTA$site)

set.seed(42)
foldid <- integer(n)
for (i in split(seq_len(n), interaction(OTTA$site, OTTA$status, drop = TRUE)))
    foldid[i] <- rep_len(sample.int(5), length(i))

cv <- cv.glmnet(OTTA_gex, y_all, family = "cox", alpha = alpha,
                foldid = foldid, nlambda = 60, cox.ties = "breslow")
lam <- cv$lambda.min
beta_default <- as.numeric(coef(cv, s = "lambda.min"))
```

The fit that the federated fits are compared with is run at \\\lambda\\
= `lambda.min` to a much tighter convergence tolerance than `glmnet`’s
default.

``` r

tight_control <- list(thresh = 1e-15, maxit = 1e7,
                      epsnr = 1e-13, mxitnr = 200)
glmnet_seconds <- system.time(
    tight <- glmnet(OTTA_gex, y_all, family = "cox", alpha = alpha,
                    lambda = cv$lambda[cv$lambda >= lam],
                    cox.ties = "breslow", control = tight_control)
)[["elapsed"]]
beta_glmnet <- as.numeric(coef(tight, s = lam))
```

Cross-validation chooses \\\lambda\\ = 0.02304, and the tight fit
selects 136 of the 513 genes. It takes 531 seconds. At the default
tolerance the fit at the same \\\lambda\\ selects 145 genes, and its
coefficients differ from those of the tight fit by up to 0.015.
[`vignette("cox-cv")`](https://bnaras.github.io/homomorpheR/articles/cox-cv.md)
carries out the cross-validation across the sites; here \\\lambda\\ is
taken as given.

## The protocol

The master generates a CKKS key pair and gives the public key to every
site.

Once, before the fit:

1.  The master asks each site for its number of patients and, for each
    gene, the sum and the sum of squares of the expression values.
2.  Each site encrypts these \\2p + 1\\ numbers under the public key and
    returns them.
3.  The master adds the encrypted replies and decrypts the sum, which
    gives \\n\\ and the \\\sigma_j\\.

At each round of the fit:

1.  The master sends the current \\\beta\\ to the sites.
2.  Each site computes \\D_s(\beta)\\ and \\\nabla D_s(\beta)\\ on its
    own records, encrypts these \\p + 1\\ numbers under the public key,
    and returns them.
3.  The master adds the encrypted replies, decrypts the sum, and takes
    one step of its optimizer in the clear.

The master sees \\n\\, each gene’s sum and sum of squares over all
patients, and at every round the deviance and its gradient summed over
the sites. It receives each site’s reply encrypted and decrypts only the
sum. It does hold the secret key, so the sites must trust it not to
decrypt a single reply.
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md)
removes that trust: there the sites hold shares of the key and the
master holds none.

## What a site computes

A site answers two kinds of query.
[`coxnet.deviance()`](https://glmnet.stanford.edu/reference/coxnet.deviance.html)
and [`coxgrad()`](https://glmnet.stanford.edu/reference/coxgrad.html)
are `glmnet`’s functions for the Cox deviance and the gradient of the
partial log-likelihood with respect to the linear predictor.

``` r

local_summary <- function(data, query) {
    switch(query$kind,
        moments  = c(nrow(data$x), colSums(data$x), colSums(data$x^2)),
        deviance = {
            eta <- drop(data$x %*% query$beta)
            dev <- coxnet.deviance(pred = eta, y = data$y,
                                   std.weights = FALSE, cox.ties = "breslow")
            g   <- coxgrad(eta, data$y, rep(1, length(eta)),
                           std.weights = FALSE, cox.ties = "breslow")
            c(dev, -2 * drop(crossprod(data$x, g)))
        })
}
```

## What the master computes

The master minimizes the penalized objective by proximal gradient steps
with acceleration (Beck and Teboulle 2009). It works with \\\gamma\\,
and writes \\f(\gamma) = D(\beta)/(2n)\\ with \\\beta_j =
\gamma_j/\sigma_j\\. A step of size \\t\\ from a point \\v\\ moves along
the gradient and then applies the penalty,

\\ \gamma^{+}\_j \\=\\ \frac{\operatorname{sign}(u_j)\\\max(\lvert
u_j\rvert - t\lambda\alpha,\\ 0)} {1 + t\lambda(1-\alpha)}, \qquad u =
v - t\\\nabla f(v). \\

The step size is halved until \\f(\gamma^{+}) \le f(v) + \nabla
f(v)^\top(\gamma^{+} - v) + \lVert \gamma^{+} - v \rVert^2 / (2t)\\. The
acceleration is restarted by the gradient test of O’Donoghue and Candès
(2015). The fit stops when \\\max_j \lvert \gamma_j - \gamma^{+}\_j
\rvert\\, for a step of size 1 from \\\gamma\\, falls below `tol`.

The function below takes `total`, a function that returns the sum of the
sites’ replies to a query. Each call of `evaluate()` is one round of the
fit. `start` is an earlier fit to continue from, at another \\\lambda\\
for instance;
[`vignette("cox-cv")`](https://bnaras.github.io/homomorpheR/articles/cox-cv.md)
uses it.

``` r

soft <- function(u, t, lambda, alpha)
    sign(u) * pmax(abs(u) - t * lambda * alpha, 0) /
        (1 + t * lambda * (1 - alpha))

enet_fit <- function(total, lambda, alpha, start = NULL,
                     tol = 1e-9, max_rounds = 20000L) {
    m <- if (is.null(start)) total(list(kind = "moments")) else start$moments
    p <- (length(m) - 1) / 2
    n <- m[1]
    sigma <- sqrt(m[p + 1 + seq_len(p)] / n - (m[1 + seq_len(p)] / n)^2)

    rounds <- 0L
    evaluate <- function(gamma) {
        rounds <<- rounds + 1L
        tot <- total(list(kind = "deviance", beta = gamma / sigma))
        list(f = tot[1] / (2 * n), grad = tot[-1] / (2 * n * sigma))
    }

    x <- if (is.null(start)) numeric(p) else start$gamma   # the current gamma
    t <- if (is.null(start)) 1 else start$step             # the step size
    v <- x; at_v <- evaluate(v)           # the point the next step starts from
    theta <- 1; residual <- Inf
    while (rounds < max_rounds) {
        repeat {                          # one step, halving t as needed
            x_new  <- soft(v - t * at_v$grad, t, lambda, alpha)
            at_new <- evaluate(x_new)
            d <- x_new - v
            if (at_new$f <= at_v$f + sum(at_v$grad * d) + sum(d * d) / (2 * t) +
                1e-14 * abs(at_v$f)) break               # allow for rounding
            t <- t / 2
        }
        residual <- max(abs(x_new - soft(x_new - at_new$grad, 1, lambda, alpha)))
        if (residual < tol) { x <- x_new; break }
        if (sum((v - x_new) * (x_new - x)) > 0) {        # restart
            theta <- 1
            x <- x_new; v <- x_new; at_v <- at_new
        } else {                                         # accelerate
            theta_new <- (1 + sqrt(1 + 4 * theta^2)) / 2
            v <- x_new + ((theta - 1) / theta_new) * (x_new - x)
            x <- x_new; theta <- theta_new
            at_v <- evaluate(v)
        }
    }
    list(beta = x / sigma, rounds = rounds, residual = residual,
         gamma = x, step = t, moments = m)
}
```

## The fit in the clear

Two fits without encryption come first. In the first, `total` applies
the site function to all records at once, with the sites as strata. In
the second it applies the site function to each site’s records and adds
the replies.

``` r

all_records <- list(x = OTTA_gex,
                    y = stratifySurv(Surv(OTTA$time, OTTA$status), OTTA$site))
pooled_total <- function(query) local_summary(all_records, query)
fit_pooled <- enet_fit(pooled_total, lam, alpha)

plain_total <- function(query)
    Reduce(`+`, lapply(site_data, local_summary, query = query))
fit_plain <- enet_fit(plain_total, lam, alpha)
```

## The encrypted fit

A site’s reply to the first query has \\2p + 1\\ = 1027 numbers, and
`batch_size`, the number of values one encrypted value holds, is set to
the next power of two. `scaling_mod_size` is raised from 50 to 59 for
extra precision, and `first_mod_size = 60`, the library default, is set
explicitly.

``` r

cc <- openfhe.R::fhe_context("CKKS",
                             multiplicative_depth = 1L,
                             scaling_mod_size     = 59L,
                             first_mod_size       = 60L,
                             batch_size           = 2048L)
keys <- openfhe.R::key_gen(cc)

workers <- lapply(names(site_data), function(s)
    make_worker(name = s, data = site_data[[s]],
                contribution_fn = local_summary))
master <- make_ckks_master("Master", crypto_context = cc, keypair = keys)
set_workers(master, workers)
```

[`master_aggregate()`](https://bnaras.github.io/homomorpheR/reference/master_aggregate.md)
runs one round: it passes the query to every site, adds the encrypted
replies, and decrypts the first `len` numbers of the sum. The loop is
the one used in the clear.

``` r

encrypted_total <- function(query)
    master_aggregate(master, query,
                     len = if (query$kind == "moments") 2 * p + 1 else p + 1)

enc_seconds <- system.time(
    fit_enc <- enet_fit(encrypted_total, lam, alpha)
)[["elapsed"]]
```

## Comparison

| Sums formed | Rounds | Genes selected | Same genes as `glmnet` | Largest \\\lvert\hat\beta - \hat\beta\_{\text{all records}}\rvert\\ | Largest \\\lvert\hat\beta - \hat\beta\_{\texttt{glmnet}}\rvert\\ |
|:---|---:|---:|:---|---:|---:|
| on all records at once | 1178 | 136 | yes | \\0\\ | \\1.9 \times 10^{-5}\\ |
| by adding the sites’ replies | 1178 | 136 | yes | \\1.2 \times 10^{-14}\\ | \\1.9 \times 10^{-5}\\ |
| under encryption | 1178 | 136 | yes | \\6.6 \times 10^{-14}\\ | \\1.9 \times 10^{-5}\\ |

The elastic net fit on the ovarian cancer data with the sums formed in
three ways, against the fit on all records at once and against the tight
`glmnet` fit. {.table .table .table-striped .table-condensed
style="margin-left: auto; margin-right: auto;"}

The three fits take the same number of rounds and select the genes that
`glmnet` selects. The encrypted fit took 90 seconds, or 0.077 seconds
per round.

## References

Beck, Amir, and Marc Teboulle. 2009. “A Fast Iterative
Shrinkage-Thresholding Algorithm for Linear Inverse Problems.” *SIAM
Journal on Imaging Sciences* 2 (1): 183–202.
<https://doi.org/10.1137/080716542>.

Friedman, Jerome, Trevor Hastie, and Robert Tibshirani. 2010.
“Regularization Paths for Generalized Linear Models via Coordinate
Descent.” *Journal of Statistical Software* 33 (1): 1–22.
<https://doi.org/10.18637/jss.v033.i01>.

Millstein, Joshua et al. 2020. “Prognostic Gene Expression Signature for
High-Grade Serous Ovarian Cancer.” *Annals of Oncology* 31 (9): 1240–50.
<https://doi.org/10.1016/j.annonc.2020.05.019>.

O’Donoghue, Brendan, and Emmanuel Candès. 2015. “Adaptive Restart for
Accelerated Gradient Schemes.” *Foundations of Computational
Mathematics* 15 (3): 715–32.
<https://doi.org/10.1007/s10208-013-9150-3>.

Simon, Noah, Jerome Friedman, Trevor Hastie, and Robert Tibshirani.
2011. “Regularization Paths for Cox’s Proportional Hazards Model via
Coordinate Descent.” *Journal of Statistical Software* 39 (5): 1–13.
<https://doi.org/10.18637/jss.v039.i05>.

Zou, Hui, and Trevor Hastie. 2005. “Regularization and Variable
Selection via the Elastic Net.” *Journal of the Royal Statistical
Society: Series B (Statistical Methodology)* 67 (2): 301–20.
<https://doi.org/10.1111/j.1467-9868.2005.00503.x>.
