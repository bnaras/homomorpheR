# Federated Cox Elastic Net via Consensus ADMM

## Introduction

This vignette runs the threshold-FHE consensus-ADMM protocol on a real,
high-dimensional survival problem: the study-stratified Cox model with
the elastic net penalty on the ovarian cancer data of Millstein et al.
(2020), the model and the data of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).

The `cox` and `cox-threshold` vignettes run an optimizer at the master,
which asks the sites for the deviance and its gradient at each round.
That does not work for [CVXR](https://cvxr.rbind.io), which does not
call a function we supply: it converts a symbolic problem once to a
standard form and passes that to a solver. Instead we use *federated
consensus ADMM* (Boyd, Parikh, Chu, Peleato and Eckstein, 2011). The
global problem is split into per-site subproblems, each solved by
[CVXR](https://cvxr.rbind.io) in the clear, and only the cross-site
*consensus average* is encrypted. Disciplined parametrized programming
(DPP) keeps the per-site solves fast: between iterations only the
`Parameter` values change, not the problem structure.

We develop the fit in two passes. First we run the whole thing in the
clear: standardize, and solve the consensus ADMM with an ordinary
unencrypted average, checking against the centralized `glmnet` fit of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).
Then we put it under threshold FHE, replacing each cross-site sum — the
standardization moments and the per-iteration consensus average — with
one round of the encrypted-summation primitive, and confirm the
encrypted fit reproduces the in-the-clear reference.

> **Reproducibility and verification.** The code chunks in this vignette
> *are* the pipeline; they are gated `eval = RECOMPUTE` and do not run
> when the vignette builds (every ADMM iteration repeats the per-site
> [CVXR](https://cvxr.rbind.io) solves). The displayed numbers come from
> `data(cvxr_consensus)`, which was produced by extracting these chunks
> with [`knitr::purl()`](https://rdrr.io/pkg/knitr/man/knit.html) and
> running them. To verify the results, do the same:
>
> ``` r
>
> vig <- system.file("doc", "cvxr-cox-enet.Rmd",
>                    package = "homomorpheR")
> RECOMPUTE <- TRUE                                  # un-gate the chunks
> src <- knitr::purl(vig, output = tempfile(fileext = ".R"), quiet = TRUE)
> source(src)                                        # runs the pipeline (about an hour)
> fresh <- cvxr_consensus                            # just recomputed
> data(cvxr_consensus, package = "homomorpheR")      # the shipped copy
> max(abs(fresh$z_enc - cvxr_consensus$z_enc))       # small, not zero
> ```
>
> Threshold key generation is randomized, so a re-run reproduces the
> shipped coefficients up to CKKS approximation noise, not bit-for-bit.
> This `purl()`-then-[`source()`](https://rdrr.io/r/base/source.html) is
> exactly what `data-raw/cvxr_consensus.R` does to build the shipped
> object. Building the vignette with the environment variable
> `HOMOMORPHER_RECOMPUTE=true` runs the chunks in place, and every
> number displayed then comes from that run.

## The global problem and its consensus split

The data are 3,769 women with high-grade serous ovarian cancer, with
overall survival and the expression of \\p = 513\\ genes, from \\N =
20\\ contributing studies. Each study is a site. With per-site
standardized design matrices \\X_k \in \mathbb{R}^{n_k \times p}\\,
event times \\t_k\\, status \\\delta_k\\, a shared coefficient \\\gamma
\in \mathbb{R}^p\\ on the standardized scale, and the per-stratum Cox
partial log-likelihood \\\ell_k\\ in Breslow form, the global problem is
the one `glmnet` solves,

\\ \min\_{\gamma \in \mathbb{R}^p}\\
-\frac{1}{n}\sum\_{k=1}^{N}\ell_k(\gamma)\\+\\\lambda\\P\_\alpha(\gamma),
\qquad P\_\alpha(\gamma) = \alpha\lVert\gamma\rVert_1 +
\tfrac{1}{2}(1-\alpha)\lVert\gamma\rVert_2^2 , \\

with \\n\\ the total number of patients. The mixing weight \\\alpha =
0.5\\ and the penalty weight \\\lambda = 0.02304\\ are those of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).

Because the partial likelihood factorizes additively across strata, the
consensus split introduces per-site copies \\x_k\\ and a global
consensus \\z\\:

\\ \min\_{\\x_k\\,\\z}\\ \sum_k\Bigl(-\tfrac{1}{n}\ell_k(x_k)\Bigr) +
\lambda P\_\alpha(z) \quad\text{s.t.}\quad x_k = z,\\ \forall k, \\

with augmented-Lagrangian iteration

\\ \begin{aligned} x_k^{t+1} &= \arg\min_x -\tfrac{1}{n}\ell_k(x) +
\tfrac{\rho}{2}\lVert x - z^t + u_k^t\rVert_2^2,\\ z^{t+1} &=
S\_{1/(N\rho)}\\\Bigl(\tfrac{1}{N}\sum_k (x_k^{t+1}+u_k^t)\Bigr),\\
u_k^{t+1} &= u_k^t + (x_k^{t+1}-z^{t+1}), \end{aligned} \\

where
\\S\_\tau(v)=\operatorname{sign}(v)\max(\|v\|-\tau\lambda\alpha,0)\\/\\(1+\tau\lambda(1-\alpha))\\
is the proximal map of \\\tau\lambda P\_\alpha\\. The \\x\\-update is
the per-site [CVXR](https://cvxr.rbind.io) solve; the \\z\\-update needs
the cross-site average \\\bar w=\tfrac1N\sum_k(x_k+u_k)\\, which
traverses the encrypted channel at every iteration; the proximal map is
closed-form at the aggregator and adds no cryptographic depth.

The pipeline needs `survival` and [CVXR](https://cvxr.rbind.io)
alongside the encryption packages.

``` r

library(survival)
library(CVXR)
library(openfhe.R)
library(homomorpheR)
```

## The federated fit in the clear

We load the data, split them by study, and keep each site’s raw
expression matrix, event times, and status. The expression matrix is not
in the package;
[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
reads it from the deposit, which it downloads on first use, as in
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).
The penalty weights and the centralized `glmnet` fit come from
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).

``` r

data(OTTA,        package = "homomorpheR")  # 3769 patients: survival, study
OTTA_gex <- otta_gex()                      # 3769 patients x 513 genes
data(cox_results, package = "homomorpheR")  # lambda and the glmnet fit
stopifnot(identical(OTTA$ID, rownames(OTTA_gex)))  # rows aligned

sites_raw <- lapply(levels(OTTA$site), function(s) {
    idx <- which(OTTA$site == s)
    list(name = s, X = OTTA_gex[idx, ], time = OTTA$time[idx],
         status = OTTA$status[idx])
})
names(sites_raw) <- levels(OTTA$site)
N_sites <- length(sites_raw)
N_total <- sum(vapply(sites_raw, function(s) nrow(s$X), 1L))
P       <- ncol(OTTA_gex)
ALPHA   <- cox_results$alpha
LAMBDA  <- cox_results$lambda
```

We standardize the features so the penalty applies uniformly across
predictors on different scales. The pooled mean and variance are
additive over sites: site \\k\\ contributes \\S_k=\sum\_{i\in k}x_i\\
and \\Q_k=\sum\_{i\in k}x_i^2\\, from which \\\mu=\tfrac1{n}\sum_k S_k\\
and \\\sigma^2=\tfrac1{n}\sum_k Q_k-\mu^2\\. In the clear this is a pair
of `colSums`.

``` r

pool_plain <- function(sites, n_total) {
    s <- Reduce(`+`, lapply(sites, function(s) colSums(s$X)))
    q <- Reduce(`+`, lapply(sites, function(s) colSums(s$X^2)))
    mu     <- s / n_total
    sigma2 <- pmax(q / n_total - mu^2, .Machine$double.eps)
    list(mu = mu, sigma = sqrt(sigma2))
}
## Each site standardizes its own rows with the pooled moments.
standardize <- function(sites, pool) lapply(sites, function(s) list(
    name = s$name,
    X    = sweep(sweep(s$X, 2, pool$mu, "-"), 2, pool$sigma, "/"),
    time = s$time, status = s$status))
pool      <- pool_plain(sites_raw, N_total)
sites_std <- standardize(sites_raw, pool)
sigma     <- pool$sigma
```

The target is the centralized `glmnet` fit of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
run there to a tight tolerance, on the standardized scale.

``` r

gamma_glmnet <- cox_results$beta_glmnet * sigma
```

The distributed fit splits the objective into per-site subproblems tied
by a consensus variable. Each local problem is built so DPP applies:
\\z\\ and \\u\\ enter as `Parameter`s whose values change every ADMM
iteration while the symbolic structure does not; \\X_k\\, time, status,
and \\\rho\\ are constants.

Let \\\tau_1 \< \dots \< \tau_G\\ be the distinct death times at site
\\k\\, with \\d_b\\ deaths at \\\tau_b\\ and risk set \\R_b\\. With
\\\eta = X_k x\\, the Breslow partial log-likelihood is

\\ -\ell_k(x) \\=\\ \sum\_{b=1}^{G} d_b \log\\\sum\_{j \in R_b}
e^{\eta_j} \\-\\ \sum\_{i:\\\delta_i = 1} \eta_i . \\

Written with one
[`log_sum_exp()`](https://www.cvxgrp.org/CVXR/reference/log_sum_exp.html)
per death time, a patient enters as many exponentials as there are risk
sets that contain her. The local problem instead has one more variable
\\s_b\\ per death time, standing for \\\log\sum\_{j\in R_b}e^{\eta_j}\\.
The risk set \\R_b\\ is the block \\B_b\\ of patients with time in
\\\[\tau_b, \tau\_{b+1})\\ together with \\R\_{b+1}\\, so the
constraints

\\ \sum\_{j \in B_b} e^{\eta_j - s_b} \\+\\ e^{s\_{b+1} - s_b} \\\le\\
1, \qquad b = 1, \dots, G \\

(without the second term for \\b = G\\) say that \\s_b \ge
\log\sum\_{j\in R_b}e^{\eta_j}\\, and minimizing \\\sum_b d_b s_b -
\sum\_{i:\delta_i=1}\eta_i\\ makes them hold with equality. Each patient
now enters one exponential.

``` r

RHO <- 0.1

build_local <- function(X_k, time_k, status_k, rho, n_total) {
    ord   <- order(time_k)
    t_o   <- time_k[ord]; stat_o <- status_k[ord]
    tau   <- sort(unique(t_o[stat_o == 1]))      # the distinct death times
    block <- findInterval(t_o, tau)              # 0: before the first death
    keep  <- block > 0                           # the rows in some risk set
    X_o   <- X_k[ord[keep], , drop = FALSE]
    block <- block[keep]; dead <- stat_o[keep] == 1
    G     <- length(tau); nr <- nrow(X_o); p <- ncol(X_o)
    d     <- tabulate(block[dead], nbins = G)    # deaths at each death time

    x  <- Variable(p); zp <- Parameter(p); up <- Parameter(p)
    s  <- Variable(G)
    ## Sparse constants are wrapped in Constant(): a sparse Matrix times
    ## a CVXR expression otherwise dispatches to the Matrix package.
    B  <- Matrix::sparseMatrix(i = seq_len(nr), j = block, x = 1,
                               dims = c(nr, G))
    in_block <- Constant(Matrix::t(B)) %*% exp(X_o %*% x - Constant(B) %*% s)
    cons <- if (G > 1) {
        D <- Matrix::sparseMatrix(i = rep(seq_len(G - 1), 2),
                                  j = c(seq_len(G - 1) + 1, seq_len(G - 1)),
                                  x = rep(c(1, -1), each = G - 1),
                                  dims = c(G - 1, G))        # s[b+1] - s[b]
        list(in_block[1:(G - 1)] + exp(Constant(D) %*% s) <= 1,
             in_block[G] <= 1)
    } else list(in_block <= 1)
    nll <- sum(d * s) - sum(colSums(X_o[dead, , drop = FALSE]) * x)
    aug <- (rho / 2) * sum_squares(x - zp + up)
    list(prob = Problem(Minimize(nll / n_total + aug), cons),
         x = x, zp = zp, up = up)
}
solve_local <- function(L, z, u) {
    value(L$zp) <- z; value(L$up) <- u
    suppressMessages(suppressWarnings(
        psolve(L$prob, solver = "CLARABEL", verbose = FALSE)))
    as.numeric(value(L$x))
}
sites_problem <- lapply(sites_std, function(s)
    build_local(s$X, s$time, s$status, RHO, N_total))
```

The ADMM driver below is the whole federated algorithm. How the
cross-site average is formed is left to its `consensus` argument, a
function of the per-site \\(x_k,u_k)\\ vectors. Everything else (the
local [CVXR](https://cvxr.rbind.io) solves, the \\z\\-update, the dual
update, the stopping rule) is ordinary R. We call it now with an
unencrypted average, and later, unchanged, with an encrypted one.

A note on the constants. We fix \\\rho = 0.1\\ and a cap of 1000
iterations, and stop when the absolute rule `primal < TOL && dual < TOL`
holds, with `TOL = 10^{-4}`; the primal residual is \\\bigl(\sum_k\lVert
x_k^{t+1}-z^{t+1}\rVert^2\bigr)^{1/2}\\ and the dual residual is
\\\rho\sqrt{N}\lVert z^{t+1}-z^t\rVert\\. The sites’ solves within an
iteration do not depend on one another, and the driver runs them on
`CORES` cores at a time. The first iteration runs them in this process,
where [CVXR](https://cvxr.rbind.io) compiles each problem once.

``` r

MAX_ITER <- 1000L; TOL <- 1e-4
CORES <- parallel::detectCores(logical = FALSE)
enet_prox <- function(v, tau)
    sign(v) * pmax(abs(v) - tau * LAMBDA * ALPHA, 0) /
        (1 + tau * LAMBDA * (1 - ALPHA))

run_admm <- function(sites_problem, consensus) {
    site_x <- replicate(N_sites, rep(0, P), simplify = FALSE)
    site_u <- replicate(N_sites, rep(0, P), simplify = FALSE)
    z_curr <- rep(0, P); trajectory <- list()
    for (iter in seq_len(MAX_ITER)) {
        site_x <- parallel::mclapply(seq_len(N_sites), function(i)
            solve_local(sites_problem[[i]], z_curr, site_u[[i]]),
            mc.cores = if (iter == 1L) 1L else CORES)
        stopifnot(all(vapply(site_x, is.numeric, NA)), !anyNA(unlist(site_x)))
        w_avg  <- consensus(site_x, site_u)
        z_new  <- enet_prox(w_avg, 1 / (N_sites * RHO))
        site_u <- Map(function(u, x) u + (x - z_new), site_u, site_x)
        primal <- sqrt(sum(vapply(site_x, function(x) sum((x - z_new)^2), 0)))
        dual   <- RHO * sqrt(N_sites) * sqrt(sum((z_new - z_curr)^2))
        z_curr <- z_new; trajectory[[iter]] <- z_new
        if (primal < TOL && dual < TOL) break
    }
    list(z = z_curr, trajectory = trajectory)
}

plain_consensus <- function(site_x, site_u)
    Reduce(`+`, Map(`+`, site_x, site_u)) / length(site_x)

seconds_ref <- system.time(
    ref <- run_admm(sites_problem, plain_consensus)
)[["elapsed"]]
z_ref      <- ref$z
n_iter_ref <- length(ref$trajectory)
```

In the clear the consensus is a single line — the average of the
\\(x_k+u_k)\\ vectors. The unencrypted ADMM stops after 302 iterations
and matches the centralized `glmnet` fit to 6.4 × 10⁻⁵ in maximum
absolute coefficient difference on the standardized scale.

## The same fit under threshold FHE

Three quantities cross a site boundary: the standardization moments
\\(S_k,Q_k)\\ with the site’s number of patients, and, at each ADMM
iteration, the consensus sum \\\sum_k(x_k+u_k)\\ and the squared primal
residuals \\\lVert x_k-z\rVert^2\\ of the stopping rule. `run_admm`
forms the primal residual in the clear here; in a deployment it is one
more sum of the same kind. Each of the first two is a sum over sites, so
each becomes one round of the same threshold-FHE summation primitive the
master/worker fits use: every site encrypts its contribution under the
joint public key, the aggregator adds the encrypted contributions, and
the total is recovered by \\n\\-of-\\n\\ partial decryption. For the
consensus, the encrypted total is first scaled by \\1/N\\, so what is
decrypted is the average \\\bar w\\. The local
[CVXR](https://cvxr.rbind.io) work and `run_admm` are untouched.

We use the same threshold infrastructure as `cox-threshold.Rmd`: a CKKS
context with `Feature$MULTIPARTY` and
[`make_threshold_master()`](https://bnaras.github.io/homomorpheR/reference/make_threshold_master.md),
which runs the key-generation chain through the sites. Each site
generates its own share and keeps it; only public keys move along the
chain, so no party — the aggregator included — ever holds the joint
secret.

So the sites have to exist before the aggregator does. Here we give each
study a site object to hold its share.

``` r

cc <- fhe_context("CKKS",
                  multiplicative_depth = 1L,
                  scaling_mod_size     = 59L,
                  first_mod_size       = 60L,
                  batch_size           = 2048L,
                  features             = c(Feature$MULTIPARTY))

key_sites <- lapply(names(sites_raw), function(s)
    make_worker(s, data = NULL, contribution_fn = function(data, theta) NULL))

master <- make_threshold_master("Aggregator",
                                crypto_context = cc, sites = key_sites)
```

Apart from the encrypted values in each round, this setup is the only
exchange between the aggregator and the sites. Each site kept its own
secret share and a copy of the public parameters, and everything below
encrypts with `encrypt(site, value)`, which uses those parameters.
`site_params(site)` returns them as an `OpenFHEParams` object. Its class
has two properties, the crypto context and the joint public key, and
none for a key share:

``` r

homomorpheR::OpenFHEParams
```

    ## <homomorpheR::OpenFHEParams> class
    ## @ parent     : <homomorpheR::PublicParams>
    ## @ constructor: function(cc, pk) {...}
    ## @ validator  : <NULL>
    ## @ properties :
    ##  $ cc: <openfhe.R::CryptoContext> = CryptoContext()
    ##  $ pk: <openfhe.R::PublicKey> = PublicKey()

The standardization round is `pool_plain` with the sums encrypted: each
site encrypts its number of patients, \\S_k\\ and \\Q_k\\, the
aggregator sums under encryption and threshold-decrypts the pooled
moments. The decrypted moments go back to the sites, which standardize
their own rows with them.

``` r

## Site side. Each site forms its own moments and encrypts them under
## the joint key; what leaves is encrypted. Encrypting at the
## aggregator instead would mean handing it the per-site column sums in
## the clear first, which is the disclosure this round exists to avoid.
site_moments <- function(site, s)
    encrypt(site, c(nrow(s$X), colSums(s$X), colSums(s$X^2)))

## Aggregator side. It receives only the encrypted moments, adds them,
## and decrypts the totals.
pool_encrypted <- function(master, parts, p) {
    m <- decrypt(master, Reduce(`+`, parts), len = 2 * p + 1)
    n_total <- m[1]
    mu      <- m[1 + seq_len(p)] / n_total
    sigma2  <- pmax(m[p + 1 + seq_len(p)] / n_total - mu^2, .Machine$double.eps)
    list(n_total = n_total, mu = mu, sigma = sqrt(sigma2))
}
moment_parts <- Map(site_moments, key_sites, sites_raw)   # at the sites
fhe_pool     <- pool_encrypted(master, moment_parts, P)
pool_agree   <- list(n     = abs(fhe_pool$n_total - N_total),
                     mu    = max(abs(fhe_pool$mu    - pool$mu)),
                     sigma = max(abs(fhe_pool$sigma - pool$sigma)))

## The decrypted moments go back to the sites, which standardize their
## own rows with them.
sites_std_fhe <- standardize(sites_raw, fhe_pool)
```

The encrypted moments agree with the unencrypted `pool` to 7.4 × 10⁻¹⁴
(mean) and 4.0 × 10⁻¹³ (SD), the CKKS approximation error.

The encrypted ADMM below runs on the design the encrypted round
produced: each site’s rows, standardized with the decrypted pooled
moments. The in-the-clear design serves only as the reference. The
consensus round is the only piece left to encrypt. It mirrors
`plain_consensus`. Each site encrypts its own \\(x_k+u_k)\\. The
aggregator sums the encrypted values, scales by \\1/N\\ (one
multiplication by an unencrypted constant, which uses one level of
multiplicative depth), and threshold-decrypts the length-\\p\\ average.
The proximal map is applied to that average in the clear at the
aggregator.

``` r

## Site side: site k forms x_k + u_k and encrypts it. What leaves the
## site is encrypted.
site_consensus_term <- function(site, x_k, u_k)
    encrypt(site, x_k + u_k)

## Aggregator side: it receives only the encrypted terms, adds them,
## scales by 1/N, and decrypts the average.
aggregate_consensus <- function(master, cts, p)
    decrypt(master, Reduce(`+`, cts) * (1 / length(cts)), len = p)

## One consensus round: the site step at every site, then the
## aggregator step.
encrypted_consensus <- function(site_x, site_u)
    aggregate_consensus(master,
                        Map(site_consensus_term, key_sites, site_x, site_u),
                        P)

## The local problems, on the design the encrypted round produced.
sites_problem_fhe <- lapply(sites_std_fhe, function(s)
    build_local(s$X, s$time, s$status, RHO, round(fhe_pool$n_total)))
seconds_enc <- system.time(
    fhe <- run_admm(sites_problem_fhe, encrypted_consensus)
)[["elapsed"]]
z_enc      <- fhe$z
trajectory <- fhe$trajectory
n_iter_enc <- length(trajectory)
```

`run_admm` is called unchanged, on local problems built from the
encrypted-round design and with `encrypted_consensus` in place of
`plain_consensus`. The encrypted ADMM ran for 302 iterations, and its
coefficients differ from the unencrypted run by at most 1.2 × 10⁻⁶.

## Comparison with the centralized fit

We compare the threshold-FHE consensus to the centralized `glmnet` fit
on both the standardized scale (where ADMM lives) and the
back-transformed original gene-expression scale.

``` r

beta_orig_agg <- gamma_glmnet / sigma
beta_orig_enc <- z_enc        / sigma
cmp <- data.frame(
    check.names    = FALSE,
    Scale          = c("standardized", "original"),
    `Max abs diff` = c(max(abs(z_enc - gamma_glmnet)),
                       max(abs(beta_orig_enc - beta_orig_agg))),
    `L1 diff`      = c(sum(abs(z_enc - gamma_glmnet)),
                       sum(abs(beta_orig_enc - beta_orig_agg))))
ktab(cmp, digits = 3,
             col.names = c("Scale",
                           "$\\max_j \\lvert \\hat\\beta_j^{\\text{ADMM}} - \\hat\\beta_j^{\\text{centralized}} \\rvert$",
                           "$\\lVert \\hat\\beta^{\\text{ADMM}} - \\hat\\beta^{\\text{centralized}} \\rVert_1$"),
             caption = "Threshold-FHE consensus ADMM vs. the centralized `glmnet` fit")
```

| Scale | \\\max_j \lvert \hat\beta_j^{\text{ADMM}} - \hat\beta_j^{\text{centralized}} \rvert\\ | \\\lVert \hat\beta^{\text{ADMM}} - \hat\beta^{\text{centralized}} \rVert_1\\ |
|:---|---:|---:|
| standardized | 0 | 0.002 |
| original | 0 | 0.003 |

Threshold-FHE consensus ADMM vs. the centralized `glmnet` fit {.table
.table .table-striped .table-condensed
style="margin-left: auto; margin-right: auto;"}

``` r

n_agg   <- sum(gamma_glmnet != 0)
n_enc   <- sum(z_enc != 0)
n_inter <- sum((gamma_glmnet != 0) & (z_enc != 0))
```

The centralized fit selects 136 genes and the encrypted ADMM fit selects
136; 136 genes are selected by both.

The figure below shows the consensus trajectory \\z^t\\ for the eight
genes with largest \\\|z\|\\ at convergence, with the centralized fit
drawn as a horizontal reference.

``` r

labs <- names(sigma)[top8]             # the genes' identifiers
op <- par(mfrow = c(2, 4), mar = c(4, 4, 2, 1), cex = 0.8)
for (j in seq_along(top8)) {
    vals <- trajectory_top[, j]
    plot(seq_along(vals), vals, type = "l", lwd = 1.6, col = "steelblue4",
         xlab = "ADMM iteration", ylab = expression(z^t), main = labs[j])
    abline(h = gamma_glmnet[top8[j]], lty = 2)
}
```

![Consensus trajectories for the eight largest-magnitude coefficients.
Solid lines are the encrypted ADMM iterates; dashed lines are the
centralized glmnet fit. Standardized
scale.](cvxr-cox-enet_files/figure-html/cox-fig-1.png)

Consensus trajectories for the eight largest-magnitude coefficients.
Solid lines are the encrypted ADMM iterates; dashed lines are the
centralized glmnet fit. Standardized scale.

``` r

par(op)
```

The unencrypted run took 11 minutes and the encrypted run 12 minutes,
with the sites’ solves on 16 cores.

## What the protocol hides and reveals

The aggregator learns the pooled per-gene sums \\\sum_k S_k\\ and
\\\sum_k Q_k\\ and the total number of patients (the standardization
round), and, at every ADMM iteration, the cross-site average \\\bar w\\
before the proximal map and the primal residual. Each is an aggregated
population-level statistic over 3,769 patients, not patient-level data.
None of the per-site design matrices \\X_k\\, the per-site
\\(S_k,Q_k)\\, or the per-site \\(x_k+u_k)\\ vectors reaches the
aggregator in cleartext. Decryption at every step is \\n\\-of-\\n\\
threshold: no single party — the aggregator included — can recover any
intermediate quantity unilaterally.

Two steps in this vignette would not exist in a real deployment. The
unencrypted reference pass forms the per-site averages that the protocol
keeps encrypted, and the centralized `glmnet` fit pools all the data. We
can run both only because this vignette holds all the sites’ data in one
R session. A deployment also has to choose \\\rho\\ without the
centralized fit.

A deployment can instead choose \\\rho\\ on a surrogate cohort built
from public design facts, as
[`vignette("cvxr-consensus-admm-dp")`](https://bnaras.github.io/homomorpheR/articles/cvxr-consensus-admm-dp.md)
does. When the protocol also spends a privacy budget, as in
[`vignette("cvxr-consensus-admm-dp")`](https://bnaras.github.io/homomorpheR/articles/cvxr-consensus-admm-dp.md),
encrypting the sweep is not enough, and the constants have to be chosen
from data that does not count against the budget.

Millstein, Joshua et al. 2020. “Prognostic Gene Expression Signature for
High-Grade Serous Ovarian Cancer.” *Annals of Oncology* 31 (9): 1240–50.
<https://doi.org/10.1016/j.annonc.2020.05.019>.
