# Threshold Cox with Gaussian Noise (Demonstration)

## Introduction

This vignette is a demonstration. The previous
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md)
fits the Cox elastic net under threshold FHE: the fit matches the
cleartext fit, no single party can decrypt, and the aggregator sees only
the deviance and its gradient, summed over the sites, at each round.

Here we ask what happens if each site also adds Gaussian noise of the
kind an *output differential privacy* mechanism uses. The sensitivity
\\\Delta = 1\\ below is a placeholder, so the \\\varepsilon\\ values are
not a privacy guarantee. Adding the noise takes one extra
[`rnorm()`](https://rdrr.io/r/stats/Normal.html) call per site per
query. The vignette runs the fits and reports the numbers.

## A brief output-DP primer

Given a query \\f: \mathcal{D} \to \mathbb{R}\\ on a dataset \\D\\, the
*Gaussian mechanism* (Dwork and Roth 2014, sec. 3.5.3) releases \\\tilde
f(D) = f(D) + \mathcal{N}(0, \sigma^2)\\. If \\f\\’s *sensitivity* (the
largest change \\f\\ can undergo when one record is added or removed) is
\\\Delta\\, then for any \\\varepsilon \in (0, 1)\\ and \\\delta \> 0\\,
choosing \\\sigma \geq \Delta \sqrt{2\ln(1.25/\delta)}/\varepsilon\\
makes a single release of \\\tilde f\\ satisfy \\(\varepsilon, \delta)\\
differential privacy. For a query that returns a vector, the noise is
added to every coordinate and \\\Delta\\ is the sensitivity in Euclidean
norm.

The optimizer issues many queries, so the per-query budget composes. We
use *zCDP composition* (Bun and Steinke 2016): the Gaussian mechanism is
\\\rho\\-zCDP with \\\rho = (\Delta/\sigma)^2/2\\; \\T\\ queries compose
linearly to \\T \cdot \rho\\ in zCDP units; and that converts to
\\(\varepsilon, \delta)\\ via \\\varepsilon = \rho + 2\sqrt{\rho
\log(1/\delta)}\\.

## The protocol

The setup is identical to
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md),
except each site adds an independent Gaussian noise term to each of the
\\p + 1\\ numbers of its reply, the deviance and its gradient, before
encryption. Since variances of independent normals add, each number of
the decrypted total carries \\\mathcal{N}(0, \sigma^2)\\ noise when each
of the \\N\\ sites adds \\\mathcal{N}(0, \sigma^2/N)\\. The reply to the
moments query, which is made once, is left as it is.

## The setup (same data as the other Cox vignettes)

``` r

library(homomorpheR)
library(survival)
library(glmnet)
data(OTTA)
OTTA_gex <- otta_gex()
data(cox_results)
data(cox_threshold_results)

n <- nrow(OTTA_gex)
p <- ncol(OTTA_gex)
site_data <- lapply(split(seq_len(n), OTTA$site), function(i)
    list(x = OTTA_gex[i, , drop = FALSE],
         y = Surv(OTTA$time[i], OTTA$status[i])))
n_sites <- length(site_data)

alpha <- cox_results$alpha
lam   <- cox_results$lambda
source(system.file("scripts", "cox-enet.R", package = "homomorpheR"))
```

The data are the 3,769 women with high-grade serous ovarian cancer of
Millstein et al. (2020), from 20 contributing studies, with overall
survival and the expression of 513 genes. As in
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
reads the expression matrix from the deposit, and the chunks that use it
are shown as they were run. Their results are stored in
`cox_threshold_dp_results`.

The model, \\\alpha\\, \\\lambda\\, and the site function
`local_summary()` are those of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).
The fit to compare with is the fit of
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md),
without noise:

``` r

fit_ref <- cox_threshold_results$fit_enc
c(rounds = fit_ref$rounds, step = fit_ref$step,
  genes = sum(fit_ref$beta != 0))
```

    ##    rounds      step     genes 
    ## 1.178e+03 3.125e-02 1.360e+02

## The loop at a fixed step

The loop of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
uses the deviance to choose its step size and to decide when to stop. A
noisy deviance cannot decide either. So the loop below takes the step
size and the number of rounds from the fit without noise, and uses the
gradient only.

``` r

enet_fit_fixed <- function(total, lambda, alpha, step, rounds) {
    m <- total(list(kind = "moments"))
    p <- (length(m) - 1) / 2
    n <- m[1]
    sigma <- sqrt(m[p + 1 + seq_len(p)] / n - (m[1 + seq_len(p)] / n)^2)
    gradient <- function(gamma)
        total(list(kind = "deviance", beta = gamma / sigma))[-1] / (2 * n * sigma)

    x <- numeric(p); v <- x; theta <- 1
    for (r in seq_len(rounds)) {
        x_new <- soft(v - step * gradient(v), step, lambda, alpha)
        if (sum((v - x_new) * (x_new - x)) > 0) {        # restart
            theta <- 1
            v <- x_new
        } else {                                         # accelerate
            theta_new <- (1 + sqrt(1 + 4 * theta^2)) / 2
            v <- x_new + ((theta - 1) / theta_new) * (x_new - x)
            theta <- theta_new
        }
        x <- x_new
    }
    list(beta = x / sigma, rounds = rounds)
}
```

## Threshold setup and DP-noised workers

The threshold setup is also the same as in `cox-threshold`. The only
change is in each worker’s `contribution_fn`: it adds an independent
\\\mathcal{N}(0, \sigma^2/N)\\ draw to each number of its deviance reply
before returning it. The noisy values are then encrypted as usual.

``` r

cc <- openfhe.R::fhe_context("CKKS",
                             multiplicative_depth = 1L,
                             scaling_mod_size     = 59L,
                             first_mod_size       = 60L,
                             batch_size           = 2048L,
                             features             = c(openfhe.R::Feature$MULTIPARTY))

build_dp_workers <- function(sigma) {
    lapply(names(site_data), function(nm) {
        make_worker(
            nm,
            data     = site_data[[nm]],
            contribution_fn = function(data, query) {
                value <- local_summary(data, query)
                if (query$kind == "deviance")
                    value <- value + rnorm(length(value), mean = 0,
                                           sd = sigma / sqrt(n_sites))
                value
            })
    })
}

fit_at_sigma <- function(sigma, seed = 1L) {
    set.seed(seed)   # stabilize the DP-noise draws across runs
    workers <- build_dp_workers(sigma)
    master  <- make_threshold_master("Aggregator",
                                     crypto_context = cc,
                                     sites          = workers)
    ## Every round is one decrypted release of p + 1 numbers.
    total <- function(query)
        master_aggregate(master, query,
                         len = if (query$kind == "moments") 2 * p + 1 else p + 1)
    enet_fit_fixed(total, lam, alpha,
                   step = fit_ref$step, rounds = fit_ref$rounds)
}
```

## Increasing noise: where does it break?

We sweep \\\sigma\\ across five orders of magnitude, after a fit at
\\\sigma = 0\\, which checks the fixed-step loop against the fit of
[`vignette("cox-threshold")`](https://bnaras.github.io/homomorpheR/articles/cox-threshold.md).
Each fit is one full run of the loop under threshold keys.

``` r

sigma_grid <- c(0, 1e-5, 1e-4, 1e-3, 1e-2, 1e-1, 1)

sweep_table <- function(fits) data.frame(
    sigma        = sigma_grid,
    rounds       = sapply(fits, `[[`, "rounds"),
    genes        = sapply(fits, function(f) sum(f$beta != 0)),
    genes_differ = sapply(fits, function(f)
        sum((f$beta != 0) != (fit_ref$beta != 0))),
    max_abs_diff = sapply(fits, function(f)
        max(abs(f$beta - fit_ref$beta))))

sweep_seconds <- system.time(
    fits <- lapply(sigma_grid, fit_at_sigma)
)[["elapsed"]]
noise_table <- sweep_table(fits)
show_sweep(noise_table)
```

| \\\sigma\\ | Rounds | Genes selected | Genes selected in one fit only | \\\max_j \lvert \hat\beta_j - \hat\beta_j^{\text{no noise}} \rvert\\ |
|:---|---:|---:|---:|---:|
| \\0\\ | 1178 | 136 | 0 | \\9.23 \times 10^{-9}\\ |
| \\10^{-5}\\ | 1178 | 136 | 0 | \\1.08 \times 10^{-8}\\ |
| \\10^{-4}\\ | 1178 | 136 | 0 | \\5.65 \times 10^{-8}\\ |
| \\10^{-3}\\ | 1178 | 136 | 0 | \\5.42 \times 10^{-7}\\ |
| \\10^{-2}\\ | 1178 | 136 | 0 | \\5.39 \times 10^{-6}\\ |
| \\10^{-1}\\ | 1178 | 136 | 0 | \\5.39 \times 10^{-5}\\ |
| \\1\\ | 1178 | 141 | 5 | \\5.39 \times 10^{-4}\\ |

The fixed-step fit under threshold keys at 7 values of \\\sigma\\,
against the fit of `vignette(“cox-threshold”)` {.table .table
.table-striped .table-condensed
style="margin-left: auto; margin-right: auto;"}

Fidelity decays as \\\sigma\\ grows.

## Privacy budget

For the fits with noise, with sensitivity \\\Delta = 1\\ (placeholder)
and target \\\delta = 10^{-5}\\, zCDP composition gives:

``` r

zcdp_to_eps <- function(rho, delta = 1e-5) rho + 2 * sqrt(rho * log(1 / delta))

budget <- data.frame(sigma  = noise_table$sigma[-1],
                     rounds = noise_table$rounds[-1])
budget$rho_per_round               <- (1 / budget$sigma)^2 / 2
budget$rho_total                   <- budget$rounds * budget$rho_per_round
budget$epsilon_at_delta_1e_minus_5 <- zcdp_to_eps(budget$rho_total)
show_budget(budget)
```

| \\\sigma\\ | Rounds \\k\\ | \\\rho\\ per round | \\\rho\_{\text{total}} = k\rho\\ | \\\varepsilon\\ at \\\delta = 10^{-5}\\ |
|:---|---:|---:|---:|---:|
| \\10^{-5}\\ | 1178 | \\5 \times 10^{9}\\ | \\5.89 \times 10^{12}\\ | \\5.89 \times 10^{12}\\ |
| \\10^{-4}\\ | 1178 | \\5 \times 10^{7}\\ | \\5.89 \times 10^{10}\\ | \\5.89 \times 10^{10}\\ |
| \\10^{-3}\\ | 1178 | \\5 \times 10^{5}\\ | \\5.89 \times 10^{8}\\ | \\5.89 \times 10^{8}\\ |
| \\10^{-2}\\ | 1178 | \\5000\\ | \\5.89 \times 10^{6}\\ | \\5.91 \times 10^{6}\\ |
| \\10^{-1}\\ | 1178 | \\50\\ | \\5.89 \times 10^{4}\\ | \\6.05 \times 10^{4}\\ |
| \\1\\ | 1178 | \\0.5\\ | \\589\\ | \\754\\ |

zCDP composition; sensitivity \\\Delta = 1\\, target \\\delta =
10^{-5}\\ {.table .table .table-striped .table-condensed
style="margin-left: auto; margin-right: auto;"}

The \\\varepsilon\\ column shows that at noise levels where the fits are
still close, \\\varepsilon\\ is large. Whether that is acceptable
depends on the application.

One could also explore tighter sensitivity bound \\\Delta\\ or allow far
fewer queries, etc. We don’t do that here.

## References

Bun, Mark, and Thomas Steinke. 2016. “Concentrated Differential Privacy:
Simplifications, Extensions, and Lower Bounds.” *Theory of Cryptography
Conference (TCC)*, 635–58.
<https://doi.org/10.1007/978-3-662-53641-4_24>.

Dwork, Cynthia, and Aaron Roth. 2014. *The Algorithmic Foundations of
Differential Privacy*. Foundations and Trends in Theoretical Computer
Science 9(3–4). Now Publishers. <https://doi.org/10.1561/0400000042>.

Millstein, Joshua et al. 2020. “Prognostic Gene Expression Signature for
High-Grade Serous Ovarian Cancer.” *Annals of Oncology* 31 (9): 1240–50.
<https://doi.org/10.1016/j.annonc.2020.05.019>.
