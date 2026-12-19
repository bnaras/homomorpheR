# Distributed Cox Regression with Threshold Key Generation

## Introduction

[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
fits a study-stratified Cox model with the elastic net penalty across
the sites of the ovarian cancer data, under CKKS. There the master holds
the secret key and decrypts the encrypted sum at every round, so it must
be trusted not to decrypt anything else, such as a single site’s reply.

In this vignette the sites generate the CKKS key pair jointly, and each
keeps its own share of the secret key. No single party holds the whole
key. The master becomes an aggregator: it adds the encrypted replies and
collects the sites’ partial decryptions, but it cannot decrypt anything
by itself.

The data, the model, the site function and the optimizer are those of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).
Only who can decrypt changes.

## Threat model

There are \\S\\ sites and one aggregator.

- Each site \\s\\ holds its patients’ records and a share
  \\\mathit{sk}\_s\\ of the secret key. The sites follow the protocol,
  but each may try to learn about the others’ data from what it
  receives.
- The aggregator holds no secret-key material. It receives the encrypted
  replies, adds them, and sends the sum back to the sites for partial
  decryption.

What the aggregator sees, by stage:

1.  The encrypted replies \\\mathit{ct}\_s\\, one from each site. It can
    decrypt none of them.
2.  The encrypted sum \\\mathit{ct}\_{\text{sum}}\\. It cannot decrypt
    this either.
3.  A partial decryption of the sum from each site. No proper subset of
    them gives the sum.
4.  After it combines all \\S\\ partial decryptions, the sum in the
    clear.

Stage 4 gives the aggregator what the master saw in
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md):
each gene’s sum and sum of squares over all patients, and at every round
the deviance and its gradient summed over the sites. Decrypting a single
site’s reply, or any other encrypted value, would take a partial
decryption of that value from every site.

## The data, the model and the code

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

The data are the 3,769 women with high-grade serous ovarian cancer of
Millstein et al. (2020), from 20 contributing studies, with overall
survival and the expression of 513 genes. The model has one baseline
hazard per study and the elastic net penalty. The mixing weight
\\\alpha\\, the penalty weight \\\lambda\\ chosen by cross-validation,
and the `glmnet` fit to compare with are those of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).

As in
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md),
[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
reads the expression matrix from the deposit, and the chunks that use it
are shown as they were run. Their results are stored in
`cox_threshold_results` and `cox_results`.

``` r

data(cox_results)
alpha <- cox_results$alpha
lam   <- cox_results$lambda
beta_glmnet <- cox_results$beta_glmnet
c(alpha = alpha, lambda = lam)
```

    ##      alpha     lambda 
    ## 0.50000000 0.02304431

The site function `local_summary()` and the master’s loop `enet_fit()`
of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md)
are installed with the package as a script.

``` r

source(system.file("scripts", "cox-enet.R", package = "homomorpheR"))
```

## The protocol

Key generation, once:

1.  The first site calls `key_gen(cc)` and obtains \\(\mathit{pk}\_1,
    \mathit{sk}\_1)\\.
2.  Each later site \\s\\ calls `multiparty_key_gen(cc, pk)` with the
    public key of its predecessor and obtains \\(\mathit{pk}\_{1..s},
    \mathit{sk}\_s)\\.
3.  The last public key, \\\mathit{pk}\_{1..S}\\, is the *joint public
    key*. Each site keeps its own \\\mathit{sk}\_s\\.

At each round:

1.  Each site computes its reply to the query and encrypts it under the
    joint public key.
2.  The aggregator adds the encrypted replies.
3.  Each site computes a partial decryption of the sum with its own
    \\\mathit{sk}\_s\\.
4.  The aggregator combines the partial decryptions into the sum.

[`make_threshold_master()`](https://bnaras.github.io/homomorpheR/reference/make_threshold_master.md)
runs the key generation across the sites and returns a `ThresholdMaster`
that holds the joint public key. The steps of a round happen inside
[`master_aggregate()`](https://bnaras.github.io/homomorpheR/reference/master_aggregate.md),
so the code of the fit is that of
[`vignette("cox")`](https://bnaras.github.io/homomorpheR/articles/cox.md).

## Implementation

The CKKS context needs the `MULTIPARTY` feature for
`multiparty_key_gen()`:

``` r

cc <- openfhe.R::fhe_context("CKKS",
                             multiplicative_depth = 1L,
                             scaling_mod_size     = 59L,
                             first_mod_size       = 60L,
                             batch_size           = 2048L,
                             features             = c(openfhe.R::Feature$MULTIPARTY))
```

The sites come first, because the joint public key is built from them.
[`make_threshold_master()`](https://bnaras.github.io/homomorpheR/reference/make_threshold_master.md)
then takes the sites and returns the master.

``` r

workers <- lapply(names(site_data), function(s)
    make_worker(name = s, data = site_data[[s]],
                contribution_fn = local_summary))

keygen_seconds <- system.time(
    master <- make_threshold_master("Aggregator", crypto_context = cc,
                                    sites = workers)
)[["elapsed"]]
```

The check below confirms that the master has no property that holds key
shares and that every site holds its own:

``` r

share_check <- c(
    master_holds_shares   = "secret_keys" %in% names(S7::props(master)),
    sites_hold_own_shares = all(vapply(workers, function(w)
                                    !is.null(w@state$sk), NA)))
share_check
```

    ##   master_holds_shares sites_hold_own_shares 
    ##                 FALSE                  TRUE

## The fit under threshold keys

``` r

encrypted_total <- function(query)
    master_aggregate(master, query,
                     len = if (query$kind == "moments") 2 * p + 1 else p + 1)

enc_seconds <- system.time(
    fit_enc <- enet_fit(encrypted_total, lam, alpha)
)[["elapsed"]]
```

## Comparison

The fit to compare with runs the same loop on the sum of the sites’
replies in the clear.

``` r

plain_total <- function(query)
    Reduce(`+`, lapply(site_data, local_summary, query = query))
fit_plain <- enet_fit(plain_total, lam, alpha)
```

| Sum of the sites’ replies | Rounds | Genes selected | Largest \\\lvert\hat\beta - \hat\beta\_{\text{clear}}\rvert\\ | Largest \\\lvert\hat\beta - \hat\beta\_{\texttt{glmnet}}\rvert\\ |
|:---|---:|---:|---:|---:|
| in the clear | 1178 | 136 | \\0\\ | \\1.9 \times 10^{-5}\\ |
| encrypted, the master holds the key | 1178 | 136 | \\6.6 \times 10^{-14}\\ | \\1.9 \times 10^{-5}\\ |
| encrypted, the sites hold key shares | 1178 | 136 | \\7.6 \times 10^{-14}\\ | \\1.9 \times 10^{-5}\\ |

The elastic net fit on the ovarian cancer data with the sites’ replies
added in the clear, under one key held by the master (from
`vignette(“cox”)`), and under threshold keys, against the fit in the
clear and against the tight `glmnet` fit. {.table .table .table-striped
.table-condensed style="margin-left: auto; margin-right: auto;"}

The three fits take the same number of rounds and select the genes that
`glmnet` selects. Key generation across the 20 sites took 0.032 seconds.
The fit under threshold keys took 170 seconds, or 0.14 seconds per
round; with one key held by the master it took 90 seconds.

## References

Millstein, Joshua et al. 2020. “Prognostic Gene Expression Signature for
High-Grade Serous Ovarian Cancer.” *Annals of Oncology* 31 (9): 1240–50.
<https://doi.org/10.1016/j.annonc.2020.05.019>.
