## Export cross-language parity fixtures for the homomorphepy port.
##
## WHY THIS EXISTS
##
## R's rpois/rbinom/sample/rnorm algorithms have no numpy equivalent:
## no seeding makes Python reproduce R's stream. Most of the
## vignettes simulate their inputs from set.seed(), so a Python twin
## that re-simulates computes on DIFFERENT DATA and there is nothing
## to compare value for value. This script exports each example's inputs
## once, from R, so both languages consume identical bytes.
##
## Run from the package root:
##   Rscript data-raw/export_parity_fixtures.R [outdir]
## Default outdir: ../homomorphepy/src/homomorphepy/fixtures relative to
## the package, i.e. a homomorphepy clone next to this one, where the
## fixtures are committed. data-raw/sync_fixtures.sh runs this and then
## the verifier.
##
## CONTRACTS THIS SCRIPT ENFORCES
##
## 1. Categorical codings are FORCED, never inferred. Every factor
##    ships its level order in the manifest, because site order is
##    protocol semantics: sites are visited in level order and the
##    FIRST site is the lead decryptor in multiparty_decrypt_lead().
##    A Python groupby that sorts alphabetically would silently
##    permute the protocol.
## 2. The expression matrix is not exported. Each language reads it from
##    the GEO deposit, and the manifest declares the SHA-256 checksum of
##    its values and names, so both compute on the same matrix.
## 3. Integer dtypes and string/int alignment keys are declared in the
##    manifest so the Python loader asserts rather than infers.
## 4. Every emitted file is listed in manifest.json with its sha256,
##    so a stale copy fails loudly instead of drifting quietly.
##
## The manifest is the API. Keep it stable; add fields, do not rename.

suppressPackageStartupMessages({
    library(homomorpheR)
    library(jsonlite)
})

args   <- commandArgs(trailingOnly = TRUE)
OUTDIR <- if (length(args) >= 1) args[[1]] else
    normalizePath(file.path("..", "homomorphepy", "src", "homomorphepy", "fixtures"),
                  mustWork = FALSE)

dir.create(OUTDIR, recursive = TRUE, showWarnings = FALSE)
cat("exporting to:", OUTDIR, "\n\n")

## ---- helpers --------------------------------------------------------------

.entries <- list()   # accumulates manifest entries

sha256 <- function(path) {
    ## digest is not a package dependency; shell out to the system tool
    ## available on macOS and Linux.
    out <- suppressWarnings(system2("shasum", c("-a", "256", shQuote(path)),
                                    stdout = TRUE, stderr = FALSE))
    if (length(out) != 1L || !nzchar(out))
        out <- system2("sha256sum", shQuote(path), stdout = TRUE)
    sub(" .*$", "", out[[1]])
}

record <- function(file, kind, ...) {
    path <- file.path(OUTDIR, file)
    .entries[[file]] <<- c(list(file = file, kind = kind,
                                bytes = as.integer(file.size(path)),
                                sha256 = sha256(path)), list(...))
    cat(sprintf("  %-46s %9d B  %s\n", file, file.size(path),
                substr(.entries[[file]]$sha256, 1, 12)))
}

write_csv_exact <- function(df, file) {
    ## 17 significant digits round-trips a float64 exactly.
    utils::write.csv(format(df, digits = 17, trim = TRUE, scientific = FALSE),
                     file.path(OUTDIR, file), row.names = FALSE,
                     quote = TRUE, na = "")
}

write_json <- function(x, file) {
    writeLines(toJSON(x, auto_unbox = TRUE, digits = 17, pretty = TRUE,
                      null = "null"), file.path(OUTDIR, file))
}

## Factor -> forced coding. Returns the spec the Python loader asserts.
factor_spec <- function(f) {
    stopifnot(is.factor(f))
    list(dtype = "category", categories = levels(f), ordered = TRUE)
}

## ---- 1. OTTA clinical table ----------------------------------------------

cat("[1/10] OTTA clinical table\n")
data(OTTA, package = "homomorpheR")

stopifnot(is.factor(OTTA$site), is.character(OTTA$ID), !anyNA(OTTA))
write_csv_exact(OTTA, "otta_clinical.csv")

## Declare EVERY column: the loader asserts the manifest rather than
## letting pandas infer. Values are written as quoted 17-digit strings
## (exact float64 round-trip), so the loader must cast explicitly.
.otta_dtypes <- lapply(OTTA, function(x)
    if (is.factor(x)) factor_spec(x)
    else if (is.integer(x)) "int64"
    else if (is.numeric(x)) "float64"
    else "str")

record("otta_clinical.csv", "table",
       nrow = nrow(OTTA), ncol = ncol(OTTA),
       columns = names(OTTA),
       csv_note = paste("All fields are quoted; numerics are 17-significant-",
                        "digit strings that round-trip float64 exactly.",
                        "Cast per `dtypes`; do not rely on inference."),
       dtypes = .otta_dtypes,
       site_column = "site",
       site_order = levels(OTTA$site),
       site_order_note = paste("Site order is protocol semantics: sites are",
                               "visited in this order and the first is the",
                               "lead decryptor."),
       site_sizes = as.list(table(OTTA$site)[levels(OTTA$site)]),
       provenance = paste("Millstein et al. (2020), GEO GSE132342: women",
                          "with high-grade serous ovarian cancer from the",
                          "contributing studies of the OTTA consortium;",
                          "overall survival in days."))

## ---- 2. OTTA gene expression matrix --------------------------------------

cat("[2/10] OTTA expression matrix (declared, not exported)\n")
## The matrix is not exported: each language reads it from the GEO
## deposit. The manifest declares its shape and the checksum of
## otta_gex(), which the Python loader verifies on every use.
OTTA_gex <- homomorpheR::otta_gex()   # read from the GEO deposit, cached
stopifnot(is.matrix(OTTA_gex), is.numeric(OTTA_gex),
          !any(grepl("[[:space:]]", unlist(dimnames(OTTA_gex)))),
          identical(homomorpheR:::.matrix_sha256(OTTA_gex),
                    homomorpheR:::.otta_gex_sha256))

.otta_gex_decl <- list(
    shape  = c(nrow(OTTA_gex), ncol(OTTA_gex)),
    sha256 = homomorpheR:::.otta_gex_sha256,
    sha256_note = paste("SHA-256 over the values, column by column as",
                        "little-endian float64, followed by the row names,",
                        "an empty line and the column names, joined by",
                        "newlines."),
    source = paste("Expression table of the series matrix file of GEO",
                   "series GSE132342, with rows and columns exchanged."),
    alignment = paste("The ID column of otta_clinical.csv must equal the",
                      "row names, elementwise and in order"))
cat(sprintf("  %-46s %s\n", "otta_gex (checksum)",
            substr(.otta_gex_decl$sha256, 1, 12)))

## Alignment invariant the Cox vignettes rely on.
stopifnot(identical(OTTA$ID, rownames(OTTA_gex)))

## ---- 3. mle.Rmd: Poisson counts ------------------------------------------

cat("[3/10] mle: Poisson counts\n")
set.seed(17822)
mle_y <- rpois(n = 40, lambda = 10)
write_json(list(seed = 17822L, n = 40L, lambda_true = 10,
                y = mle_y,
                sites = list(list(name = "site1", y = mle_y[1:15]),
                             list(name = "site2", y = mle_y[16:28]),
                             list(name = "site3", y = mle_y[29:40]))),
           "mle_poisson.json")
record("mle_poisson.json", "json", generator = "rpois",
       note = "R rpois (Ahrens-Dieter) is not reproducible by numpy.")

## ---- 4. privacy-preserving-aggregation.Rmd -------------------------------

cat("[4/10] aggregation: three site cohorts\n")
set.seed(42)
agg_sites <- lapply(c(1000, 500, 1500), function(n) {
    data.frame(age       = sample(40:70, n, replace = TRUE),
               sex       = sample(c("M", "F"), n, replace = TRUE),
               biomarker = runif(n, 0, 1),
               stringsAsFactors = FALSE)
})
write_json(list(seed = 42L, site_sizes = c(1000L, 500L, 1500L),
                dtypes = list(age = "int64", sex = "str",
                              biomarker = "float64"),
                sites = lapply(agg_sites, as.list)),
           "aggregation_sites.json")
record("aggregation_sites.json", "json", generator = "sample/runif",
       note = "sex is a plain character vector here, not a factor.")

## ---- 5. query-count-threshold.Rmd ----------------------------------------

cat("[5/10] query-count: three site cohorts + the query\n")
set.seed(130)
qc_sizes <- c(60, 15, 25)
qc_data <- local({
    tmp   <- c(0, cumsum(qc_sizes))
    start <- tmp[1:3] + 1
    end   <- tmp[-1]
    id_list <- Map(seq, from = start, to = end)
    lapply(seq_along(qc_sizes), function(i) {
        data.frame(id  = sprintf("P%4d", id_list[[i]]),
                   sex = sample(c("F", "M"), qc_sizes[i], replace = TRUE),
                   age = sample(40:70,      qc_sizes[i], replace = TRUE),
                   bm  = rnorm(qc_sizes[i]),
                   stringsAsFactors = FALSE)
    })
})
qc_counts <- vapply(qc_data,
                    function(d) sum(d$age < 50 & d$sex == "F" & d$bm < 0.2),
                    integer(1))
write_json(list(seed = 130L, site_sizes = as.integer(qc_sizes),
                dtypes = list(id = "str", sex = "str", age = "int64",
                              bm = "float64"),
                query = list(r = 'age < 50 & sex == "F" & bm < 0.2',
                             python = '(age < 50) & (sex == "F") & (bm < 0.2)'),
                expected = list(per_site = as.integer(qc_counts),
                                total = sum(qc_counts),
                                exact = TRUE,
                                plaintext_modulus = 65537L,
                                note = paste("BFV is exact: assert ==,",
                                             "not a tolerance.")),
                sites = lapply(qc_data, as.list)),
           "query_count.json")
record("query_count.json", "json", generator = "sample/rnorm",
       expected_total = sum(qc_counts))

## ---- 6. encrypted-regression.Rmd -----------------------------------------

cat("[6/10] encrypted-regression: logistic training set\n")
set.seed(123)
er_n         <- 500
er_age       <- rnorm(er_n, 55, 10)
er_biomarker <- rnorm(er_n, 0, 1)
er_prob      <- plogis(-2 + 0.03 * er_age + 0.8 * er_biomarker)
er_outcome   <- rbinom(er_n, 1, er_prob)
er_beta      <- coef(glm(er_outcome ~ er_age + er_biomarker,
                         family = binomial))
write_json(list(seed = 123L, n = er_n,
                beta_true = c(intercept = -2, age = 0.03, biomarker = 0.8),
                age = er_age, biomarker = er_biomarker,
                outcome = as.integer(er_outcome),
                expected = list(beta_fit = unname(er_beta),
                                beta_names = c("(Intercept)", "age", "biomarker"),
                                note = paste("glm IRLS vs statsmodels Logit",
                                             "agree to ~1e-8; assert at 1e-6."))),
           "encrypted_regression.json")
record("encrypted_regression.json", "json", generator = "rnorm/rbinom",
       note = "R rbinom (BTPE) is not reproducible by numpy.")

## ---- 7. secure-inference.Rmd (deterministic, no RNG) ---------------------

cat("[7/10] secure-inference: fixed biomarker panel\n")
write_json(list(seed = NULL,
                note = "Hand-specified in the vignette; no RNG involved.",
                biomarkers = list(
                    b1 = c(1.2, 0.8, 1.5, 0.3, 2.1, 0.9, 1.1, 1.8),
                    b2 = c(0.5, 1.1, 0.3, 0.8, 0.2, 1.4, 0.7, 0.6),
                    b3 = c(2.0, 1.5, 2.3, 1.0, 1.8, 2.1, 1.6, 2.5),
                    b4 = c(0.1, 0.4, 0.2, 0.6, 0.3, 0.1, 0.5, 0.2))),
           "secure_inference.json")
record("secure_inference.json", "json", generator = "none")

## ---- 7a. consensus-ADMM simulated cohort ---------------------------------

cat("[7a/10] consensus ADMM: simulated logistic cohort\n")
## The cohort of the former cvxr-consensus-admm vignette (removed in
## homomorpheR 1.0), kept so the exported fixtures do not change.
## rbinom (BTPE) has no numpy
## equivalent, so like every other simulated example this is exported
## rather than regenerated.
set.seed(98765)
.admm_p     <- 4L
.admm_beta  <- c(0.5, -1.0, 0.3, 0.8)
.admm_n_per <- c(400, 250, 350)
.admm_sites <- lapply(seq_along(.admm_n_per), function(i) {
    X   <- matrix(rnorm(.admm_n_per[i] * .admm_p), nrow = .admm_n_per[i])
    eta <- X %*% .admm_beta
    y   <- rbinom(.admm_n_per[i], size = 1, prob = 1 / (1 + exp(-eta)))
    list(X = X, y = as.integer(y))
})

write_json(list(
    seed = 98765L, p = .admm_p, N = length(.admm_n_per),
    beta_true = .admm_beta, n_per = .admm_n_per,
    lambda = 1,
    rho_grid = c(10, 50, 200),
    max_iter = 40L,
    tol = 1e-3,
    solver = "CLARABEL",
    solver_note = paste("R passes solver='CLARABEL' to psolve()",
                        "explicitly. The Python port must pass",
                        "solver=cp.CLARABEL rather than accept cvxpy's",
                        "automatic choice, or the two languages can",
                        "silently use different algorithms."),
    sites = lapply(.admm_sites, function(s)
        list(X = as.vector(t(s$X)), y = s$y, n = nrow(s$X),
             X_order = "C"))),
    "admm_cohort.json")
record("admm_cohort.json", "json", generator = "rnorm/rbinom",
       p = .admm_p, N = length(.admm_n_per))

## ---- 7b. cvxr-consensus-admm-dp cohorts and reference --------------------

cat("[7b/10] consensus ADMM + DP: cohort, surrogate, R's choices\n")
## The two draws of cvxr-consensus-admm-dp.Rmd, made in the same order
## with the same calls, so the bytes are the ones the vignette used:
## the cohort (seed 20260412) and the surrogate cohort on which rho and
## T are chosen (seed 20260413). R's choices and centralized fit come
## from data(cvxr_admm_dp_results). The noisy runs are not exported:
## their noise is drawn afresh and cannot be compared across languages.
.dp_n_per <- c(500L, 1000L, 1500L)
.dp_draw  <- function(n, beta) {
    X  <- cbind(1, rnorm(n), rnorm(n), rbinom(n, 1, 0.5))
    pr <- plogis(as.numeric(X %*% beta))
    list(X = X, y = as.integer(runif(n) < pr))
}
.dp_beta_true    <- c(-0.5, 0.4, -0.3, 0.6)
.dp_beta_nominal <- c(0, 0.5, 0.5, 0.5)
set.seed(20260412)
.dp_cohort <- lapply(.dp_n_per, .dp_draw, beta = .dp_beta_true)
set.seed(20260413L)
.dp_surrogate <- lapply(.dp_n_per, .dp_draw, beta = .dp_beta_nominal)

data(cvxr_admm_dp_results, package = "homomorpheR")
.dp_res <- cvxr_admm_dp_results
.dp_central <- unlist(.dp_res$summary_table["centralized",
                                            c("intercept", "age", "bmi", "sex")])
.dp_sites_json <- function(cohort) lapply(cohort, function(s)
    list(X = as.vector(t(s$X)), y = s$y, n = nrow(s$X), X_order = "C"))

write_json(list(
    p = 4L, N = length(.dp_n_per), n_per = .dp_n_per,
    covariates = c("intercept", "age", "bmi", "sex"),
    lambda = 1,
    seed = 20260412L, beta_true = .dp_beta_true,
    surrogate_seed = 20260413L, beta_nominal = .dp_beta_nominal,
    tol = .dp_res$tol,
    max_iter = 60L,
    rho_grid = .dp_res$rho_sweep$rho,
    solver = "CLARABEL",
    residuals = paste("primal = sqrt(mean_i ||x_i - z||^2),",
                      "dual = rho * ||z - z_prev||; stop when both < tol."),
    cohort = .dp_sites_json(.dp_cohort),
    surrogate = .dp_sites_json(.dp_surrogate),
    reference = list(
        rho_sweep  = list(rho       = .dp_res$rho_sweep$rho,
                          iters     = .dp_res$rho_sweep$iters,
                          converged = .dp_res$rho_sweep$converged),
        rho_chosen = .dp_res$rho_chosen,
        T_fixed    = .dp_res$T_fixed,
        beta_centralized = unname(.dp_central),
        clean_dev  = .dp_res$clean_dev)),
    "admm_dp_cohort.json")
record("admm_dp_cohort.json", "json", generator = "rnorm/rbinom/runif",
       p = 4L, N = length(.dp_n_per))

## ---- 7c. Cox deviance and gradient reference -----------------------------

cat("[7c/10] Cox deviance and gradient reference (Breslow)\n")
suppressPackageStartupMessages({
    library(survival)
    library(glmnet)
})
data(cox_results,           package = "homomorpheR")
data(cox_threshold_results, package = "homomorpheR")

## The site function and the loop of the Cox vignettes, as installed
## with the package: local_summary(), soft(), enet_fit().
source(system.file("scripts", "cox-enet.R", package = "homomorpheR"))

.site_rows <- split(seq_len(nrow(OTTA)), OTTA$site)
.site_data <- lapply(.site_rows, function(i)
    list(x = OTTA_gex[i, , drop = FALSE],
         y = Surv(OTTA$time[i], OTTA$status[i])))

.p <- ncol(OTTA_gex)
set.seed(20261216)
.sparse <- numeric(.p)
.sparse[sample.int(.p, 25)] <- round(rnorm(25, sd = 0.2), 6)
.betas <- list(zero = numeric(.p), glmnet = cox_results$beta_glmnet,
               sparse = .sparse)

## Guard the fixture's own meaning: the cases must differ.
stopifnot(abs(local_summary(.site_data[[1]],
                            list(kind = "deviance", beta = .betas$zero))[1] -
              local_summary(.site_data[[1]],
                            list(kind = "deviance", beta = .betas$sparse))[1]) > 1e-6)

.dev_cases <- lapply(names(.betas), function(nm) {
    beta    <- .betas[[nm]]
    replies <- lapply(.site_data, function(d)
        unname(local_summary(d, list(kind = "deviance", beta = beta))))
    list(name = nm, beta = beta,
         by_site = lapply(names(replies), function(s)
             list(site = s, n = nrow(.site_data[[s]]$x),
                  events = sum(OTTA$status[.site_rows[[s]]]),
                  deviance = replies[[s]][1],
                  gradient_norm = sqrt(sum(replies[[s]][-1]^2)))),
         ## What the protocol aggregates: the sum of the sites' replies.
         total_deviance = sum(vapply(replies, `[`, 0, 1)),
         total_gradient = Reduce(`+`, lapply(replies, `[`, -1)))
})

.moments <- Reduce(`+`, lapply(.site_data, function(d)
    unname(local_summary(d, list(kind = "moments")))))

write_json(list(
    site_order = levels(OTTA$site),
    ties = "breslow",
    glmnet_version = as.character(utils::packageVersion("glmnet")),
    semantics = paste("deviance is glmnet::coxnet.deviance(pred = X beta,",
                      "y, std.weights = FALSE, cox.ties = 'breslow') on one",
                      "site's rows: twice the gap between the saturated and",
                      "the fitted partial log-likelihood. The gradient is",
                      "its gradient in beta, -2 X' coxgrad(X beta, y)."),
    n = .moments[1],
    sigma = sqrt(.moments[.p + 1 + seq_len(.p)] / .moments[1] -
                 (.moments[1 + seq_len(.p)] / .moments[1])^2),
    sigma_note = "Pooled standard deviations of the genes, divisor n.",
    tolerance = list(
        deviance = list(value = 1e-9, kind = "numeric",
                        note = "Relative, per site and in total."),
        gradient = list(value = 1e-9, kind = "numeric",
                        note = "Relative to the largest entry.")),
    cases = .dev_cases),
    "cox_deviance.json")
record("cox_deviance.json", "reference", n_cases = length(.dev_cases),
       ties = "breslow",
       consumer = "coxdev CoxDeviance(tie_breaking='breslow')")

## ---- 7d. Cross-validation folds -------------------------------------------

cat("[7d/10] cross-validation folds\n")
## The fold assignment of vignettes/cox.Rmd and vignettes/cox-cv.Rmd,
## drawn with the same calls in the same order. sample.int has no numpy
## equivalent, so the assignment is exported.
.nfolds <- 5L
set.seed(42)
.foldid <- integer(nrow(OTTA))
for (i in split(seq_len(nrow(OTTA)),
                interaction(OTTA$site, OTTA$status, drop = TRUE)))
    .foldid[i] <- rep_len(sample.int(.nfolds), length(i))

write_json(list(seed = 42L, nfolds = .nfolds,
                foldid = .foldid,
                note = paste("One fold label per row of otta_clinical.csv,",
                             "drawn within site and status.")),
           "otta_folds.json")
record("otta_folds.json", "json", generator = "sample.int",
       nfolds = .nfolds, n = length(.foldid))

## ---- 8. Cox elastic net reference ----------------------------------------

cat("[8/10] Cox elastic net reference\n")
.fit_single    <- cox_results$fit_enc
.fit_threshold <- cox_threshold_results$fit_enc
.fit_json <- function(f) list(rounds = f$rounds, step = f$step,
                              residual = f$residual, beta = f$beta)

write_json(list(
    alpha  = cox_results$alpha,
    lambda = cox_results$lambda,
    objective = paste("deviance / (2 n) + lambda * (alpha * |gamma|_1 +",
                      "(1 - alpha) / 2 * |gamma|_2^2), with gamma = beta *",
                      "sigma and sigma the pooled standard deviations",
                      "(divisor n); the deviance is the sum of the sites'."),
    beta_reference = cox_results$beta_glmnet,
    reference_note = paste("glmnet on all records at lambda, strata = site,",
                           "Breslow ties, run to a tight tolerance",
                           "(thresh = 1e-15). The centralized reference."),
    n_selected  = sum(cox_results$beta_glmnet != 0),
    tol         = formals(enet_fit)$tol,
    fit           = .fit_json(.fit_single),
    fit_threshold = .fit_json(.fit_threshold),
    fit_note = paste("enet_fit() of vignettes/cox.Rmd on encrypted sums:",
                     "under one key (fit) and under threshold keys",
                     "(fit_threshold). rounds counts every sum of deviance",
                     "replies."),
    tolerances = list(
        beta_vs_reference = list(value = 1e-4, kind = "statistical",
            note = paste("Two algorithms and two stopping rules; R's own",
                         "encrypted fit is",
                         signif(max(abs(.fit_single$beta -
                                        cox_results$beta_glmnet)), 2),
                         "from glmnet.")),
        beta_vs_python = list(value = 1e-9, kind = "numeric",
            note = paste("The same loop in both languages, with the site",
                         "function from glmnet in R and from coxdev in",
                         "Python. Measured agreement is ~1e-13",
                         "(2026-12-16).")),
        beta_enc_vs_clear = list(value = 1e-9, kind = "ckks",
            note = "Within-language encrypted-vs-plaintext; the real claim."),
        rounds = list(value = 0L, kind = "iteration_count",
            note = paste("The Python loop took the same number of rounds",
                         "as R's (2026-12-16)."))),
    provenance = paste("data(cox_results) and data(cox_threshold_results)",
                       "from homomorpheR",
                       as.character(utils::packageVersion("homomorpheR")))),
    "cox_enet_reference.json")
record("cox_enet_reference.json", "golden",
       rounds = .fit_single$rounds, n_selected = sum(.fit_single$beta != 0))

## ---- 9. Cross-validation reference ---------------------------------------

cat("[9/10] Cox elastic net cross-validation reference\n")
data(cox_cv_results, package = "homomorpheR")

.curve_json <- function(cv) list(lambda = cv$lambda, cvm = cv$cvm,
                                 cvsd = cv$cvsd, index_min = cv$index_min)
stopifnot(isTRUE(all.equal(cox_cv_results$cv_enc$lambda[cox_cv_results$cv_enc$index_min],
                           cox_results$lambda)))

write_json(list(
    alpha   = cox_results$alpha,
    nfolds  = .nfolds,
    folds   = "otta_folds.json",
    ## The defaults of cv_path() in vignettes/cox-cv.Rmd.
    tol      = 1e-5,
    patience = 5L,
    lambda_all = cox_cv_results$lambda_enc,
    federated  = c(.curve_json(cox_cv_results$cv_enc),
                   list(rounds = cox_cv_results$enc_rounds)),
    reference = .curve_json(cox_cv_results$cv_tight),
    reference_default_tolerance = .curve_json(cox_cv_results$cv_default),
    reference_note = paste("cv.glmnet on all records with the same folds,",
                           "on the weights the federated procedure visited:",
                           "at a tight tolerance (reference) and at glmnet's",
                           "default tolerance."),
    index_note = "index_min is 1-based.",
    tolerances = list(
        cvm_vs_python = list(value = 1e-4, kind = "statistical",
            note = paste("Fits stopped at tol in both languages; the curve",
                         "inherits the fits' accuracy.")),
        cvm_enc_vs_clear = list(value = 1e-9, kind = "ckks",
            note = "Within-language encrypted-vs-plaintext; the real claim."),
        index_min = list(value = 0L, kind = "set_equality",
            note = "The same penalty weight is chosen.")),
    provenance = paste("data(cox_cv_results) from homomorpheR",
                       as.character(utils::packageVersion("homomorpheR")))),
    "cox_cv_reference.json")
record("cox_cv_reference.json", "golden",
       n_lambda = length(cox_cv_results$cv_enc$lambda),
       index_min = cox_cv_results$cv_enc$index_min)

## ---- 10. cvxr_consensus golden outputs -----------------------------------

cat("[10/10] cvxr_consensus golden fixture\n")
data(cvxr_consensus, package = "homomorpheR")

write_json(list(
    params      = cvxr_consensus$params,
    sigma       = unname(cvxr_consensus$sigma),
    gamma_reference = unname(cvxr_consensus$gamma_glmnet),
    reference_note  = paste("beta_reference of cox_enet_reference.json times",
                            "sigma: the glmnet fit on all records, on the",
                            "standardized scale."),
    z_ref       = cvxr_consensus$z_ref,
    z_enc       = cvxr_consensus$z_enc,
    top8        = cvxr_consensus$top8,
    top8_note   = "1-based column indices of the eight largest |z_enc|.",
    trajectory_top = cvxr_consensus$trajectory_top,
    n_iter_ref  = cvxr_consensus$n_iter_ref,
    n_iter_enc  = cvxr_consensus$n_iter_enc,
    pool_agree  = cvxr_consensus$pool_agree,
    tolerances = list(
        z_ref_vs_python = list(value = 1e-4, kind = "statistical",
            note = paste("CVXR and cvxpy canonicalize independently and",
                         "ship different CLARABEL builds; this is a",
                         "solver-scale tolerance, NOT CKKS noise.")),
        z_enc_vs_z_ref  = list(value = 1e-4, kind = "statistical",
            note = paste("Within-language encrypted-vs-plaintext. The",
                         "two runs differ by what the site solver makes of",
                         "inputs that differ at the CKKS noise level.")),
        z_vs_reference  = list(value = 1e-3, kind = "statistical",
            note = "ADMM stopped at TOL against glmnet at a tight tolerance."),
        n_iter          = list(value = 25L, kind = "iteration_count",
            note = paste("Absolute stopping rule near a slowly decaying",
                         "residual; cvxpy may land near R's n_iter_enc,",
                         "not on it."))),
    provenance = paste("data(cvxr_consensus) from homomorpheR",
                       as.character(utils::packageVersion("homomorpheR")),
                       "-- generated by inst/scripts/cvxr-consensus.R.")),
    "cvxr_consensus_golden.json")
record("cvxr_consensus_golden.json", "golden",
       n_iter_enc = cvxr_consensus$n_iter_enc,
       p = length(cvxr_consensus$z_enc))

## ---- manifest -------------------------------------------------------------

cat("\nwriting manifest\n")
manifest <- list(
    schema_version = 1L,
    generated_by   = "homomorpheR/data-raw/export_parity_fixtures.R",
    homomorpheR    = as.character(utils::packageVersion("homomorpheR")),
    openfhe_R      = as.character(utils::packageVersion("openfhe.R")),
    R_version      = paste(R.version$major, R.version$minor, sep = "."),
    rng            = list(kind = RNGkind(),
                          note = paste("R's rpois/rbinom/sample/rnorm have no",
                                       "numpy equivalent; these fixtures are",
                                       "the only way both languages see the",
                                       "same inputs.")),
    contracts = list(
        forced_categoricals = paste("Categorical codings are forced from the",
                                    "manifest, never inferred. Site order is",
                                    "protocol semantics (lead decryptor)."),
        expression_matrix   = paste("Read from the GEO deposit in each",
                                    "language; verified against the sha256",
                                    "declared under otta_gex."),
        integrity           = "Every file carries a sha256; verify on load."),
    otta_gex = .otta_gex_decl,
    files = unname(.entries))
write_json(manifest, "manifest.json")
cat(sprintf("  %-46s %9d B\n", "manifest.json",
            file.size(file.path(OUTDIR, "manifest.json"))))

cat("\ndone:", length(.entries), "fixture files + manifest\n")
