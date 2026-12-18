## R-SPECIFIC: roxygen documentation for the shipped OTTA clinical table
## and the precomputed result objects. The OTTA_gex expression matrix is
## not shipped; otta_gex() in R/otta_gex.R reads it from the deposit.

#' High-Grade Serous Ovarian Cancer Cohort (Millstein et al. 2020)
#'
#' Overall survival, contributing study, and clinical covariates for
#' the 3769 patients with high-grade serous ovarian cancer in the
#' gene-expression study of the Ovarian Tumor Tissue Analysis (OTTA)
#' consortium (Millstein et al. 2020). Twenty studies contributed
#' tumor samples; the Cox-regression vignettes treat each contributing
#' study as a site.
#'
#' @usage data(OTTA)
#'
#' @format A data frame with 3769 observations on the following 8 variables:
#' \describe{
#'   \item{\code{ID}}{GEO sample accession (character).}
#'   \item{\code{site}}{Contributing study, a factor with 20 levels
#'     (three-letter codes as deposited, \code{"AOC"} to
#'     \code{"WMH"}).}
#'   \item{\code{time}}{Days to death or to last follow-up, with
#'     follow-up ending at 3650 days.}
#'   \item{\code{status}}{\code{1} for death and \code{0} for alive at
#'     last follow-up.}
#'   \item{\code{age}}{Age group, a factor with levels \code{"q1"} to
#'     \code{"q4"}.}
#'   \item{\code{stage}}{Stage as coded in the deposit, a factor with
#'     levels \code{"1"}, \code{"2"}, and \code{"8"}.}
#'   \item{\code{tissue}}{Anatomical site of the tumor sample, a factor
#'     with 5 levels.}
#'   \item{\code{signature}}{The prognostic signature score of
#'     Millstein et al. (2020), as deposited.}
#' }
#'
#' @details
#' Each row is one patient. There are 2475 deaths. The studies differ
#' widely in size, from 11 patients (\code{"GER"}) to 660
#' (\code{"DOV"}); `table(OTTA$site)` gives the counts.
#'
#' The publication analyzed overall survival with right censoring at
#' 10 years and left truncation of prevalent cases. The deposit has no
#' entry times, so analyses of these data cannot account for delayed
#' entry and do not reproduce the published ones. A contributing study
#' may itself span several hospitals.
#'
#' The publication models age in four groups defined by the quartiles
#' of its training set (under 53, 53 to 59, 60 to 66, and 67 or older)
#' and stage as early (FIGO I or II), advanced (FIGO III or IV), or
#' unknown. The deposit does not label the codes of \code{age} and
#' \code{stage}. \code{signature} was derived from the survival
#' outcomes of part of this cohort and is not a baseline covariate.
#'
#' @source NCBI Gene Expression Omnibus, series GSE132342; processed by
#'   \file{data-raw/OTTA.R}.
#'
#' @references
#' Millstein, J., Budden, T., Goode, E. L., et al. (2020). Prognostic
#' gene expression signature for high-grade serous ovarian cancer.
#' *Annals of Oncology* **31**(9), 1240--1250.
#' \doi{10.1016/j.annonc.2020.05.019}
#'
#' @seealso [otta_gex()] for the gene-expression matrix (3769 x 513) on
#'   the same patients.
#'
#' @examples
#' data(OTTA)
#' rbind(patients = table(OTTA$site),
#'       deaths   = tapply(OTTA$status, OTTA$site, sum))
#' @keywords datasets
"OTTA"

#' Precomputed encrypted Cox elastic net consensus-ADMM results
#'
#' Result objects from the encrypted stratified Cox elastic net
#' consensus-ADMM demonstration on the [OTTA] / [OTTA_gex] data: the
#' centralized `glmnet` fit of [cox_results] on the standardized scale,
#' the same fit recovered by consensus ADMM in the clear with
#' [CVXR][CVXR::CVXR-package] local solves, and the encrypted
#' threshold-FHE fit, whose standardization and consensus rounds run
#' under encryption. The iterated ADMM runs are expensive, so they are
#' computed once and shipped here; the manuscript and the
#' `cvxr-cox-enet` vignette load this object instead of recomputing
#' (see Details).
#'
#' @format A named list with components
#' \describe{
#'   \item{params}{list of the run constants: `ALPHA` and `LAMBDA` (the
#'     elastic net weights, from [cox_results]), `RHO` (ADMM penalty),
#'     `MAX_ITER`, `TOL`, and `CORES` (cores used for the sites' local
#'     solves).}
#'   \item{sigma}{numeric vector, one per gene; pooled standard
#'     deviations, for the back-transform to the original scale.}
#'   \item{gamma_glmnet}{numeric vector, one per gene; the centralized
#'     `glmnet` coefficients on the standardized scale.}
#'   \item{z_ref}{consensus-ADMM coefficients computed in the clear
#'     (cleartext reference), standardized scale.}
#'   \item{z_enc}{consensus-ADMM coefficients under threshold FHE,
#'     standardized scale.}
#'   \item{top8}{indices of the eight largest coefficients of `z_enc`.}
#'   \item{trajectory_top}{matrix, iterations by 8; the encrypted
#'     consensus iterate \eqn{z^t} of those eight genes at each ADMM
#'     iteration.}
#'   \item{n_iter_ref, n_iter_enc}{iterations to convergence for the
#'     cleartext and encrypted runs.}
#'   \item{pool_agree}{list `n`, `mu`, `sigma`: max absolute
#'     disagreement between the encrypted and cleartext pooled
#'     standardization moments.}
#'   \item{seconds_ref, seconds_enc}{elapsed seconds of the two runs.}
#'   \item{versions}{versions of `CVXR`, `clarabel`, `openfhe.R` and
#'     `homomorpheR` that produced the object.}
#' }
#'
#' @details
#' The `cvxr-cox-enet` vignette is the single source of truth.
#' `data-raw/cvxr_consensus.R` extracts its code chunks with
#' [knitr::purl()] into `inst/scripts/cvxr-consensus.R`, runs that
#' script, and saves the result. The openfhe-jss manuscript reads the
#' labeled chunks of the generated script with [knitr::read_chunk()],
#' so the code displayed there is exactly the code that produced these
#' results. Find the installed copy with
#' `system.file("scripts", "cvxr-consensus.R", package = "homomorpheR")`.
#'
#' @seealso [OTTA], [OTTA_gex], [cox_results]
#' @keywords datasets
"cvxr_consensus"

## ---- Precomputed vignette results ------------------------------------
## Each object below holds the displayed results of the encrypted
## chunks of one vignette. The chunks are gated `eval = RECOMPUTE`, so a
## normal build shows the code and reads these results;
## `HOMOMORPHER_RECOMPUTE=true` runs the chunks for real. Each object is
## regenerated by the matching `data-raw/<name>.R`, which purls the
## vignette with RECOMPUTE = TRUE, sources it, and saves the result.
## Encrypted computations use fresh keys and CKKS noise, so a rerun
## reproduces these values up to CKKS approximation error.

#' Precomputed results for the `cox` vignette
#'
#' The centralized `glmnet` fit, the two fits in the clear and the
#' encrypted single-decrypter fit of the study-stratified Cox elastic
#' net on [OTTA] and [OTTA_gex].
#'
#' @format A list with
#' \describe{
#'   \item{alpha, lambda}{the elastic net mixing weight and the penalty
#'     weight `lambda.min` chosen by `glmnet::cv.glmnet()` on all
#'     records.}
#'   \item{cv}{the cross-validation curve of that call: `lambda`,
#'     `cvm`, `cvsd`, `nzero`, and `lambda_1se`.}
#'   \item{beta_default, beta_glmnet}{coefficients of the `glmnet` fit
#'     at `lambda`, at the default tolerance and at the tight tolerance
#'     the vignette compares with; one per column of [OTTA_gex].}
#'   \item{glmnet_seconds}{elapsed seconds of the tight fit.}
#'   \item{fit_pooled, fit_plain}{the fits in the clear, with the sums
#'     formed on all records at once and by adding the sites' replies:
#'     `beta`, `rounds`, `residual`, and `step`.}
#'   \item{fit_enc}{the encrypted fit, with the same four items.}
#'   \item{enc_seconds}{elapsed seconds of the encrypted fit.}
#'   \item{versions}{versions of `glmnet`, `openfhe.R` and `homomorpheR`
#'     that produced the object.}
#' }
#' @source `data-raw/cox_results.R`, from `vignettes/cox.Rmd`.
#' @keywords datasets
"cox_results"

#' Precomputed results for the `cox-threshold` vignette
#'
#' @format A list with `fit_enc` (`beta`, `rounds`, and `residual` of
#'   the fit under threshold keys, as in [cox_results]), `enc_seconds`
#'   and `keygen_seconds` (elapsed seconds of that fit and of key
#'   generation across the sites), `share_check` (a logical vector
#'   recording that the master holds no key share and that every site
#'   holds its own), and `versions`.
#' @source `data-raw/cox_threshold_results.R`, from
#'   `vignettes/cox-threshold.Rmd`.
#' @keywords datasets
"cox_threshold_results"

#' Precomputed results for the `cox-cv` vignette
#'
#' Cross-validation of the study-stratified Cox elastic net on [OTTA]
#' and [OTTA_gex], carried out across the sites and, for comparison, on
#' all records with `glmnet::cv.glmnet()`.
#'
#' @format A list with
#' \describe{
#'   \item{lambda, lambda_enc}{the sequence of penalty weights derived
#'     from the sites' sums in the clear and under encryption.}
#'   \item{cv_clear, cv_enc}{the federated cross-validation in the clear
#'     and under threshold keys: `lambda` (the weights visited), `cvm`,
#'     `cvsd`, `rounds` (a folds by weights matrix), and `index_min`.}
#'   \item{cv_default, cv_tight}{`cv.glmnet()` on the same weights and
#'     folds, at the default and at a tight tolerance: `lambda`, `cvm`,
#'     `cvsd`, and `index_min`.}
#'   \item{clear_seconds, enc_seconds, glmnet_seconds}{elapsed seconds of
#'     `cv_clear`, `cv_enc`, and `cv_tight`.}
#'   \item{enc_rounds}{the number of encrypted sums that `lambda_enc`
#'     and `cv_enc` took.}
#'   \item{versions}{versions of `glmnet`, `openfhe.R` and `homomorpheR`
#'     that produced the object.}
#' }
#' @source `data-raw/cox_cv_results.R`, from `vignettes/cox-cv.Rmd`.
#' @keywords datasets
"cox_cv_results"

#' Precomputed results for the `cox-threshold-dp` vignette
#'
#' @format A list with the vignette's tables, `noise_table` (the
#'   fixed-step fits under threshold keys over the noise grid, against
#'   the fit without noise of [cox_threshold_results]) and `budget` (the
#'   zCDP privacy budget of the fits with noise), and with
#'   `sweep_seconds` and `versions`.
#' @source `data-raw/cox_threshold_dp_results.R`, from
#'   `vignettes/cox-threshold-dp.Rmd`.
#' @keywords datasets
"cox_threshold_dp_results"

#' Precomputed results for the `cvxr-consensus-admm-dp` vignette
#'
#' @format A list with `tol`, `rho_sweep` (convergence on the surrogate
#'   cohort), `rho_chosen` and `T_fixed` (the pre-committed constants),
#'   `sigma_grid` (the noise scales), `clean_dev` (deviation from the
#'   centralized fit at zero noise), and `summary_table` (coefficients
#'   at each noise scale).
#' @source `data-raw/cvxr_admm_dp_results.R`, from
#'   `vignettes/cvxr-consensus-admm-dp.Rmd`.
#' @keywords datasets
"cvxr_admm_dp_results"

#' Precomputed results for the `similarity` vignette
#'
#' @format A list of the encrypted walk-through's outputs: the printed
#'   public parameters (`pub_print`), the smoke-test errors (`rot_err`,
#'   `matvec_err`, `ip_err`, `fold_err`, `slots_same`, `slots_dev`),
#'   the site-1 and full-query timings (`site1_n`, `site1_elapsed`,
#'   `query_elapsed`), the encrypted top-k table (`top_result`), and its
#'   agreement with the cleartext reference (`score_err`, `set_match`).
#' @source `data-raw/similarity_results.R`, from
#'   `vignettes/similarity.Rmd`.
#' @keywords datasets
"similarity_results"
