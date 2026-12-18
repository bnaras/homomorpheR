## R-SPECIFIC: build data/cox_results.rda for vignettes/cox.Rmd.
##
## The vignette is the single source of truth: its encrypted chunks are
## gated `eval = RECOMPUTE`. This script purls them with RECOMPUTE = TRUE
## (so they tangle as runnable code), sources the result to run the
## centralized `glmnet` fit and the encrypted fit once, and saves what
## the vignette displays. About 18 minutes, most of it the `glmnet` fit
## at a tight tolerance.
##
## Run from the package root:  Rscript data-raw/cox_results.R

RECOMPUTE <- TRUE   # un-gate the eval=RECOMPUTE chunks when purling

## The site function and the loop, for the other Cox vignettes.
source("data-raw/cox_enet_script.R")

script <- knitr::purl("vignettes/cox.Rmd",
                      output = tempfile(fileext = ".R"), quiet = TRUE)
source(script)

stopifnot(is.list(cox_results),
          length(cox_results$beta_glmnet) == ncol(OTTA_gex),
          length(cox_results$fit_enc$beta) == ncol(OTTA_gex),
          cox_results$fit_enc$residual < 1e-9)

save(cox_results, file = "data/cox_results.rda", compress = "xz")
