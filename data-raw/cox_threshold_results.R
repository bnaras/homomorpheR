## R-SPECIFIC: build data/cox_threshold_results.rda for
## vignettes/cox-threshold.Rmd.
##
## The vignette is the single source of truth: its encrypted chunks are
## gated `eval = RECOMPUTE`. This script purls them with RECOMPUTE = TRUE
## (so they tangle as runnable code), sources the result to run the
## threshold-encrypted fit once, and saves what the vignette displays.
## The vignette reads data(cox_results) and inst/scripts/cox-enet.R from
## the installed package, so run data-raw/cox_results.R and reinstall
## first. About 4 minutes.
##
## Run from the package root:  Rscript data-raw/cox_threshold_results.R

RECOMPUTE <- TRUE   # un-gate the eval=RECOMPUTE chunks when purling

script <- knitr::purl("vignettes/cox-threshold.Rmd",
                      output = tempfile(fileext = ".R"), quiet = TRUE)
source(script)

stopifnot(is.list(cox_threshold_results),
          length(cox_threshold_results$fit_enc$beta) == ncol(OTTA_gex),
          cox_threshold_results$fit_enc$residual < 1e-9,
          !cox_threshold_results$share_check[["master_holds_shares"]],
          cox_threshold_results$share_check[["sites_hold_own_shares"]])

save(cox_threshold_results, file = "data/cox_threshold_results.rda",
     compress = "xz")
