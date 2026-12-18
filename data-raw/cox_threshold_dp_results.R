## R-SPECIFIC: build data/cox_threshold_dp_results.rda for
## vignettes/cox-threshold-dp.Rmd.
##
## The vignette is the single source of truth: its encrypted chunks are
## gated `eval = RECOMPUTE`. This script purls them with RECOMPUTE = TRUE
## (so they tangle as runnable code), sources the result to run the
## fits with noise once, and saves the tables the vignette displays.
## The vignette reads data(cox_results), data(cox_threshold_results) and
## inst/scripts/cox-enet.R from the installed package, so run
## data-raw/cox_results.R and data-raw/cox_threshold_results.R and
## reinstall first. About 28 minutes.
##
## Run from the package root:  Rscript data-raw/cox_threshold_dp_results.R

RECOMPUTE <- TRUE   # un-gate the eval=RECOMPUTE chunks when purling

script <- knitr::purl("vignettes/cox-threshold-dp.Rmd",
                      output = tempfile(fileext = ".R"), quiet = TRUE)
source(script)

stopifnot(is.list(cox_threshold_dp_results),
          nrow(cox_threshold_dp_results$noise_table) == 7L,
          nrow(cox_threshold_dp_results$budget)      == 6L,
          cox_threshold_dp_results$noise_table$genes_differ[1] == 0)

save(cox_threshold_dp_results, file = "data/cox_threshold_dp_results.rda",
     compress = "xz")
