## R-SPECIFIC: build data/cox_cv_results.rda for vignettes/cox-cv.Rmd.
##
## The vignette is the single source of truth: its cross-validation
## chunks are gated `eval = RECOMPUTE`. This script purls them with
## RECOMPUTE = TRUE (so they tangle as runnable code), sources the result
## to run the federated cross-validation once in the clear and once
## under threshold keys, and `cv.glmnet()` twice, and saves what the
## vignette displays. The vignette reads data(cox_results) and
## inst/scripts/cox-enet.R from the installed package, so run
## data-raw/cox_results.R and reinstall first. About four hours: 66
## minutes for the encrypted cross-validation and 2 hours 40 minutes
## for `cv.glmnet()` at the tight tolerance.
##
## Run from the package root:  Rscript data-raw/cox_cv_results.R

RECOMPUTE <- TRUE   # un-gate the eval=RECOMPUTE chunks when purling

script <- knitr::purl("vignettes/cox-cv.Rmd",
                      output = tempfile(fileext = ".R"), quiet = TRUE)
## The vignette's comparison chunk ends in checks of what its text
## states. The results exist before those checks run, so they are saved
## first and a failed check is reported afterwards.
outcome <- try(source(script), silent = TRUE)

stopifnot(exists("cox_cv_results"), is.list(cox_cv_results),
          identical(cox_cv_results$cv_enc$index_min,
                    cox_cv_results$cv_clear$index_min),
          length(cox_cv_results$cv_enc$lambda) ==
              length(cox_cv_results$cv_tight$lambda))

save(cox_cv_results, file = "data/cox_cv_results.rda", compress = "xz")

if (inherits(outcome, "try-error"))
    cli::cli_abort(c("The results are saved, but the vignette's code stopped.",
                     "x" = conditionMessage(attr(outcome, "condition"))))
