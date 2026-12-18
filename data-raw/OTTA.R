## R-SPECIFIC: provenance and processing for the OTTA datasets.
##
## Builds data/OTTA.rda (survival, contributing study, age, stage;
## 3769 x 8) from the public NCBI GEO series GSE132342, the deposit of:
##
##   Millstein J, Budden T, Goode EL, et al. (2020). Prognostic gene
##   expression signature for high-grade serous ovarian cancer. Annals
##   of Oncology 31(9):1240-1250. doi:10.1016/j.annonc.2020.05.019
##
## The expression matrix of the same deposit (3769 x 513, about 12 MB)
## is not shipped: otta_gex() builds it on the user's machine. This
## script checks that the matrix read today is the one whose checksum
## is recorded in R/otta_gex.R.
##
## Source file: GSE132342_series_matrix.txt.gz. Its address and the
## reader, .read_otta_geo(), are in R/otta_gex.R, so the package and
## this script read the deposit with the same code.
##
## Processing:
##   1. The sample fields `site`, `time.last.fu`, `status`, `age`,
##      `Stage`, `tissue` and `signature` are read from the header of
##      the series matrix; the 513 x 3769 expression table follows it.
##      Sample identifiers in the header and in the table must agree.
##   2. Nothing is filtered: all 3769 samples and all 513 genes are
##      kept. Genes are labeled by the platform's identifiers (RefSeq
##      accessions).
##   3. Expression values are kept as deposited (log2 scale, 9
##      decimals).
##   4. Standardization is left to the analyses that use the data.
##
## Run from the package root:  Rscript data-raw/OTTA.R
## A copy of the series matrix in the working directory, or in the
## directory named by the environment variable OTTA_GEO_DIR, is used in
## place of a download.

source("R/otta_gex.R")   # .otta_geo_url, .read_otta_geo(), the checksum

options(timeout = max(300, getOption("timeout")))

fname <- "GSE132342_series_matrix.txt.gz"
src <- c(fname, file.path(Sys.getenv("OTTA_GEO_DIR", "."), fname))
src <- src[file.exists(src)][1]
if (is.na(src)) {
    src <- file.path(tempdir(), fname)
    download.file(.otta_geo_url, src, mode = "wb")
}

deposit  <- .read_otta_geo(src)
OTTA     <- deposit$OTTA
OTTA_gex <- deposit$OTTA_gex

## --- the clinical table ---
stopifnot(!anyNA(OTTA), nlevels(OTTA$site) == 20L,
          sum(OTTA$status) == 2475L, all(OTTA$status %in% 0:1),
          all(OTTA$time > 0), max(OTTA$time) == 3650)

## --- the expression matrix, as deposited ---
stopifnot(dim(OTTA_gex) == c(3769L, 513L),
          all(apply(OTTA_gex, 2, sd) > 0),
          identical(rownames(OTTA_gex), OTTA$ID))
## A new checksum here means GEO changed the values or the names. Every
## stored result of the Cox vignettes then has to be regenerated before
## the constant in R/otta_gex.R is changed.
stopifnot(.matrix_sha256(OTTA_gex) == .otta_gex_sha256)

save(OTTA, file = "data/OTTA.rda", compress = "xz")

cat("OTTA:", nrow(OTTA), "patients,", sum(OTTA$status), "deaths,",
    nlevels(OTTA$site), "studies\n")
print(rbind(patients = table(OTTA$site),
            deaths   = tapply(OTTA$status, OTTA$site, sum)))
print(table(age = OTTA$age, stage = OTTA$stage))
print(table(OTTA$tissue))
cat("OTTA_gex:", paste(dim(OTTA_gex), collapse = " x "),
    " checksum:", .matrix_sha256(OTTA_gex), "\n")
