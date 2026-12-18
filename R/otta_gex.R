## R-SPECIFIC: the OTTA gene-expression matrix, built from the public
## deposit. The matrix is about 12 MB, too large for the package, so
## otta_gex() downloads the deposit's series matrix file from NCBI GEO
## and reads the matrix from it. data-raw/OTTA.R builds the shipped
## clinical table `OTTA` with the same reader.

## The deposit's series matrix file. The address is kept here, in code,
## and not in the documentation.
.otta_geo_url <- paste0("https://ftp.ncbi.nlm.nih.gov/geo/series/GSE132nnn/",
                        "GSE132342/matrix/GSE132342_series_matrix.txt.gz")

## SHA-256 of the matrix the stored results were computed on: its values
## and its row and column names. GEO rewrites the series matrix file
## from time to time, so the matrix is verified and not the file.
.otta_gex_sha256 <-
    "eaf95489fc591901709bd6bc91d110649c29ee0d441abae8f5f50ba4bdf8ccff"

.matrix_sha256 <- function(x) {
    bytes <- c(writeBin(as.double(x), raw(), endian = "little"),
               charToRaw(paste(c(rownames(x), "", colnames(x)), collapse = "\n")))
    sodium::bin2hex(sodium::sha256(bytes))
}

## Read a series matrix file of GEO series GSE132342. The sample fields
## are in the header, one line per field; the expression table follows
## it, one line per gene. Nothing is filtered and no value is altered.
## Returns the clinical table and the expression matrix (patients in
## rows, genes in columns).
.read_otta_geo <- function(path) {
    fields <- c("site", "time.last.fu", "status", "age", "Stage", "tissue",
                "signature")
    con <- gzfile(path, "rt")
    on.exit(close(con))

    id <- NULL
    pheno <- list()
    repeat {
        s <- readLines(con, n = 1L)
        if (length(s) != 1L)
            stop("no expression table in the file")
        if (startsWith(s, "!series_matrix_table_begin")) break
        if (!startsWith(s, "!Sample_")) next
        v <- scan(text = s, what = "", sep = "\t", quiet = TRUE, quote = '"',
                  na.strings = NULL)
        if (v[1] == "!Sample_geo_accession") id <- v[-1]
        if (v[1] == "!Sample_characteristics_ch1") {
            k <- sub(": .*", "", v[2])
            if (k %in% fields) {
                stopifnot(all(startsWith(v[-1], paste0(k, ": "))))
                pheno[[k]] <- substring(v[-1], nchar(k) + 3L)
            }
        }
    }
    table_id <- scan(text = readLines(con, n = 1L), what = "", sep = "\t",
                     quiet = TRUE, quote = '"')[-1]
    stopifnot(identical(id, table_id), !anyDuplicated(id),
              setequal(names(pheno), fields),
              all(lengths(pheno) == length(id)))
    mat <- utils::read.table(con, nrows = 513L,
                             colClasses = c("character",
                                            rep("numeric", length(id))),
                             row.names = 1, sep = "\t", comment.char = "",
                             quote = '"', header = FALSE)
    stopifnot(startsWith(readLines(con, n = 1L), "!series_matrix_table_end"))

    x <- t(as.matrix(mat))
    dimnames(x) <- list(id, rownames(mat))
    stopifnot(all(is.finite(x)), !anyDuplicated(colnames(x)))

    OTTA <- data.frame(
        ID        = id,
        site      = factor(pheno$site),
        time      = as.numeric(pheno$time.last.fu),
        status    = as.integer(pheno$status),
        age       = factor(pheno$age),
        stage     = factor(pheno$Stage),
        tissue    = factor(pheno$tissue),
        signature = as.numeric(pheno$signature),
        stringsAsFactors = FALSE)

    list(OTTA = OTTA, OTTA_gex = x)
}

#' Gene-expression matrix of the OTTA ovarian cancer cohort
#'
#' Expression of 513 genes in the tumor samples of the 3769 patients of
#' [OTTA], used in the penalized Cox-regression vignettes. The matrix is
#' about 12 MB and is not part of the installed package: on first use
#' `otta_gex()` downloads the series matrix file of the public deposit
#' from NCBI GEO, reads the matrix from it, keeps a copy in `dir`, and
#' returns it.
#'
#' @param dir Directory that holds the matrix once it is built. The
#'   default is the package's user cache directory, so the download
#'   happens once.
#' @param file Path of a copy of the deposit's series matrix file,
#'   `GSE132342_series_matrix.txt.gz`, to read in place of the download.
#'
#' @return A numeric matrix with 3769 rows (patients) and 513 columns
#'   (genes). Row names are the GEO sample accessions, matching
#'   `OTTA$ID`; column names are the identifiers of the measurement
#'   platform (GEO platform GPL26748), mostly RefSeq accessions. Values
#'   are on the log2 scale, as deposited.
#'
#' @details
#' The matrix is the expression table of the series matrix file, with
#' rows and columns exchanged. No sample or gene is dropped, and no
#' value is altered. [OTTA] was built from the header of the same file.
#'
#' The genes were measured with the NanoString nCounter technology.
#' The depositors log2-transformed the counts and centered each sample
#' by the mean of five housekeeping genes (Millstein et al. 2020).
#' Standardization is not applied to the matrix; the vignettes carry it
#' out as part of the analysis.
#'
#' A SHA-256 checksum of the values and the row and column names is
#' verified on every use. If the matrix read from the file is not the
#' one the stored results of the vignettes were computed on, an error
#' is raised and nothing is kept.
#' `unlink(tools::R_user_dir("homomorpheR", "cache"), recursive = TRUE)`
#' removes the default cache.
#'
#' @source NCBI Gene Expression Omnibus, series GSE132342.
#'
#' @references
#' Millstein, J., Budden, T., Goode, E. L., et al. (2020). Prognostic
#' gene expression signature for high-grade serous ovarian cancer.
#' *Annals of Oncology* **31**(9), 1240--1250.
#' \doi{10.1016/j.annonc.2020.05.019}
#'
#' @seealso [OTTA]
#'
#' @aliases OTTA_gex
#' @examplesIf interactive()
#' OTTA_gex <- otta_gex()
#' dim(OTTA_gex)
#' @importFrom cli cli_inform
#' @export
otta_gex <- function(dir = tools::R_user_dir("homomorpheR", "cache"),
                     file = NULL) {
    path <- file.path(dir, "OTTA_gex.rds")
    if (file.exists(path)) {
        x <- tryCatch(readRDS(path), error = function(e) NULL)
        if (is.matrix(x) && is.double(x) &&
            .matrix_sha256(x) == .otta_gex_sha256)
            return(x)
    }

    if (is.null(file)) {
        file <- tempfile("GSE132342-", fileext = ".txt.gz")
        on.exit(unlink(file), add = TRUE)
        cli_inform("Downloading the series matrix file of GEO series GSE132342 (about 11 MB).")
        old <- options(timeout = max(300, getOption("timeout")))
        on.exit(options(old), add = TRUE)
        status <- tryCatch(
            suppressWarnings(utils::download.file(.otta_geo_url, file,
                                                  mode = "wb", quiet = TRUE)),
            error = function(e) conditionMessage(e))
        if (!identical(status, 0L) || !file.exists(file))
            cli_abort(c("Could not download the series matrix file of GEO
                         series GSE132342.",
                        i = "Tried {.url {(.otta_geo_url)}}.",
                        i = "With a copy of the file on disk, pass its path
                             as {.arg file}."))
    } else if (!file.exists(file)) {
        cli_abort("{.arg file} does not exist: {.file {file}}.")
    }

    x <- tryCatch(suppressWarnings(.read_otta_geo(file)$OTTA_gex),
                  error = function(e) NULL)
    if (is.null(x))
        cli_abort(c("The file does not have the layout of the series matrix
                     file of GEO series GSE132342.",
                    i = "Nothing was kept in {.path {dir}}."))
    if (.matrix_sha256(x) != .otta_gex_sha256)
        cli_abort(c("The expression matrix read from the file is not the one
                     this version of the package expects.",
                    i = "The SHA-256 checksum of its values and names does
                         not match.",
                    i = "Nothing was kept in {.path {dir}}."))

    ## A cache that cannot be written is not an error; the next call
    ## builds the matrix again.
    try({
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        saveRDS(x, path)
    }, silent = TRUE)
    x
}
