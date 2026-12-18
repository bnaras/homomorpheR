## otta_gex(): the OTTA expression matrix, read from the series matrix
## file of the GEO deposit. These tests read small files written here,
## so they need no network. The deposit itself is not in the package, so
## the successful path of otta_gex() is not tested here.

library(homomorpheR)

cache <- tempfile("otta-cache-")

## A series matrix file with the deposit's layout: 3 samples, the 7
## sample fields, and a table of 513 genes.
ids    <- c("GSM1", "GSM2", "GSM3")
quoted <- function(x) paste0('"', x, '"')
field  <- function(name, values)
    paste(c("!Sample_characteristics_ch1", quoted(paste0(name, ": ", values))),
          collapse = "\t")
genes  <- sprintf("NM_%06d.1", 1:513)
values <- matrix(round(seq(-2, 2, length.out = 513 * 3), 6), 513, 3)
small  <- tempfile(fileext = ".txt.gz")
con <- gzfile(small, "wt")
writeLines(c(
    '!Series_title\t"a title"',
    paste(c("!Sample_geo_accession", quoted(ids)), collapse = "\t"),
    field("site",         c("AOC", "AOC", "DOV")),
    field("time.last.fu", c(100, 2500, 3650)),
    field("status",       c(1, 0, 1)),
    field("age",          c("q1", "q2", "q4")),
    field("Stage",        c(1, 2, 8)),
    field("tissue",       c("ovary", "omentum", "ovary")),
    field("signature",    c(-0.5, 0.25, 1.5)),
    "!series_matrix_table_begin",
    paste(c(quoted("ID_REF"), quoted(ids)), collapse = "\t"),
    paste(quoted(genes), values[, 1], values[, 2], values[, 3], sep = "\t"),
    "!series_matrix_table_end"), con)
close(con)

## The reader: patients in rows, genes in columns, values unaltered.
read <- homomorpheR:::.read_otta_geo(small)
expect_equal(dim(read$OTTA_gex), c(3L, 513L))
expect_identical(dimnames(read$OTTA_gex), list(ids, genes))
expect_equal(unname(read$OTTA_gex), t(values))
expect_identical(read$OTTA$ID, ids)
expect_identical(levels(read$OTTA$site), c("AOC", "DOV"))
expect_equal(read$OTTA$time, c(100, 2500, 3650))
expect_identical(read$OTTA$status, c(1L, 0L, 1L))

## Its matrix is not the deposit's: refused by the checksum, not kept.
expect_error(otta_gex(dir = cache, file = small), pattern = "checksum")
expect_equal(length(list.files(cache)), 0L)

## A file without the layout, and a path with no file.
garbage <- tempfile(fileext = ".txt.gz")
writeLines(c("not", "a series matrix file"), garbage)
expect_error(otta_gex(dir = cache, file = garbage), pattern = "layout")
expect_error(otta_gex(dir = cache, file = tempfile("no-such-file-")),
             pattern = "does not exist")
expect_equal(length(list.files(cache)), 0L)

unlink(c(cache, small, garbage), recursive = TRUE)
