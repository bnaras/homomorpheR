# Gene-expression matrix of the OTTA ovarian cancer cohort

Expression of 513 genes in the tumor samples of the 3769 patients of
[OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md), used in
the penalized Cox-regression vignettes. The matrix is about 12 MB and is
not part of the installed package: on first use `otta_gex()` downloads
the series matrix file of the public deposit from NCBI GEO, reads the
matrix from it, keeps a copy in `dir`, and returns it.

## Usage

``` r
otta_gex(dir = tools::R_user_dir("homomorpheR", "cache"), file = NULL)
```

## Source

NCBI Gene Expression Omnibus, series GSE132342.

## Arguments

- dir:

  Directory that holds the matrix once it is built. The default is the
  package's user cache directory, so the download happens once.

- file:

  Path of a copy of the deposit's series matrix file,
  `GSE132342_series_matrix.txt.gz`, to read in place of the download.

## Value

A numeric matrix with 3769 rows (patients) and 513 columns (genes). Row
names are the GEO sample accessions, matching `OTTA$ID`; column names
are the identifiers of the measurement platform (GEO platform GPL26748),
mostly RefSeq accessions. Values are on the log2 scale, as deposited.

## Details

The matrix is the expression table of the series matrix file, with rows
and columns exchanged. No sample or gene is dropped, and no value is
altered. [OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md)
was built from the header of the same file.

The genes were measured with the NanoString nCounter technology. The
depositors log2-transformed the counts and centered each sample by the
mean of five housekeeping genes (Millstein et al. 2020). Standardization
is not applied to the matrix; the vignettes carry it out as part of the
analysis.

A SHA-256 checksum of the values and the row and column names is
verified on every use. If the matrix read from the file is not the one
the stored results of the vignettes were computed on, an error is raised
and nothing is kept.
`unlink(tools::R_user_dir("homomorpheR", "cache"), recursive = TRUE)`
removes the default cache.

## References

Millstein, J., Budden, T., Goode, E. L., et al. (2020). Prognostic gene
expression signature for high-grade serous ovarian cancer. *Annals of
Oncology* **31**(9), 1240–1250.
[doi:10.1016/j.annonc.2020.05.019](https://doi.org/10.1016/j.annonc.2020.05.019)

## See also

[OTTA](https://bnaras.github.io/homomorpheR/reference/OTTA.md)

## Examples

``` r
if (FALSE) { # interactive()
OTTA_gex <- otta_gex()
dim(OTTA_gex)
}
```
