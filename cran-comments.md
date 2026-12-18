## homomorpheR 1.1

An update of homomorpheR 1.0.

### What a reviewer may want to know

- The new function `otta_gex()` returns a gene-expression matrix that
  is too large for the package (about 12 MB). On first use it downloads
  the series matrix file of a public deposit (NCBI GEO, series
  GSE132342), reads the matrix from it, verifies a SHA-256 checksum of
  the matrix, and keeps a copy in
  `tools::R_user_dir("homomorpheR", "cache")`. The package now requires
  R >= 4.0.0 for that reason.
- Nothing is downloaded during the check, and nothing is written
  outside the session's temporary directory. The example of
  `otta_gex()` runs in interactive sessions only. The tests of the
  function read a synthetic file created with `tempfile()`. The
  vignettes show the chunks that use the matrix without running them;
  their tables and figures are made from results stored in the package.
- The data sets `DLBCL` and `DLBCL_gex` of version 1.0 are removed.

### Test environments

- macOS 27.3 (aarch64), R 4.6.2: `R CMD check --as-cran` on the
  submitted tarball.
- win-builder, R-devel, 2026-12-17: on a build of version 1.1 made
  before the submitted tarball. Since that build, the stored results of
  five vignettes were recomputed with 'openfhe.R' 1.6.1, 'OpenFHE' was
  put in single quotes in the Description field, and one line of
  `NEWS.md` was reworded. No R code changed.

### R CMD check results

Local: 0 errors | 0 warnings | 0 notes.

win-builder: 0 errors | 0 warnings | 1 note.

    Possibly misspelled words in DESCRIPTION:
      Narasimhan (21:60)

The word flagged as possibly misspelled, Narasimhan, is the author's
surname in the citation.

### Reverse dependencies

One package on CRAN depends on homomorpheR: 'distcomp' (imports).
`R CMD check` of 'distcomp' 1.3-4 with homomorpheR 1.1 installed:
Status OK.
