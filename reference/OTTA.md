# High-Grade Serous Ovarian Cancer Cohort (Millstein et al. 2020)

Overall survival, contributing study, and clinical covariates for the
3769 patients with high-grade serous ovarian cancer in the
gene-expression study of the Ovarian Tumor Tissue Analysis (OTTA)
consortium (Millstein et al. 2020). Twenty studies contributed tumor
samples; the Cox-regression vignettes treat each contributing study as a
site.

## Usage

``` r
data(OTTA)
```

## Format

A data frame with 3769 observations on the following 8 variables:

- `ID`:

  GEO sample accession (character).

- `site`:

  Contributing study, a factor with 20 levels (three-letter codes as
  deposited, `"AOC"` to `"WMH"`).

- `time`:

  Days to death or to last follow-up, with follow-up ending at 3650
  days.

- `status`:

  `1` for death and `0` for alive at last follow-up.

- `age`:

  Age group, a factor with levels `"q1"` to `"q4"`.

- `stage`:

  Stage as coded in the deposit, a factor with levels `"1"`, `"2"`, and
  `"8"`.

- `tissue`:

  Anatomical site of the tumor sample, a factor with 5 levels.

- `signature`:

  The prognostic signature score of Millstein et al. (2020), as
  deposited.

## Source

NCBI Gene Expression Omnibus, series GSE132342; processed by
`data-raw/OTTA.R`.

## Details

Each row is one patient. There are 2475 deaths. The studies differ
widely in size, from 11 patients (`"GER"`) to 660 (`"DOV"`);
`table(OTTA$site)` gives the counts.

The publication analyzed overall survival with right censoring at 10
years and left truncation of prevalent cases. The deposit has no entry
times, so analyses of these data cannot account for delayed entry and do
not reproduce the published ones. A contributing study may itself span
several hospitals.

The publication models age in four groups defined by the quartiles of
its training set (under 53, 53 to 59, 60 to 66, and 67 or older) and
stage as early (FIGO I or II), advanced (FIGO III or IV), or unknown.
The deposit does not label the codes of `age` and `stage`. `signature`
was derived from the survival outcomes of part of this cohort and is not
a baseline covariate.

## References

Millstein, J., Budden, T., Goode, E. L., et al. (2020). Prognostic gene
expression signature for high-grade serous ovarian cancer. *Annals of
Oncology* **31**(9), 1240–1250.
[doi:10.1016/j.annonc.2020.05.019](https://doi.org/10.1016/j.annonc.2020.05.019)

## See also

[`otta_gex()`](https://bnaras.github.io/homomorpheR/reference/otta_gex.md)
for the gene-expression matrix (3769 x 513) on the same patients.

## Examples

``` r
data(OTTA)
rbind(patients = table(OTTA$site),
      deaths   = tapply(OTTA$status, OTTA$site, sum))
#>          AOC AOV BRO CNI DOV GER HAW LAX MAY NCO POC POL RTR SEA SRF TRI UKO
#> patients 572  71  73  65 660  11  64  28 365 421  77  44  82 238 137 143 123
#> deaths   451  34  39  26 497  10  45  24 234 306  43  31  61 144  56  25  79
#>          USC VAN WMH
#> patients  43 424 128
#> deaths    30 242  98
```
