# Phase 02C validation

## Required R gates
From a clean package source directory, with R >= 4.2 and all Suggests available:

```r
install.packages(c("testthat", "rsm", "car", "roxygen2", "knitr", "rmarkdown"))
# Install any additional missing dependencies listed in DESCRIPTION.
```

Run from the extracted source directory in a terminal:

```
Rscript --vanilla scripts/VALIDATE_MODERNIZATION.R
```

Review `validation/modernization-*/rsmFlow.Rcheck/00check.log` and `tests/testthat.Rout`. The R check is the authority for parser, installation, examples and tests. Review all NOTES and explicitly document skipped optional tests. Roxygen regeneration must be tested on a copy first: older grouped Rd pages are maintained manually. Do not overwrite the source documentation blindly.

## Published appendix benchmark
Use the locally supplied PDF of Aftab, Ahmad & Nawaz (2026), DOI 10.1002/qre.70325. Do not treat the reported Table 6 metrics as numerical truth until reconciled. Python 3 with NumPy, SciPy and Poppler `pdftotext` on PATH is required. Use the installed candidate R package for the comparison. The PDF and the extracted observations are not included in the distribution.

```
python scripts/benchmarks/audit_aftab_2026.py "PATH_TO_ARTICLE.pdf" reference.csv local_data.csv
Rscript --vanilla scripts/benchmarks/validate_aftab_2026.R local_data.csv reference.csv comparison.csv
```

The R script checks nine statistics per design (36 comparisons) using absolute/relative tolerance 1e-7. The four-factor example is restricted to the legacy Gaussian fitter and is not a claim that the modern 2/3-factor API supports four factors. Keep the local extraction private. The benchmark is not automatically part of CRAN checks.
