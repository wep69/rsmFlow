# Run from source root with testthat and pkgload installed.
if (!requireNamespace("testthat", quietly=TRUE) || !requireNamespace("pkgload", quietly=TRUE)) stop("Install testthat and pkgload first.")
pkgload::load_all(".", quiet=TRUE)
testthat::test_dir("tests/testthat", filter="ridge-restricted|efficiency-decision", stop_on_failure=TRUE)
