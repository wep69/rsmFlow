# Run from the source root after installing dependencies and the package.
stopifnot(requireNamespace("testthat",quietly=TRUE),requireNamespace("rsmFlow",quietly=TRUE))
library(rsmFlow)
testthat::test_file("tests/testthat/test-phase05d06c.R",reporter="summary",stop_on_failure=TRUE)
