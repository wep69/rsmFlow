#' Launch the optional rsmFlow teaching/research Shiny interface
#' @param legacy Launch the preserved legacy GLM/nonlinear/surrogate interface.
#' @export
run_rsm_app <- function(legacy = FALSE) {
  if (!is.logical(legacy) || length(legacy)!=1L || is.na(legacy)) .rf_stop("legacy must be TRUE or FALSE.")
  if (!requireNamespace("shiny", quietly = TRUE)) .rf_stop("Package 'shiny' is required to launch the optional app.")
  app <- system.file(if (legacy) "shiny-legacy" else "shiny", "app.R", package = "rsmFlow")
  if (!nzchar(app)) .rf_stop("Shiny app was not installed with the package.")
  old <- options(shiny.maxRequestSize = 11 * 1024^2)
  on.exit(options(old), add = TRUE)
  shiny::runApp(dirname(app), host = "127.0.0.1")
}
