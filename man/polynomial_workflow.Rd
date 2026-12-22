\name{rsm_fit_polynomial}
\alias{rsm_fit_polynomial}
\alias{rsm_fit_statistics}
\alias{rsm_fit_many}
\title{Gaussian polynomial fitting, selection and diagnostics}
\usage{
rsm_fit_polynomial(data, response, factors, block = NULL,
  type = c("quadratic", "linear", "interaction", "pure_quadratic"),
  select = FALSE, alpha = .05, hierarchy = c("strong", "weak"),
  bounds = NULL, coding = NULL, na_policy = c("omit", "fail"),
  selection_method = c("partial_F", "AIC", "AICc", "BIC", "PRESS", "CV_RMSE"))
rsm_fit_statistics(object)
rsm_fit_many(data, responses, factors, block = NULL, type = "quadratic",
  select = TRUE, alpha = .05, hierarchy = "strong", bounds = NULL, coding = NULL,
  na_policy = c("omit", "fail"), sample_policy = c("response", "common"),
  response_options = NULL,
  selection_method = "partial_F")
}
\arguments{
\item{data}{Data frame; factors are in the analysis units, or previously coded with \code{rsm_code}.}
\item{response,responses}{One or more distinct numeric response column names.}
\item{factors}{Two or three distinct quantitative factor names.}
\item{block}{Optional additive fixed block.}
\item{type}{Polynomial family.}
\item{select}{Enable model selection.}
\item{selection_method}{Backward partial F tests, or exhaustive hierarchical minimization of AIC, AICc, BIC, PRESS or leave-one-row-out CV_RMSE.}
\item{alpha}{Removal threshold.}
\item{hierarchy}{Strong or weak heredity for interactions; squares retain their linear parent.}
\item{bounds}{Rectangular bounds in input units.}
\item{coding}{NULL preserves input units (including pre-coded data); "auto" codes natural input from bounds, or supply center and scale. For multiple responses, automatic coding uses a shared factor region.}
\item{na_policy}{Omit incomplete or nonfinite rows and record them, or fail.}
\item{sample_policy}{Response-specific or common complete-case sample.}
\item{response_options}{Optional named list keyed by response, with overrides for type, select, alpha, hierarchy, and selection_method.}
\item{object}{Unweighted Gaussian OLS fit.}
}
\description{Fits hierarchical polynomial surfaces with response-specific complete finite rows. Selection is exploratory and retains blocks. Predicted R-squared uses analytic leave-one-out PRESS, conditional on the fitted model specification. ANOVA is sequential; component ANOVA is returned separately. Fit statistics also include \code{rsm_collinearity()} and \code{rsm_influence()} outputs. Partial F selection uses nested tests. Score-based selection searches all admissible subsets with the same data, intercept and fixed blocks. AICc counts the variance parameter and is unavailable when n is not greater than the parameter count plus one. PRESS and CV_RMSE use row-wise deletion, not deletion of replicated conditions. The candidate table records scores, delta from the best score and selected model; normalized Akaike weights are provided for AIC and AICc searches only (relative support among eligible candidates, not probability of a true model). Score ties favor smaller rank. Selection scores and ordinary intervals are conditional/exploratory; use outer grouped cross-validation with reselection to assess the procedure. Weak hierarchy is basis dependent. Existing prediction and optimization functions use analysis units; use \code{rsm_predict_original()} and \code{rsm_decode()} for original-unit predictions and coordinates.}
\details{Rank-deficient starting models and saturated models are rejected; no automatic family downgrade is performed. Selection records eligible and ineligible terms and stops if ordinary F tests are numerically undefined. Constant-response R-squared and likelihood criteria for numerical exact fits are unavailable. The row audit records original row positions and excluded columns; complete-case analysis does not correct missing-data bias.}
\value{A fit with row audit, selection tests and status, a diagnostic list, or a list of successful fits, summary, fit errors, diagnostic errors, status, per-response row audits, eligibility and fitted membership matrices. Diagnostic failures do not discard an otherwise estimable fit.}
\examples{
d <- expand.grid(N = c(-1, 0, 1), K = c(-1, 0, 1), rep = 1:3)
set.seed(12)
d$yield <- 12 + d$N - d$N^2 - d$K^2 + rnorm(nrow(d), sd=.1)
d$quality <- 5 - d$K + rnorm(nrow(d), sd=.1)
f <- rsm_fit_polynomial(d, "yield", c("N", "K"))
rsm_fit_statistics(f)$statistics
rsm_fit_many(d, c("yield", "quality"), c("N", "K"))$summary
}
