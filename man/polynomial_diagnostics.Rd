\name{rsm_collinearity}
\alias{rsm_collinearity}
\alias{rsm_influence}
\alias{rsm_cv_polynomial}
\title{Collinearity, deletion diagnostics and grouped prediction validation}
\usage{
rsm_collinearity(object, tol = sqrt(.Machine$double.eps))
rsm_influence(object, tol = sqrt(.Machine$double.eps))
rsm_cv_polynomial(object, folds = 5L, repeats = 1L, group = NULL,
  selection = c("fixed", "reselect"), seed = 123L)
}
\arguments{
\item{object}{Full-rank, unweighted Gaussian OLS response-surface fit.}
\item{tol}{Relative numerical threshold between zero and one; for influence diagnostics, applied to one minus leverage and relative deleted residual sum of squares.}
\item{folds,repeats}{Integer numbers of folds and repeated partitions.}
\item{group}{NULL groups exact quantitative settings across blocks; otherwise a column name or vector aligned with fitted rows.}
\item{selection}{Fixed formula or hierarchical reselection within each training fold.}
\item{seed}{Nonnegative integer seed; caller RNG state is restored.}
}
\description{Collinearity uses singular values of the raw, unit-length, and centered standardized model matrices. Individual VIF and term/component GVIF use the centered standardized non-intercept matrix. GVIF adjusted for dimension is GVIF raised to the power 1/(2 df). Variance proportions correspond to unit-length condition indices including the intercept. Near-singularity is flagged rather than regularized silently. These measures depend on the polynomial basis; translation can change component interpretation.}
\details{Influence includes internally and externally studentized residuals, Cook's distance, DFFITS, DFBETAS and PRESS contributions. Unit leverage makes deletion-based predictions unavailable. Heuristic flags never remove observations. Block summaries are descriptive.\cr
Grouped cross-validation keeps replicate settings together by default and stores every held-out row, failed fold and reason. The formula is fixed by default; use reselection for assessment of the selection procedure; the stored selection criterion is repeated in training. The coding map is held fixed as experimental design metadata. Unseen fixed blocks or non-estimable training fits fail explicitly. Primary metrics are NA if any held-out prediction fails; partial metrics and coverage remain available. Pooled R2 uses the mean of held-out observations, and Q2 uses fold-specific training means. Neither is a causal measure or a confidence interval.}
\value{Lists containing individual and grouped diagnostics, row-level predictions, fold status, coverage and summary metrics as applicable.}
\references{Fox, J. and Monette, G. (1992). Generalized collinearity diagnostics. Journal of the American Statistical Association, 87, 178--183.\cr
Lenth, R. V. (2009). Response-surface methods in R, using rsm. Journal of Statistical Software, 32(7), 1--17. doi:10.18637/jss.v032.i07.}
\examples{
d <- expand.grid(x = -1:1, z = -1:1, block = factor(1:3))
set.seed(12)
d$y <- 5 + d$x - d$z^2 + as.integer(d$block) + rnorm(nrow(d))
f <- rsm_fit_polynomial(d, "y", c("x", "z"), block = "block")
rsm_collinearity(f)$component_gvif
rsm_influence(f)$block_summary
rsm_cv_polynomial(f, folds = 9)$metrics
}
