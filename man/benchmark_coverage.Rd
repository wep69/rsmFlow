\name{rsm_coverage_plan}
\alias{rsm_coverage_plan}
\alias{rsm_coverage_run}
\alias{rsm_coverage_summary}
\title{Bootstrap coverage and optimum stability benchmark}
\usage{
rsm_coverage_plan(repetitions = 2L, seed = 20261210L)
rsm_coverage_run(plan, B = 199L,
  schemes = c("fixed", "selected_fixed", "selected_reselect"),
  methods = c("residual", "parametric"), conf = .95, min_valid = .9,
  selection_method = "partial_F", alpha = .05, response_price = 2,
  cost_per_factor = .4)
rsm_coverage_summary(results)
}
\arguments{
\item{repetitions}{Independent datasets per baseline scenario.}
\item{seed}{Master seed; caller RNG restored.}
\item{plan}{Saved coverage plan, optionally subsetted.}
\item{B}{Number of bootstrap replicates, at least 20.}
\item{schemes}{Fixed full quadratic, fixed selected formula, or repeated selection within each bootstrap sample.}
\item{methods}{Residual, parametric or iid pairs (sensitivity analysis for fixed design).}
\item{conf}{Marginal confidence level.}
\item{min_valid}{Minimum fraction of finite replicates for an interval.}
\item{selection_method}{Selection criterion supported by rsm_fit_polynomial.}
\item{alpha}{Partial F threshold.}
\item{response_price}{Positive output price.}
\item{cost_per_factor}{Common nonnegative linear marginal cost in coded units, relative to the lower bound.}
\item{results}{Long table returned by rsm_coverage_run.}
}
\description{Evaluates marginal percentile interval coverage for technical maximum coordinates, fitted maximum response, economic maximum coordinates and maximum profit. Uses the baseline quadratic scenarios with a known separable optimum on the closed cube. Reports availability, conditional coverage, coverage-and-availability, bias, RMSE, interval width and boundary mass.}
\details{All schemes share data within tasks. Bootstrap seeds are separate from data seeds and reused across methods for reproducibility, not to assert identical bootstrap samples. The selected-fixed and selected-reselect schemes generate from the original selected model; the latter repeats selection inside each bootstrap sample. This is an empirical assessment, not a guarantee of valid post-selection inference. Residual and parametric methods assume homoscedasticity; heteroscedastic scenarios deliberately assess assumption violations. Pairs change the fixed design and may fail rank checks. Tied and boundary optima can be nonregular; no automatic BCa or joint confidence region is claimed. The generator uses unique analytic maxima for default costs; alternative prices may yield ties, in which case a deterministic representative is compared. Coverage of optimum value concerns the maximum of the true mean or true profit, not the response at a random estimated location. Unavailable intervals remain missing; coverage-and-availability uses all requested tasks. Boundary mass is the fraction of finite coordinate replicates at the box boundary. Plug-in binomial Monte Carlo standard errors are zero at extreme observed rates and are not confidence limits. The pilot defaults are for testing only.}
\value{A task plan, a long result data frame, or an aggregated summary data frame.}
\examples{
p <- rsm_coverage_plan(1, seed = 123)
z <- rsm_coverage_run(p[1, ], B = 20, schemes = "fixed",
  methods = "parametric")
rsm_coverage_summary(z)
}
