\name{rsm_efficiency_extrema}
\alias{rsm_efficiency_extrema}
\alias{rsm_economic_sensitivity}
\title{Technical and economic response surface extrema}
\usage{
rsm_efficiency_extrema(object, response_price = NULL, factor_cost = NULL,
  fixed_cost = 0, baseline = NULL, block_level = NULL, tol = 1e-8)
rsm_economic_sensitivity(object, response_prices, factor_cost,
  fixed_cost = 0, baseline = NULL, block_level = NULL, tol = 1e-8)
}
\arguments{
\item{object}{Fully estimable unweighted Gaussian OLS polynomial with two or three factors.}
\item{response_price}{Positive output price per response unit; NULL requests technical extrema only.}
\item{response_prices}{Positive vector of output prices for paired scenarios.}
\item{factor_cost}{Named nonnegative marginal costs per original factor unit. For sensitivity, a numeric matrix or data frame with factor-named columns is also allowed.}
\item{fixed_cost}{Nonnegative constant cost.}
\item{baseline}{Named original-unit reference for incremental costs; defaults to the lower declared bounds.}
\item{block_level}{Explicit observed fixed block level if applicable.}
\item{tol}{Numerical feasibility and near-tie tolerance.}}
\description{Evaluates extrema of the fitted response and of predicted profit in a rectangular experimental region. Costs are converted internally from original units to standardized units.}
\details{Profit equals output price times predicted response minus linear incremental costs relative to the reference and fixed cost. Technical extrema are not output/input efficiency ratios or DEA scores. If coding metadata are absent, input units are treated as original. The solver enumerates face stationary candidates, vertices and singular stationary representatives numerically; no certified global bound or observed convex-hull test is provided. A single price or cost row may be reused; otherwise scenario counts must match. Neither price scenarios nor near ties are confidence intervals. Bootstrap inference is a separate task.}
\value{Extrema, candidates, price ratios and baseline; sensitivity returns a scenario summary, coordinate matrices and detailed results.}
\examples{
 d <- expand.grid(N = c(0, 50, 100), P = c(0, 25, 50))
 d$y <- 10 + 4*d$N/100 - 2*(d$N/100)^2 + 2*d$P/50 - (d$P/50)^2
 m <- rsm_fit_polynomial(d, "y", c("N", "P"), coding = "auto")
 rsm_efficiency_extrema(m, 10, c(N = .2, P = .2))$economic$maximum
 rsm_economic_sensitivity(m, c(5, 10), c(N = .2, P = .2))$summary
}
