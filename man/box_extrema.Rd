\name{rsm_box_extrema}
\alias{rsm_box_extrema}
\alias{rsm_bootstrap_extrema}
\title{Quadratic box extrema and percentile bootstrap}
\usage{
rsm_box_extrema(object, response_price = 1, factor_cost = NULL)
rsm_bootstrap_extrema(object, B = 999L,
  method = c("residual", "parametric", "pairs"), conf = .95,
  seed = 123L, response_price = 1, factor_cost = NULL)
}
\arguments{
\item{object}{Fully estimable Gaussian polynomial with two or three factors; unweighted OLS for bootstrap.}
\item{response_price}{Positive output price.}
\item{factor_cost}{Named marginal linear costs in analysis units, or NULL for zero costs.}
\item{B}{Number of bootstrap replicates.}
\item{method}{Centered leverage-adjusted residuals, Gaussian parametric simulation, or pairs sensitivity analysis.}
\item{conf}{Marginal confidence level.}
\item{seed}{Random seed.}
}
\description{Enumerates stationary candidates on all faces of a rectangular region. Provides technical extrema and, with prices, extrema of the declared linear-cost objective. Bootstrap reports failures and conditional stationary-coordinate intervals separately from bounded extrema. It assumes independent homoscedastic errors for residual/parametric resampling. No simultaneous or BCa interval is asserted.}
\value{Lists of extrema, candidates, or replicate-level statistics and percentile intervals.}
\examples{
d <- expand.grid(N=c(-1,0,1), K=c(-1,0,1), rep=1:3)
set.seed(1)
d$y <- 10+d$N-d$N^2-d$K^2+rnorm(nrow(d),sd=.1)
f <- rsm_fit_polynomial(d,"y",c("N","K"))
rsm_box_extrema(f)
rsm_bootstrap_extrema(f,B=10L)
}
