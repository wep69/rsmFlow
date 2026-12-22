\name{rsm_ridge_restricted}
\alias{rsm_ridge_restricted}
\title{Ridge extrema on spheres clipped by a factor box}
\usage{rsm_ridge_restricted(object, radii = seq(0, 1, by = .1),
  block_level = NULL, tol = 1e-8)}
\arguments{
\item{object}{Fully estimable Gaussian OLS polynomial fit with two or three factors.}
\item{radii}{Nonnegative radii, up to the square root of the factor count.}
\item{block_level}{Observed fixed block level when applicable.}
\item{tol}{Numerical feasibility tolerance between 1e-12 and 1e-4.}}
\description{Numerically evaluates maximum and minimum fitted responses at fixed radii from the box midpoint, in coordinates scaled by each half-range.}
\details{The search enumerates faces and solves the stationary secular equation on their remaining spheres, including singular multiplier cases. Deterministic feasible seeds are included. Results are numerical candidates, not certified global bounds; near-degenerate roots may be missed. Coordinate matrices distinguish original, analysis and standardized units. Box feasibility does not establish interpolation in the observed design convex hull. No uncertainty intervals are returned.}
\value{A list with minimum and maximum paths, each containing a summary and coordinate matrices, plus numerical status and tolerance.}
\examples{
 d <- expand.grid(x = -2:2, z = -2:2)
 d$y <- 10 + 2*d$x - d$x^2 - d$z^2
 m <- rsm_fit_polynomial(d, "y", c("x", "z"))
 rsm_ridge_restricted(m, radii = c(0, .5, 1))$maximum$summary
}
