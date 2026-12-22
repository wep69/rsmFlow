\name{rsm_canonical_details}
\alias{rsm_canonical_details}
\title{Detailed canonical geometry of a Gaussian polynomial surface}
\usage{rsm_canonical_details(object, tol = 1e-7, block_level = NULL)}
\arguments{
\item{object}{Fully estimable unweighted Gaussian polynomial fit with two or three factors.}
\item{tol}{Relative numerical tolerance for standardized curvature and gradient.}
\item{block_level}{Explicit observed fixed block level if the model has blocks.}}
\description{Diagonalizes the quadratic form in standardized rectangular-region coordinates, with explicit linear terms along the canonical axes.}
\details{The response is intercept plus the sum of canonical linear and quadratic terms at coordinates obtained by rotating the standardized factor displacement from the box midpoint. The eigenvalues describe the quadratic coefficient matrix; Hessian eigenvalues are twice these values. Near-flat directions are treated according to the returned thresholds. A stationary set is approximate at the numerical tolerance; the returned representative is minimum-norm in standardized coordinates and need not be feasible. Eigenvectors within a repeated eigenspace are nonunique. Bounds are not a convex-hull test. No confidence intervals or constrained optimization are provided. First-order fits can be described by the same geometry.}
\value{A list with canonical coefficients, coordinate transformations, eigenvectors, rank, curvature, stationary status, representative and interpretation.}
\examples{
 d <- expand.grid(x = -2:2, z = -2:2)
 d$y <- 10 + 2*d$x - d$x^2 - d$z^2
 m <- rsm_fit_polynomial(d, "y", c("x", "z"))
 rsm_canonical_details(m)$stationary_point_original
}
