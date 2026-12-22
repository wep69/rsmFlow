\name{rsm_geometry_audit}
\alias{rsm_geometry_audit}
\title{Audit consistency of response surface geometry}
\usage{rsm_geometry_audit(object, radii = c(0, .5, 1), block_level = NULL, tol = 1e-7)}
\arguments{
\item{object}{Gaussian OLS polynomial fit with two or three factors.}
\item{radii}{Radii in standardized box units.}
\item{block_level}{Explicit observed fixed block level when fitted.}
\item{tol}{Scaled numerical tolerance.}}
\description{Checks agreement of model predictions, eigen decomposition, box extremum first-order conditions and ridge feasibility and range.}
\value{Diagnostic table, aggregate pass flag and component results.}
\details{Checks are necessary consistency conditions, not a global optimality certificate. No observations are removed.}
