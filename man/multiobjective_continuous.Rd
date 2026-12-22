\name{rsm_multi_continuous}
\alias{rsm_multi_continuous}
\alias{rsm_multi_sensitivity}
\title{Continuous multiresponse refinement and decision scenarios}
\usage{
rsm_multi_continuous(object, goals, limits, importance = NULL,
  grid_n = 9L, candidates = NULL, block_level = NULL,
  region = c("flag_hull", "hull", "box"), linear = NULL,
  radius = NULL, response_bounds = NULL, tol = 1e-8,
  starts = 6L, maxeval = 500L)
rsm_multi_sensitivity(object, scenarios, continuous = FALSE)
}
\arguments{
\item{object}{Result of \code{rsm_fit_many()}.}
\item{goals, limits, importance, grid_n, candidates, block_level, region, linear, radius, response_bounds, tol}{Decision settings and constraints as in \code{rsm_multi_compare()}.}
\item{starts}{Maximum number of initial candidates per criterion.}
\item{maxeval}{Maximum objective evaluations per solver call.}
\item{scenarios}{Named list of named argument lists for the chosen search.}
\item{continuous}{Use continuous refinement rather than grid search.}
}
\description{Refines four scalar objectives with optional nloptr COBYLA using standardized coordinates and multiple starts. Retains feasible sampled solutions and checks final predictions and constraints. Compares decision scenarios without conflating objective scores with different scales.}
\value{Continuous search returns solutions, best candidate details, the solver log and the original grid search. Sensitivity returns per-scenario results and status.}
\details{No global convergence or infeasibility certificate is provided. Pareto remains sampled. Linear and response limits are rechecked exactly; hull and radius use the stated tolerance. Solver termination status is not a feasibility certificate. Requires optional nloptr for continuous refinement.}
\seealso{\code{rsm_multi_compare}, \code{rsm_multi_scores}}
