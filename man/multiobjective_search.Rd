\name{rsm_multi_compare}
\alias{rsm_multi_compare}
\title{Compare multiple objectives on a shared experimental candidate set}
\usage{
rsm_multi_compare(object, goals, limits, importance = NULL, grid_n = 17L,
  candidates = NULL, block_level = NULL,
  region = c("flag_hull", "hull", "box"), linear = NULL, radius = NULL,
  response_bounds = NULL, tol = 1e-8)
}
\arguments{
\item{object}{Result of rsm_fit_many().}
\item{goals}{Response-named goals.}
\item{limits}{Response-named list of desirability limits.}
\item{importance}{Response-named nonnegative importance.}
\item{grid_n}{Integer number of grid levels per factor (2 to 25).}
\item{candidates}{Optional additional settings in original units.}
\item{block_level}{Explicit common fixed block level.}
\item{region}{flag_hull reports pooled observed hull membership; hull restricts to their intersection; box omits hull analysis.}
\item{linear}{Optional list A (numeric matrix, factor-named columns in original units) and b (right-hand sides), imposing A x <= b.}
\item{radius}{Optional radius about the common box midpoint in half-range units.}
\item{response_bounds}{Optional response-named list of lower/upper bounds; infinite endpoints allowed.}
\item{tol}{Numerical geometric tolerance, not a relaxation of response or linear bounds.}}
\description{Uses the same candidate settings for desirability, weighted utility, ideal distance, quadratic loss and Pareto comparison.}
\details{Candidate set includes a regular grid, observed settings, center and optional user settings, filtered to the common box. Hulls pool observations across blocks and are not evidence of local support. Degenerate hulls are unavailable; 3D enumeration is limited to 100 distinct settings per response. The Pareto front is nondominated only within the sampled feasible set. A missing feasible candidate is not proof of infeasibility. This is not continuous global optimization.}
\value{Candidate feasibility and scores, factor coordinates, predictions, response-level desirabilities and hull flags, indices of criterion solutions and Pareto candidates.}
