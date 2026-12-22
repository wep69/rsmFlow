\name{rsm_bootstrap_many}
\alias{rsm_bootstrap_many}
\title{Joint bootstrap of multiresponse compromise solutions}
\usage{
rsm_bootstrap_many(object, goals, limits, importance = NULL, B = 999L,
  method = c("residual", "parametric", "pairs"), seed = 123L,
  workers = 1L, conf = .95, min_valid = .9,
  criterion = c("desirability", "weighted", "distance", "quadratic_loss"),
  continuous = FALSE, search_args = list())
}
\arguments{
\item{object}{Result of rsm_fit_many with identical fitted rows.}
\item{goals,limits,importance}{Decision criteria as in rsm_multi_scores.}
\item{B}{At least 20 replicates.}
\item{method}{Joint residual vectors, Gaussian errors or iid pairs.}
\item{seed}{Integer RNG seed.}
\item{workers}{PSOCK worker count; same installed package version required.}
\item{conf,min_valid}{Confidence level and minimum valid fraction.}
\item{criterion}{Optimization criterion.}
\item{continuous}{Use optional continuous search.}
\item{search_args}{Named additional arguments, e.g. grid_n and region.}
}
\description{Fixed-formula joint resampling preserves aligned response vectors. Requires independent units and, for residual or Gaussian errors, homoscedasticity. Pairs use a fixed box and no fixed blocks.}
\value{Estimate, replicate matrix, failure statuses, covariance and marginal percentile intervals.}
\details{Gaussian covariance is a positive semidefinite plug-in; off-diagonal estimates for different fitted formulas are approximate. PSOCK execution is optional. Intervals are conditional on successful replicas, not simultaneous or post-selection corrected.}
