\name{rsm_bootstrap_polynomial}
\alias{rsm_bootstrap_polynomial}
\alias{rsm_bootstrap_intervals}
\title{Fixed-specification Gaussian polynomial bootstrap and guarded intervals}
\usage{
rsm_bootstrap_polynomial(object, B = 999L,
  method = c("residual", "parametric", "pairs"), conf = 0.95,
  seed = 123L, statistic = NULL, block_level = NULL,
  response_price = NULL, factor_cost = NULL, fixed_cost = 0,
  baseline = NULL, bca = FALSE, regular = FALSE, min_valid = 0.9)
rsm_bootstrap_intervals(estimate, replicates, conf = 0.95,
  jackknife = NULL, min_valid = 0.9)
}
\arguments{
\item{object}{Full-rank unweighted Gaussian OLS fit from \code{rsm_fit_polynomial()}.}
\item{B}{Number of replicates, at least 20.}
\item{method}{Residual, Gaussian parametric or iid pairs bootstrap.}
\item{conf}{Marginal confidence level.}
\item{seed}{Nonnegative integer seed. Caller RNG state is restored.}
\item{statistic}{Optional deterministic function of one refitted object returning a uniquely named numeric vector. Default returns technical and economic extrema and canonical statistics.}
\item{block_level, response_price, factor_cost, fixed_cost, baseline}{Arguments to the default statistic; see \code{rsm_efficiency_extrema()}.}
\item{bca}{Request BCa for an explicitly justified regular custom statistic under iid unblocked pairs.}
\item{regular}{Explicit assertion that iid pairs and regularity are justified.}
\item{min_valid}{Minimum finite fraction for percentile intervals, also requiring at least 20 values.}
\item{estimate}{Named statistic vector.}
\item{replicates}{Numeric matrix of bootstrap statistics with matching column names.}
\item{jackknife}{Optional matching delete-one jackknife matrix. Only supply for a justified regular iid pairs statistic.}
}
\description{Refits the fixed selected model using deterministic random streams. Returns the estimate, replicate statistics, failures, warnings and guarded marginal intervals.}
\value{Bootstrap returns a list including replicate and jackknife matrices, statuses and interval table. Interval helper returns a data frame with percentile and BCa endpoints, valid counts and diagnostic status.}
\details{Residual resampling assumes independent exchangeable homoscedastic errors; parametric additionally assumes Gaussian errors. Pairs resampling changes the design and assumes independent identically distributed rows, and is disabled for fixed blocks. BCa is limited to regular custom statistics with complete replicates and jackknife. Type-6 quantiles are used, not the normal-scale interpolation in boot.ci. Degenerate or unstable BCa tails are not clamped. Stationary coordinates require unique in-box stationarity. Percentiles with failed replicates are conditional on valid replicates. Neither coverage nor regularity is guaranteed for boundary or tied optima. No simultaneous or post-selection inference. Runs serially.}
\references{Efron, B. (1987). Better Bootstrap Confidence Intervals. Journal of the American Statistical Association 82, 171--185. doi:10.1080/01621459.1987.10478410.}
\seealso{\code{rsm_canonical_details}, \code{rsm_efficiency_extrema}}
