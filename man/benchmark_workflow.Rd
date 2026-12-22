\name{rsm_benchmark_plan}
\alias{rsm_benchmark_plan}
\alias{rsm_benchmark_data}
\alias{rsm_benchmark_metrics}
\alias{rsm_benchmark_run}
\alias{rsm_benchmark_summary}
\title{Reproducible polynomial benchmark workflow}
\usage{
rsm_benchmark_plan(repetitions = 2L, seed = 20261210L)
rsm_benchmark_data(task, grid_n = 9L)
rsm_benchmark_metrics(data, prediction, optimum)
rsm_benchmark_run(plan, methods = c("fixed", "partial_F", "AICc", "BIC"),
  grid_n = 9L)
rsm_benchmark_summary(results)
}
\arguments{
\item{repetitions}{Integer number of simulated datasets per scenario, 1 to 10000. Two is a smoke-test default, not a scientific sample size.}
\item{seed}{Nonnegative integer master seed. Caller RNG restored.}
\item{task}{One row of the saved baseline or stress plan.}
\item{grid_n}{Integer number of evaluation levels per factor, 2 to 31.}
\item{data}{Result of rsm_benchmark_data.}
\item{prediction}{Finite predictions of the mean at all evaluation grid rows, in original order.}
\item{optimum}{Named finite candidate maximum within the coded cube.}
\item{plan}{Data frame from rsm_benchmark_plan, possibly subset; task IDs and seeds must be unique.}
\item{methods}{Distinct methods from fixed, partial_F, AIC, AICc, BIC, PRESS.}
\item{results}{One row per task and method returned by rsm_benchmark_run.}
}
\description{Defines 80 scenarios for two and three factors: five dimension/design combinations, four surface geometries, two noise levels and two variance patterns. Generates common noisy training data, deterministic true-mean evaluation grids, and analytical box maxima. Runs a paired benchmark of hierarchical polynomial selection and summarizes Monte Carlo variability.}
\details{Designs are face-centered and inscribed CCDs and three-factor Box-Behnken designs, with five center runs. Run counts differ across designs. All methods use the same dataset for a task. Reuse the saved plan to preserve seeds when subsetting or reordering; rebuilding with another repetition count changes seed assignment. For the baseline plan, the generator uses separable quadratic means, with interior, boundary, external stationary point and saddle geometries; noise is Gaussian with constant SD or SD multiplied by exp(0.5*x1). Evaluation is on a common finite cube grid, including points outside the observed convex hull. RMSE is root mean squared grid error against the true mean, not noisy outcomes or CV. Regret is the true maximum minus the true response at the estimated maximum. Elapsed time is machine-dependent. Failures are retained, and non-failure performance means are conditional on successful tasks; failure rate uses all supplied tasks. The failure-rate MCSE is a plug-in binomial estimate, zero at observed rates zero or one; it is not a confidence interval. MCSE of a mean is the sample SD divided by the square root of the valid count. No pairwise inferential comparisons or coverage claims are made. The initial workflow is serial, unblocked, complete-data, single-response and correctly specified at full quadratic order in the baseline plan. The stress plan adds sparse, coupled quadratic and nonquadratic means (see \code{rsm_benchmark_stress_plan}).}
\value{A task data frame, a simulation data list, a named metric vector, a task-method result data frame, or a long performance summary respectively.}
\references{Morris TP, White IR, Crowther MJ (2019). Using simulation studies to evaluate statistical methods. Statistics in Medicine 38(11), 2074--2102. \doi{10.1002/sim.8086}.}
\examples{
p <- rsm_benchmark_plan(repetitions = 1, seed = 123)
d <- rsm_benchmark_data(p[1, ], grid_n = 5)
rsm_benchmark_metrics(d, d$grid_mean, d$true_maximum)
a <- rsm_benchmark_run(p[1, ], methods = "fixed", grid_n = 5)
rsm_benchmark_summary(a)
}
