\name{rsm_benchmark_stress_plan}
\alias{rsm_benchmark_stress_plan}
\alias{rsm_benchmark_paired}
\title{Stress scenarios and paired comparisons for response-surface benchmarks}
\usage{
rsm_benchmark_stress_plan(repetitions = 2L, seed = 20261211L)
rsm_benchmark_paired(results, reference = "fixed")
}
\arguments{
\item{repetitions}{Independent datasets per scenario, integer from 1 to 10000. Default is a smoke test.}
\item{seed}{Nonnegative integer master seed; caller RNG restored.}
\item{results}{Task-method results from one plan and runner, with unique task-method keys. Do not combine independent runs using the same task identifiers.}
\item{reference}{Name of reference method present in results.}
}
\description{Adds 80 stress scenarios to the baseline benchmark suite. Includes two and three factors, five dimension-design combinations, four mean structures, two noise levels and constant or varying error variance. Paired comparisons retain the requested task union per scenario and report common valid observations.}
\details{Sparse truth is linear in the first factor with a boundary maximum and quadratic in the remaining factors. Coupled truth is negative definite quadratic with an interior maximum. Quartic truth adds fourth powers and a nonnegative product of squared distances to a separable quadratic with an exterior center. Oscillatory truth adds a nonnegative cosine loss with an interior maximum. All true constrained maxima are unique and analytic. The same training data and finite external evaluation grid are used for all methods in a task. The grid covers the cube, not only the design hull. Run counts differ by design. Stress and baseline plans are separate; use distinct master seeds and analyze their results separately or harmonize schemas and verify unique tasks before combining. Selection is not tuned on the true grid. Paired contrasts are comparator minus reference, conditional on common successful finite outcomes; they are not unconditional effects when failure is informative. The requested denominator is the union of tasks supplied for a scenario; absent tasks not supplied anywhere cannot be inferred. MCSE is sample SD of paired differences divided by square root of valid count. Wins indicate smaller error or higher true response, with relative numerical tie tolerance; signed bias is not ranked. No significance or superiority claim follows from a small pilot.}
\value{A saved task plan or long data frame of paired differences, MCSE, requested, missing, common-success, valid and failure counts, plus wins, ties and losses.}
\examples{
p <- rsm_benchmark_stress_plan(1, 13)
d <- rsm_benchmark_data(p[1, ], 5)
rsm_benchmark_metrics(d, d$grid_mean, d$true_maximum)
a <- rsm_benchmark_run(p[1, ], c("fixed", "BIC"), 5)
rsm_benchmark_paired(a)
}
