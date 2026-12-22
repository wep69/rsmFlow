\name{rsm_design_run_loss}
\alias{rsm_design_run_loss}
\alias{rsm_design_exchange}
\title{Run loss and finite candidate design exchange}
\usage{
rsm_design_run_loss(design, factors, region = c("cube", "sphere"),
  radius = sqrt(length(factors)), losses = 1L, max_scenarios = 2000L,
  seed = 123L)
rsm_design_exchange(candidates, factors, runs, criterion = c("D", "I"),
  region = c("cube", "sphere"), radius = sqrt(length(factors)),
  starts = 3L, max_iter = 10L, seed = 123L, tol = 1e-8)
}
\arguments{
\item{design}{Coded unblocked design data frame, at most 500 rows.}
\item{factors}{Two to four factor names.}
\item{region}{Unit cube or sphere.}
\item{radius}{Sphere radius.}
\item{losses}{One or two lost runs.}
\item{max_scenarios}{Maximum deletion scenarios.}
\item{seed}{Nonnegative integer seed; caller RNG restored.}
\item{candidates}{Finite coded candidate data frame. Duplicate settings removed.}
\item{runs}{Number of experimental runs; replication permitted.}
\item{criterion}{D or I objective.}
\item{starts}{Number of starts.}
\item{max_iter}{Maximum exchange sweeps.}
\item{tol}{Relative improvement tolerance.}
}
\description{Audits the effect of lost observations and constructs exact-run-count designs by finite candidate exchange for a full quadratic model.}
\details{Run-loss scenarios compare unscaled information before and after deletion: relative D efficiency, A and I variance inflation. Singular matrices have zero D efficiency and infinite inflation. Loss combinations are sampled without replacement when the cap is exceeded. Exchange is a local optimization over a fixed candidate set with replication permitted. The D criterion minimizes the inverse determinant power; I minimizes integrated unscaled prediction variance using exact uniform moments. No guarantee of global optimality, block allocation or replication quota.}
\value{Run-loss returns scenario rows and summary; exchange returns design, objective, starts and history.}
\references{Ahmad and Gilmour (2010), Journal of Statistical Planning and Inference 140, 92--103.}
\examples{
f <- c("x", "z")
d <- rsm_classical_design(f, "ccf")
rsm_design_run_loss(d, f)$summary
candidates <- expand.grid(x = -1:1, z = -1:1)
rsm_design_exchange(candidates, f, runs = 9, starts = 1,
  max_iter = 2)$starts
}
