\name{rsm_cv_many}
\alias{rsm_cv_many}
\title{Synchronized grouped cross-validation of multiple response surfaces}
\usage{rsm_cv_many(object, folds = 5L, repeats = 1L,
  selection = c("reselect", "fixed"), seed = 123L,
  group = NULL, allow_partial = FALSE)}
\arguments{
\item{object}{Result of \code{rsm_fit_many()}.}
\item{folds,repeats}{Number of group folds and repeated partitions.}
\item{selection}{Fixed fitted formula or repeat the original per-response selection procedure in each training fold.}
\item{seed}{Nonnegative integer seed; caller RNG state is restored.}
\item{group}{Optional vector named by original row identifiers. Custom groups may not split identical factor settings.}
\item{allow_partial}{Explicitly allow failed requested fits to be omitted.}}
\value{List of shared partitions, held-out predictions, fold status, response and common-row metrics, and per-repeat summaries.}
\description{Assigns exact experimental settings to shared folds across responses, including repeated settings across fixed blocks.}
\details{Missing responses retain their fitted-row eligibility. Unseen fixed blocks and nonestimable refits are recorded as failures, not silently discarded. Common-row metrics share test observations but training rows can differ. Repeated splits are descriptive, not independent. Fixed formula scores are conditional on full-data selection; reselection uses fixed design coding and the recorded selection procedure.}
\examples{
 d <- expand.grid(x = -1:1, z = -1:1, rep = 1:3)
 d$a <- 2 + d$x + sin(seq_len(nrow(d))) / 10
 d$b <- 3 - d$z + cos(seq_len(nrow(d))) / 10
 m <- rsm_fit_many(d, c("a", "b"), c("x", "z"), type = "linear",
                   select = FALSE)
 rsm_cv_many(m, folds = 3)$metrics
}
