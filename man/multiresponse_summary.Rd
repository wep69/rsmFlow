\name{rsm_response_dependence}
\alias{rsm_response_dependence}
\alias{rsm_multi_summary}
\title{Aligned response dependence and model comparison}
\usage{
rsm_response_dependence(object, sample = c("common", "pairwise"),
  method = c("pearson", "spearman"), cv = NULL, allow_partial = FALSE)
rsm_multi_summary(object, cv = NULL)
}
\arguments{
\item{object}{Result of \code{rsm_fit_many()}.}
\item{sample}{Use common complete or pairwise available errors.}
\item{method}{Pearson or Spearman correlation. Covariance always uses raw errors.}
\item{cv}{Optional aligned result of \code{rsm_cv_many()}.}
\item{allow_partial}{Explicit permission to omit failed responses from dependence analysis.}}
\value{The dependence function returns matrices of covariance, correlation, overlap counts, positive-semidefinite status and aligned errors, separately per CV repeat when supplied. The summary function returns a numeric-ready data frame for all requested responses, including failed fits and optional CV metrics.}
\description{Aligns residuals or held-out errors by original row identifiers and reports model fit and prediction results without rounding.}
\details{Dependence is descriptive. Pairwise matrices may not be positive semidefinite and are not a joint bootstrap covariance model. Numerically exact and constant fitted residuals are unavailable for dependence estimates. CV repeats are not independent. Common-row prediction metrics use the same eligible test rows but not necessarily identical training rows. RMSE and MAE in different response units are not directly comparable.}
\examples{
 d <- expand.grid(x = -1:1, z = -1:1, rep = 1:3)
 d$a <- 2 + d$x + sin(seq_len(nrow(d))) / 10
 d$b <- 3 - d$z + cos(seq_len(nrow(d))) / 10
 m <- rsm_fit_many(d, c("a", "b"), c("x", "z"), type = "linear",
                   select = FALSE)
 rsm_response_dependence(m)$matrices$fitted$correlation
 rsm_multi_summary(m)
}
