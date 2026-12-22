\name{rsm_multi_contract}
\alias{rsm_multi_contract}
\alias{rsm_predict_many}
\title{Shared contracts and predictions for polynomial response surfaces}
\usage{
rsm_multi_contract(object, allow_partial = FALSE)
rsm_predict_many(object, newdata, units = c("original", "analysis"),
  interval = c("none", "confidence", "prediction"), level = .95,
  outside = c("warn", "error", "flag"), allow_partial = FALSE)
}
\arguments{
\item{object}{Current result of \code{rsm_fit_many()}.}
\item{allow_partial}{Explicit permission to use only successful requested fits (at least two).}
\item{newdata}{Nonempty data frame with finite factor settings and an explicit shared fixed block, if applicable.}
\item{units}{Coordinate system of newdata; original units by default.}
\item{interval}{Marginal OLS confidence interval for the mean or prediction interval for an observation, or none.}
\item{level}{Interval confidence level between zero and one.}
\item{outside}{Warn, error, or flag outside a model or observed rectangular bounding box.}
}
\description{Checks shared factor names, coding, fixed blocks, fitted response identities and common positive-width model box. Separates observed factor bounds from declared model bounds. Produces aligned predictions across responses.}
\details{Observed bounds are not convex hulls and do not prove interpolation. A shared observed box may be empty even if declared model bounds overlap. In that case outside flags still apply. Fewer than two fitted responses, a missing requested fit (unless explicitly allowed), nonoverlapping model boxes or no common fixed block prevent joint prediction. Intervals are marginal and conditional on each fitted model, with no simultaneous or post-selection adjustment. Degenerate fits return point predictions but unavailable intervals. Existing optimization functions still accept a list of fits in analysis units and do not yet implement this contract.}
\value{The contract returns readiness, reasons, available and failed responses, bounds in original and analysis units, block levels and counts of shared fitted rows. Prediction returns a list with long-form predictions, original and analysis candidate data frames and the contract.}
\examples{
d <- expand.grid(N=c(40,80,120), K=c(30,60,90), rep=1:3)
d$yield <- 4 + .02*d$N + sin(seq_len(nrow(d)))/10
d$quality <- 10 - .001*d$K^2 + cos(seq_len(nrow(d)))/10
m <- rsm_fit_many(d,c("yield","quality"),c("N","K"),
  coding="auto",select=FALSE,response_options=list(yield=list(type="linear")))
rsm_multi_contract(m)$ready
rsm_predict_many(m,data.frame(N=80,K=60),interval="confidence")$predictions
}
