\name{rsm_multi_scores}
\alias{rsm_multi_scores}
\title{Evaluate multiresponse decision criteria}
\usage{rsm_multi_scores(predictions, goals, limits, importance = NULL)}
\arguments{
\item{predictions}{Finite numeric matrix or data frame, response-named columns.}
\item{goals}{Response-named character vector: max, min, target or interval.}
\item{limits}{Response-named list with low, high, optional target and optional shape.}
\item{importance}{Response-named finite nonnegative importance, at least one positive; NULL uses equal weights.}}
\description{Computes individual desirabilities, weighted geometric and arithmetic means, distance to clipped ideal and unbounded quadratic loss.}
\details{Shape affects desirability and its weighted arithmetic mean; distance and loss use normalized deviations from goals. Target deviations are normalized separately on each side. Interval loss is zero inside the interval. Zero importance excludes a response from aggregate scores and Pareto dominance but not explicit constraints. Pareto utilities for max/min preserve raw response improvements beyond desirability saturation.}
\value{Individual desirabilities, deviations, normalized importance, Pareto utilities and a table of scores. Larger desirability and weighted scores are better; smaller distance and quadratic loss are better.}
\references{Derringer, G. and Suich, R. (1980). Simultaneous optimization of several response variables. Journal of Quality Technology, 12, 214--219. \doi{10.1080/00224065.1980.11980968}.}
