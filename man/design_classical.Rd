\name{rsm_classical_design}
\alias{rsm_classical_design}
\alias{rsm_subset_design}
\alias{rsm_aftab_designs}
\title{Classical and subset response surface designs}
\usage{
rsm_classical_design(factors, type = c("ccc", "ccf", "cci", "bbd"),
  n0 = 5L, alpha = "rotatable", randomize = FALSE, seed = 123L)
rsm_subset_design(factors, subsets, region = c("cube", "sphere"),
  radius = sqrt(length(factors)), randomize = FALSE, seed = 123L)
rsm_aftab_designs(factors = paste0("x", 1:4), randomize = FALSE, seed = 123L)
}
\arguments{
\item{factors}{Two to four factor names; Aftab recipes require four.}
\item{type}{Circumscribed, face-centered, inscribed CCD or Box-Behnken.}
\item{n0}{Number of center runs.}
\item{alpha}{Rotatable or numeric axial distance >= 1.}
\item{randomize,seed}{Randomization flag and seed.}
\item{subsets}{Named counts for S0 through Sk and H3/H4; half fractions use positive sign product.}
\item{region,radius}{Unit cube or sphere of specified radius.}
}
\description{Generate unblocked coded designs. Subset recipes do not imply rank or optimality.}
\value{A data frame of factor settings and run metadata, or a named list for Aftab recipes.}
\references{Aftab, Ahmad and Nawaz (2026). \doi{10.1002/qre.70325}. Theoretical Tables 1 and 2, not the appendix observations.}
