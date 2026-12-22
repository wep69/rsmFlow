\name{rsm_design_criteria}
\alias{rsm_design_criteria}
\title{Common-region quadratic design information criteria}
\usage{
rsm_design_criteria(designs, factors, region = c("cube", "sphere"),
  radius = sqrt(length(factors)), samples = 10000L, seed = 123L)
}
\arguments{
\item{designs}{Named list of unblocked coded designs.}
\item{factors}{Two to four common coded factor names.}
\item{region,radius}{Unit cube or ball of specified radius.}
\item{samples}{100 to 10000 uniform evaluation points.}
\item{seed}{Integer seed.}
}
\description{Compare normalized information matrices on the same basis and region.}
\value{Summary, FDS, coefficient variance, correlations and VIF, radial dispersion.}
\details{I and ID use exact uniform-region moments. ID is prediction-difference variance to center. G and radial spread are sampled, not certified. Rotatability defect checks radial symmetry of polynomial coefficients at relative tolerance 1e-8. N is mean absolute correlation, not necessarily the convention used by Aftab et al. All information losses use the normalized matrix.}
