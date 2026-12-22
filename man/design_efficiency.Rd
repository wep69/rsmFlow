\name{rsm_design_efficiency}
\alias{rsm_design_efficiency}
\title{Compare quadratic design information on a common region}
\usage{rsm_design_efficiency(designs, factors, bounds, grid_n = 31L)}
\arguments{
\item{designs}{Named list of design data frames.}
\item{factors}{Two or three distinct quantitative factor names.}
\item{bounds}{Common rectangular region in original units.}
\item{grid_n}{Number of grid points per factor, between 3 and 100.}
}
\description{Compares unblocked full quadratic design matrices in common coded coordinates using singular values and analytic uniform-box moments. D and A are information criteria, not relative efficiencies. G and FDS are grid approximations; I is an analytic average scaled prediction variance. Rank-deficient designs have undefined criteria.}
\value{List containing a comparison table, FDS data and common bounds.}
\examples{
d <- expand.grid(N=c(-1,0,1), K=c(-1,0,1))
rsm_design_efficiency(list(factorial=d),c("N","K"),
  list(lower=c(-1,-1),upper=c(1,1)),grid_n=11L)$summary
}
