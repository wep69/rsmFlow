\name{rsm_design_dispersion}
\alias{rsm_design_dispersion}
\title{Common-region prediction and difference variance dispersion}
\usage{
rsm_design_dispersion(designs, factors, region = c("cube", "sphere"),
  radius = sqrt(length(factors)), reference = NULL, samples = 5000L,
  radii = NULL, directions = 1000L, seed = 123L)
}
\arguments{
\item{designs}{Uniquely named list of coded, unblocked design data frames.}
\item{factors}{Two to four factor names.}
\item{region}{Unit cube or sphere.}
\item{radius}{Sphere radius.}
\item{reference}{Named coded reference point, default center.}
\item{samples}{Number of uniform volume samples (100 to 10000).}
\item{radii}{Distinct radii. For a cube, restricted to the inscribed unit ball.}
\item{directions}{Number of sampled directions per radius (100 to 10000).}
\item{seed}{Nonnegative integer seed; caller RNG is restored.}
}
\description{Evaluates FDS, VDG, DFDS and DVDG with shared samples for a full quadratic model under independent homoscedastic errors.}
\details{Scaled prediction variance is \eqn{n f(x)^T(X^TX)^{-1}f(x)}. Difference variance replaces \eqn{f(x)} by \eqn{f(x)-f(x_0)}. It is not the difference of two variances. FDS and DFDS cover the full uniform region. Radial summaries cover the inscribed sphere for a cube and are approximate. Rank-deficient designs are recorded and omitted from curves.}
\value{List with curves, radial summaries, paired pointwise values, common points, status, reference, region and sampling metadata.}
\references{Trinca and Gilmour (1999), Applied Statistics 48, 441--455. Zahran, Anderson-Cook and Myers (2003), doi:10.1080/00224065.2003.11980235.}
\examples{
f <- c("x", "z")
d <- list(CCF = rsm_classical_design(f, "ccf"))
rsm_design_dispersion(d, f, samples = 100, directions = 100)$status
}
