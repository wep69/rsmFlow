\name{rsm_polynomial_coefficients}
\alias{rsm_polynomial_coefficients}
\alias{rsm_polynomial_anova}
\alias{rsm_predict_original}
\title{Polynomial coordinate and inference contracts}
\usage{
rsm_predict_original(object, newdata, ...)
rsm_polynomial_coefficients(object, units = c("original", "analysis"))
rsm_polynomial_anova(object)
}
\arguments{
\item{object}{Fully estimable unweighted Gaussian polynomial fit. Original-unit prediction requires coding metadata.}
\item{newdata}{Data frame in original factor units. Include the block column for blocked fits.}
\item{...}{Arguments to \code{predict()}, such as \code{interval}.}
\item{units}{Original or analysis coefficient basis.}
}
\description{Predicts explicitly in original units, transforms the polynomial coefficient vector and covariance by an affine change of coordinates, and decomposes ANOVA by polynomial component. The fitted model and existing optimization API always remain in analysis coordinates.}
\details{Coefficient transformation returns the full quadratic basis, including structural zero and translation-induced coefficients. Block contrasts are retained. Original-unit coefficients can be poorly conditioned; evaluate predictions through the coded model. Sequential ANOVA order is block, linear, interaction and pure quadratic. Partial tests compare the fitted model with one component deleted and are descriptive rather than hierarchy-preserving selection rules. Pure-error reference uses exact factor settings and additive fixed blocks; reference residuals can include block-by-setting interaction. No adjustment for model selection is made.}
\value{A prediction, a list with coefficient table, covariance and transformation, or a list with sequential and partial ANOVA tables and lack-of-fit diagnostics.}
\examples{
d <- expand.grid(N = c(40,80,120), K = c(20,40,60), rep = 1:3)
set.seed(41)
d$yield <- 10 + .05*d$N - .0003*d$N^2 + rnorm(nrow(d),sd=.1)
f <- rsm_fit_polynomial(d,"yield",c("N","K"),coding="auto")
rsm_predict_original(f,d[1:3,],interval="confidence")
rsm_polynomial_coefficients(f)$coefficients
rsm_polynomial_anova(f)$sequential
}
