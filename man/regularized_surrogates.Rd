\name{rsm_regularized_fit}
\alias{rsm_regularized_fit}
\alias{rsm_regularized_predict}
\alias{rsm_regularized_cv}
\title{Regularized predictive metamodels and nested grouped validation}
\usage{
rsm_regularized_fit(data, response, factors,
  method = c("ols", "ridge", "lasso", "ann_l1"), lambda = NULL,
  hidden = 3L, starts = 3L, maxit = 500L, tol = 1e-5, seed = 123L)
rsm_regularized_predict(object, newdata)
rsm_regularized_cv(data, response, factors,
  methods = c("ols", "ridge", "lasso", "ann_l1"),
  lambdas = c(0.001, 0.01, 0.1), outer = 3L, inner = 3L,
  repeats = 1L, group = NULL, hidden = 3L, starts = 2L,
  maxit = 300L, tol = 1e-5, seed = 123L)
}
\arguments{
\item{data}{Complete finite numeric training data frame.}
\item{response}{Numeric response column name.}
\item{factors}{Two to four distinct numeric factor column names.}
\item{method,methods}{Single method or unique set of methods.}
\item{lambda}{Nonnegative penalty, strictly positive for penalized methods. NULL selects 0 for OLS or 0.01 otherwise.}
\item{lambdas}{Distinct positive tuning values.}
\item{hidden}{Hidden neurons, 1 to 10.}
\item{starts}{Number of neural initializations.}
\item{maxit,tol}{Maximum proximal iterations and gradient-mapping tolerance.}
\item{seed}{Nonnegative integer seed. Caller RNG restored.}
\item{object}{Fitted regularized object.}
\item{newdata}{Finite numeric factors in original units.}
\item{outer,inner}{Numbers of outer and inner grouped folds.}
\item{repeats}{Number of repeated outer partitions.}
\item{group}{Optional row-aligned group labels. Identical factor settings cannot be split.}
}
\description{Predictive metamodels for small response-surface experiments. Quadratic OLS is a reference; ridge and LASSO penalize standardized polynomial coefficients, and a single-hidden-layer ReLU network penalizes connection weights.}
\details{Training-only centering and scaling are applied to factors and response, and also to polynomial features. Biases are not penalized. Ridge minimizes half mean squared standardized error plus lambda times half the squared coefficient norm; LASSO and ANN use the L1 norm instead. ANN uses multi-start proximal gradient with backtracking, a linear output, and a zero derivative at the ReLU kink. Stationary tolerance is numerical, not a certificate of a global optimum. Finite iteration-limited fits are retained and labelled; line-search failures and nonestimable OLS are failures. No term hierarchy guarantee or classical inference applies to penalized fits.\cr
Nested grouped validation uses identical outer and inner partitions across methods. Hyperparameters are chosen using only inner predictions; ties favor larger lambda. Failed candidates are not assigned a finite score. Primary metrics require complete predictions; common metrics use the intersection of successful predictions and are conditional on that coverage. Repeats and folds are not independent samples. No automatic deletion or fixed-block inference. Four-factor support is confined to this predictive API.}
\value{Fit: list of parameters, preprocessing, objective, status and neural start diagnostics. Predict: numeric vector in original response units. CV: list of predictions, partitions, tuning, fold status and summary tables.}
\references{Aftab, M., Ahmad, T., and Nawaz, T. (2026). Novel Response Surface Designs and LASSO-Regularized Neural Network Models for Robust Optimization With Limited Data. Quality and Reliability Engineering International, 42, 4240--4256. \doi{10.1002/qre.70325}.\cr
Parikh, N. and Boyd, S. (2014). Proximal Algorithms. Foundations and Trends in Optimization, 1(3), 123--231.\cr
Varma, S. and Simon, R. (2006). Bias in error estimation when using cross-validation for model selection. BMC Bioinformatics, 7, 91.}
\examples{
d <- expand.grid(x1 = c(-1,0,1), x2 = c(-1,0,1))
d$y <- with(d, 4 + x1 - x2^2)
f <- rsm_regularized_fit(d, "y", c("x1", "x2"), "ridge")
rsm_regularized_predict(f, d[1:2, ])
}
