\name{rsm_plot_multiobjective}
\alias{rsm_plot_multiobjective}
\alias{rsm_plot_multi_sensitivity}
\alias{rsm_plot_economic_sensitivity}
\alias{rsm_plot_bootstrap}
\title{Publication graphics for optimization, sensitivity and uncertainty}
\usage{
rsm_plot_multiobjective(object, kind = c("pareto", "desirability"),
  axes = NULL, response = NULL, language = c("pt", "en"),
  interactive = FALSE)
rsm_plot_multi_sensitivity(object, kind = c("responses", "factors"),
  language = c("pt", "en"), interactive = FALSE)
rsm_plot_economic_sensitivity(object, kind = c("profit", "factors"),
  language = c("pt", "en"), interactive = FALSE)
rsm_plot_bootstrap(object, statistics = NULL, kind = c("ecdf", "interval"),
  interval = c("percentile", "bca"), language = c("pt", "en"),
  interactive = FALSE)
}
\arguments{
\item{object}{Result of the corresponding optimization, sensitivity or bootstrap function.}
\item{kind}{Plot family as indicated by the function signature.}
\item{axes}{Two distinct response names for Pareto or factor names for desirability. Defaults to the first two columns.}
\item{response}{Individual desirability response name, or NULL for global desirability.}
\item{language}{Portuguese (pt) or English (en). Factor, response and scenario names are preserved.}
\item{interactive}{Convert the static ggplot to a plotly widget.}
\item{statistics}{One to thirty distinct bootstrap statistic names. NULL requests all statistics, subject to that limit.}
\item{interval}{Percentile or BCa intervals already computed by the bootstrap procedure.}
}
\description{Plots sampled candidates, compromise solutions, deterministic scenarios and marginal bootstrap uncertainty. Uses the optional ggplot2 publication layer and optional plotly conversion. Static plots can be exported with \code{rsm_save_figure}.}
\details{Pareto membership is inherited from the original full active-objective space and is not recomputed after projection. Raw predicted responses are plotted, even for target or interval goals. No lines are drawn between nondominated points. Infeasible candidates are crosses, not Pareto members. Continuous compromise markers are not a continuous Pareto front. Three-factor desirability projections may overlap at different third-factor levels; these are neither slices nor interpolated contours. Sensitivity plots show coordinates or predictions, not scores across incomparable goal definitions. Economic scenarios have no implied probability distribution. Bootstrap empirical CDFs retain atoms, including at zero and one, and are conditional on finite replicates. Panels report finite/requested counts. Interval endpoints come from the input, without recomputation or substitution of unavailable BCa intervals. Distinct statistic units use separate facet scales. Intervals are marginal, not joint or post-selection corrected.}
\value{A ggplot object or plotly widget.}
\examples{
d <- expand.grid(N = c(0, 50, 100), P = c(0, 25, 50))
d$yield <- 10 - ((d$N - 60)/50)^2 - ((d$P - 20)/25)^2
d$quality <- 8 - ((d$N - 30)/50)^2 - ((d$P - 40)/25)^2
m <- rsm_fit_many(d, c("yield", "quality"), c("N", "P"),
                 coding = "auto", select = FALSE)
g <- c(yield = "max", quality = "max")
l <- list(yield = list(low = 6, high = 10),
          quality = list(low = 4, high = 8))
a <- rsm_multi_compare(m, g, l, grid_n = 7, region = "box")
if (requireNamespace("ggplot2", quietly = TRUE)) {
  rsm_plot_multiobjective(a, "pareto")
  rsm_plot_multiobjective(a, "desirability")
}
}
