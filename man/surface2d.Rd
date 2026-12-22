\name{rsm_surface2d_data}
\alias{rsm_surface2d_data}
\alias{rsm_plot_surface2d}
\title{Two-factor response surface graphics}
\usage{
rsm_surface2d_data(object, n = 81L, units = c("original", "analysis"),
  block_level = NULL, region = c("box", "hull"), response_range = NULL,
  tol = 1e-8)
rsm_plot_surface2d(object, kind = c("contour", "feasible", "surface"),
  language = c("pt", "en"), interactive = FALSE, bins = 10L,
  labels = NULL)
}
\arguments{
\item{object}{For data preparation, a fully estimable Gaussian OLS two-factor polynomial fit. For plotting, its prepared surface data.}
\item{n}{Integer grid size per axis, 11 to 201.}
\item{units}{Original or analysis factor coordinates.}
\item{block_level}{Explicit observed fixed block if applicable.}
\item{region}{Declared box or observed pooled convex hull mask.}
\item{response_range}{Optional ordered predicted-response limits, infinite endpoints allowed.}
\item{tol}{Tolerance in standardized box coordinates.}
\item{kind}{Contour, feasibility or interactive 3D surface.}
\item{language}{Portuguese or English.}
\item{interactive}{Convert a two-dimensional plot to plotly. Surface always uses plotly.}
\item{bins}{Number of contour intervals, 2 to 30.}
\item{labels}{Optional named axis labels including units, keyed by factor or response.}
}
\description{Builds a regular prediction grid and displays observed runs, a pooled observed hull, technical box extrema and a unique stationary point when visible. The feasibility map checks predicted-response limits at grid nodes. The grid does not certify a continuous feasible region. Box extrema are not hull-constrained optima. Three-dimensional observations use measured responses; two-dimensional observations show run locations. Repeated settings may overlap. Static two-dimensional plots can be exported with \code{rsm_save_figure}.}
\value{Prepared surface data, a ggplot object, or a plotly widget.}
\examples{
d <- expand.grid(N = c(0, 50, 100), P = c(0, 40, 80))
d$yield <- 10 - (d$N - 60)^2/1000 - (d$P - 30)^2/800
m <- rsm_fit_polynomial(d, "yield", c("N", "P"), coding = "auto")
s <- rsm_surface2d_data(m, n = 21, response_range = c(8, Inf))
if (requireNamespace("ggplot2", quietly = TRUE)) {
  rsm_plot_surface2d(s, "contour")
  rsm_plot_surface2d(s, "feasible")
}
}
