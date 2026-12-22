\name{rsm_surface3d_data}
\alias{rsm_surface3d_data}
\alias{rsm_plot_surface3d}
\title{Three-factor response surface graphics}
\usage{
rsm_surface3d_data(object, n = 31L, units = c("original", "analysis"),
  slice_factor = NULL, slice_levels = NULL, block_level = NULL,
  region = c("flag_hull", "hull", "box"), response_range = NULL,
  tol = 1e-8)
rsm_plot_surface3d(object, kind = c("slices", "feasible", "volume",
  "isosurface", "nodes"), language = c("pt", "en"), interactive = FALSE,
  bins = 10L, labels = NULL, iso_range = NULL, surface_count = 8L)
}
\arguments{
\item{object}{A fully estimable unweighted Gaussian OLS polynomial with three factors, or its prepared surface data for plotting.}
\item{n}{Number of grid coordinates per axis, 11 to 61.}
\item{units}{Original or analysis coordinates.}
\item{slice_factor}{Name of the fixed factor for cuts, default third factor. The remaining factors retain their fitted order.}
\item{slice_levels}{One to twelve distinct levels within the declared bounds in requested units. Defaults to low, midpoint, high.}
\item{block_level}{Explicit observed fixed block if fitted.}
\item{region}{Box (omit hull analysis), flag_hull (box with hull flags), or hull (mask outside pooled convex hull). Hull computation is limited to 100 distinct observed settings.}
\item{response_range}{Optional ordered predicted-response bounds, infinite endpoints permitted.}
\item{tol}{Geometric tolerance in normalized box coordinates, including membership in a cut.}
\item{kind}{Faceted cuts, feasibility cuts, interactive volume, interactive isosurface, or interactive feasible nodes.}
\item{language}{Portuguese or English.}
\item{interactive}{Convert planar plots to plotly; 3D kinds always require plotly.}
\item{bins}{Number of contour intervals, 2 to 30.}
\item{labels}{Optional factor and response labels, keyed by names.}
\item{iso_range}{Increasing finite endpoints in the sampled field range; defaults to the inner 10--90 percent of the range (not quantiles).}
\item{surface_count}{Number of displayed iso levels, 2 to 25.}
}
\description{Builds volume nodes and separately evaluated planar cuts, preserving the selected factor order and units. Cut plots share one response scale; observed and special points are drawn only when on the cut within tolerance. In 3D, all three axes are factors; the response is encoded by colour or hover text. The observed hull pools blocks, while observed responses and predictions refer to the specified block. Box extrema are not hull-constrained optima. Feasibility checks are at discrete nodes only. Volume and isosurface plots require \code{region = "box"} and are not clipped by hull or response bounds. Use cuts or feasible nodes for hull-aware displays. Constant fields have no distinct iso levels. Static cuts can be exported using \code{rsm_save_figure}.}
\value{Prepared data with grid, slices, observed runs, extrema and slice membership, or a ggplot object or plotly widget.}
\examples{
d <- expand.grid(N = c(0, 50, 100), P = c(0, 40, 80), K = c(0, 30, 60))
d$yield <- 10 - (d$N - 60)^2/1000 - (d$P - 30)^2/800 - (d$K - 25)^2/600
m <- rsm_fit_polynomial(d, "yield", c("N", "P", "K"), coding = "auto")
s <- rsm_surface3d_data(m, n = 11, slice_levels = c(10, 30, 50),
                        region = "box", response_range = c(8, Inf))
if (requireNamespace("ggplot2", quietly = TRUE)) {
  rsm_plot_surface3d(s, "slices")
  rsm_plot_surface3d(s, "feasible")
}
}
