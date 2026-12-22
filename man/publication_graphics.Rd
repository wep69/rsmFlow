\name{rsm_publication_theme}
\alias{rsm_publication_theme}
\alias{rsm_plot_design_dispersion}
\alias{rsm_save_figure}
\title{Publication graphics and export}
\usage{
rsm_publication_theme(base_size = 11, base_family = "")
rsm_plot_design_dispersion(object, kind = c("FDS", "VDG", "DFDS", "DVDG"),
  language = c("pt", "en"), interactive = FALSE, base_size = 11,
  base_family = "")
rsm_save_figure(plot, filename, width = 7, height = 5, dpi = 600,
  overwrite = FALSE)
}
\arguments{
\item{base_size}{Font size in points.}
\item{base_family}{Font family; default is device-specific.}
\item{object}{Result of \code{rsm_design_dispersion}.}
\item{kind}{Type of dispersion graph.}
\item{language}{Portuguese or English.}
\item{interactive}{Return plotly widget.}
\item{plot}{Static ggplot object.}
\item{filename}{Output PDF, PNG, TIF or TIFF path.}
\item{width,height}{Dimensions in inches.}
\item{dpi}{Raster resolution, ignored for PDF.}
\item{overwrite}{Allow replacing an existing file.}
}
\description{Shared editorial theme, bilingual design dispersion plots and static export. Requires ggplot2; interactive conversion requires plotly.}
\value{A theme, ggplot/plotly object, or invisibly the normalized output filename.}
\examples{
if (requireNamespace("ggplot2", quietly = TRUE)) {
  f <- c("x", "z")
  d <- list(CCF = rsm_classical_design(f, "ccf"))
  a <- rsm_design_dispersion(d, f, samples = 100, directions = 100)
  rsm_plot_design_dispersion(a, "DFDS", language = "en")
}
}
