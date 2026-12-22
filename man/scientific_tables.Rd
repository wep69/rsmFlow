\name{rsm_scientific_table}
\alias{rsm_scientific_table}
\alias{rsm_report_tables}
\alias{rsm_export_table}
\title{Scientific reporting tables and editable exports}
\usage{
rsm_scientific_table(data, title = "", notes = character(),
  language = c("pt", "en"), digits = 3L, p_digits = 3L,
  p_threshold = 10^(-p_digits), p_columns = NULL,
  count_columns = NULL, labels = NULL, columns = NULL)
rsm_report_tables(object, kind = c("fit", "multi", "design", "bootstrap",
  "multiobjective"), cv = NULL, units = c("original", "analysis"),
  language = c("pt", "en"), digits = 3L, p_digits = 3L)
rsm_export_table(object, filename, overwrite = FALSE)
}
\arguments{
\item{data}{Data frame of plain numeric, character, logical or factor columns. Names must be nonempty and distinct; row names are not exported. Zero rows are allowed.}
\item{title,notes}{Plain-text caption and methodological notes. Control characters are not supported.}
\item{language}{Portuguese (pt) or English (en). Known headers are translated; custom labels may override them. Original response names, status strings and source notes are preserved.}
\item{digits,p_digits}{Decimal places for general numbers (0 to 10) and probabilities (1 to 10), respectively.}
\item{p_threshold}{Display threshold for probabilities, representable with the requested p-value precision. Values strictly below it are displayed as an inequality, including numerical zero.}
\item{p_columns,count_columns}{Column names for probabilities and integer counts. NULL uses recognized names; character(0) disables automatic identification. Ambiguous columns should be specified explicitly.}
\item{labels}{Named character vector of optional display header overrides.}
\item{columns}{Optional ordered nonempty subset of columns.}
\item{object}{For reporting, the corresponding result of rsm_fit_polynomial, rsm_fit_many, rsm_design_criteria, rsm_bootstrap_polynomial, rsm_bootstrap_many or rsm_multi_compare. For export, an object from rsm_scientific_table.}
\item{kind}{Report family. Multiobjective accepts sampled results only.}
\item{cv}{Optional aligned rsm_cv_many result for multiresponse reporting.}
\item{units}{Original or analysis units for polynomial coefficients.}
\item{filename}{Path with docx, xlsx or tex extension; parent directory must exist.}
\item{overwrite}{Permit replacing an existing file.}
}
\description{Prepares an editable reporting table without rounding the numeric source. Builds report tables for polynomial coefficients, ANOVA, lack of fit, model statistics, multiple responses, design criteria, marginal bootstrap intervals and sampled multiobjective compromise solutions.}
\details{Presentation uses decimal commas in Portuguese and decimal points in English. Small nonzero general values and large magnitudes may be shown in scientific notation. NA, NaN and positive/negative infinity are distinct display states. Count and p-value columns are validated. Line breaks and tabs in cell text are replaced by spaces in the display only; other control characters are rejected. No new inferential tests are created, significance letters are not generated, and bootstrap interval status fields are retained. Sequential ANOVA and partial component tests are separate. Original-unit coefficient rows may be induced by translation or structural zero. Notes may contain source-language diagnostic text. Word exports use optional officer and flextable; wide tables may require a selected subset or landscape orientation. Excel exports use optional openxlsx, with a presentation sheet, unrounded numeric raw sheet, metadata and a special-values sheet recording the original row and column of nonfinite numeric cells (blank in the raw sheet). Excel numeric precision is limited by the format and application. LaTeX output is an escaped UTF-8 table fragment for inclusion in a document body; XeLaTeX or LuaLaTeX is recommended for arbitrary Unicode. No external LaTeX package is needed for the basic tabular structure. Wide tables may require manual layout. The functions do not replace statistical inference or a journal-specific template.}
\value{A list of class rsmFlow_table containing raw and display data and metadata; a named list of such tables for rsm_report_tables; invisibly a normalized file path for rsm_export_table.}
\examples{
d <- data.frame(term = c("N", "P"), estimate = c(1.12345, 0.002),
                p_value = c(0.00002, 0.15))
tab <- rsm_scientific_table(d, title = "Model coefficients", language = "en")
tab$display
tab$raw
f <- tempfile(fileext = ".tex")
rsm_export_table(tab, f)
unlink(f)
}
