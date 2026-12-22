# Current snapshot 0.99.1.9002 (11C)

All functional validation and release decisions must occur on the local Windows 11 PC. Historical results below are not certification of this snapshot.

# Current snapshot 0.99.0.9004 (10E)

Documentation consolidated; static HTML reading editions are not R-rendered vignettes. Three article proposals are planned studies, not completed publications. No R runtime or scientific coverage gate has been closed. See `docs/10E/RELEASE_GATES.md`. All entries below are historical.

# Current snapshot 0.99.0.9002 (10C)

Six bilingual teaching materials rendered as static HTML/PDF (16 PDF pages). These are not knitted R outputs. The example runtime, optional R exporters, 12 vignette renders, testthat, roxygen2, Shiny and R CMD check are pending.

# Current snapshot 0.99.0.9001 (10B)

Twelve vignette sources, including nine revised chapters and three new tutorials. Static audit only. Current main examples, supplementary recipes, rendering, installed help, tests and R CMD check remain unvalidated. The historical HTML is not a current render. See `scripts/VALIDATE_DOCS_10B.R`.

# Current snapshot 0.99.0.9000 (10A)

Documentation inventory and source links checked statically; no R execution or rendering. The historical entries below apply to prior snapshots. Coverage and post-selection inference remain open scientific issues.

# rsmFlow 0.3.0.9002: development snapshot

Static lexical and export/documentation mapping checks completed; see separate audit evidence. R and Rscript are unavailable in the build environment. R parsing, testthat, examples, vignette rendering, installation, benchmarks against packages, R CMD build and R CMD check have NOT been run. Existing 0.2.0 HTML pages are historical, not documentation of the new code. This source archive is not a release or an R CMD build artifact. New functions are documented in Rd and roxygen comments; roxygen regeneration has not been run (the original package uses grouped Rd files and manual NAMESPACE).

Run `Rscript --vanilla scripts/VALIDATE_MODERNIZATION.R` from the extracted source folder with all Suggests installed. Review every NOTE and numerical result before promotion. No version 1.0.0 is asserted.

03A (0.4.0.9000): independent Python checks of prediction/interval invariance
and row overlap passed. R tests, roxygen2, vignette rendering, installation and
R CMD check remain pending. The existing rendered documentation is historical.

## Snapshot 0.6.0.9002 (04D–05C)

Independent Python geometry and scoring benchmarks passed; lexical source audit passed. R, testthat, roxygen2 and R CMD check not executed. Sampled multiobjective search is not a certified continuous optimum. See NEWS.md and scripts/benchmarks/validate_04d05c_math.py.

## 0.9.0.9003 (08D)
Four decision graphics functions and confidence metadata for joint bootstrap. Independent Python graphical-data contract checks and lexical/export/Rd audit completed. R execution, rendering, optional plotly conversion, testthat, roxygen2 and R CMD check not run. Use scripts/VALIDATE_08D.R after installation. Historical rendered documentation is not updated.

## 0.9.0.9004 (08E)
Scientific table and export layer, and consolidated graphical validator. R parsing, actual table export, plot rendering, testthat, roxygen2 and R CMD check remain pending. See scripts/VALIDATE_08E.R and scripts/AUDIT_PHASE08.R.

## 0.95.0.9003 (09D)
Coverage benchmark infrastructure implemented. Independent Python pilot on 32 scenarios and 1,280 datasets; numerical checks passed, but nominal coverage was not uniformly attained. R parsing, installation, testthat, selection comparisons, and R CMD check not executed.

## 0.95.0.9004 (09E)
Consolidated independent evidence; saved summaries and coverage indicators rechecked, 09A mathematics rerun independently, and integrated R pilot prepared (`scripts/AUDIT_PHASE09.R`). No new public API. R/Rscript, tests, actual execution of integrated pilot, graphics, roxygen regeneration and R CMD check remain unvalidated. Coverage and model selection inference gates remain open. See `scripts/benchmarks/PROTOCOL_09E.md`. Earlier HTML and validation claims refer to their historical versions.
