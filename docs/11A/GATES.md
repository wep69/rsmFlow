# Gate registry: 11A (diagnostic, not a release)

| ID | Required evidence | Automatic result possible |
|---|---|---|
| Preflight | Snapshot SHA-256, Windows 11 desktop, Rscript path | Launcher stop on mismatch |
| G01_environment | R >= 4.2, Windows, sessionInfo | PASS / FAIL |
| G02_parse | R parser, file-level messages | PASS / FAIL / REVIEW |
| G03_dependencies | Version constraints, installed/loadable inventory | PASS / FAIL / REVIEW |
| G04_toolchain | Compiler test, Pandoc, XeLaTeX and pdfLaTeX | PASS / FAIL / REVIEW / BLOCKED |
| G05_install_source | Source installation, log | PASS / FAIL / REVIEW / BLOCKED |
| G06_build | R CMD build, expected versioned TAR.GZ | PASS / FAIL / REVIEW / BLOCKED |
| G07_install_tar | Install exact built TAR.GZ | PASS / FAIL / REVIEW / BLOCKED |
| G08_check | R CMD check --as-cran, 00check.log | PASS only Status: OK without warning; otherwise FAIL or REVIEW |
| G09_tests | Testthat CSV/RDS, at least 177 cases, no skip/fail/error/warning | PASS / FAIL / REVIEW / BLOCKED |
| G10_smoke | Legacy/core smoke test, log | PASS / FAIL / REVIEW / BLOCKED |
| G11_psock | Joint bootstrap 1 vs 2 workers and seeds, log | PASS / FAIL / REVIEW / BLOCKED |
| G12_graphics | Phase08 validators and produced files | REVIEW even on exit 0; manual check required |
| G13_benchmarks | Phase09 integration pilot, raw results and status | REVIEW even on exit 0; scientific review required |
| G14_vignettes_html | 12 independently rendered HTML, parsed chunks and help | PASS / FAIL / REVIEW / BLOCKED |
| G15_vignettes_pdf | 12 independently rendered PDF, per-file CSV | PASS / FAIL / REVIEW / BLOCKED |
| G16_materials | Executed manual and actual PDF/XLSX | PASS / FAIL / REVIEW / BLOCKED |
| G17_shiny_server | Seven server/helper tests, CSV and log | PASS / FAIL / REVIEW / BLOCKED |
| G18_roxygen_audit | Disposable generated documentation diff | REVIEW even on exit 0 |
| G19_browser | Browser and downloads for both Shiny interfaces | PENDING |
| G20_visual | Visual review of figures, tables and executed documents | PENDING |
| G21_science | Scientific limitations and confirmatory validation | PENDING |
| G22_recipes | Supplementary examples and outstanding reviews | PENDING |
| G23_release | Final exact candidate, gate decisions, reproducibility | BLOCKED in 11A |

A PASS is limited to its gate, not a global certificate. `REVIEW` is not PASS. `BLOCKED` is not success. `PENDING` is not executed. An early preflight error may prevent the creation of evidence or later gate rows. Logs are not automatically cleared or warnings silently accepted. A new run has a new directory. The runner is not a dependency lockfile and does not implement automatic repairs.
