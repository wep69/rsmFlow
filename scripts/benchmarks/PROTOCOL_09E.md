# Scientific validation protocol, phase 09E

## Integration versus scientific validation

Run `Rscript --vanilla scripts/AUDIT_PHASE09.R validation09e 20` from the extracted source after installing the cumulative package. The pilot covers both dimensions and each geometry/truth type, but uses only one dataset per selected scenario. It writes task-level, fold-level, and interval-level records, warnings and session information, and checks completeness of the requested combinations. Failed fits are not silently removed. Missing article input is explicitly recorded as not run. Exit code zero is not a scientific certification. Review any failed or iteration-limited neural or OLS fits, unavailable intervals, and warning records, even when a module completed.

Optional appendix: extract locally from the authorized PDF with `python scripts/benchmarks/audit_aftab_2026.py ARTICLE.pdf ols_reference.csv appendix_local.csv`, then run `Rscript --vanilla scripts/AUDIT_PHASE09.R validation09e_article 20 appendix_local.csv`. The appendix is not redistributed. For a larger study, use the individual 09A–09D scripts, new output paths, and task partitions; keep seeds, complete task IDs, software versions, data generation and failure records. Avoid aggregating heterogeneous scenarios to claim nominal coverage.

## ADEMP: confirmatory study proposals (not run)

| Component | Plan |
|---|---|
| Aims | Compare prediction, decision regret, estimability, interval coverage and stability under specified models and constraints. |
| Data generation | 80 baseline and 80 stress scenarios; extend with blocks, missing runs, correlated responses, equal run budgets, nearly flat or tied optima and heteroscedasticity. Treat extensions separately until implemented and verified. |
| Estimands | True mean response, technical/economic maximum, coordinate or set of maximizers where nonunique, marginal confidence interval coverage and availability. |
| Methods | Fixed and hierarchical OLS, penalized prediction, residual/parametric/pairs bootstrap; investigate wild bootstrap for heteroscedastic errors and simultaneous or set-valued inference for nonregular optima. Not yet implemented/validated here. |
| Performance | RMSE/MAE, regret, failure rate, convergence, coverage conditional on availability and unconditional success, width, MCSE and computational cost. |

Predefine independent replications M from MC precision. For coverage near 0.95, M=1900 yields approximate MCSE 0.005; M=2000 yields 0.00487, and a worst-case binary rate requires M=10000 for MCSE 0.005. Estimate MCSE for paired contrasts from the independent dataset-level differences, not from CV folds or individual bootstrap replicates. Increase B (e.g. 1999, with sensitivity checks at larger B) for stable bootstrap tail quantiles; this does not replace independent M. Examine scenarios separately, using predeclared acceptance bands and MC uncertainty rather than requiring every empirical proportion to equal 0.95. Do not claim BCa validity for boundary or nonregular targets. Do not extrapolate pilot results from complete-model Gaussian bootstrap to selection, pairs, or multiple-response optima. Record all unavailable intervals in the denominator.

## Scientific release gates (open unless explicitly verified)

- Reproduce R package execution for all phase 09 modules, including cross-engine reference tests, warnings, reproducible seeds and PSOCK equivalence on Windows.
- Extend inferential assessment to model selection and re-selection; include heteroscedasticity, boundary and nonunique optima, and joint response optimization.
- Repeat nested grouped CV with identical outer partitions and report method-specific and common coverage, tuning and convergence; do not rank methods when coverage is incomparable.
- Compare design efficiency with matched budgets/regions and reference calculations. Keep theoretical Aftab matrices separate from appendix conditions and acknowledge discrepancies.
- Review computational efficiency, API examples, documentation and exported tables/figures, then run installation, tests and R CMD check --as-cran. No release claim before gates.

## Publication support (proposals, not evidence of novelty)

1. Software paper: integrated design-aware RSM workflow for agronomic experiments, with reproducible examples and reference-package comparisons.
2. Methodology paper: effects of hierarchical selection and model misspecification on prediction and constrained decisions; paired simulation, common experimental budgets and MCSE.
3. Inference paper: bootstrap coverage and stability of technical and economic constrained optima; investigate alternative intervals and set-valued targets before making claims.

Morris, White and Crowther (2019), Using simulation studies to evaluate statistical methods, DOI 10.1002/sim.8086 (ADEMP); Aftab, Ahmad and Nawaz (2026), DOI 10.1002/qre.70325 (independent critical reanalysis). These sources were documented in earlier phases; no new literature search was conducted in 09E.
