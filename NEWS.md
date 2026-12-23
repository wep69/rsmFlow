# rsmFlow 1.0.0

* Version 1.0.0 candidate. Release requires local approval of the exact built package; see installed LIMITATIONS.md.

# rsmFlow 0.99.1.9002 (11C)

* Added `rsm_anova_hierarchical()` for blocked two-factor experiments: partial ANOVA decomposition (linear, quadratic, L×L and lack-of-fit terms) with pure-error denominator, backward hierarchical selection with a user-supplied `alpha`, single-factor fallback regressions, R-squared on treatment or marginal means, natural-unit equations and constrained optima. No multiple-testing correction is applied. Added the bundled hierarchical ANOVA example data (`rsmFlow_exemplo_anova_hierarquica.csv`), a vignette (`12-hierarchical-anova-and-factor-regressions`), documentation and regression/guardrail tests.
* Prepared the local-only two-stage release workflow and Windows binary verification. No runtime certification or publication performed. Statistical algorithms and existing tests are unchanged.

# rsmFlow 0.99.1.9001 (11B)

* Prepared a local-only, hash-bound diagnostic and controlled replacement workflow. No runtime corrections, validation or release performed outside the local PC. Existing tests and release gates remain unchanged.

# rsmFlow 0.99.1.9000 (11A)

* Added an isolated Windows 11 diagnostic runner, dependency/toolchain checks, real parser, build/check, test inventory, PSOCK, graphical, benchmark, vignette and Shiny gates.
* Added manual-review checklist and evidence packaging. No automatic release or runtime claim. Updated the historical PSOCK validator to accept cumulative versions. No statistical code changes.

# rsmFlow 0.99.0.9004 (10E)

* Consolidated documentation and prepared three scientific article proposals, with a release gate matrix and non-executed HTML reading editions of the vignettes.
* Updated current documentation versions and portal links. No statistical algorithm changes; all R runtime gates remain open.

# rsmFlow 0.99.0.9003 (10D)

* Modernized the optional local Shiny workflow: data checks, design, polynomial and regularized fits, grouped CV, box extrema, sampled multiresponse decisions, marginal bootstrap, interactive graphics and scientific exports.
* Preserved the legacy GLM/nonlinear/Tier-3 app as `run_rsm_app(legacy = TRUE)`.
* Added server-side request snapshots, validation messages and seven optional tests; runtime/browser validation pending.

# rsmFlow 0.99.0.9002 (10C)

* Added Portuguese and English quick references, methodological workflows and six-page practical manuals, each in standalone HTML and PDF.
* Added the manual R example and local runtime gate. Materials render independently of R; the scientific examples remain unexecuted in R.
* No statistical API or algorithm changes.

# rsmFlow 0.99.0.9001 (10B)

* Revised nine vignette sources and added joint decisions, publication outputs and regularized benchmark tutorials.
* Separated small main examples from supplementary recipes; runtime validation remains pending.
* Added static API coverage and local documentation validator. No statistical algorithm changes.

# rsmFlow 0.99.0.9000 (10A)

* Documentation architecture: current README, installation guide, dynamic citation, bilingual static portal and API-to-vignette ownership map. Nine current vignette sources preserved; three planned. Runtime, current rendered outputs and roxygen2 pending.

# rsmFlow 0.95.0.9003 (development snapshot, phase 09D)

* Added reproducible bootstrap coverage plans, technical and economic optimum targets, fixed versus selected and reselected formulas, explicit interval availability and conditional coverage, Monte Carlo standard errors and boundary mass. Independent Python pilot for fixed full models, residual and parametric bootstrap; R execution pending.

# rsmFlow 0.95.0.9002 (development snapshot, phase 09C)

* Added quadratic OLS, ridge and LASSO predictive metamodels and small ReLU networks with L1 connection-weight regularization. Nested grouped CV shares partitions, estimates scaling and tuning inside training, and records rank failure and iteration limits. Four-factor predictive comparison supported; no extension of classical inference. Independent Python pilot on Aftab et al. appendix; R execution pending.

# rsmFlow 0.95.0.9001 (development snapshot, phase 09B)

* Added 80 stress scenarios with sparse, coupled quadratic, quartic and oscillatory means, analytical constrained optima, and paired contrasts with explicit common-success and missing-pair denominators. Independent Python pilot; R execution pending.

# rsmFlow 0.95.0.9000 (development snapshot, phase 09A)

* Added an ADEMP-inspired reproducible benchmark plan, common training sets, true-mean evaluation grids, analytical box optima, paired execution with failure records, and Monte Carlo summaries. R execution pending.

# rsmFlow 0.9.0.9004 (development snapshot, phase 08E)

* Added scientific table objects with separate numeric and editorial views, bilingual labels, p-value formatting and explicit missing/nonfinite values. Added editable DOCX, XLSX and LaTeX export; optional officer, flextable and openxlsx. Added consolidated reporting and graphical validation scripts. Fixed strict version gate in the prior 07D08A validation script. R execution pending.

# rsmFlow 0.9.0.9003 (development snapshot, phase 08D)

* Added bilingual sampled Pareto and desirability projections, deterministic scenario sensitivity plots and marginal bootstrap ECDF and interval displays. R rendering pending.

# rsmFlow 0.9.0.9002 (development snapshot, phase 08C)

* Added three-factor volume grids and exact planar cuts, shared contour scale, hull-aware feasibility nodes, and interactive full-box volume and isosurface plots. Static cut export via the publication layer. R rendering pending.

# rsmFlow 0.9.0.9001 (development snapshot, phase 08B)

* Added two-factor publication surface data, contour and feasibility maps and interactive 3D surface; explicit block, original coordinates, pooled hull and box-extrema markers. R rendering pending.

# rsmFlow 0.9.0.9000 (development snapshot, phases 07D–08A)

* 07D: common-region FDS/VDG and reference-response difference variance DFDS/DVDG. Sampled radial extrema, cube shells restricted to inscribed ball.
* 07E: deletion of one or two runs with explicit rank failures and finite D/I coordinate exchange with convergence histories. No global certificate or block allocation.
* 08A: reusable publication theme, Portuguese/English dispersion figures, optional plotly and PDF/PNG/TIFF export. Requires optional ggplot2 >= 3.4.0. R validation pending.

# rsmFlow 0.6.0.9002 (development snapshot, phases 04D–05C)

* 04D: added `rsm_geometry_audit()` for canonical, box and ridge consistency and necessary first-order checks.
* 04E: added independent numerical benchmarks and R regression tests; R execution pending.
* 05A: added `rsm_multi_scores()` with named goals, shape weights, stable global desirability and alternative criteria.
* 05B: added `rsm_multi_compare()` for shared finite candidate sets and sampled Pareto comparison.
* 05C: added pooled observed convex-hull flags/intersection, sphere, linear and response constraints. No continuous global optimality or infeasibility certificate. Legacy API retained.

# rsmFlow 0.5.0.9002 (development snapshot)

* Added rsm_efficiency_extrema and rsm_economic_sensitivity for original-unit costs, explicit fixed block and cost baseline, technical/economic minima and maxima, and paired price scenarios. No bootstrap or convex-hull guarantee. Legacy functions retained; R execution pending.

# rsmFlow 0.5.0.9001 (development snapshot)

* Added rsm_ridge_restricted: numerical minimum and maximum paths on box-clipped spheres, explicit fixed block, original coordinates, feasibility diagnostics and singular multiplier candidates. No certified global bounds. Legacy ridge unchanged; R execution pending.

# rsmFlow 0.5.0.9000 (development snapshot)

* Added rsm_canonical_details with standardized eigensystem, canonical linear and quadratic coefficients, block-specific intercept, original-unit coordinate maps, and tolerance-aware stationary sets.
* Kept legacy rsm_canonical unchanged for compatibility. Ridge and bootstrap inference deferred. R execution pending.

# rsmFlow 0.4.0.9004 (development snapshot)

* Audited synchronized CV inputs for group leakage, invalid fold IDs and mismatched training baselines.
* Added regression tests and a reproducible multiresponse benchmark; R execution remains pending.

# rsmFlow 0.4.0.9003 (development snapshot)

* Added aligned residual and held-out error dependence with common or pairwise samples, per-repeat matrices, overlap counts and PSD diagnostics.
* Added numeric comparison table for all requested responses, including failed fits and shared CV summaries.
* R execution remains pending; formatted export is deferred.

# rsmFlow 0.4.0.9002 (development snapshot)

* Added synchronized grouped multiresponse CV with original-row membership, shared folds, explicit failure status, common-test-row and per-repeat metrics.
* Reselection now respects the recorded select flag in both CV workflows.
* R execution remains pending.

# rsmFlow 0.4.0.9001 (development snapshot)

* Added exhaustive strong/weak hierarchical selection by AIC, AICc, BIC, PRESS and row-wise CV_RMSE; retained backward partial F as default.
* Added candidate scores, deltas and deterministic ties; fixed blocks and rows are retained.
* Added per-response selection methods and criterion-aware grouped CV reselection.
* Added AICc to Gaussian fit statistics. R runtime validation remains pending.

# rsmFlow 0.4.0.9000 (development snapshot)

* Added strictly named per-response model overrides, separate fit and diagnostic status, original-row eligibility and fitted membership matrices.
* Added `rsm_multi_contract()` and `rsm_predict_many()` for shared coordinates, explicit fixed blocks, response-specific observed bounds, and marginal prediction intervals.
* Incomplete requested fits require explicit opt-in for joint prediction. Bounding-box checks are not convex-hull checks. Legacy optimization remains unchanged.
* R runtime validation remains pending.

# rsmFlow 0.3.0.9003 (development snapshot)

* Explicit complete-case policies, common-sample multiresponse fitting and original-row audit.
* Hierarchical removal audit and degeneracy status; no implicit rank-deficient model downgrade.
* Undefined F tests, influence and likelihood metrics are flagged in numerical exact fits.
* Fixed refits retain fitted block levels and contrasts; generic diagnostics preserve legacy fields for the new polynomial objects.
* Guarded canonical geometry and added reproducible four-factor legacy benchmark from a locally supplied article (data not bundled).
* Runtime validation remains pending.

# rsmFlow 0.3.0.9002 (development snapshot)

* Added SVD-based collinearity diagnostics, VIF, term/component GVIF and variance proportions.
* Added row-level PRESS, studentized residuals, Cook, DFFITS, DFBETAS and block summaries.
* Added grouped polynomial CV with training-only reselection, RNG restoration and explicit fold failures; no silent new-block substitution.
* Integrated diagnostics into fit statistics; kept the legacy generic CV API unchanged.
* Added tests against stats, optional car and rsm. Runtime execution pending.

# rsmFlow 0.3.0.9001 (development snapshot)

* Added explicit natural-to-coded fitting and shared multiresponse coding; original-unit prediction and coefficient/covariance transformation.
* Added component ANOVA and exact-setting lack-of-fit decomposition with additive fixed blocks, including unavailable-test diagnostics.
* Reject incompatible coordinate systems in joint optimization; retain existing analysis-unit API.
* Registered Aftab et al. (2026) as a future four-factor design and prediction benchmark; published metrics require reconciliation.

# rsmFlow 0.2.0

* Added two-factor GLM response surfaces through `rsm_glm_fit()` and unified `rsm_fit(engine="glm")` routing.
* Added Gaussian, Poisson, quasi-Poisson, binomial, quasi-binomial, Gamma, inverse-Gaussian and optional negative-binomial GLM support.
* Added GLM dispersion, diagnostics, replicated-cell lack-of-fit assessment, response-scale canonical classification and response/link-scale plotting.
* Added two-factor nonlinear response surfaces with Mitscherlich, Gompertz, Michaelis-Menten, asymptotic, Hoerl, linear plateau, quadratic plateau and custom formulas.
* Added `rsm_nonlinear_start_ga()` and bounded random multistart parameter initialization. GA is used to obtain starting values, while final estimation remains `nlsLM`, `nls`, or `gnls`.
* Added optional `minpack.lm::nlsLM` and Tier-3 `nlme::gnls` backends, including power/exponential variance structures and user-supplied correlation structures.
* Generalized bounded/GA/hybrid optimization, optimum bootstrap, near-optimal regions, economic optimum, profiles and perturbation plots to the new model classes.
* Added cross-engine and optimum comparison helpers.
* Retained and documented Tier-3 GP, GAM/TPS, random forest, neural network and expected-improvement Bayesian optimization.
* Added five new vignettes and expanded manuals with at least three worked examples per new major module.
* Added GLM, nonlinear, GA-start, `gnls`, cross-engine and Tier-3 test/simulation scenarios.

# rsmFlow 0.1.0

* Extracted the scientific core from the supplied modular Shiny application.
* Generalized core fitting and optimization from two factors to two or more quantitative factors.
* Added design-aware diagnostics for non-orthogonal and imperfect RSM designs.
* Added prediction-variance/FDS summaries, approximate rotatability, and design augmentation.
* Added generalized canonical analysis, bounded/global optimization, optimum bootstrap inference, near-optimal regions, robust confidence-bound optimization, desirability/Pareto workflows, and economic optimum analysis.
* Mixture designs explicitly excluded from scope.

## rsmFlow 0.3.0.9000 (development snapshot; runtime validation pending)

- Added polynomial family fitting and hierarchical backward selection, multiple-response fit summaries and OLS diagnostics (PRESS, predicted R-squared, AIC/BIC, VIF).
- Recover Gaussian canonical curvature algebraically; classify relative to standardized factor ranges.
- Added quadratic box enumeration, technical/economic extrema, and percentile bootstrap with replicate-level status.
- Added common-region quadratic information criteria and FDS data.
- Corrected Gaussian parametric bootstrap dispatch, zero-importance desirability and common-domain multiresponse searches. Guarded infeasible epsilon searches, ridge bounds, and weighted OLS refits.
- Removed unused archived vdg Suggests entry. Original HTML documentation is retained as legacy 0.2.0 material; not re-rendered.

## rsmFlow 0.7.0.9002 (05D–06C development snapshot)

* 05D: optional COBYLA multistart continuous multiobjective refinement, solver and feasibility logs.
* 05E: named decision scenarios with isolated failures; sampled Pareto retained.
* 06A: deterministic L'Ecuyer-CMRG streams and caller RNG restoration.
* 06B: fixed-formula residual, Gaussian parametric and unblocked iid pairs bootstrap, technical/economic and stationary statistics.
* 06C: marginal percentile and guarded BCa intervals, requiring justified regular iid pairs for the automated jackknife. No automatic BCa for nonregular optima.
* R execution, full benchmarks and parallel processing remain pending.

## rsmFlow 0.8.0.9002 (06D–07C development snapshot)

* Joint residual, Gaussian and iid pairs bootstrap for aligned response samples; per-replicate deterministic streams and optional PSOCK for the joint API.
* Unblocked classical CCD and Box-Behnken generators, general subset recipes and seven theoretical Aftab et al. (2026) designs.
* Common-region information criteria, analytic cube/ball moments, ID prediction-difference criterion, sampled G/FDS and radial dispersion diagnostics.
* R execution, PSOCK equivalence, coverage and comparison with reference packages remain release gates.

## rsmFlow 0.95.0.9004 (09E development snapshot)

* Consolidated phase 09 evidence audit and added an integration pilot covering 09A–09D, including raw predictions and coverage failure records.
* Restored the independent 09B Python pilot script in the source snapshot. Standalone 09C/09D validators now reject existing output paths.
* Scientific coverage, numerical convergence, runtime tests, and R CMD check remain open; no new statistical methods or exports in this phase.
