# rsmFlow

**Design-aware response surface modelling, optimization and decision support for agricultural and experimental sciences.**

`rsmFlow` goes from the experimental design to the decision: it generates and audits response-surface designs, fits polynomial, generalized-linear and nonlinear surfaces, selects terms under hierarchy, explores constrained optima, quantifies uncertainty, compares multiple responses, and produces publication-ready figures and tables. The package is designed for reproducible agronomic and industrial experimentation in R (>= 4.2.0). Mixture experiments are deliberately outside its scope.

Version 1.0.0 adds **`rsm_anova_hierarchical()`**, a blocked two-factor layer that decomposes the treatment sum of squares, tests terms against pure error, performs backward hierarchical selection with a user-supplied `alpha`, falls back to single-factor regressions, reports R² on means and returns constrained optima. See Example 5.

---

## Installation

`rsmFlow` is distributed from GitHub (`wep69/rsmFlow`). The package itself only requires R (>= 4.2.0) and packages usually shipped with R (`stats`, `graphics`, `grDevices`, `utils`, `parallel`, `tools`). The examples in this README use optional packages listed in `Suggests` (`ggplot2`, `plotly`, `shiny`, `mgcv`, `nlsLM`/`minpack.lm`, `DiceKriging`, `officer`, `flextable`, `openxlsx`, `knitr`, `rmarkdown`, etc.). Install with dependencies when you want the full functionality:

### Option 1 — `remotes` (recommended for most users)

```r
install.packages("remotes")
remotes::install_github("wep69/rsmFlow", dependencies = TRUE, build_vignettes = TRUE)
```

- `dependencies = TRUE` installs the packages in `Suggests` needed for the examples, extra plot types and table exports.
- `build_vignettes = TRUE` builds the 13 vignettes during installation (requires `knitr`, `rmarkdown`, Pandoc and, for PDF output, a LaTeX installation). For a faster installation without building vignettes:

```r
remotes::install_github("wep69/rsmFlow", dependencies = TRUE, build_vignettes = FALSE)
```

### Option 2 — `pak`

```r
install.packages("pak")
pak::pak("wep69/rsmFlow", dependencies = TRUE)
```

`pak` caches downloads and resolves dependencies in parallel. To install a local clone or a downloaded source tarball with `pak`:

```r
pak::local_install(".", dependencies = TRUE)                    # from the cloned rsmFlow directory
pak::pkg_install("local::./rsmFlow_1.0.0.tar.gz", dependencies = TRUE)
```

### Option 3 — Other `remotes` alternatives

```r
# From a downloaded release tarball or a local source directory
remotes::install_local("rsmFlow_1.0.0.tar.gz", dependencies = TRUE, build_vignettes = FALSE)
remotes::install_local("path/to/rsmFlow", dependencies = TRUE)

# From a URL or from a Git clone with a specific ref (branch, tag or commit)
remotes::install_url(
  "https://github.com/wep69/rsmFlow/archive/refs/heads/main.tar.gz",
  dependencies = TRUE
)
remotes::install_git("https://github.com/wep69/rsmFlow.git", dependencies = TRUE)
remotes::install_github("wep69/rsmFlow", ref = "main", dependencies = TRUE)
```

### Option 4 — Base R / command line

```r
# After downloading or building the source tarball
install.packages("rsmFlow_1.0.0.tar.gz", repos = NULL, type = "source")

# Or from a terminal, from the cloned repository
# R CMD build rsmFlow
# R CMD INSTALL rsmFlow_1.0.0.tar.gz
```

### Optional: Shiny interface and extra exports

```r
rsmFlow::run_rsm_app()              # modern local Shiny interface
rsmFlow::run_rsm_app(legacy = TRUE) # preserved GLM / nonlinear / Tier-3 interface
```

After installation, check that the package is available:

```r
library(rsmFlow)
packageVersion("rsmFlow")
```

---

## Five self-contained examples

Each example below can be copied into a fresh R session after installing `rsmFlow` with `dependencies = TRUE`. Each uses only that code plus the installed package; the figures and tables shown are the actual outputs used for interpretation. All simulated data are for illustration and are not agronomic recommendations. Every code block in this section was executed in a fresh R 4.6.2 session against rsmFlow 1.0.0; the figure and table assets can be regenerated with [`scripts/README_figures.R`](https://github.com/wep69/rsmFlow/blob/main/scripts/README_figures.R).

### 1. Design information: circumscribed CCD vs Box-Behnken

Before fitting a surface, compare candidate designs in the region where you intend to predict. Here a three-factor spherical region (radius 3, coded scale) is evaluated for a circumscribed central composite design (CCD) and a Box-Behnken design (BBD). D-, A-, E- and I-losses are minimized; G-efficiency is an upper bound based on the sampled maximum prediction variance; lower FDS curves are better.

```r
library(rsmFlow)

factors <- c("N", "P", "K")
designs <- list(
  CCD = rsm_classical_design(factors, "ccc", n0 = 6),
  BBD = rsm_classical_design(factors, "bbd", n0 = 6)
)

criteria <- rsm_design_criteria(designs, factors, region = "sphere",
                                radius = sqrt(3), samples = 4000, seed = 2026)
criteria$summary[, c("design", "runs", "D_loss", "A_loss", "E_loss",
                     "I_loss", "G_efficiency_upper_bound", "rotatable_numeric")]

disp <- rsm_design_dispersion(designs, factors, region = "sphere",
                              radius = sqrt(3), samples = 1200, seed = 2026)
rsm_plot_design_dispersion(disp, kind = "FDS", language = "en")
```

**Table 1.** Information criteria from `rsm_design_criteria()` (shared spherical region, radius `sqrt(3)`).

| Design | Runs | D-loss | A-loss | E-loss | I-loss | G-efficiency (%) | Rotatable |
|---|---:|---:|---:|---:|---:|---:|:---:|
| CCD | 20 | 1.624 | 19.38 | 4.63 | 7.23 | 74.7 | Yes |
| BBD | 18 | 3.056 | 35.62 | 5.79 | 14.09 | 26.4 | No |

![Fraction of design space for a circumscribed CCD and a Box-Behnken design](man/figures/readme/fig01-design-fds.png)

*Figure 1. Empirical distribution of scaled prediction variance over the shared spherical region. The circumscribed CCD (green dashed) has lower variance than the BBD (purple) over most of the design space and is rotatable; the BBD uses two fewer runs but shows larger D-, A-, E- and I-losses and a much steeper FDS tail. These are single-design comparisons with different run counts: choose the design together with the required precision, cost per run and the region where predictions matter.*

### 2. Quadratic response surface: ANOVA, canonical analysis and constrained optimum

This example simulates a 13-run rotatable CCD in natural units (nitrogen N and potassium K, kg ha⁻¹) for a yield response (t ha⁻¹), then fits the full second-order model in natural units. `anova()` gives the partial F tests; `rsm_canonical()` classifies the stationary point; `rsm_optimize()` finds the maximum inside the experimental region.

```r
library(rsmFlow)
library(ggplot2)

set.seed(2026)
d <- rsm_classical_design(c("N", "K"), "ccc", n0 = 5, randomize = TRUE, seed = 2026)
d$N <- 90 + 60 * d$N            # coded -1, 0, 1 -> natural kg ha⁻¹ (plus axial points)
d$K <- 60 + 40 * d$K
nc <- (d$N - 90) / 60
kc <- (d$K - 60) / 40
d$yield <- 7.5 + 1.1 * nc + 0.6 * kc - 0.85 * nc^2 - 0.65 * kc^2 -
  0.25 * nc * kc + rnorm(nrow(d), 0, 0.18)

fit <- rsm_fit(d, "yield", c("N", "K"), order = 2)
anova(fit$model)
summary(fit$model)$r.squared
rsm_canonical(fit)[c("stationary_point", "predicted_response", "nature", "inside_region")]

opt <- rsm_optimize(fit, goal = "max")
opt[c("solution", "predicted", "method", "inside_region")]

p <- suppressMessages(suppressWarnings(
  rsm_plot(fit, type = "contour", optimum = opt)
)) +
  labs(title = "Quadratic response surface for yield",
       x = "Nitrogen, N (kg ha⁻¹)", y = "Potassium, K (kg ha⁻¹)",
       caption = "Black points: 13 CCD runs; cross: constrained maximum inside the experimental region.") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(size = 8))
suppressMessages(print(p))
```

**Table 2.** Partial ANOVA for the quadratic model (`anova(fit$model)`).

| Term | Df | Sum Sq | Mean Sq | F value | p value |
|---|---:|---:|---:|---:|---:|
| N | 1 | 8.4660 | 8.4660 | 460.72 | 1.201e-07 |
| K | 1 | 3.3135 | 3.3135 | 180.32 | 2.980e-06 |
| I(N^2) | 1 | 4.9649 | 4.9649 | 270.19 | 7.523e-07 |
| I(K^2) | 1 | 2.8865 | 2.8865 | 157.08 | 4.747e-06 |
| N:K | 1 | 0.2290 | 0.2290 | 12.46 | 9.597e-03 |
| Residuals | 7 | 0.1286 | 0.0184 |  |  |

![Quadratic response surface contour for yield with optimum](man/figures/readme/fig02-rsm-contour.png)

*Figure 2. Fitted quadratic surface in natural units. Contours are elliptical around the fitted stationary point; the cross marks the constrained maximum returned by `rsm_optimize()`.*

**Interpretation.** The model explains 99.36% of the plot-level variation (adjusted R² = 98.90%; RMSE = 0.136 t ha⁻¹). Both linear terms are positive and both quadratic terms are negative, producing a convex elliptical surface with a **maximum** at **N = 120.3 kg ha⁻¹** and **K = 76.2 kg ha⁻¹**, predicted yield **7.83 t ha⁻¹**. The negative N:K interaction (p = 0.0096) means the two nutrients partly substitute for one another at high rates. Because the stationary point lies inside the experimental region and the Hessian is negative definite, the model has an interior maximum; confirm it in a new experiment before making a fertilizer recommendation. `rsm_optimize()` searches the fitted region (box bounds from the design by default); see `?rsm_optimize` for restricting or enlarging bounds.

### 3. Nonlinear agronomic surface: Mitscherlich response

Polynomials are not always the right shape. This example fits a Mitscherlich product model, `yield = A * (1 - exp(-k1 * N)) * (1 - exp(-k2 * K))`, to a simulated 6 × 6 factorial in the same natural units. The parameters are directly interpretable: `A` is the asymptotic yield and `k1`, `k2` control the N and K response rates.

```r
library(rsmFlow)
library(ggplot2)

set.seed(2026)
d <- expand.grid(N = seq(0, 180, length.out = 6),
                 K = seq(0, 120, length.out = 6))
d$yield <- 9.5 * (1 - exp(-0.018 * d$N)) * (1 - exp(-0.025 * d$K)) +
  rnorm(nrow(d), 0, 0.08)

fit <- rsm_nonlinear_fit(
  d, "yield", c("N", "K"), model = "mitscherlich2_product",
  start = c(A = 9.5, k1 = 0.018, k2 = 0.025), engine = "nlsLM"
)
coef(summary(fit$model))

diag <- rsm_nonlinear_diagnostics(fit)
diag[c("converged", "RMSE", "AIC", "jacobian_condition")]

opt <- rsm_optimize(
  fit, goal = "max", method = "L-BFGS-B",
  bounds = list(lower = c(N = 0, K = 0), upper = c(N = 180, K = 120))
)
opt[c("solution", "predicted", "method", "inside_region")]

grid <- expand.grid(N = seq(0, 180, length.out = 90),
                    K = seq(0, 120, length.out = 90))
grid$predicted <- as.numeric(predict(fit, newdata = grid))
max_pt <- data.frame(N = unname(opt$solution["N"]), K = unname(opt$solution["K"]))

ggplot(grid, aes(N, K, fill = predicted)) +
  geom_tile() +
  geom_contour(data = grid, aes(x = N, y = K, z = predicted),
               inherit.aes = FALSE, colour = "white", linewidth = 0.25, bins = 8) +
  geom_point(data = d, aes(N, K), inherit.aes = FALSE, colour = "black", size = 1.1) +
  geom_point(data = max_pt, aes(N, K), inherit.aes = FALSE,
             colour = "#d7191c", shape = 4, size = 4.5, stroke = 1.3) +
  scale_fill_viridis_c(option = "D", name = "Yield (t ha⁻¹)") +
  labs(x = "Nitrogen, N (kg ha⁻¹)", y = "Potassium, K (kg ha⁻¹)",
       title = "Fitted Mitscherlich response surface",
       caption = "Black dots: 36 simulated plots; cross: box-constrained maximum at N = 180, K = 120 kg ha⁻¹.") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(size = 8))
```

**Table 3.** Nonlinear parameter estimates and Wald tests from `coef(summary(fit$model))`.

| Parameter | Estimate | Std. Error | t value | p value |
|---|---:|---:|---:|---:|
| A | 9.64366 | 0.07099 | 135.85 | 6.187e-47 |
| k1 | 0.01786 | 0.00028 | 64.61 | 2.508e-36 |
| k2 | 0.02432 | 0.00038 | 63.19 | 5.215e-36 |

![Fitted Mitscherlich response surface for yield](man/figures/readme/fig03-nonlinear-surface.png)

*Figure 3. Fitted Mitscherlich surface over the experimental rectangle; black dots are the 36 simulated plots and the red cross is the constrained maximum at the upper corner (N = 180, K = 120 kg ha⁻¹).*

**Interpretation.** The fit converged (`nlsLM`; RMSE = 0.0749 t ha⁻¹; AIC = −76.43; Jacobian condition number = 633). The estimated asymptote is **A = 9.64 t ha⁻¹**; the N response rate `k1 = 0.0179` is smaller than the K rate `k2 = 0.0243`, so yield approaches saturation more slowly for N than for K over the tested ranges. The surface increases in both factors throughout the box, so the maximum is a **boundary optimum** at N = 180, K = 120 kg ha⁻¹ (predicted 8.76 t ha⁻¹), not an interior stationary point. This is an honest result of the tested region: a follow-up experiment extending the N range (or fitting a plateau model) is needed to locate an interior optimum; extrapolation beyond 180 kg N/ha or 120 kg K/ha is not supported by these data.

### 4. Two conflicting responses: desirability and sampled Pareto solutions

Agricultural decisions often trade yield against quality. Here the same 13-run CCD is simulated with two responses: `yield` (to maximize, target range 6–10 t ha⁻¹) and `quality` (to maximize, target range 6–9). `rsm_fit_many()` fits both models on a common sample; `rsm_multi_compare()` evaluates candidates over the convex hull of observed factor settings and reports the compromise points chosen by four decision rules.

```r
library(rsmFlow)
library(ggplot2)

set.seed(2026)
d <- rsm_classical_design(c("N", "K"), "ccc", n0 = 5, randomize = TRUE, seed = 2026)
d$N <- 90 + 60 * d$N
d$K <- 60 + 40 * d$K
nc <- (d$N - 90) / 60
kc <- (d$K - 60) / 40
d$yield <- 7.5 + 1.1 * nc + 0.6 * kc - 0.85 * nc^2 - 0.65 * kc^2 -
  0.25 * nc * kc + rnorm(nrow(d), 0, 0.18)
d$quality <- 8.2 - 0.6 * nc + 0.9 * kc - 0.45 * nc^2 - 0.7 * kc^2 +
  0.15 * nc * kc + rnorm(nrow(d), 0, 0.15)

m <- rsm_fit_many(d, c("yield", "quality"), c("N", "K"), coding = "auto",
                  select = FALSE, sample_policy = "common")
goals <- c(yield = "max", quality = "max")
limits <- list(yield = list(low = 6, high = 10), quality = list(low = 6, high = 9))
s <- rsm_multi_compare(m, goals, limits, grid_n = 15, region = "hull")

sol <- s$solutions
idx <- match(sol$candidate, s$candidates$candidate)
data.frame(
  rule = sol$method,
  candidate = sol$candidate,
  N = round(s$original[idx, "N"], 1),
  K = round(s$original[idx, "K"], 1),
  yield = round(s$predictions[idx, "yield"], 2),
  quality = round(s$predictions[idx, "quality"], 2),
  desirability = round(s$candidates$desirability[idx], 3),
  feasible = s$candidates$feasible[idx]
)

pareto_plot <- suppressMessages(suppressWarnings(
  rsm_plot_multiobjective(s, kind = "pareto", language = "en")
)) +
  labs(title = "Sampled Pareto front: yield vs quality",
       caption = "Grey: feasible candidates; blue: sampled Pareto-efficient set; symbols: four decision rules.") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), plot.caption = element_text(size = 8))
pareto_plot

desirability_plot <- suppressMessages(suppressWarnings(
  rsm_plot_multiobjective(s, kind = "desirability", language = "en")
)) +
  labs(title = "Global desirability over the experimental region",
       caption = "Coloured points: feasible candidates; symbols: preferred candidates under each rule.") +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), plot.caption = element_text(size = 8))
desirability_plot
```

**Table 4.** Compromise candidates selected by four decision rules (`s$solutions` joined to predictions and desirability).

| Rule | Candidate | N (kg ha⁻¹) | K (kg ha⁻¹) | Yield (t ha⁻¹) | Quality | Desirability | Feasible |
|---|---:|---:|---:|---:|---:|---:|:---:|
| desirability | 159 | 102.0 | 84.2 | 7.74 | 8.48 | 0.598 | TRUE |
| weighted | 158 | 90.0 | 84.2 | 7.59 | 8.60 | 0.588 | TRUE |
| distance | 159 | 102.0 | 84.2 | 7.74 | 8.48 | 0.598 | TRUE |
| quadratic_loss | 159 | 102.0 | 84.2 | 7.74 | 8.48 | 0.598 | TRUE |

![Sampled Pareto front for yield and quality](man/figures/readme/fig04a-pareto.png)

*Figure 4a. Sampled candidate cloud in the two-response plane. Grey dots are feasible candidates; crosses are infeasible candidates under the stated limits and region; blue dots are the sampled Pareto-efficient set (9 candidates among 229 evaluated; 145 feasible). Markers show the candidates chosen by each decision rule.*

![Global desirability over the experimental region](man/figures/readme/fig04b-desirability.png)

*Figure 4b. Global desirability across the sampled convex-hull candidates. Darker purple is low desirability and yellow is high; symbols again mark the four selected candidates.*

**Interpretation.** All four rules select feasible candidates near the high-N/high-K corner, but they differ in the yield–quality trade-off. The equal-weight **desirability**, **distance** and **quadratic-loss** rules choose candidate 159 at N = 102, K = 84.2 kg ha⁻¹ (yield 7.74 t ha⁻¹, quality 8.48, desirability 0.598). The **weighted** rule shifts toward quality: candidate 158 at N = 90, K = 84.2 kg ha⁻¹ gives yield 7.59 t ha⁻¹ and quality 8.60 with a slightly lower desirability (0.588). The Pareto set has nine sampled candidates, so the choice between yield-leaning and quality-leaning compromises remains a management decision; the candidate grid is finite and is not a global optimum certificate. Change the limits or weights in `rsm_multi_compare()` to reflect local market or quality requirements.

### 5. Hierarchical ANOVA, reduced RSM and single-factor regressions

Version 1.0.0 adds `rsm_anova_hierarchical()` for blocked two-factor experiments. It fits the complete quadratic model in a randomized complete block design, decomposes the 9 treatment degrees of freedom (two linear, two quadratic, one interaction and lack of fit), tests partial terms against the **pure-error** mean square from replicated treatment cells, and performs backward hierarchical selection at a formal `alpha` (default 0.10; no FDR). If only one factor remains, it fits a one-factor regression. The example uses the bundled hierarchical ANOVA data (`rsmFlow_exemplo_anova_hierarquica.csv`) from a blocked two-factor *Passiflora edulis* 'Guinezinho' experiment: four blocks and ten treatments for growth and biomass, with three blocks and 30 observations for foliar Mn because B4 is missing for that nutrient.

```r
library(rsmFlow)
library(ggplot2)

dat <- read.csv(system.file("extdata", "rsmFlow_exemplo_anova_hierarquica.csv", package = "rsmFlow"),
                stringsAsFactors = FALSE)

total <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                alpha = 0.10, goal = "max",
                                reference = c(GB = 0, CE = 0.40),
                                decimal.mark = ".")
altura <- rsm_anova_hierarchical(dat, "Altura_m", c("GB", "CE"), "Bloco",
                                 alpha = 0.10, goal = "max",
                                 reference = c(GB = 0, CE = 0.40),
                                 decimal.mark = ".")
mn <- rsm_anova_hierarchical(dat, "Mn_mg_kg", c("GB", "CE"), "Bloco",
                             alpha = 0.10, goal = "none",
                             reference = c(GB = 0, CE = 0.40),
                             decimal.mark = ".")

total$anova[, c("fonte", "gl", "sq", "qm", "F", "p", "sigla", "cv_pct")]
total
altura
mn
```

**Table 5.** Partial (type III) ANOVA for `MS_Total_g` from `total$anova` (source labels translated from the returned Portuguese labels; `qm` = mean square, `sigla` = significance symbol). Both `anova` and `anova_sequential` carry the experimental coefficient of variation in the column `cv_pct`; for `MS_Total_g`, `cv_pct` = 9.956% (`CV = 100 * sqrt(MS Residual) / mean(y)`).

| Source | df | SS | MS | F | p | Sig. |
|---|---:|---:|---:|---:|---:|:---:|
| Block | 3 | 1.9450 | 0.6483 | 0.706 | 0.5570 | ns |
| Treatment | 9 | 12.8967 | 1.4330 | 1.560 | 0.1779 | ns |
| GB linear | 1 | 4.2677 | 4.2677 | 4.645 | 0.0402 | * |
| CE linear | 1 | 4.5485 | 4.5485 | 4.951 | 0.0346 | * |
| GB quadratic | 1 | 1.0977 | 1.0977 | 1.195 | 0.2840 | ns |
| CE quadratic | 1 | 4.1232 | 4.1232 | 4.488 | 0.0435 | * |
| GB × CE | 1 | 0.0447 | 0.0447 | 0.049 | 0.8271 | ns |
| Lack of fit | 4 | 1.3293 | 0.3323 | 0.362 | 0.8336 | ns |
| Residual | 27 | 24.8048 | 0.9187 |  |  |  |
| Total | 39 | 39.6465 |  |  |  |  |

**Table 6.** Models selected at `alpha = 0.10` for the three responses.

| Response | Scope | Retained terms | R² on means (%) | p model | Lack-of-fit p | CV (%) |
|---|---|---|---:|---:|---:|---:|
| MS_Total_g | RSM (2 factors) | GB linear + CE linear + CE quadratic | 80.9 | 0.0218 | 0.841 | 10.0 |
| Altura_m | Single factor (CE) | CE linear | 97.4 | 0.00244 | 0.896 | 5.9 |
| Mn_mg_kg | Single factor (GB) | GB linear | 45.3 | 0.0297 | 0.603 | 8.1 |

**Table 7.** Sensitivity of selection to the formal `alpha` argument (three responses; terms retained in the final model).

| alpha | MS_Total_g | Altura_m | Mn_mg_kg |
|---:|---|---|---|
| 0.01 | none | CE (linear) | none |
| 0.05 | CE (linear) | CE (linear) | GB (linear) |
| 0.10 | GB (linear) + CE (linear) + CE (quadratic) | CE (linear) | GB (linear) |

```r
# Reduced RSM for MS_Total_g on the observed convex hull
grid <- total$optimum$grid
p_total <- ggplot(grid, aes(f1, f2, fill = pred)) +
  geom_tile(width = diff(range(grid$f1)) / 200 * 1.02,
            height = diff(range(grid$f2)) / 200 * 1.02) +
  geom_point(data = total$means, aes(.f1, .f2), inherit.aes = FALSE, size = 2.4) +
  geom_point(data = as.data.frame(total$optimum$maximum), aes(f1, f2),
             inherit.aes = FALSE, colour = "#cb181d", shape = 4, size = 4.5, stroke = 1.3) +
  annotate("label", x = 0.15, y = 5.55, hjust = 0, vjust = 1,
           label = paste0(total$equation, "\n",
                          sprintf("R\u00b2 = %.1f%%", 100 * total$r2_means$value)),
           size = 3.0, lineheight = 0.95, fill = "white") +
  coord_cartesian(ylim = c(0.4, 5.6)) +
  scale_fill_gradient(low = "#f7fbff", high = "#08519c") +
  labs(x = "GB (mL L⁻¹)", y = "CE (dS m⁻¹)", fill = "Predicted MS (g)") +
  theme_minimal(base_size = 11)
p_total

# Single-factor natural-unit regressions for Altura_m (CE) and Mn_mg_kg (GB)
ce_line <- data.frame(CE = seq(min(dat$CE), max(dat$CE), length.out = 200))
ce_b <- altura$equation_coefficients$estimativa[
  altura$equation_coefficients$termo_interno %in% c("(Intercept)", ".f2")]
ce_line$predicted <- ce_b[1] + ce_b[2] * ce_line$CE
p_altura <- ggplot(ce_line, aes(CE, predicted)) +
  geom_line(colour = "#08519c", linewidth = 1.1) +
  geom_point(data = altura$means, aes(.f2, .y), inherit.aes = FALSE, size = 2.6) +
  annotate("label", x = 4.95, y = 1.123, hjust = 1, vjust = 1,
           label = paste0(altura$equation, "\n",
                          sprintf("R\u00b2 = %.1f%%", 100 * altura$r2_means$value)),
           size = 3.0, lineheight = 0.95, fill = "white") +
  coord_cartesian(ylim = c(1.005, 1.125)) +
  scale_y_continuous(breaks = seq(1.025, 1.10, by = 0.025)) +
  labs(x = "CE (dS m⁻¹)", y = "Plant height (m)") +
  theme_minimal(base_size = 11)
p_altura

gb_line <- data.frame(GB = seq(min(dat$GB, na.rm = TRUE), max(dat$GB, na.rm = TRUE), length.out = 200))
gb_b <- mn$equation_coefficients$estimativa[
  mn$equation_coefficients$termo_interno %in% c("(Intercept)", ".f1")]
gb_line$predicted <- gb_b[1] + gb_b[2] * gb_line$GB
p_mn <- ggplot(gb_line, aes(GB, predicted)) +
  geom_line(colour = "#08519c", linewidth = 1.1) +
  geom_point(data = mn$means, aes(.f1, .y), inherit.aes = FALSE, size = 2.6) +
  annotate("label", x = 10.4, y = 187.5, hjust = 1, vjust = 1,
           label = paste0(mn$equation, "\n",
                          sprintf("R\u00b2 = %.1f%%", 100 * mn$r2_means$value)),
           size = 3.0, lineheight = 0.95, fill = "white") +
  coord_cartesian(ylim = c(160, 189)) +
  labs(x = "GB (mL L⁻¹)", y = "Foliar Mn (mg kg⁻¹)") +
  theme_minimal(base_size = 11)
p_mn
```

![Reduced response surface for total dry mass](man/figures/readme/fig05-hierarchical-rsm.png)

*Figure 5. Reduced RSM for `MS_Total_g` on the observed convex hull (GB × CE). Tiles show predicted total dry mass; black dots are the ten treatment means; the red cross marks the constrained maximum at GB = 0 and CE = 2.00 dS m⁻¹ (predicted 10.44 g). The white box inside the plotting area contains only the fitted equation in original GB/CE units and the R² on means (80.9%); the lack-of-fit p value (0.841) and other statistics are reported in Tables 5 and 6. The hull is used for prediction and optimization; no extrapolation outside the observed factor combinations is performed by default.*

| Altura_m: CE-only regression | Mn_mg_kg: GB-only regression |
|---|---|
| ![Altura_m CE-only regression](man/figures/readme/fig06-hierarchical-altura.png) | ![Mn_mg_kg GB-only regression](man/figures/readme/fig07-hierarchical-mn.png) |

*Figure 6. Single-factor fits returned when only one factor survives selection. Left: `Altura_m` decreases linearly with CE (five marginal means; `**` p < 0.01; R² = 97.4%); right: `Mn_mg_kg` decreases linearly with GB (five marginal means from 30 plots in three blocks; `*` p < 0.05; R² = 45.3%). Each panel contains only the observed means, the fitted line and the original-unit equation with R² on means; there is no main title and no individual replicate is plotted. Both are first-degree models, so `optimum = NULL`: there is no interior stationary point to report.*

**Interpretation.** In `MS_Total_g`, the global treatment test is not significant (p = 0.178), yet the pure-error-based partial tests identify GB linear (p = 0.040), CE linear (p = 0.035) and CE quadratic (p = 0.043), with no lack of fit (p = 0.834). Hierarchical selection keeps CE linear as the parent of CE quadratic even though its p-value in the final reduced model is 0.192 (`total$coefficients`; the quadratic term has p = 0.067 in that table); the final RSM retains GB + CE + CE², explains 80.9% of the variation among the ten treatment means, and has its constrained maximum on the GB boundary at GB = 0, CE = 2.00 dS m⁻¹ (10.44 g). The apparent conflict between the non-significant global treatment test and the significant partial terms is expected in a non-orthogonal design with an extra low-low point (T10); report both and interpret selection as exploratory.

For `Altura_m`, only CE linear is retained: a single-factor regression with R² = 97.4% on five marginal means (p = 0.0024; lack-of-fit p = 0.896; CV = 5.86%). For `Mn_mg_kg`, the 10 missing values in B4 leave 30 plots in three blocks (18 residual df); only GB linear is retained (R² = 45.3% on five marginal means; p = 0.030; lack-of-fit p = 0.603; CV = 8.13%). Both linear models return `optimum = NULL` by design. The `alpha` argument is a real screening choice (Table 7): lowering it to 0.05 reduces `MS_Total_g` to CE-only and lowering it to 0.01 removes all terms; raw p-values are not adjusted for multiplicity or selection.

The function returns the equation in original GB/CE units: for `MS_Total_g`, with `decimal.mark = "."`, it is **ŷ = 9.856 − 0.085▲GB + 0.583CE − 0.145▲CE²**, with the significance symbols superscripted between each coefficient and its variable in the HTML version (`▲` = p ≤ alpha; `**` = p < 0.01; `*` = p < 0.05; `ns` = not significant). The CE linear coefficient is kept as a hierarchical parent although it is non-significant in the reduced model (`ns`), and `total$coefficients` reports its p-value (0.192); `total$equation_coefficients` gives the raw-scale intercept, slopes, standard errors, t and p values, confidence limits and symbols. The R² shown in each figure is computed on the ten treatment means (RSM) or five marginal means (single-factor fit), not on individual plots, and does not include selection uncertainty; adjusted R² and model p values remain available in `total$r2_means` and the tables.

---

## Documentation and vignettes

The package ships **13 vignettes** covering the full workflow (source files are in `vignettes/`):

| Topic | Vignette |
|---|---|
| Integrated introduction | `vignette("v00-foundations-to-advanced")` |
| Design and prediction precision | `vignette("v01-design-audit-and-augmentation")` |
| Polynomial models and geometry | `vignette("v02-classical-rsm-geometry-diagnostics")` |
| GLM and nonlinear surfaces | `vignette("v03-glm-and-nonlinear-surfaces")` |
| Optimization, economics and uncertainty | `vignette("v04-optimization-uncertainty-economics")` |
| Multiple responses and Tier-3 models | `vignette("v05-multiresponse-and-tier3")` |
| Visualization and the Shiny interface | `vignette("v06-visualization-shiny-and-teaching")` |
| Validation and reproducibility | `vignette("v07-validation-reproducibility-and-method-selection")` |
| Agronomic polynomial workflow | `vignette("v08-agronomic-polynomial-workflow")` |
| Joint response decisions and bootstrap | `vignette("v09-joint-response-decisions")` |
| Publication figures and scientific tables | `vignette("v10-publication-outputs")` |
| Regularized metamodels and benchmarks | `vignette("v11-regularized-benchmarks")` |
| Hierarchical ANOVA, reduced RSM and single-factor regressions | `vignette("v12-hierarchical-anova-and-factor-regressions")` |

For installation details, local validation notes and historical documentation, see the [installation guide](https://github.com/wep69/rsmFlow/blob/main/INSTALLATION.md), the [NEWS](https://github.com/wep69/rsmFlow/blob/main/NEWS.md), the [validation status](https://github.com/wep69/rsmFlow/blob/main/VALIDATION_STATUS.md), and the [scientific scope and limitations](https://github.com/wep69/rsmFlow/blob/main/inst/LIMITATIONS.md). The `docs/` folder in the GitHub repository holds historical reports and static teaching materials; they are not part of the installed package tarball.

Other capabilities available through the R API include: GLM response surfaces (Poisson, binomial, Gamma and related families), nonlinear models with genetic-algorithm or multistart starts, Gaussian-process/GAM/random-forest/neural-network surrogates, constrained and ridge optima, bootstrap uncertainty for optima, joint-response and Pareto analysis, design augmentation and exchange, regularized polynomial and neural metamodels with grouped cross-validation, scientific tables (`rsm_scientific_table()`, `rsm_report_tables()`, `rsm_export_table()` for DOCX/XLSX/TeX), publication graphics and the local Shiny interface. See `?rsmFlow` and the vignettes for the complete API.

---

## Validation, scope and responsible use

- **Local validation.** The 1.0.0 release candidate was validated on Windows 11 x64 with R 4.6.2 in an isolated library. Gates covered parsing, dependencies, build/install, `R CMD check --as-cran`, 186 testthat blocks (2,609 expectations, 0 failures/warnings/skips), 13 vignettes rendered to HTML and PDF, graphics and table validators, materials, the Shiny server and browser checks of both interfaces. The released source tarball also passed win-builder on R-oldrelease (R 4.5.3) with `Status: 1 NOTE` (incoming-feasibility metadata only).
- **No blanket guarantee.** Software validation is not evidence of universal inferential validity. Response surfaces are conditional on the design, experimental region and model; stationary points may be saddles, boundary points, non-unique or outside the region. Optimisation on the observed convex hull is not a global certificate.
- **Selection and uncertainty.** `rsm_anova_hierarchical()` uses raw p-values with no FDR or multiplicity correction; its standard errors, R² and optima do not include selection uncertainty. R² on means is descriptive of treatment means, not a predictive R² for individual plots. First-degree models return `optimum = NULL`.
- **Bootstrap and regularized models.** Bootstrap intervals are experimental and marginal (not simultaneous); pilot coverage is below nominal in several settings. Regularized metamodels and neural networks are exploratory predictive alternatives and may have rank-deficient folds or non-converged fits.
- **Agronomic use.** Simulated data and the bundled hierarchical ANOVA example illustrate methods; they are not fertilizer or management recommendations. Confirm optima in independent experiments and report the selection procedure, region and limitations. Read `inst/LIMITATIONS.md` before applied use.

---

## Authors and citation

- **Walter Esfrain Pereira** — author, maintainer, copyright holder (ORCID `0000-0003-1085-0191`)
- **Magali Haidee Pereira Martinez** — author (ORCID `0009-0009-5419-959X`)

```r
citation("rsmFlow")
```

## License

MIT © Walter Esfrain Pereira and Magali Haidee Pereira Martinez. See `LICENSE`.
