# Generate the figures and tables used in the README.
# Run from the repository root (after installing rsmFlow with its Suggests):
#   Rscript scripts/README_figures.R
# Optional environment variables:
#   README_LIB     extra library path containing rsmFlow and dependencies
#   README_FIG_DIR output directory (default: man/figures/readme)
#   README_TAB_DIR output directory for CSV/Markdown tables (default: man/figures/readme/tables)

lib <- Sys.getenv("README_LIB")
if (nzchar(lib)) {
  .libPaths(c(strsplit(lib, .Platform$path.sep, fixed = TRUE)[[1]], .libPaths()))
}
out_dir <- Sys.getenv("README_FIG_DIR", "man/figures/readme")
tab_dir <- Sys.getenv("README_TAB_DIR", file.path(out_dir, "tables"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({
  library(rsmFlow)
  library(ggplot2)
})

save_png <- function(plot, file, width = 9.5, height = 5.6) {
  suppressMessages(ggsave(file.path(out_dir, file), plot, width = width, height = height,
                          dpi = 180, bg = "white"))
}
save_table <- function(x, stem, digits = 4) {
  write.csv(x, file.path(tab_dir, paste0(stem, ".csv")), row.names = FALSE)
  writeLines(knitr::kable(x, format = "pipe", digits = digits),
             file.path(tab_dir, paste0(stem, ".md")))
  cat("\n--- ", stem, " ---\n", sep = "")
  print(x, row.names = FALSE, digits = digits)
}
theme_readme <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(plot.title = element_text(face = "bold", size = base_size + 1),
          plot.caption = element_text(size = base_size - 3, hjust = 0),
          legend.position = "right")
}

# ============================================================================
# Example 1. Design information: circumscribed CCD vs Box-Behnken (3 factors)
# ============================================================================
factors1 <- c("N", "P", "K")
designs1 <- list(
  CCD = rsm_classical_design(factors1, "ccc", n0 = 6),
  BBD = rsm_classical_design(factors1, "bbd", n0 = 6)
)
crit1 <- rsm_design_criteria(designs1, factors1, region = "sphere",
                             radius = sqrt(3), samples = 4000, seed = 2026)
disp1 <- rsm_design_dispersion(designs1, factors1, region = "sphere",
                               radius = sqrt(3), samples = 1200,
                               directions = 300, seed = 2026)
tab1 <- data.frame(
  Design = crit1$summary$design,
  Runs = crit1$summary$runs,
  `D-loss` = round(crit1$summary$D_loss, 3),
  `A-loss` = round(crit1$summary$A_loss, 2),
  `E-loss` = round(crit1$summary$E_loss, 2),
  `I-loss` = round(crit1$summary$I_loss, 2),
  `G-efficiency (%)` = round(crit1$summary$G_efficiency_upper_bound, 1),
  `Rotatable` = ifelse(crit1$summary$rotatable_numeric, "Yes", "No"),
  check.names = FALSE
)
save_table(tab1, "table1_design_criteria", digits = 4)

p1 <- rsm_plot_design_dispersion(disp1, kind = "FDS", language = "en") +
  labs(title = "Fraction of design space: CCD vs Box-Behnken",
       caption = "Shared spherical region (radius sqrt(3)); lower scaled prediction variance is better.") +
  theme_readme()
save_png(p1, "fig01-design-fds.png")

# ============================================================================
# Example 2. Quadratic RSM in natural units: fit, ANOVA, canonical, optimum
# ============================================================================
set.seed(2026)
d2 <- rsm_classical_design(c("N", "K"), "ccc", n0 = 5, randomize = TRUE, seed = 2026)
d2$N <- 90 + 60 * d2$N
d2$K <- 60 + 40 * d2$K
nc2 <- (d2$N - 90) / 60
kc2 <- (d2$K - 60) / 40
d2$yield <- 7.5 + 1.1 * nc2 + 0.6 * kc2 - 0.85 * nc2^2 - 0.65 * kc2^2 -
  0.25 * nc2 * kc2 + rnorm(nrow(d2), 0, 0.18)
fit2 <- rsm_fit(d2, "yield", c("N", "K"), order = 2)
opt2 <- rsm_optimize(fit2, goal = "max")
can2 <- rsm_canonical(fit2)
sm2 <- summary(fit2$model)
a2 <- anova(fit2$model)
tab2 <- data.frame(
  Term = trimws(rownames(a2)),
  Df = a2$Df,
  `Sum Sq` = round(a2$`Sum Sq`, 4),
  `Mean Sq` = round(a2$`Mean Sq`, 4),
  `F value` = round(a2$`F value`, 2),
  `p value` = signif(a2$`Pr(>F)`, 4),
  check.names = FALSE
)
tab2$Term[tab2$Term == "Residuals"] <- "Residuals"
save_table(tab2, "table2_rsm_anova", digits = 4)
cat(sprintf("\nExample 2: R2=%.4f R2adj=%.4f RMSE=%.4f optimum N=%.2f K=%.2f predicted=%.3f nature=%s inside=%s\n",
            sm2$r.squared, sm2$adj.r.squared, sm2$sigma,
            opt2$solution["N"], opt2$solution["K"], opt2$predicted,
            can2$nature, can2$inside_region))

p2 <- suppressWarnings(rsm_plot(fit2, type = "contour", optimum = opt2)) +
  labs(title = "Quadratic response surface for yield",
       x = "Nitrogen, N (kg ha⁻¹)", y = "Potassium, K (kg ha⁻¹)",
       caption = "Black points: 13 CCD runs; cross: constrained maximum inside the experimental region.") +
  theme_readme()
save_png(p2, "fig02-rsm-contour.png")

# ============================================================================
# Example 3. Nonlinear Mitscherlich response surface
# ============================================================================
set.seed(2026)
d3 <- expand.grid(N = seq(0, 180, length.out = 6), K = seq(0, 120, length.out = 6))
d3$yield <- 9.5 * (1 - exp(-0.018 * d3$N)) * (1 - exp(-0.025 * d3$K)) +
  rnorm(nrow(d3), 0, 0.08)
fit3 <- rsm_nonlinear_fit(
  d3, "yield", c("N", "K"), model = "mitscherlich2_product",
  start = c(A = 9.5, k1 = 0.018, k2 = 0.025), engine = "nlsLM"
)
opt3 <- rsm_optimize(fit3, goal = "max", method = "L-BFGS-B",
                     bounds = list(lower = c(N = 0, K = 0),
                                   upper = c(N = 180, K = 120)))
diag3 <- rsm_nonlinear_diagnostics(fit3)
cf3 <- coef(summary(fit3$model))
tab3 <- data.frame(
  Parameter = rownames(cf3),
  Estimate = round(cf3[, 1], 5),
  `Std. Error` = round(cf3[, 2], 5),
  `t value` = round(cf3[, 3], 2),
  `p value` = signif(cf3[, 4], 4),
  check.names = FALSE
)
save_table(tab3, "table3_nonlinear_parameters", digits = 4)
cat(sprintf("\nExample 3: converged=%s RMSE=%.4f AIC=%.2f optimum N=%.1f K=%.1f predicted=%.3f\n",
            diag3$converged, diag3$RMSE, diag3$AIC,
            opt3$solution["N"], opt3$solution["K"], opt3$predicted))

grid3 <- expand.grid(N = seq(0, 180, length.out = 90), K = seq(0, 120, length.out = 90))
grid3$predicted <- as.numeric(predict(fit3, newdata = grid3))
max3 <- data.frame(N = unname(opt3$solution["N"]), K = unname(opt3$solution["K"]))
p3 <- ggplot(grid3, aes(N, K, fill = predicted)) +
  geom_tile() +
  geom_contour(data = grid3, aes(x = N, y = K, z = predicted),
               inherit.aes = FALSE, colour = "white", linewidth = 0.25, bins = 8) +
  geom_point(data = d3, aes(N, K), inherit.aes = FALSE, colour = "black", size = 1.1) +
  geom_point(data = max3, aes(N, K), inherit.aes = FALSE, colour = "#d7191c",
             shape = 4, size = 4.5, stroke = 1.3) +
  scale_fill_viridis_c(option = "D", name = "Yield (t ha⁻¹)") +
  labs(x = "Nitrogen, N (kg ha⁻¹)", y = "Potassium, K (kg ha⁻¹)",
       title = "Fitted Mitscherlich response surface",
       caption = "Black dots: 36 simulated plots; cross: box-constrained maximum at N = 180, K = 120 kg ha⁻¹.") +
  theme_readme()
save_png(p3, "fig03-nonlinear-surface.png")

# ============================================================================
# Example 4. Two responses: desirability and sampled Pareto solutions
# ============================================================================
set.seed(2026)
d4 <- rsm_classical_design(c("N", "K"), "ccc", n0 = 5, randomize = TRUE, seed = 2026)
d4$N <- 90 + 60 * d4$N
d4$K <- 60 + 40 * d4$K
nc4 <- (d4$N - 90) / 60
kc4 <- (d4$K - 60) / 40
d4$yield <- 7.5 + 1.1 * nc4 + 0.6 * kc4 - 0.85 * nc4^2 - 0.65 * kc4^2 -
  0.25 * nc4 * kc4 + rnorm(nrow(d4), 0, 0.18)
d4$quality <- 8.2 - 0.6 * nc4 + 0.9 * kc4 - 0.45 * nc4^2 - 0.7 * kc4^2 +
  0.15 * nc4 * kc4 + rnorm(nrow(d4), 0, 0.15)
m4 <- rsm_fit_many(d4, c("yield", "quality"), c("N", "K"), coding = "auto",
                   select = FALSE, sample_policy = "common")
s4 <- rsm_multi_compare(
  m4, goals = c(yield = "max", quality = "max"),
  limits = list(yield = list(low = 6, high = 10),
                quality = list(low = 6, high = 9)),
  grid_n = 15, region = "hull"
)
sol <- s4$solutions
idx <- match(sol$candidate, s4$candidates$candidate)
tab4 <- data.frame(
  Rule = sol$method,
  Candidate = sol$candidate,
  N = round(s4$original[idx, "N"], 1),
  K = round(s4$original[idx, "K"], 1),
  Yield = round(s4$predictions[idx, "yield"], 2),
  Quality = round(s4$predictions[idx, "quality"], 2),
  Desirability = round(s4$candidates$desirability[idx], 3),
  Feasible = s4$candidates$feasible[idx],
  check.names = FALSE
)
save_table(tab4, "table4_multiresponse", digits = 3)
cat(sprintf("\nExample 4: candidates=%d feasible=%d pareto=%d\n",
            nrow(s4$candidates), sum(s4$candidates$feasible), length(s4$pareto)))

p4a <- suppressWarnings(rsm_plot_multiobjective(s4, kind = "pareto", language = "en")) +
  labs(title = "Sampled Pareto front: yield vs quality",
       caption = "Grey: feasible candidates; blue: sampled Pareto-efficient set; symbols: four decision rules.") +
  theme_readme()
save_png(p4a, "fig04a-pareto.png")

p4b <- suppressWarnings(rsm_plot_multiobjective(s4, kind = "desirability", language = "en")) +
  labs(title = "Global desirability over the experimental region",
       caption = "Coloured points: feasible candidates; symbols: preferred candidates under each rule.") +
  theme_readme()
save_png(p4b, "fig04b-desirability.png")

# ============================================================================
# Example 5. Hierarchical ANOVA, reduced RSM and single-factor regressions
# ============================================================================
dat5 <- read.csv(system.file("extdata", "rsmFlow_exemplo_anova_hierarquica.csv", package = "rsmFlow"),
                 stringsAsFactors = FALSE)
fit5 <- rsm_anova_hierarchical(dat5, "MS_Total_g", c("GB", "CE"), "Bloco",
                               alpha = 0.10, goal = "max",
                               reference = c(GB = 0, CE = 0.40),
                               decimal.mark = ".")
alt5 <- rsm_anova_hierarchical(dat5, "Altura_m", c("GB", "CE"), "Bloco",
                               alpha = 0.10, goal = "max",
                               reference = c(GB = 0, CE = 0.40),
                               decimal.mark = ".")
mn5 <- rsm_anova_hierarchical(dat5, "Mn_mg_kg", c("GB", "CE"), "Bloco",
                              alpha = 0.10, goal = "none",
                              reference = c(GB = 0, CE = 0.40),
                              decimal.mark = ".")

a5 <- fit5$anova
src_en <- c(
  "Bloco" = "Block", "Tratamento (9 GL)" = "Treatment",
  "GB (linear)" = "GB linear", "CE (linear)" = "CE linear",
  "GB (quadrático)" = "GB quadratic", "CE (quadrático)" = "CE quadratic",
  "GB x CE (LxL)" = "GB x CE", "Falta de ajuste" = "Lack of fit",
  "Residuo" = "Residual", "Total" = "Total"
)
tab5 <- data.frame(
  Source = unname(src_en[a5$fonte]),
  df = a5$gl,
  SS = round(a5$sq, 4),
  MS = round(a5$qm, 4),
  F = round(a5$F, 3),
  p = signif(a5$p, 4),
  Sig. = a5$sigla,
  check.names = FALSE
)
save_table(tab5, "table5_hierarchical_anova", digits = 4)

sumrow <- function(f, label, scope) {
  data.frame(
    Response = label,
    Scope = scope,
    Terms = paste(f$terms_labels, collapse = " + "),
    `R2 means (%)` = round(100 * f$r2_means$value, 1),
    `p model` = signif(f$r2_means$p_model, 3),
    `LoF p` = signif(f$lof_final[["p"]], 3),
    `CV (%)` = round(f$cv_pct, 1),
    check.names = FALSE
  )
}
tab6 <- rbind(
  sumrow(fit5, "MS_Total_g", "RSM (2 factors)"),
  sumrow(alt5, "Altura_m", "Single factor (CE)"),
  sumrow(mn5, "Mn_mg_kg", "Single factor (GB)")
)
save_table(tab6, "table6_hierarchical_models", digits = 3)

# alpha sensitivity table
alpha_tab <- do.call(rbind, lapply(c(0.01, 0.05, 0.10), function(a) {
  row <- data.frame(alpha = a)
  for (y in c("MS_Total_g", "Altura_m", "Mn_mg_kg")) {
    f <- rsm_anova_hierarchical(dat5, y, c("GB", "CE"), "Bloco", alpha = a,
                                goal = "none", reference = c(GB = 0, CE = 0.40))
    row[[y]] <- if (length(f$terms_labels)) paste(f$terms_labels, collapse = " + ") else "none"
  }
  row
}))
save_table(alpha_tab, "table7_hierarchical_alpha", digits = 3)

cat("\nExample 5 summaries:\n")
print(tab6, row.names = FALSE)
cat("\nExample 5 optimum:\n")
print(fit5$optimum$maximum)
cat("\nExample 5 alpha sensitivity:\n")
print(alpha_tab, row.names = FALSE)

# Figure 5: constrained RSM contour
grid5 <- fit5$optimum$grid
obs5 <- fit5$means
max5 <- as.data.frame(fit5$optimum$maximum)
p5 <- ggplot(grid5, aes(f1, f2, fill = pred)) +
  geom_tile(width = diff(range(grid5$f1)) / 200 * 1.02,
            height = diff(range(grid5$f2)) / 200 * 1.02) +
  geom_point(data = obs5, aes(.f1, .f2), inherit.aes = FALSE,
             colour = "black", size = 2.4) +
  geom_point(data = max5, aes(f1, f2), inherit.aes = FALSE,
             colour = "#cb181d", shape = 4, size = 4.5, stroke = 1.3) +
  annotate("label", x = 0.15, y = 5.55, hjust = 0, vjust = 1,
           label = paste0(fit5$equation, "\n",
                          sprintf("R\u00b2 = %.1f%%", 100 * fit5$r2_means$value)),
           size = 3.0, lineheight = 0.95, fill = "white") +
  coord_cartesian(ylim = c(0.4, 5.6)) +
  scale_fill_gradient(low = "#f7fbff", high = "#08519c") +
  labs(x = "GB (mL L⁻¹)", y = "CE (dS m⁻¹)", fill = "Predicted MS (g)") +
  theme_minimal(base_size = 11)
save_png(p5, "fig05-hierarchical-rsm.png", width = 9, height = 5.7)

# Figure 6: single-factor regressions (Altura_m on CE; Mn_mg_kg on GB)
ce_means <- alt5$means
ce_coef <- alt5$equation_coefficients
ce_line <- data.frame(CE = seq(min(dat5$CE), max(dat5$CE), length.out = 200))
ce_line$predicted <- ce_coef$estimativa[ce_coef$termo_interno == "(Intercept)"] +
  ce_coef$estimativa[ce_coef$termo_interno == ".f2"] * ce_line$CE
p6 <- ggplot(ce_line, aes(CE, predicted)) +
  geom_line(colour = "#08519c", linewidth = 1.1) +
  geom_point(data = ce_means, aes(.f2, .y), inherit.aes = FALSE, size = 2.6) +
  annotate("label", x = 4.95, y = 1.123, hjust = 1, vjust = 1,
           label = paste0(alt5$equation, "\n",
                          sprintf("R\u00b2 = %.1f%%", 100 * alt5$r2_means$value)),
           size = 3.0, lineheight = 0.95, fill = "white") +
  coord_cartesian(ylim = c(1.005, 1.125)) +
  scale_y_continuous(breaks = seq(1.025, 1.10, by = 0.025)) +
  labs(x = "CE (dS m⁻¹)", y = "Plant height (m)") +
  theme_minimal(base_size = 11)
save_png(p6, "fig06-hierarchical-altura.png", width = 6.4, height = 4.8)

gb_means <- mn5$means
gb_coef <- mn5$equation_coefficients
gb_line <- data.frame(GB = seq(min(dat5$GB, na.rm = TRUE), max(dat5$GB, na.rm = TRUE), length.out = 200))
gb_line$predicted <- gb_coef$estimativa[gb_coef$termo_interno == "(Intercept)"] +
  gb_coef$estimativa[gb_coef$termo_interno == ".f1"] * gb_line$GB
p7 <- ggplot(gb_line, aes(GB, predicted)) +
  geom_line(colour = "#08519c", linewidth = 1.1) +
  geom_point(data = gb_means, aes(.f1, .y), inherit.aes = FALSE, size = 2.6) +
  annotate("label", x = 10.4, y = 187.5, hjust = 1, vjust = 1,
           label = paste0(mn5$equation, "\n",
                          sprintf("R\u00b2 = %.1f%%", 100 * mn5$r2_means$value)),
           size = 3.0, lineheight = 0.95, fill = "white") +
  coord_cartesian(ylim = c(160, 189)) +
  labs(x = "GB (mL L⁻¹)", y = "Foliar Mn (mg kg⁻¹)") +
  theme_minimal(base_size = 11)
save_png(p7, "fig07-hierarchical-mn.png", width = 6.4, height = 4.8)

cat("\nAll README figures and tables written to", normalizePath(out_dir), "\n")
