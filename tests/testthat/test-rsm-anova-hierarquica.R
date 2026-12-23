# Regression and guardrail tests for rsm_anova_hierarchical()
# Reference values come from the bundled hierarchical ANOVA example (see
# inst/extdata/rsmFlow_exemplo_anova_hierarquica.csv).

exemplo_data <- function() {
  utils::read.csv(system.file("extdata", "rsmFlow_exemplo_anova_hierarquica.csv",
                              package = "rsmFlow"),
                  stringsAsFactors = FALSE)
}

test_that("MS_Total_g: RSM, R2 on means, partial ANOVA and hull optimum", {
  dat <- exemplo_data()
  fit <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                alpha = 0.10, goal = "max",
                                reference = c(GB = 0, CE = 0.40))
  expect_s3_class(fit, "rsmFlow_anova")
  expect_identical(fit$factor_scope, "rsm")
  expect_identical(fit$terms, c(".u", ".v", "I(.v^2)"))
  expect_identical(fit$terms_natural, c(".x1c", ".x2c", "I(.x2c^2)"))
  expect_identical(fit$terms_labels,
                   c("GB (linear)", "CE (linear)", "CE (quadrático)"))
  expect_true(fit$has_quadratic)
  expect_identical(fit$model_degree, 2L)
  expect_identical(fit$n, 40L)
  expect_identical(fit$n_blocks, 4L)
  expect_identical(fit$n_terms, 3L)
  expect_equal(fit$alpha, 0.10)
  expect_equal(unname(fit$center), c(5.27, 2.70))
  expect_equal(unname(fit$scale), c(5.27, 2.30))
  expect_equal(unname(fit$reference), c(0, 0.40))

  # R2 on the ten treatment means (not on plots)
  expect_equal(fit$r2_means$value, 0.809320905956706, tolerance = 1e-10)
  expect_equal(fit$r2_means$adj, 0.713981358935059, tolerance = 1e-10)
  expect_equal(fit$r2_means$p_model, 0.0217823590690232, tolerance = 1e-10)
  expect_identical(fit$r2_means$n_means, 10L)
  expect_identical(fit$r2_means$k, 3L)
  expect_equal(fit$lof_final[["p"]], 0.841240773910057, tolerance = 1e-10)
  expect_equal(fit$lof_final[["df1"]], 6, tolerance = 1e-12)
  expect_equal(fit$cv_pct, 9.95552210896719, tolerance = 1e-10)

  # Partial (type III) ANOVA uses pure error MSE and 27 residual df
  an <- fit$anova
  expect_identical(an$fonte,
                   c("Bloco", "Tratamento (9 GL)", "GB (linear)", "CE (linear)",
                     "GB (quadrático)", "CE (quadrático)", "GB x CE (LxL)",
                     "Falta de ajuste", "Residuo", "Total"))
  expect_identical(an$gl, c(3L, 9L, 1L, 1L, 1L, 1L, 1L, 4L, 27L, 39L))
  expect_equal(an$sq[an$fonte == "GB (linear)"], 4.267681251, tolerance = 1e-8)
  expect_equal(an$sq[an$fonte == "CE (quadrático)"], 4.123229135, tolerance = 1e-8)
  expect_equal(an$p[an$fonte == "GB (linear)"], 0.040214711, tolerance = 1e-8)
  expect_equal(an$p[an$fonte == "CE (quadrático)"], 0.043478082, tolerance = 1e-8)
  expect_equal(an$p[an$fonte == "Falta de ajuste"], 0.833598653, tolerance = 1e-8)
  expect_equal(an$cv_pct, rep(fit$cv_pct, nrow(an)))

  # Sequential partition adds up to the treatment SS when lack of fit is included
  seq <- fit$anova_sequential
  lof_seq <- seq$sq[seq$fonte == "Falta de ajuste"]
  expect_equal(sum(seq$sq[3:7]) + lof_seq,
               an$sq[an$fonte == "Tratamento (9 GL)"], tolerance = 1e-9)
  expect_false(isTRUE(all.equal(sum(seq$sq[3:7]),
                                an$sq[an$fonte == "Tratamento (9 GL)"])))

  # Hierarchical backward selection log and hierarchy (CE linear kept as parent)
  expect_identical(fit$selection_log$removido[1:2], c(NA_character_, NA_character_))
  expect_equal(fit$selection_log$p_parcial[fit$selection_log$candidato == "GB x CE (LxL)"],
               0.82712877, tolerance = 1e-6)
  expect_true(any(fit$selection_log$removido == "sim", na.rm = TRUE))
  expect_equal(fit$coefficients$p[fit$coefficients$termo == ".x2c"],
               0.1921865185, tolerance = 1e-8)
  expect_true(fit$coefficients$sigla[fit$coefficients$termo == ".x2c"] == "ns")

  # Equation in original GB and CE units, anchored at T10 (not CE - 0.40)
  expect_true(grepl("^ŷ = ", fit$equation))
  expect_true(grepl("GB", fit$equation))
  expect_true(grepl("CE²", fit$equation))
  expect_false(grepl("\\(CE", fit$equation))
  expect_true(grepl("<sup>", fit$equation_html, fixed = TRUE))
  raw_lm <- stats::lm(MS_Total_g ~ Bloco + GB + CE + I(CE^2), data = dat)
  rb <- stats::coef(raw_lm)
  raw_lm_sum <- stats::lm(MS_Total_g ~ Bloco + GB + CE + I(CE^2), data = dat,
                          contrasts = list(Bloco = "contr.sum"))
  rbs <- stats::coef(raw_lm_sum)
  eqcf <- fit$equation_coefficients
  expect_equal(eqcf$estimativa[eqcf$termo_interno == "(Intercept)"],
               unname(rbs["(Intercept)"]), tolerance = 1e-10)
  expect_equal(eqcf$estimativa[eqcf$termo_interno == ".f1"], unname(rb["GB"]), tolerance = 1e-10)
  expect_equal(eqcf$estimativa[eqcf$termo_interno == ".f2"], unname(rb["CE"]), tolerance = 1e-10)
  expect_equal(eqcf$estimativa[eqcf$termo_interno == "I(.f2^2)"], unname(rb["I(CE^2)"]),
               tolerance = 1e-10)
  expect_true(all(c("**", "*", "▲", "ns") %in% c(fit$coefficients$sigla,
                                                  fit$equation_coefficients$sigla,
                                                  fit$anova$sigla)))

  # Constrained optima: GA + hull edge refinement, maximum on CE boundary
  expect_identical(fit$optimum$optimizer,
                   "GA real-coded (hull-projected) + edge refinement")
  expect_identical(fit$optimum$optimizer_seed, 2026L)
  expect_equal(unname(fit$optimum$maximum$f1), 0, tolerance = 1e-4)
  expect_equal(unname(fit$optimum$maximum$f2), 2.004792832357, tolerance = 1e-4)
  expect_equal(unname(fit$optimum$maximum$predicted), 10.440084737349, tolerance = 1e-4)
  expect_identical(fit$optimum$maximum$local, "fronteira")
  expect_equal(unname(fit$optimum$minimum$f1), 5.27, tolerance = 1e-4)
  expect_equal(unname(fit$optimum$minimum$f2), 5.00, tolerance = 1e-4)
  expect_equal(unname(fit$optimum$minimum$predicted), 8.687859784975, tolerance = 1e-4)
  expect_equal(unname(fit$optimum$adopted$predicted), 10.440084737349, tolerance = 1e-4)
  expect_identical(names(fit$optimum$stationary$point), "CE")
  expect_equal(unname(fit$optimum$stationary$CE), 2.004792856347, tolerance = 1e-4)
  expect_true(grepl("maximo condicional em CE", fit$optimum$stationary$nature))
  expect_equal(nrow(fit$optimum$grid), 31385L)
  expect_true(all(c("f1", "f2", "pred") %in% names(fit$optimum$grid)))
})

test_that("Altura_m and Mn_mg_kg: single-factor regressions, no optima for linear models", {
  dat <- exemplo_data()
  fa <- rsm_anova_hierarchical(dat, "Altura_m", c("GB", "CE"), "Bloco",
                               alpha = 0.10, goal = "max",
                               reference = c(GB = 0, CE = 0.40))
  fm <- rsm_anova_hierarchical(dat, "Mn_mg_kg", c("GB", "CE"), "Bloco",
                               alpha = 0.10, goal = "none",
                               reference = c(GB = 0, CE = 0.40))

  expect_identical(fa$factor_scope, "factor2")
  expect_identical(fa$terms, ".v")
  expect_false(fa$has_quadratic)
  expect_identical(fa$model_degree, 1L)
  expect_equal(fa$r2_means$value, 0.974241212070747, tolerance = 1e-10)
  expect_equal(fa$r2_means$p_model, 0.00243789923674606, tolerance = 1e-10)
  expect_equal(fa$r2_means$adj, 0.965654949427663, tolerance = 1e-8)
  expect_identical(fa$r2_means$n_means, 5L)
  expect_equal(fa$lof_final[["p"]], 0.896169290508, tolerance = 1e-8)
  expect_null(fa$optimum)
  expect_true(fa$equation_coefficients$eq_termo[
    fa$equation_coefficients$termo_interno == ".f2"])

  expect_identical(fm$factor_scope, "factor1")
  expect_identical(fm$terms, ".u")
  expect_false(fm$has_quadratic)
  expect_identical(fm$n, 30L)
  expect_identical(fm$n_blocks, 3L)
  expect_equal(fm$r2_means$value, 0.452600725308697, tolerance = 1e-10)
  expect_equal(fm$r2_means$p_model, 0.0297194205057618, tolerance = 1e-10)
  expect_equal(fm$lof_final[["p"]], 0.603266282971, tolerance = 1e-8)
  expect_null(fm$optimum)
  expect_equal(fm$anova$gl[fm$anova$fonte == "Bloco"], 2L)
  expect_equal(fm$anova$gl[fm$anova$fonte == "Residuo"], 18L)

  # Parsing, help topic and examples data ship with the package
  expect_true(nzchar(system.file("extdata", "rsmFlow_exemplo_anova_hierarquica.csv",
                                 package = "rsmFlow")))
  expect_true(length(utils::help("rsm_anova_hierarchical", package = "rsmFlow")) > 0L)
})

test_that("alpha is a formal, validated and effective selection argument", {
  dat <- exemplo_data()
  f05 <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                alpha = 0.05, goal = "max")
  expect_identical(f05$alpha, 0.05)
  expect_identical(f05$factor_scope, "factor2")
  expect_identical(f05$terms, ".v")
  expect_equal(f05$r2_means$value, 0.675191714967632, tolerance = 1e-10)
  expect_equal(f05$r2_means$p_model, 0.0391894888318189, tolerance = 1e-10)

  f001 <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                 alpha = 0.01)
  expect_identical(f001$factor_scope, "none")
  expect_length(f001$terms, 0L)
  expect_null(f001$r2_means)
  expect_null(f001$optimum)
  expect_identical(f001$equation, "—")

  for (bad in list(0, 1, -0.1, 1.2, NA_real_, "0.10", c(0.10, 0.05))) {
    expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                        alpha = bad),
                 "alpha")
  }
})

test_that("goal controls the adopted optimum while both extremes are always reported", {
  dat <- exemplo_data()
  fmax <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                 goal = "max", reference = c(GB = 0, CE = 0.40))
  fmin <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                 goal = "min", reference = c(GB = 0, CE = 0.40))
  fnone <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                  goal = "none", reference = c(GB = 0, CE = 0.40))
  expect_identical(fmax$optimum$goal, "max")
  expect_identical(fmin$optimum$goal, "min")
  expect_identical(fnone$optimum$goal, "none")
  expect_equal(unname(fmax$optimum$adopted$predicted), 10.440084737349, tolerance = 1e-4)
  expect_equal(unname(fmin$optimum$adopted$predicted), 8.687859784975, tolerance = 1e-4)
  expect_null(fnone$optimum$adopted)
  expect_equal(unname(fnone$optimum$maximum$predicted), 10.440084737349, tolerance = 1e-4)
  expect_equal(unname(fnone$optimum$minimum$predicted), 8.687859784975, tolerance = 1e-4)
  expect_equal(unname(fmax$optimum$minimum$predicted), 8.687859784975, tolerance = 1e-4)
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      goal = "maximum"))
})

test_that("univariate quadratic selection returns stationary maximum inside the range", {
  set.seed(20261222)
  d <- expand.grid(N = c(0, 25, 50, 75, 100), P = c(0, 12.5, 25, 37.5, 50),
                   block = factor(c("B1", "B2", "B3", "B4")))
  d$yield <- 30 - 0.004 * (d$N - 70)^2 +
    c(B1 = -0.4, B2 = 0, B3 = 0.2, B4 = 0.3)[as.character(d$block)] +
    stats::rnorm(nrow(d), 0, 0.05)
  fit <- rsm_anova_hierarchical(d, "yield", c("N", "P"), "block",
                                alpha = 0.10, goal = "max",
                                reference = c(N = 0, P = 0))
  expect_identical(fit$factor_scope, "factor1")
  expect_identical(fit$terms, c(".u", "I(.u^2)"))
  expect_true(fit$has_quadratic)
  expect_identical(fit$model_degree, 2L)
  expect_equal(fit$r2_means$value, 1, tolerance = 1e-6)
  expect_identical(fit$r2_means$n_means, 5L)
  expect_equal(unname(fit$optimum$stationary$GB), 70, tolerance = 0.1)
  expect_equal(unname(fit$optimum$stationary$point), 70, tolerance = 0.1)
  expect_identical(names(fit$optimum$stationary$point), "GB")
  expect_identical(fit$optimum$stationary$nature, "maximo")
  expect_true(fit$optimum$stationary$inside)
  expect_equal(unname(fit$optimum$maximum$f1), 70, tolerance = 0.1)
  expect_true(is.na(fit$optimum$maximum$f2))
  expect_identical(fit$optimum$maximum$local, "interior")
  expect_equal(unname(fit$optimum$minimum$f1), 0, tolerance = 1e-6)
  expect_identical(fit$optimum$minimum$local, "fronteira")
  expect_identical(nrow(fit$optimum$curve), 1005L)
})

test_that("decimal.mark and explicit coding arguments behave as documented", {
  dat <- exemplo_data()
  f_en <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                 alpha = 0.10, goal = "max",
                                 reference = c(GB = 0, CE = 0.40),
                                 decimal.mark = ".")
  expect_true(grepl("ŷ = 9\\.856", f_en$equation))
  expect_false(grepl("0,", f_en$equation))
  expect_identical(f_en$decimal.mark, ".")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      decimal.mark = ";"))

  # Supplying the same center/scale explicitly reproduces the default fit
  f_def <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                  alpha = 0.10, goal = "max",
                                  reference = c(GB = 0, CE = 0.40))
  f_cen <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                  alpha = 0.10, goal = "max",
                                  reference = c(GB = 0, CE = 0.40),
                                  center = c(GB = 5.27, CE = 2.70),
                                  scale = c(GB = 5.27, CE = 2.30))
  expect_equal(f_cen$anova$sq, f_def$anova$sq, tolerance = 1e-10)
  expect_identical(f_cen$terms, f_def$terms)

  # Positive rescaling of the coding variables does not change partial SS
  f_scl <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                  alpha = 0.10, goal = "max",
                                  reference = c(GB = 0, CE = 0.40),
                                  scale = c(GB = 1, CE = 1))
  expect_equal(f_scl$anova$sq, f_def$anova$sq, tolerance = 1e-8)
  expect_identical(f_scl$terms, f_def$terms)

  # Code must not depend on the global contrasts option
  old <- options(contrasts = c("contr.treatment", "contr.poly"))
  on.exit(options(old), add = TRUE)
  f_opt <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                  alpha = 0.10, goal = "max",
                                  reference = c(GB = 0, CE = 0.40))
  expect_equal(f_opt$anova$sq, f_def$anova$sq, tolerance = 1e-10)
  expect_identical(f_opt$terms, f_def$terms)
})

test_that("domain='box' is a different, explicitly requested optimization domain", {
  dat <- exemplo_data()
  f_hull <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                   goal = "max", reference = c(GB = 0, CE = 0.40),
                                   domain = "hull")
  f_box <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                  goal = "max", reference = c(GB = 0, CE = 0.40),
                                  domain = "box")
  expect_true(all(f_box$optimum$maximum$f1 >= min(dat$GB) - 1e-6,
                  f_box$optimum$maximum$f1 <= max(dat$GB) + 1e-6,
                  f_box$optimum$maximum$f2 >= min(dat$CE) - 1e-6,
                  f_box$optimum$maximum$f2 <= max(dat$CE) + 1e-6))
  expect_true(is.finite(f_box$optimum$maximum$predicted))
  expect_true(is.finite(f_hull$optimum$maximum$predicted))
  expect_equal(f_box$optimum$maximum$predicted, 10.440084737349, tolerance = 1e-3)
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      domain = "sphere"))
})

test_that("guardrails reject invalid data and arguments with clear errors", {
  dat <- exemplo_data()
  expect_error(rsm_anova_hierarchical(as.list(dat), "MS_Total_g", c("GB", "CE"), "Bloco"),
               "data.frame")
  expect_error(rsm_anova_hierarchical(dat, "missing", c("GB", "CE"), "Bloco"),
               "response")
  expect_error(rsm_anova_hierarchical(dat, "Bloco", c("GB", "CE"), "Bloco"),
               "numerica")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE", "Tratamento"), "Bloco"),
               "dois fatores")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "missing"),
               "block")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "Tratamento"), "Bloco"),
               "numericas")

  # No pure error: two blocks but every treatment appears only once
  d1 <- dat[dat$Bloco == "B1", ]
  d1$Bloco <- rep(c("B1", "B2"), each = 5)
  expect_error(rsm_anova_hierarchical(d1, "MS_Total_g", c("GB", "CE"), "Bloco"),
               "duas repeticoes")
  # One block only is rejected before any pure-error computation
  d2 <- dat[dat$Bloco == "B1", ]
  expect_error(rsm_anova_hierarchical(d2, "MS_Total_g", c("GB", "CE"), "Bloco"),
               "dois blocos")
  # Three blocks for a nutrient response yields 18 residual df and 2 block df
  fm <- rsm_anova_hierarchical(dat, "Mn_mg_kg", c("GB", "CE"), "Bloco")
  expect_identical(fm$n, 30L)
  expect_identical(fm$n_blocks, 3L)

  # Invalid reference / center / scale vectors
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      reference = c(GB = 0)),
               "reference")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      reference = c(GB = 0, XX = 0.4)),
               "reference")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      center = c(GB = 1, CE = 2, XX = 3)),
               "center")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      scale = c(GB = 1, CE = -2)),
               "scale")
  expect_error(rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                      grid_n = 10),
               "grid_n")

  # Fewer than three levels cannot support quadratic terms
  d3 <- dat[dat$GB %in% sort(unique(dat$GB))[1:2], ]
  expect_error(rsm_anova_hierarchical(d3, "MS_Total_g", c("GB", "CE"), "Bloco"),
               "tres niveis")
  # Missing values in the response are removed only on used columns
  d4 <- dat
  d4$MS_Total_g[1] <- NA
  f4 <- rsm_anova_hierarchical(d4, "MS_Total_g", c("GB", "CE"), "Bloco")
  expect_identical(f4$n, 39L)
})

test_that("print method summarises the fitted object and returns it invisibly", {
  dat <- exemplo_data()
  fit <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                alpha = 0.10, goal = "max",
                                reference = c(GB = 0, CE = 0.40))
  out <- capture.output(res <- print(fit))
  expect_identical(res, fit)
  expect_true(any(grepl("ANOVA hierarquica", out)))
  expect_true(any(grepl("Equacao:", out)))
  expect_true(any(grepl("R2 nas medias", out)))
  expect_true(any(grepl("Maximo previsto", out)))
  expect_true(any(grepl("Otimo adotado", out)))

  f_none <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
                                   alpha = 0.01)
  out_none <- capture.output(print(f_none))
  expect_true(any(grepl("nenhum", out_none)))
  expect_false(any(grepl("R2 nas medias", out_none)))
})
