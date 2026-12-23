# ============================================================================
# rsmFlow_contrib/R/rsm_anova_hierarquica.R
# Proposta de implementacao para o pacote rsmFlow:
#   rsm_anova_hierarchical(): ANOVA em DBC com decomposicao do tratamento
#   (GB linear, CE linear, GB quadratico, CE quadratico, GB x CE e falta de
#   ajuste), selecao hierarquica reversa com alpha, regressao de um fator,
#   R2 nas medias, equacao natural e otimos restritos ao dominio observado.
#
# Requer apenas stats. alpha e argumento formal (default 0.10), sem FDR.
# ============================================================================

utils::globalVariables(c(".y", ".block", ".cell", ".f1", ".f2", ".u", ".v",
                         ".x1c", ".x2c"))

.rsm_stars <- function(p, alpha = 0.10) {
  ifelse(is.na(p), "", ifelse(p < 0.01, "**",
         ifelse(p < 0.05, "*", ifelse(p <= alpha, "\u25b2", "ns"))))
}

.rsm_fmt <- function(x, digits = NULL, decimal.mark = ",") {
  big.mark <- if (identical(decimal.mark, ".")) "," else "."
  vapply(x, function(xi) {
    if (is.na(xi)) return("\u2014")
    if (abs(xi) < 5e-4) xi <- 0
    if (is.null(digits)) {
      ax <- abs(xi)
      d <- if (ax >= 100) 1 else if (ax >= 10) 2 else 3
    } else d <- digits
    formatC(xi, format = "f", digits = d, decimal.mark = decimal.mark, big.mark = big.mark)
  }, character(1))
}

.rsm_pfmt <- function(p, decimal.mark = ",") {
  ifelse(is.na(p), "\u2014", ifelse(p < 0.001, paste0("<0", decimal.mark, "001"),
                              formatC(p, format = "f", digits = 3, decimal.mark = decimal.mark)))
}

.rsm_formula <- function(terms, block = TRUE, response = ".y") {
  rhs <- c(if (block) ".block", terms)
  stats::as.formula(paste(response, "~", if (length(rhs)) paste(rhs, collapse = " + ") else "1"))
}

.rsm_pred_avg_block <- function(fit, newdata) {
  bl <- levels(droplevels(fit$model$.block))
  p <- sapply(bl, function(b) {
    nd <- newdata
    nd$.block <- factor(b, levels = levels(fit$model$.block))
    as.numeric(stats::predict(fit, newdata = nd))
  })
  if (is.null(dim(p))) p <- matrix(p, nrow = nrow(newdata))
  rowMeans(p)
}

.rsm_in_hull <- function(x1, x2, hull, tol = 1e-8) {
  hx <- hull[, 1]; hy <- hull[, 2]; n <- length(hx)
  j <- c(2:n, 1L)
  ex <- hx[j] - hx; ey <- hy[j] - hy
  # Cross products for every point (rows) and hull edge (columns).
  cr <- outer(x2, ex) - outer(x1, ey) + rep(ey * hx - ex * hy, each = length(x1))
  (rowSums(cr >= -tol) == n) | (rowSums(cr <= tol) == n)
}

.rsm_on_hull <- function(x1, x2, hull, tol = 1e-4) {
  hx <- hull[, 1]; hy <- hull[, 2]; n <- length(hx)
  j <- c(2:n, 1L)
  ex <- hx[j] - hx; ey <- hy[j] - hy
  cr <- outer(x2, ex) - outer(x1, ey) + rep(ey * hx - ex * hy, each = length(x1))
  rowSums(abs(cr) <= tol) > 0L
}

# Projeta um ponto (GB, CE) no envoltorio convexo observado. Usado pelo
# algoritmo genetico para garantir que toda avaliacao pertenca ao espaco
# experimental (hull dos tratamentos observados).
.rsm_project_hull <- function(pt, hull) {
  pt <- as.numeric(pt)
  if (.rsm_in_hull(pt[1], pt[2], hull)) return(pt)
  n <- nrow(hull); best_d <- Inf; best_p <- pt
  for (i in seq_len(n)) {
    j <- if (i == n) 1L else i + 1L
    a <- as.numeric(hull[i, ]); b <- as.numeric(hull[j, ])
    ab <- b - a; den <- sum(ab * ab)
    t <- if (den > 0) sum((pt - a) * ab) / den else 0
    t <- max(0, min(1, t))
    q <- a + t * ab
    dd <- sum((pt - q)^2)
    if (dd < best_d) { best_d <- dd; best_p <- q }
  }
  best_p
}

# Algoritmo genetico real-coded (maximizacao) com projecao no envoltorio
# convexo e refinamento local nas arestas/vertices. Base R apenas; semente
# fixa e estado do RNG restaurado. Retorna par (GB, CE), valor e metodo.
.rsm_ga_max <- function(fn, hull, lower, upper, pop_size = 96L, n_iter = 250L,
                        seed = 2026L, p_cross = 0.9, p_mut = 0.35) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  set.seed(seed)
  hull <- as.matrix(hull); D <- ncol(hull)
  nv <- nrow(hull)
  eval_pop <- function(P) {
    if (is.null(dim(P))) P <- matrix(P, nrow = 1)
    as.numeric(fn(P))
  }
  mid <- (hull + hull[c(2:nv, 1L), , drop = FALSE]) / 2
  init <- rbind(hull, mid)
  n_rand <- max(0L, pop_size - nrow(init))
  if (n_rand > 0L) {
    W <- matrix(stats::rexp(n_rand * nv), nrow = n_rand)
    W <- W / rowSums(W)
    init <- rbind(init, W %*% hull)
  }
  pop <- init[seq_len(min(pop_size, nrow(init))), , drop = FALSE]
  pop <- t(apply(pop, 1L, function(z) pmin(pmax(z, lower), upper)))
  pop <- t(apply(pop, 1L, function(z) .rsm_project_hull(z, hull)))
  fit <- eval_pop(pop)
  bi <- which.max(fit); best <- list(par = as.numeric(pop[bi, ]), value = fit[bi])
  n_elite <- min(4L, nrow(pop))
  for (it in seq_len(n_iter)) {
    ord <- order(fit, decreasing = TRUE)
    elite <- pop[ord[seq_len(n_elite)], , drop = FALSE]
    fit_elite <- fit[ord[seq_len(n_elite)]]
    n_off <- nrow(pop) - n_elite
    if (n_off > 0L) {
      par_idx <- t(replicate(n_off, {
        cand <- sample.int(nrow(pop), 3L, replace = FALSE)
        cand[which.max(fit[cand])]
      }))
      off <- pop[par_idx, , drop = FALSE]
      if (n_off >= 2L) for (k in seq(1L, n_off - 1L, by = 2L)) {
        if (stats::runif(1) < p_cross) {
          mask <- stats::runif(D) < 0.5
          tmp <- off[k, mask]; off[k, mask] <- off[k + 1L, mask]; off[k + 1L, mask] <- tmp
        }
      }
      sigma <- (upper - lower) * (0.15 * (1 - (it - 1) / n_iter) + 0.01)
      mut <- matrix(stats::rnorm(length(off)), nrow = n_off) *
        matrix(sigma, nrow = n_off, ncol = D, byrow = TRUE)
      mask <- matrix(stats::runif(length(off)) < p_mut, nrow = n_off)
      off <- off + mut * mask
      off <- t(apply(off, 1L, function(z) pmin(pmax(z, lower), upper)))
      off <- t(apply(off, 1L, function(z) .rsm_project_hull(z, hull)))
      off_fit <- eval_pop(off)
    } else { off <- matrix(numeric(0), ncol = D); off_fit <- numeric(0) }
    pop <- rbind(elite, off)[seq_len(pop_size), , drop = FALSE]
    fit <- c(fit_elite, off_fit)[seq_len(pop_size)]
    bi <- which.max(fit)
    if (fit[bi] > best$value) best <- list(par = as.numeric(pop[bi, ]), value = fit[bi])
  }
  # refinamento: vertices e arestas do envoltorio (1D optimize em cada aresta)
  for (i in seq_len(nv)) {
    z <- as.numeric(hull[i, ]); v <- fn(matrix(z, ncol = D))
    if (v > best$value) best <- list(par = z, value = v)
  }
  for (i in seq_len(nv)) {
    j <- if (i == nv) 1L else i + 1L
    a <- as.numeric(hull[i, ]); b <- as.numeric(hull[j, ])
    op <- stats::optimize(function(t) fn(matrix(a + t * (b - a), ncol = D)),
                          interval = c(0, 1), maximum = TRUE, tol = 1e-10)
    z <- a + op$maximum * (b - a); v <- op$objective
    if (v > best$value) best <- list(par = z, value = v)
  }
  list(par = best$par, value = best$value,
       method = "GA real-coded (hull-projected) + edge refinement", seed = seed)
}

.rsm_select <- function(d, term_names, term_labels, children, mse, df_res, alpha) {
  cur <- term_names
  log_rows <- list()
  step <- 0L
  repeat {
    fit <- if (length(cur)) stats::lm(.rsm_formula(cur), data = d) else stats::lm(.y ~ .block, data = d)
    elig <- cur[!vapply(cur, function(t) any(children[[t]] %in% cur), logical(1))]
    if (!length(elig)) break
    pdrop <- vapply(elig, function(tr) {
      fit_red <- stats::lm(.rsm_formula(setdiff(cur, tr)), data = d)
      ss <- sum(stats::resid(fit_red)^2) - sum(stats::resid(fit)^2)
      unname(stats::pf(ss / mse, 1, df_res, lower.tail = FALSE))
    }, numeric(1))
    step <- step + 1L
    for (tr in elig) {
      log_rows[[length(log_rows) + 1L]] <- data.frame(
        passo = step, termos_atuais = paste(cur, collapse = ", "),
        candidato = unname(term_labels[tr]), p_parcial = unname(pdrop[tr]),
        removido = NA_character_, stringsAsFactors = FALSE)
    }
    cand <- names(pdrop)[pdrop > alpha]
    if (!length(cand)) break
    if (".u:.v" %in% cand) {
      drop <- ".u:.v"
    } else if (any(grepl("\\^2", cand))) {
      drop <- cand[which.max(pdrop[cand])]
    } else {
      drop <- cand[which.max(pdrop[cand])]
    }
    idx <- which(vapply(log_rows, function(z) z$passo == step &&
                          z$candidato == unname(term_labels[drop]), logical(1)))
    if (length(idx)) log_rows[[idx[1]]]$removido <- "sim"
    cur <- setdiff(cur, drop)
  }
  if (length(cur)) {
    fit <- stats::lm(.rsm_formula(cur), data = d)
    for (tr in cur) {
      fit_red <- stats::lm(.rsm_formula(setdiff(cur, tr)), data = d)
      ss <- sum(stats::resid(fit_red)^2) - sum(stats::resid(fit)^2)
      pv <- unname(stats::pf(ss / mse, 1, df_res, lower.tail = FALSE))
      step <- step + 1L
      log_rows[[length(log_rows) + 1L]] <- data.frame(
        passo = step, termos_atuais = paste(cur, collapse = ", "),
        candidato = unname(term_labels[tr]), p_parcial = pv,
        removido = "nao (mantido)", stringsAsFactors = FALSE)
    }
  }
  list(terms = cur, log = if (length(log_rows)) do.call(rbind, log_rows) else data.frame())
}

#' Hierarchical ANOVA, reduced RSM and optima for blocked two-factor experiments
#'
#' Fits the complete quadratic model in a randomized complete block design,
#' decomposes the 9 treatment degrees of freedom into two linear, two quadratic,
#' one interaction and lack-of-fit terms, and performs backward hierarchical
#' selection at a user-supplied `alpha` (no FDR). If only one factor remains,
#' it fits a separate one-factor polynomial regression. R-squared is calculated
#' on treatment means (RSM) or marginal means of the retained factor.
#'
#' Both ANOVA tables (`anova` and `anova_sequential`) carry the experimental
#' coefficient of variation in the column `cv_pct`, computed as
#' `CV (%) = 100 * sqrt(QM Residuo) / mean(y)` (the same value is also returned
#' as `cv_pct`). Significance symbols are `**` (p < 0.01), `*` (p < 0.05), a
#' filled triangle (p <= alpha) and `ns`; they are used in the ANOVA tables and
#' in the equations. The printed equation follows `y_hat = b0 + b1*x1 + ...`
#' and places the significance symbol as a superscript between each coefficient
#' and its variable (for example `-0.145` followed by a superscript filled
#' triangle and `CE^2`); `equation_html` provides the HTML-superscript version
#' for reports.
#'
#' Critical points/maxima/minima are computed only for models that retain at
#' least one quadratic or higher-order term; purely first-degree models
#' (linear in one factor or a two-factor plane) are monotone/planar and have
#' no maximum or minimum (`optimum = NULL`). The mathematical nature of each
#' stationary point is reported; a single agronomic "goal" is not required and
#' `goal` is kept only for backward compatibility (default `"none"`).
#'
#' For R2 on means, let `ybar_i` be each observed treatment mean (RSM) or
#' marginal mean of the retained factor (single-factor regression) and `yhat_i`
#' the corresponding model prediction averaged over the blocks. Then
#' `R2 = 1 - sum_i (ybar_i - yhat_i)^2 / sum_i (ybar_i - ybar)^2` and
#' `R2_adj = 1 - (1 - R2) * (n - 1) / (n - k - 1)`, where `n` is the number of
#' means (for example, 10 treatment means in a 3 x 3 + centre RSM or 5 marginal
#' means in a single-factor fit) and `k` is the number of retained slope terms.
#' `r2_means` stores the value, adjusted R2, number of means, k, type of means,
#' model F and p value. These are descriptive measures of the fitted means:
#' they are not a plot-level predictive R2 and they do not include selection
#' uncertainty. The reported model p value compares the final model with the
#' block-only model using the pure-error mean square; the lack-of-fit test
#' compares the final model with the saturated treatment-cell model, also
#' against pure error.
#'
#' The reported equation is always written in the ORIGINAL factor values
#' (`GB` and `CE`, without the centering offset), for example
#' `9.856 - 0.085*GB + 0.583*CE - 0.145*CE^2` (with the significance symbols on
#' the coefficients); `decimal.mark` controls the decimal separator. The same
#' final model space is reparameterized/fitted in original units and
#' `equation_coefficients` gives its intercept, slopes, standard errors,
#' t values, p values, confidence limits and significance symbols. ANOVA and
#' hierarchical selection keep the centered parameterization
#' (`CE - reference`) because the split of linear/quadratic partial sums of
#' squares depends on the coding center. The two parameterizations are
#' equivalent for fitted values, R2 and lack-of-fit; a linear-term test can
#' differ between them when a quadratic term is present.
#'
#' @section Figures: The returned `means` and `optimum$grid` support the
#' recommended displays. Plot only the treatment means (`means`; RSM) or the
#' marginal means (single-factor regressions), never the individual
#' replicates. For RSM, draw the predicted surface restricted to the observed
#' convex hull (`optimum$grid`), without a main title, and show the marker for
#' a critical point only for models with a quadratic or interaction term.
#' Inside the plotting area (in a free white box that does not overlap points
#' or curves) put only the fitted equation and `R2` on means; do not put
#' adjusted R2, model or lack-of-fit p values, coefficient lists or extra notes
#' in the figure. Explain the significance symbols and the meaning of R2 on
#' means in the figure caption or report. Use units consistently on axes and
#' tables (for example mL/L, dS/m, g and mg/kg), and choose
#' `decimal.mark = "."` for English-language equations and decimal points.
#'
#' @param data A data frame with one row per experimental unit.
#' @param response Name of the numeric response column.
#' @param factors Character vector of length two with the numeric factor names.
#' @param block Name of the block column (factor or character).
#' @param alpha Significance level used for partial F tests and hierarchical
#'   selection. Numeric scalar in (0, 1); default `0.10`. No multiple-testing
#'   correction is applied.
#' @param goal One of `"none"` (report maxima and minima), `"max"` or `"min"`.
#'   Optional legacy objective used only to fill `optimum$adopted`; the
#'   stationary point and its mathematical nature do not depend on it.
#' @param reference Named numeric vector of length two with the reference levels
#'   for natural-unit equations. Default: observed minima of the two factors.
#' @param center Optional named numeric vector of length two giving the coding
#'   center (the design center for a CCD). Default: the midpoint of the observed
#'   range of each factor. The centering affects the split between the linear
#'   and quadratic partial sums of squares in a non-orthogonal design, so it
#'   must be the design center, not the sample mean.
#' @param scale Optional named numeric vector of length two giving the coding
#'   scale. Default: half the observed range (only improves numerical
#'   conditioning; partial sums of squares do not depend on a positive scale
#'   once the center is fixed).
#' @param domain `"hull"` (default) restricts predictions/optimization to the
#'   convex hull of observed factor combinations; `"box"` uses the full
#'   rectangular range. For RSM models the maximum and minimum are obtained by
#'   a real-coded genetic algorithm whose candidates are projected into this
#'   experimental domain, followed by local refinement on all convex-hull
#'   vertices and edges (deterministic seed 2026).
#' @param grid_n Number of grid divisions per axis for the RSM optimization
#'   grid (default 201) and for the returned prediction grid.
#' @param decimal.mark Decimal separator for numbers in equations and printed
#'   output: `","` (default, Portuguese) or `"."` (English).
#' @return An object of class `rsmFlow_anova` with the partial and sequential
#'   ANOVA tables (including `cv_pct`), `cv_pct`, selection log, final natural
#'   model, coefficients, `means`, `r2_means` (R2 on means, adjusted R2, n
#'   means, k, model p value), lack-of-fit test, equation and HTML-superscript
#'   equation in original GB/CE units,
#'   `equation_coefficients` (raw-scale coefficients with EP/p/sigla),
#'   `terms_original`, `has_quadratic`, `model_degree`, and (only for
#'   quadratic or higher-order models) the constrained critical point/optima,
#'   with `optimum$optimizer` identifying the GA + edge-refinement method.
#' @examples
#' dat <- read.csv(system.file("extdata", "rsmFlow_exemplo_anova_hierarquica.csv",
#'                             package = "rsmFlow"))
#' fit <- rsm_anova_hierarchical(dat, "MS_Total_g", c("GB", "CE"), "Bloco",
#'                               alpha = 0.10, goal = "max",
#'                               reference = c(GB = 0, CE = 0.40))
#' print(fit)
#' @export
rsm_anova_hierarchical <- function(data, response, factors, block, alpha = 0.10,
                                  goal = c("none", "max", "min"),
                                  reference = NULL,
                                  center = NULL, scale = NULL,
                                  domain = c("hull", "box"),
                                  grid_n = 201L,
                                  decimal.mark = c(",", ".")) {
  goal <- match.arg(goal)
  domain <- match.arg(domain)
  decimal.mark <- match.arg(decimal.mark)
  if (!is.data.frame(data)) stop("`data` deve ser um data.frame.", call. = FALSE)
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) || alpha <= 0 || alpha >= 1)
    stop("`alpha` deve ser um numero entre 0 e 1 (ex.: 0.10).", call. = FALSE)
  if (length(response) != 1L || !response %in% names(data))
    stop("`response` deve nomear uma coluna de `data`.", call. = FALSE)
  if (length(factors) != 2L || !all(factors %in% names(data)))
    stop("`factors` deve ser um vetor com os nomes de dois fatores.", call. = FALSE)
  if (length(block) != 1L || !block %in% names(data))
    stop("`block` deve nomear uma coluna de `data`.", call. = FALSE)
  if (!is.numeric(data[[response]])) stop("A resposta deve ser numerica.", call. = FALSE)
  if (!is.numeric(data[[factors[1]]]) || !is.numeric(data[[factors[2]]]))
    stop("Os dois fatores devem ser colunas numericas (unidades naturais).", call. = FALSE)
  if (!is.numeric(grid_n) || length(grid_n) != 1L || grid_n < 11)
    stop("`grid_n` deve ser um inteiro >= 11.", call. = FALSE)

  keep <- stats::complete.cases(data[, c(response, factors, block), drop = FALSE])
  d <- data[keep, , drop = FALSE]
  d$.y <- d[[response]]
  d$.f1 <- d[[factors[1]]]
  d$.f2 <- d[[factors[2]]]
  d$.block <- factor(d[[block]])
  d$.cell <- droplevels(interaction(d$.f1, d$.f2, drop = TRUE, lex.order = TRUE))
  if (nlevels(d$.block) < 2L) stop("Sao necessarios pelo menos dois blocos.", call. = FALSE)
  if (length(unique(d$.f1)) < 3L || length(unique(d$.f2)) < 3L)
    stop("Cada fator deve ter pelo menos tres niveis para estimar quadraticas.", call. = FALSE)
  if (any(table(d$.cell) < 2L))
    stop("Cada combinacao de tratamento precisa de pelo menos duas repeticoes (erro puro).", call. = FALSE)
  if (stats::sd(d$.f1) == 0 || stats::sd(d$.f2) == 0)
    stop("Os fatores devem ter variabilidade.", call. = FALSE)
  stats::contrasts(d$.block) <- stats::contr.sum(nlevels(d$.block))
  # coding center must be the design center (not the sample mean): the linear/
  # quadratic partial SS split in a non-orthogonal design depends on centering.
  if (is.null(center)) {
    center <- c((min(d$.f1) + max(d$.f1)) / 2, (min(d$.f2) + max(d$.f2)) / 2)
    names(center) <- factors
  } else {
    if (!is.numeric(center) || length(center) != 2L)
      stop("`center` deve ser um vetor numerico de comprimento 2.", call. = FALSE)
    if (is.null(names(center))) names(center) <- factors
    if (!all(factors %in% names(center))) stop("`center` deve ter os nomes dos fatores.", call. = FALSE)
    center <- center[factors]
  }
  if (is.null(scale)) {
    scale <- c((max(d$.f1) - min(d$.f1)) / 2, (max(d$.f2) - min(d$.f2)) / 2)
    names(scale) <- factors
  } else {
    if (!is.numeric(scale) || length(scale) != 2L || any(scale <= 0))
      stop("`scale` deve ser um vetor numerico positivo de comprimento 2.", call. = FALSE)
    if (is.null(names(scale))) names(scale) <- factors
    if (!all(factors %in% names(scale))) stop("`scale` deve ter os nomes dos fatores.", call. = FALSE)
    scale <- scale[factors]
  }
  names(center) <- factors; names(scale) <- factors
  d$.u <- (d$.f1 - center[1]) / scale[1]
  d$.v <- (d$.f2 - center[2]) / scale[2]

  if (is.null(reference)) {
    reference <- c(min(d$.f1), min(d$.f2))
    names(reference) <- factors
  } else {
    if (!is.numeric(reference) || length(reference) != 2L)
      stop("`reference` deve ser um vetor numerico de comprimento 2.", call. = FALSE)
    if (is.null(names(reference))) names(reference) <- factors
    if (!all(factors %in% names(reference)))
      stop("`reference` deve ter os nomes dos dois fatores.", call. = FALSE)
    reference <- reference[factors]
  }
  names(reference) <- factors
  d$.x1c <- d$.f1 - reference[1]
  d$.x2c <- d$.f2 - reference[2]

  term_names <- c(".u", ".v", "I(.u^2)", "I(.v^2)", ".u:.v")
  term_labels <- stats::setNames(c(
    paste0(factors[1], " (linear)"), paste0(factors[2], " (linear)"),
    paste0(factors[1], " (quadr\u00e1tico)"), paste0(factors[2], " (quadr\u00e1tico)"),
    paste0(factors[1], " x ", factors[2], " (LxL)")), term_names)
  children <- list(.u = c("I(.u^2)", ".u:.v"), .v = c("I(.v^2)", ".u:.v"),
                   `I(.u^2)` = character(), `I(.v^2)` = character(), `.u:.v` = character())
  term_nat <- c(.u = ".x1c", .v = ".x2c", `I(.u^2)` = "I(.x1c^2)",
                `I(.v^2)` = "I(.x2c^2)", `.u:.v` = ".x1c:.x2c")

  # ---- ANOVA: celulas, modelo quadratrico completo e erro puro ------------
  m0 <- stats::lm(.y ~ 1, data = d)
  m_blk <- stats::lm(.y ~ .block, data = d)
  m_cell <- stats::lm(.y ~ .block + .cell, data = d)
  m_full <- stats::lm(.rsm_formula(term_names), data = d)
  sse <- function(m) sum(stats::resid(m)^2)
  ss_tot <- sum((d$.y - mean(d$.y))^2)
  df_tot <- nrow(d) - 1L
  ss_blk <- sse(m_blk) - sse(m_full); df_blk <- nlevels(d$.block) - 1L
  ss_trt <- sse(m_blk) - sse(m_cell); df_trt <- nlevels(d$.cell) - 1L
  ss_res <- sse(m_cell); df_res <- stats::df.residual(m_cell); mse <- ss_res / df_res
  if (df_res <= 0L) stop("Sem graus de liberdade de erro puro.", call. = FALSE)
  cv_pct <- if (abs(mean(d$.y)) > 1e-12) 100 * sqrt(mse) / mean(d$.y) else NA_real_
  ss_lof <- sse(m_full) - sse(m_cell); df_lof <- stats::df.residual(m_full) - df_res
  if (df_lof < 0L) stop("Modelo quadratrico completo nao e hierarquico ao modelo de celulas.", call. = FALSE)
  ss_part <- vapply(term_names, function(tr) {
    m_red <- stats::lm(.rsm_formula(setdiff(term_names, tr)), data = d)
    sse(m_red) - sse(m_full)
  }, numeric(1))
  ss_blk_part <- sse(stats::lm(.rsm_formula(term_names, block = FALSE), data = d)) - sse(m_full)
  Fp <- function(ss, df) {
    Fv <- (ss / df) / mse
    c(F = unname(Fv), p = unname(stats::pf(Fv, df, df_res, lower.tail = FALSE)))
  }
  rows <- list()
  z <- Fp(ss_blk_part, df_blk)
  rows[[1]] <- data.frame(fonte = "Bloco", gl = df_blk, sq = ss_blk_part, qm = ss_blk_part / df_blk,
                          F = z["F"], p = z["p"], stringsAsFactors = FALSE)
  z <- Fp(ss_trt, df_trt)
  rows[[2]] <- data.frame(fonte = paste0("Tratamento (", df_trt, " GL)"), gl = df_trt,
                          sq = ss_trt, qm = ss_trt / df_trt, F = z["F"], p = z["p"],
                          stringsAsFactors = FALSE)
  for (tr in term_names) {
    z <- Fp(ss_part[tr], 1L)
    rows[[length(rows) + 1L]] <- data.frame(fonte = unname(term_labels[tr]), gl = 1L,
                                            sq = unname(ss_part[tr]), qm = unname(ss_part[tr]),
                                            F = z["F"], p = z["p"], stringsAsFactors = FALSE)
  }
  z <- Fp(ss_lof, df_lof)
  rows[[length(rows) + 1L]] <- data.frame(fonte = "Falta de ajuste", gl = df_lof, sq = ss_lof,
                                           qm = ss_lof / df_lof, F = z["F"], p = z["p"],
                                           stringsAsFactors = FALSE)
  rows[[length(rows) + 1L]] <- data.frame(fonte = "Residuo", gl = df_res, sq = ss_res,
                                           qm = mse, F = NA_real_, p = NA_real_,
                                           stringsAsFactors = FALSE)
  rows[[length(rows) + 1L]] <- data.frame(fonte = "Total", gl = df_tot, sq = ss_tot,
                                           qm = NA_real_, F = NA_real_, p = NA_real_,
                                           stringsAsFactors = FALSE)
  anova_tab <- do.call(rbind, rows)
  anova_tab$sigla <- ifelse(anova_tab$fonte %in% c("Residuo", "Total"), "",
                            .rsm_stars(anova_tab$p, alpha))
  anova_tab$cv_pct <- cv_pct

  # particao sequencial aditiva (Bloco, GB lin, CE lin, GB quad, CE quad, LxL, LoF)
  seqrows <- list()
  z <- Fp(sse(m0) - sse(m_blk), df_blk)
  seqrows[[1]] <- data.frame(fonte = "Bloco", gl = df_blk, sq = sse(m0) - sse(m_blk),
                              qm = (sse(m0) - sse(m_blk)) / df_blk, F = z["F"], p = z["p"],
                              stringsAsFactors = FALSE)
  z <- Fp(ss_trt, df_trt)
  seqrows[[2]] <- data.frame(fonte = paste0("Tratamento (", df_trt, " GL)"), gl = df_trt,
                              sq = ss_trt, qm = ss_trt / df_trt, F = z["F"], p = z["p"],
                              stringsAsFactors = FALSE)
  prev <- m_blk
  for (j in seq_along(term_names)) {
    m_cur <- stats::lm(.rsm_formula(term_names[seq_len(j)]), data = d)
    ssj <- sse(prev) - sse(m_cur); prev <- m_cur
    z <- Fp(ssj, 1L)
    seqrows[[length(seqrows) + 1L]] <- data.frame(fonte = unname(term_labels[term_names[j]]),
                                                  gl = 1L, sq = ssj, qm = ssj, F = z["F"], p = z["p"],
                                                  stringsAsFactors = FALSE)
  }
  z <- Fp(ss_lof, df_lof)
  seqrows[[length(seqrows) + 1L]] <- data.frame(fonte = "Falta de ajuste", gl = df_lof,
                                                 sq = ss_lof, qm = ss_lof / df_lof, F = z["F"], p = z["p"],
                                                 stringsAsFactors = FALSE)
  seqrows[[length(seqrows) + 1L]] <- data.frame(fonte = "Residuo", gl = df_res, sq = ss_res,
                                                 qm = mse, F = NA_real_, p = NA_real_,
                                                 stringsAsFactors = FALSE)
  seqrows[[length(seqrows) + 1L]] <- data.frame(fonte = "Total", gl = df_tot, sq = ss_tot,
                                                 qm = NA_real_, F = NA_real_, p = NA_real_,
                                                 stringsAsFactors = FALSE)
  anova_seq <- do.call(rbind, seqrows)
  anova_seq$sigla <- ifelse(anova_seq$fonte %in% c("Residuo", "Total"), "",
                            .rsm_stars(anova_seq$p, alpha))
  anova_seq$cv_pct <- cv_pct

  # ---- selecao hierarquica reversa -----------------------------------------
  sel <- .rsm_select(d, term_names, term_labels, children, mse, df_res, alpha)
  chosen <- sel$terms
  has1 <- any(chosen %in% c(".u", "I(.u^2)", ".u:.v"))
  has2 <- any(chosen %in% c(".v", "I(.v^2)", ".u:.v"))
  scope <- if (!length(chosen)) "none" else if (has1 && has2) "rsm" else if (has1) "factor1" else "factor2"
  chosen_nat <- unname(term_nat[chosen])
  m_final <- if (length(chosen_nat)) stats::lm(.rsm_formula(chosen_nat), data = d) else
    stats::lm(.y ~ .block, data = d)

  # ---- coeficientes em unidades naturais, com erro puro -------------------
  X <- stats::model.matrix(m_final)
  XtXinv <- tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(XtXinv)) stop("Matriz de delineamento do modelo final e singular.", call. = FALSE)
  b <- stats::coef(m_final)
  se_pure <- sqrt(diag(XtXinv) * mse)
  tval <- b / se_pure
  pval <- 2 * stats::pt(abs(tval), df = df_res, lower.tail = FALSE)
  crit <- stats::qt(0.975, df = df_res)
  cf <- data.frame(termo = names(b), estimativa = as.numeric(b), ep = as.numeric(se_pure),
                   t = as.numeric(tval), p = as.numeric(pval),
                   ic_inf = as.numeric(b - crit * se_pure),
                   ic_sup = as.numeric(b + crit * se_pure),
                   sigla = .rsm_stars(pval, alpha), stringsAsFactors = FALSE)
  cf$eq_termo <- cf$termo %in% c("(Intercept)", chosen_nat)

  d1 <- if (abs(reference[1]) > 1e-12) paste0("(", factors[1], " \u2212 ", .rsm_fmt(reference[1], digits = 2, decimal.mark = decimal.mark), ")") else factors[1]
  d2 <- if (abs(reference[2]) > 1e-12) paste0("(", factors[2], " \u2212 ", .rsm_fmt(reference[2], digits = 2, decimal.mark = decimal.mark), ")") else factors[2]
  d1h <- if (abs(reference[1]) > 1e-12) paste0("(", factors[1], " \u2212 ", .rsm_fmt(reference[1], digits = 2, decimal.mark = decimal.mark), ")") else factors[1]
  d2h <- if (abs(reference[2]) > 1e-12) paste0("(", factors[2], " \u2212 ", .rsm_fmt(reference[2], digits = 2, decimal.mark = decimal.mark), ")") else factors[2]
  disp <- stats::setNames(c(d1, d2, paste0(d1, "\u00b2"), paste0(d2, "\u00b2"),
                            paste0(d1, " \u00d7 ", d2)),
                          c(".x1c", ".x2c", "I(.x1c^2)", "I(.x2c^2)", ".x1c:.x2c"))
  disp_html <- stats::setNames(c(d1h, d2h, paste0(d1h, "<sup>2</sup>"), paste0(d2h, "<sup>2</sup>"),
                                 paste0(d1h, " \u00d7 ", d2h)),
                               c(".x1c", ".x2c", "I(.x1c^2)", "I(.x2c^2)", ".x1c:.x2c"))
  cf$rotulo <- cf$termo
  cf$rotulo[cf$termo == "(Intercept)"] <- "Intercepto (referencia; media dos blocos)"
  for (tr in chosen_nat) cf$rotulo[cf$termo == tr] <- unname(disp[tr])
  for (tr in setdiff(cf$termo, c("(Intercept)", chosen_nat))) {
    cf$rotulo[cf$termo == tr] <- sub("^\\.block", "Bloco ", tr)
  }

  # ---- equacao em valores ORIGINAIS de CE e GB ----------------------------
  # O modelo e ajustado/parametrizado na forma centrada (CE - 0,40) para ANOVA
  # e selecao hierarquica. Para a EQUACAO, o mesmo espaco de modelo e reajustado
  # na parametrizacao original (CE e GB sem deslocamento); o espaco de colunas
  # e identico, os valores ajustados/R2/LoF sao iguais, e os EP/p da equacao
  # usam o mesmo QM do Residuo (erro puro). Assim, a equacao e
  #   yhat = b0 + b1*GB + b2*CE + b11*GB^2 + b22*CE^2 + b12*GB*CE
  # com b0 na origem (GB=0; CE=0), sem (CE - 0,40).
  raw_term_expr <- c(.u = ".f1", .v = ".f2", `I(.u^2)` = "I(.f1^2)",
                     `I(.v^2)` = "I(.f2^2)", `.u:.v` = ".f1:.f2")
  raw_term_disp <- stats::setNames(
    c(factors[1], factors[2], paste0(factors[1], "\u00b2"), paste0(factors[2], "\u00b2"),
      paste0(factors[1], " \u00d7 ", factors[2])),
    c(".u", ".v", "I(.u^2)", "I(.v^2)", ".u:.v"))
  cf_raw <- NULL
  eq <- eqh <- "\u2014"
  if (length(chosen)) {
    raw_rhs <- unname(raw_term_expr[chosen])
    m_raw <- stats::lm(stats::as.formula(paste(".y ~ .block +", paste(raw_rhs, collapse = " + "))),
                       data = d)
    Xr <- stats::model.matrix(m_raw)
    XrXr_inv <- tryCatch(solve(crossprod(Xr)), error = function(e) NULL)
    if (is.null(XrXr_inv))
      stop("Matriz de delineamento (unidades originais) e singular.", call. = FALSE)
    br <- stats::coef(m_raw)
    ser <- sqrt(diag(XrXr_inv) * mse)
    tr <- br / ser
    pr <- 2 * stats::pt(abs(tr), df = df_res, lower.tail = FALSE)
    cr <- stats::qt(0.975, df = df_res)
    disp_map <- c(.f1 = factors[1], .f2 = factors[2],
                  "I(.f1^2)" = paste0(factors[1], "\u00b2"),
                  "I(.f2^2)" = paste0(factors[2], "\u00b2"),
                  ".f1:.f2" = paste0(factors[1], " \u00d7 ", factors[2]))
    raw_internal <- names(br)
    raw_internal <- sub("^\\.block", "Bloco", raw_internal)
    raw_disp <- names(br)
    hit <- raw_disp %in% names(disp_map)
    raw_disp[hit] <- unname(disp_map[raw_disp[hit]])
    raw_disp <- sub("^\\.block(B)?", "Bloco ", raw_disp)
    raw_disp[raw_disp == "(Intercept)"] <- "Intercepto"
    cf_raw <- data.frame(
      termo = raw_disp, termo_interno = raw_internal,
      estimativa = as.numeric(br), ep = as.numeric(ser), t = as.numeric(tr), p = as.numeric(pr),
      ic_inf = as.numeric(br - cr * ser), ic_sup = as.numeric(br + cr * ser),
      sigla = .rsm_stars(pr, alpha), stringsAsFactors = FALSE)
    raw_eq_terms <- unname(raw_term_expr[chosen])
    cf_raw$eq_termo <- cf_raw$termo_interno %in% c("(Intercept)", raw_eq_terms)
    cf_raw$rotulo <- cf_raw$termo
    cf_raw$rotulo[cf_raw$termo_interno == "(Intercept)"] <-
      "Intercepto (GB = 0; CE = 0; m\u00e9dia dos blocos)"
    cf_raw <- cf_raw[, c("termo", "termo_interno", "rotulo", "estimativa", "ep", "t", "p",
                         "ic_inf", "ic_sup", "sigla", "eq_termo")]
    # equacao (coeficientes e simbolos da reparametrizacao em unidades originais)
    eq <- paste0("\u0177 = ",
                 .rsm_fmt(cf_raw$estimativa[cf_raw$termo_interno == "(Intercept)"],
                          decimal.mark = decimal.mark))
    eqh <- eq
    for (trn in raw_eq_terms) {
      rr <- cf_raw[cf_raw$termo_interno == trn, ]
      sgn <- if (rr$estimativa < 0) " \u2212 " else " + "
      st <- if (rr$sigla == "ns") "" else rr$sigla
      btxt <- .rsm_fmt(abs(rr$estimativa), decimal.mark = decimal.mark)
      eq <- paste0(eq, sgn, btxt, st, rr$termo)
      sth <- if (nzchar(st)) paste0("<sup>", st, "</sup>") else ""
      eqh <- paste0(eqh, sgn, btxt, sth, rr$termo)
    }
  }

  # ---- R2 nas medias --------------------------------------------------------
  pred_avg <- .rsm_pred_avg_block
  if (scope != "none") {
    if (scope == "rsm") {
      means <- stats::aggregate(.y ~ .cell + .f1 + .f2, data = d, FUN = mean)
      nd <- data.frame(.x1c = means$.f1 - reference[1], .x2c = means$.f2 - reference[2])
    } else if (scope == "factor1") {
      means <- stats::aggregate(.y ~ .f1, data = d, FUN = mean)
      nd <- data.frame(.x1c = means$.f1 - reference[1], .x2c = 0)
    } else {
      means <- stats::aggregate(.y ~ .f2, data = d, FUN = mean)
      nd <- data.frame(.x1c = 0, .x2c = means$.f2 - reference[2])
    }
    pmean <- pred_avg(m_final, nd)
    sst <- sum((means$.y - mean(means$.y))^2)
    r2 <- 1 - sum((means$.y - pmean)^2) / sst
    n_means <- nrow(means)
    k <- length(chosen)
    r2adj <- if (n_means - k - 1 > 0) 1 - (1 - r2) * (n_means - 1) / (n_means - k - 1) else NA_real_
    sse_blk_model <- sum(resid(stats::lm(.y ~ .block, data = d))^2)
    sse_final <- sum(resid(m_final)^2)
    Fmod <- ((sse_blk_model - sse_final) / k) / mse
    pmod <- unname(stats::pf(Fmod, k, df_res, lower.tail = FALSE))
    df_lof_final <- stats::df.residual(m_final) - df_res
    lof <- if (df_lof_final > 0) {
      ss <- sse_final - ss_res
      Fv <- (ss / df_lof_final) / mse
      c(F = unname(Fv), df1 = df_lof_final, df2 = df_res,
        p = unname(stats::pf(Fv, df_lof_final, df_res, lower.tail = FALSE)))
    } else c(F = NA, df1 = NA, df2 = df_res, p = NA)
    r2_info <- list(value = r2, adj = r2adj, n_means = n_means, k = k,
                    type = switch(scope, rsm = "10 medias de tratamento",
                                  factor1 = paste0("5 medias marginais de ", factors[1]),
                                  factor2 = paste0("5 medias marginais de ", factors[2])),
                    p_model = pmod, F_model = Fmod, df1 = k, df2 = df_res)
  } else {
    means <- NULL; r2_info <- NULL
    df_lof_final <- NA; lof <- c(F = NA, df1 = NA, df2 = df_res, p = NA)
  }

  # ---- pontos criticos/otimos: somente modelos quadratizados ou superiores --
  # Modelos de primeiro grau (um fator linear ou plano com dois lineares) sao
  # monotonicos/planos: nao possuem ponto de maximo ou de minimo.
  has_quad <- any(chosen %in% c("I(.u^2)", "I(.v^2)", ".u:.v"))
  model_degree <- if (!length(chosen)) 0L else if (has_quad) 2L else 1L
  opt <- if (has_quad) {
    .rsm_optimum(d, m_final, chosen, chosen_nat, scope, factors, reference,
                 goal, domain, grid_n, mse, pred_avg)
  } else NULL

  out <- list(call = match.call(), data = d, response = response, factors = factors,
              block = block, alpha = alpha, goal = goal, reference = reference,
              center = center, scale = scale,
              n = nrow(d), n_blocks = nlevels(d$.block), n_terms = length(chosen),
              has_quadratic = has_quad, model_degree = model_degree,
              anova = anova_tab, anova_sequential = anova_seq,
              cv_pct = cv_pct,
              selection_log = sel$log, terms = chosen,
              terms_labels = if (length(chosen)) unname(term_labels[chosen]) else character(0),
              terms_natural = chosen_nat,
              factor_scope = scope, model = m_final, coefficients = cf,
              equation_coefficients = cf_raw,
              terms_original = if (length(chosen)) unname(raw_term_disp[chosen]) else character(0),
              equation = eq, equation_html = eqh, decimal.mark = decimal.mark,
              means = means, r2_means = r2_info, lof_final = lof, optimum = opt)
  class(out) <- "rsmFlow_anova"
  out
}

.rsm_optimum <- function(d, fit, chosen, chosen_nat, scope, factors, reference,
                         goal, domain, grid_n, mse, pred_avg) {
  if (scope == "none") return(NULL)
  b <- stats::coef(fit)
  getb <- function(nm) if (nm %in% names(b)) unname(b[nm]) else 0
  ref1 <- unname(reference[1]); ref2 <- unname(reference[2])
  # Mean-over-blocks prediction at the fitted coefficients. With sum-to-zero
  # block contrasts the average block effect is zero, so the closed form is
  # exact and avoids thousands of predict.lm() calls inside the GA.
  fast_pred <- function(x1c, x2c) {
    getb("(Intercept)") + getb(".x1c") * x1c + getb(".x2c") * x2c +
      getb("I(.x1c^2)") * x1c^2 + getb("I(.x2c^2)") * x2c^2 +
      getb(".x1c:.x2c") * x1c * x2c
  }
  if (scope == "rsm") {
    hull_pts <- unique(d[, c(".f1", ".f2")]); names(hull_pts) <- c("f1", "f2")
    hull <- hull_pts[grind <- grDevices::chull(hull_pts), , drop = FALSE]
    g <- expand.grid(f1 = seq(min(d$.f1), max(d$.f1), length.out = grid_n),
                     f2 = seq(min(d$.f2), max(d$.f2), length.out = grid_n))
    if (domain == "hull") {
      g <- g[.rsm_in_hull(g$f1, g$f2, as.matrix(hull)), , drop = FALSE]
      v <- as.data.frame(hull); names(v) <- c("f1", "f2"); g <- rbind(g, v)
    }
    g$pred <- fast_pred(g$f1 - ref1, g$f2 - ref2)
    # Otimizacao dos extremos no espaco experimental:
    # GA real-coded com populacao projetada no envoltorio convexo observado
    # (ou na caixa, se domain="box") + refinamento em vertices/arestas.
    fobj <- function(mat) {
      fast_pred(mat[, 1] - ref1, mat[, 2] - ref2)
    }
    lo <- c(min(d$.f1), min(d$.f2)); hi <- c(max(d$.f1), max(d$.f2))
    opt_hull <- if (domain == "hull") as.matrix(hull) else
      rbind(c(lo[1], lo[2]), c(hi[1], lo[2]), c(hi[1], hi[2]), c(lo[1], hi[2]))
    ga_max <- .rsm_ga_max(fobj, opt_hull, lo, hi, seed = 2026L)
    ga_min <- .rsm_ga_max(function(mat) -fobj(mat), opt_hull, lo, hi, seed = 2026L)
    ga_min$value <- -ga_min$value
    maxp <- list(f1 = ga_max$par[1], f2 = ga_max$par[2], predicted = ga_max$value)
    minp <- list(f1 = ga_min$par[1], f2 = ga_min$par[2], predicted = ga_min$value)
    ga_method <- ga_max$method
    on_b <- function(pt) {
      if (domain == "hull") .rsm_on_hull(pt$f1, pt$f2, as.matrix(hull)) else
        any(abs(pt$f1 - range(d$.f1)) < 1e-5) || any(abs(pt$f2 - range(d$.f2)) < 1e-5)
    }
    maxp$local <- if (on_b(maxp)) "fronteira" else "interior"
    minp$local <- if (on_b(minp)) "fronteira" else "interior"
    has_gb2 <- "I(.x1c^2)" %in% chosen_nat; has_ce2 <- "I(.x2c^2)" %in% chosen_nat
    has_int <- ".x1c:.x2c" %in% chosen_nat
    st <- list(point = NULL, predicted = NA_real_, nature = "nao definido",
               inside = NA, GB = NA_real_, CE = NA_real_)
    if (has_gb2 && has_ce2) {
      H <- matrix(c(2 * getb("I(.x1c^2)"), getb(".x1c:.x2c"),
                    getb(".x1c:.x2c"), 2 * getb("I(.x2c^2)")), 2, 2)
      gr <- c(getb(".x1c"), getb(".x2c"))
      stp <- tryCatch(-solve(H, gr), error = function(e) c(NA_real_, NA_real_))
      if (all(is.finite(stp))) {
        nature <- if (all(eigen(H, symmetric = TRUE)$values < -1e-9)) "maximo" else
          if (all(eigen(H, symmetric = TRUE)$values > 1e-9)) "minimo" else "sela"
        ins <- if (domain == "hull") .rsm_in_hull(stp[1] + reference[1], stp[2] + reference[2],
                                                   as.matrix(hull)) else
          all(stp[1] + reference[1] >= min(d$.f1), stp[1] + reference[1] <= max(d$.f1),
              stp[2] + reference[2] >= min(d$.f2), stp[2] + reference[2] <= max(d$.f2))
        st <- list(point = c(GB = unname(stp[1] + reference[1]),
                             CE = unname(stp[2] + reference[2])),
                   predicted = unname(fast_pred(stp[1], stp[2])),
                   nature = nature, inside = ins,
                   GB = unname(stp[1] + reference[1]), CE = unname(stp[2] + reference[2]))
      }
    } else if (has_ce2) {
      xv <- -getb(".x2c") / (2 * getb("I(.x2c^2)"))
      st <- list(point = c(CE = unname(xv + reference[2])), predicted = NA_real_,
                 nature = if (getb("I(.x2c^2)") < 0) "maximo condicional em CE; sem estacionario em GB" else
                   "minimo condicional em CE; sem estacionario em GB",
                 inside = NA, GB = NA_real_, CE = unname(xv + reference[2]))
    } else if (has_gb2) {
      xv <- -getb(".x1c") / (2 * getb("I(.x1c^2)"))
      st <- list(point = c(GB = unname(xv + reference[1])), predicted = NA_real_,
                 nature = if (getb("I(.x1c^2)") < 0) "maximo condicional em GB; sem estacionario em CE" else
                   "minimo condicional em GB; sem estacionario em CE",
                 inside = NA, GB = unname(xv + reference[1]), CE = NA_real_)
    }
    adopted <- NULL
    if (goal == "max") adopted <- list(f1 = maxp$f1, f2 = maxp$f2, predicted = maxp$pred, local = maxp$local)
    if (goal == "min") adopted <- list(f1 = minp$f1, f2 = minp$f2, predicted = minp$pred, local = minp$local)
    return(list(goal = goal, adopted = adopted,
                maximum = list(f1 = maxp$f1, f2 = maxp$f2, predicted = maxp$pred, local = maxp$local),
                minimum = list(f1 = minp$f1, f2 = minp$f2, predicted = minp$pred, local = minp$local),
                stationary = st, grid = g[, c("f1", "f2", "pred")],
                optimizer = ga_method, optimizer_seed = 2026L))
  }
  # regressao de um fator
  is1 <- scope == "factor1"
  fvar <- if (is1) d$.f1 else d$.f2
  xr <- range(fvar); xx <- seq(xr[1], xr[2], length.out = max(501L, grid_n * 5L))
  pr <- if (is1) fast_pred(xx - ref1, rep(0, length(xx))) else
    fast_pred(rep(0, length(xx)), xx - ref2)
  imax <- which.max(pr); imin <- which.min(pr)
  atb <- function(x) abs(x - xr[1]) < 1e-6 || abs(x - xr[2]) < 1e-6
  maxp <- list(f1 = if (is1) xx[imax] else NA_real_, f2 = if (!is1) xx[imax] else NA_real_,
               predicted = pr[imax], local = if (atb(xx[imax])) "fronteira" else "interior")
  minp <- list(f1 = if (is1) xx[imin] else NA_real_, f2 = if (!is1) xx[imin] else NA_real_,
               predicted = pr[imin], local = if (atb(xx[imin])) "fronteira" else "interior")
  qn <- if (is1) "I(.x1c^2)" else "I(.x2c^2)"
  ln <- if (is1) ".x1c" else ".x2c"
  st <- list(point = NULL, predicted = NA_real_, nature = "reto (sem ponto estacionario)",
             inside = NA, GB = NA_real_, CE = NA_real_)
  if (qn %in% chosen_nat) {
    xv_c <- -getb(ln) / (2 * getb(qn))
    xv <- unname(xv_c + (if (is1) reference[1] else reference[2]))
    if (xv >= xr[1] && xv <= xr[2]) {
      st <- list(point = if (is1) c(GB = xv) else c(CE = xv),
                 predicted = unname(if (is1) fast_pred(xv_c, 0) else fast_pred(0, xv_c)),
                 nature = if (getb(qn) < 0) "maximo" else "minimo", inside = TRUE,
                 GB = if (is1) unname(xv) else NA_real_, CE = if (!is1) unname(xv) else NA_real_)
    } else st$nature <- "vertice fora da faixa observada"
  }
  adopted <- NULL
  if (goal == "max") adopted <- list(f1 = maxp$f1, f2 = maxp$f2, predicted = maxp$predicted, local = maxp$local)
  if (goal == "min") adopted <- list(f1 = minp$f1, f2 = minp$f2, predicted = minp$predicted, local = minp$local)
  list(goal = goal, adopted = adopted, maximum = maxp, minimum = minp,
       stationary = st, curve = data.frame(x = xx, predicted = pr))
}

#' @rdname rsm_anova_hierarchical
#' @param x An object of class `rsmFlow_anova`.
#' @param digits Unused; accepted for compatibility with the `print` generic.
#'   Values are formatted according to their magnitude.
#' @param ... Further arguments, currently ignored.
#' @export
print.rsmFlow_anova <- function(x, digits = 3, ...) {
  dm <- if (is.null(x$decimal.mark)) "," else x$decimal.mark
  cat("rsmFlow: ANOVA hierarquica, RSM reduzido e regressoes por fator\n")
  cat("Resposta:", x$response, "| Fatores:", paste(x$factors, collapse = ", "),
      "| Bloco:", x$block, "| alpha:", formatC(x$alpha, format = "f", digits = 2, decimal.mark = dm), "\n")
  cat("Observacoes:", x$n, "| bloco(s):", x$n_blocks,
      "| escopo:", x$factor_scope, "\n")
  cat("Termos retidos:", if (length(x$terms_labels)) paste(x$terms_labels, collapse = "; ") else "nenhum", "\n")
  cat("Equacao:", x$equation, "\n")
  if (!is.null(x$r2_means)) {
    cat(sprintf("R2 nas medias = %.1f%% | R2aj = %.1f%% | n medias = %d | p modelo = %s | LoF p = %s | CV = %s%%\n",
                100 * x$r2_means$value, 100 * x$r2_means$adj, x$r2_means$n_means,
                .rsm_pfmt(x$r2_means$p_model, dm), .rsm_pfmt(x$lof_final["p"], dm),
                .rsm_fmt(x$cv_pct, digits = 1, decimal.mark = dm)))
  }
  if (!is.null(x$optimum)) {
    cat("Maximo previsto:", .rsm_fmt(x$optimum$maximum$predicted, decimal.mark = dm), "em",
        paste(x$factors[1], "=", .rsm_fmt(x$optimum$maximum$f1, digits = 2, decimal.mark = dm), ";",
              x$factors[2], "=", .rsm_fmt(x$optimum$maximum$f2, digits = 2, decimal.mark = dm)), "\n")
    if (!is.null(x$optimum$adopted)) {
      ad <- x$optimum$adopted
      cat("Otimo adotado (goal =", x$optimum$goal, "):", .rsm_fmt(ad$predicted, decimal.mark = dm), "em",
          paste(x$factors[1], "=", .rsm_fmt(ad$f1, digits = 2, decimal.mark = dm), ";",
                x$factors[2], "=", .rsm_fmt(ad$f2, digits = 2, decimal.mark = dm)), "\n")
    }
  }
  invisible(x)
}
