#' Fit a hierarchical response-surface model
#'
#' @param data Data frame.
#' @param response Numeric response column name.
#' @param factors Two or more quantitative factor names.
#' @param order Polynomial order, 1 or 2.
#' @param block Optional block column included additively.
#' @param estimator OLS or robust regression (MASS::rlm, optional).
#' @param weights Optional prior weights for weighted least squares.
#' @param bounds Optional optimization/design region.
#' @param coding Optional coding metadata with center and scale.
#' @param na.action Missing-value action.
#' @param engine Model class: classical Gaussian polynomial RSM, GLM-RSM, or nonlinear surface.
#' @param family GLM family when \code{engine = "glm"}.
#' @param nonlinear_model Built-in nonlinear two-factor model name.
#' @param nonlinear_formula Optional custom nonlinear formula.
#' @param nonlinear_start Named numeric starting vector or \code{"ga"}, \code{"multistart"}, \code{"auto"}.
#' @param nonlinear_start_bounds Named lower/upper parameter bounds for automatic starts.
#' @param nonlinear_engine Nonlinear backend: \code{nlsLM}, \code{nls}, or Tier-3 \code{gnls}.
#' @param ... Additional arguments forwarded to the selected engine.
#' @export
rsm_fit <- function(data, response, factors, order = 2, block = NULL,
                    estimator = c("ols", "wls_power", "robust"), weights = NULL,
                    bounds = NULL, coding = NULL, na.action = stats::na.omit,
                    engine = c("lm", "glm", "nonlinear"), family = NULL,
                    nonlinear_model = "mitscherlich2_product", nonlinear_formula = NULL,
                    nonlinear_start = "ga", nonlinear_start_bounds = NULL,
                    nonlinear_engine = "nlsLM", ...) {
  engine <- match.arg(engine)
  if (engine == "glm") {
    if (is.null(family)) family <- stats::gaussian()
    return(rsm_glm_fit(data, response, factors, order=order, block=block, family=family,
                       bounds=bounds, weights=weights, na.action=na.action, ...))
  }
  if (engine == "nonlinear") {
    return(rsm_nonlinear_fit(data, response, factors, model=nonlinear_model,
                             formula=nonlinear_formula, start=nonlinear_start,
                             start_bounds=nonlinear_start_bounds, engine=nonlinear_engine,
                             bounds=bounds, weights=weights, ...))
  }
  estimator <- match.arg(estimator)
  if (is.null(coding)) coding <- attr(data,"rsmFlow_coding")
  if (!is.null(coding)) coding <- .rf_validate_coding(coding,factors)
  if (!is.data.frame(data)) data <- as.data.frame(data)
  if (!response %in% names(data)) .rf_stop("Response column not found: ", response)
  if (!is.numeric(data[[response]])) .rf_stop("Response must be numeric.")
  if (length(factors) < 2L) .rf_stop("At least two quantitative factors are required.")
  .rf_assert_numeric_factors(data, factors)
  if (!is.null(block) && !block %in% names(data)) .rf_stop("Block column not found: ", block)
  if (!is.null(block) && !is.factor(data[[block]])) data[[block]] <- factor(data[[block]])
  formula <- .rf_surface_formula(response, factors, order, block)

  variance_model <- NULL
  if (estimator == "robust") {
    if (!requireNamespace("MASS", quietly = TRUE)) .rf_stop("Package 'MASS' is required for estimator='robust'.")
    model <- MASS::rlm(formula, data = data, weights = weights, na.action = na.action, model = TRUE, x.ret = TRUE)
  } else if (estimator == "wls_power") {
    if (!is.null(weights)) .rf_stop("Do not supply weights= together with estimator='wls_power'.")
    initial <- stats::lm(formula, data=data, na.action=na.action, model=TRUE, x=TRUE, y=TRUE)
    e <- stats::residuals(initial); fv <- stats::fitted(initial)
    eps <- max(.Machine$double.eps, stats::median(abs(e),na.rm=TRUE)^2 * 1e-8)
    variance_model <- stats::lm(log(e^2 + eps) ~ log(abs(fv) + sqrt(eps)))
    logv <- stats::predict(variance_model)
    w <- exp(-logv); w <- w/mean(w)
    model <- stats::lm(formula, data=initial$model, weights=w, na.action=na.action, model=TRUE, x=TRUE, y=TRUE)
  } else {
    model <- stats::lm(formula, data = data, weights = weights, na.action = na.action, model = TRUE, x = TRUE, y = TRUE)
  }

  used <- match(rownames(model$model), rownames(data))
  if (anyNA(used)) .rf_stop("Cannot identify fitted rows.")
  fit_data <- data[used, , drop=FALSE]
  b <- .rf_bounds(fit_data, factors, bounds)
  out <- list(
    call = match.call(), data = fit_data, response = response, factors = factors,
    order = as.integer(order), block = block, estimator = estimator, model = model,
    formula = formula, bounds = b, coding = coding, variance_model = variance_model,
    hierarchy = TRUE, created = Sys.time()
  )
  class(out) <- "rsmFlow_fit"
  out
}

#' @export
predict.rsmFlow_fit <- function(object, newdata = NULL, se.fit = FALSE, interval = "none", level = 0.95, ...) {
  if (is.null(newdata)) newdata <- object$data
  stats::predict(object$model, newdata = newdata, se.fit = se.fit, interval = interval, level = level, ...)
}

#' Decompose residual error into pure error and lack of fit
#'
#' The pure-error reference is obtained from a cell-means model for the unique
#' quantitative-factor settings. When a block is present, the block term is
#' retained in that reference model, so between-block variation is not silently
#' counted as pure error.
# internal core
.rf_lm_lack_of_fit <- function(object) {
  if (!inherits(object, "rsmFlow_fit")) .rf_stop("object must be an rsmFlow_fit.")
  if (object$estimator != "ols") .rf_stop("Formal lack-of-fit decomposition is implemented for OLS fits.")
  if (!is.null(object$model$weights)) return(list(available = FALSE, reason = "Formal pure-error/lack-of-fit decomposition is not reported for weighted least-squares fits."))
  dat <- object$data
  X <- stats::model.matrix(object$model)
  y <- stats::model.response(stats::model.frame(object$model))
  if(nrow(dat)!=length(y) || !identical(rownames(dat),rownames(X)) || any(!is.finite(y)) || any(!is.finite(X))) .rf_stop("Fit rows are not aligned or finite.")
  # Exact binary numeric identity; do not silently merge nearby treatments.
  key <- .rf_condition_key(dat,object$factors)
  cell <- match(key,unique(key)); ncell <- length(unique(cell))
  C <- outer(cell,seq_len(ncell),`==`)*1
  B <- if(is.null(object$block)) matrix(numeric(),nrow(dat),0L) else stats::model.matrix(~b,data=data.frame(b=factor(dat[[object$block]])))
  reference <- cbind(C,B)
  fit <- stats::lm.fit(reference,y)
  # Verify column-space inclusion, not just nonnegative SS difference.
  projected <- qr.resid(fit$qr,X)
  ratios <- sqrt(colSums(projected^2))/pmax(sqrt(colSums(X^2)),.Machine$double.xmin)
  if(any(!is.finite(ratios)) || any(ratios>1e-7)) .rf_stop("Cell-means reference is not nested with the fitted model.")
  ss_pe <- sum(fit$residuals^2); df_pe <- length(y)-fit$rank
  ss_res <- sum(stats::residuals(object$model)^2); df_res <- stats::df.residual(object$model)
  df_lof <- df_res-df_pe; ss_lof <- ss_res-ss_pe
  tolerance <- 1e-8*max(ss_res,ss_pe,sum((y-mean(y))^2)*.Machine$double.eps,.Machine$double.xmin)
  if(ss_lof< -tolerance || df_lof<0) .rf_stop("Non-nested residual decomposition; inspect model and cell identity.")
  ss_lof <- max(0,ss_lof)
  ms_pe <- if(df_pe>0) ss_pe/df_pe else NA_real_
  ms_lof <- if(df_lof>0) ss_lof/df_lof else NA_real_
  available <- df_pe>0 && df_lof>0
  zero_pe <- available && ss_pe <= sum((y-mean(y))^2)*.Machine$double.eps^2*100
  F <- if(available && !zero_pe) ms_lof/ms_pe else NA_real_
  p <- if(!is.na(F)) stats::pf(F,df_lof,df_pe,lower.tail=FALSE) else NA_real_
  list(available=available, test_available=available && !zero_pe,
    reason=if(df_pe<=0) "No pure-error degrees of freedom." else if(df_lof<=0) "No lack-of-fit degrees of freedom." else if(zero_pe) "Pure error is numerically zero; ordinary F inference is not reliable." else NULL,
    pure_error=c(SS=ss_pe,df=df_pe,MS=ms_pe),
    lack_of_fit=c(SS=ss_lof,df=df_lof,MS=ms_lof,F=F,p.value=p),
    residual=c(SS=ss_res,df=df_res),unique_settings=ncell,reference_rank=fit$rank,
    reference=if(is.null(object$block)) "cell-means" else "block + cell-means",
    cell_rule="exact numeric settings; pre-harmonize nominal levels explicitly if required",
    note=if(is.null(object$block)) "Independent homoscedastic errors assumed." else "Additive fixed blocks: reference residual may include block-by-setting interaction; not necessarily within-block replication error.")
}

#' General model diagnostics for response-surface fits
# internal core
.rf_lm_diagnostics <- function(object) {
  if (!inherits(object, "rsmFlow_fit")) .rf_stop("object must be an rsmFlow_fit.")
  m <- object$model
  X <- stats::model.matrix(m)
  X0 <- X[, colnames(X) != "(Intercept)", drop = FALSE]
  vif <- if (ncol(X0) > 1L) vapply(seq_len(ncol(X0)), function(j) {
    z <- X0[, j]; rest <- X0[, -j, drop = FALSE]
    mj <- stats::lm(z ~ rest)
    sst <- sum((z - mean(z))^2)
    R2 <- if (sst > 0) 1 - sum(stats::residuals(mj)^2) / sst else NA_real_
    if (!is.finite(R2)) Inf else if (R2 >= 1) Inf else 1/(1 - R2)
  }, numeric(1)) else setNames(1, colnames(X0))
  if (length(vif)) names(vif) <- colnames(X0)
  res <- stats::residuals(m)
  fit <- stats::fitted(m)
  std <- if (inherits(m, "lm")) stats::rstandard(m) else res/stats::sd(res)
  cook <- if (inherits(m, "lm")) stats::cooks.distance(m) else rep(NA_real_, length(res))
  lev <- if (inherits(m, "lm")) stats::hatvalues(m) else rep(NA_real_, length(res))
  Xs0 <- scale(X0)
  Xs0 <- Xs0[, apply(Xs0, 2, function(z) all(is.finite(z))), drop = FALSE]
  Xsfull <- cbind(`(Intercept)` = 1, Xs0)
  # Compute R2 directly from residuals to avoid summary.lm warnings for exact fits.
  y <- if (inherits(m, "lm")) stats::model.response(stats::model.frame(m)) else NULL
  sst <- if (is.null(y)) NA_real_ else sum((y - mean(y))^2)
  r2 <- if (!is.na(sst) && sst > 0) 1 - sum(res^2)/sst else NA_real_
  rdf <- if (inherits(m, "lm")) stats::df.residual(m) else NA_real_
  df_int <- if (inherits(m, "lm")) as.integer(!is.null(attr(stats::terms(m), "intercept")) && attr(stats::terms(m), "intercept") == 1L) else 0L
  r2adj <- if (!is.na(r2) && !is.na(rdf) && rdf > 0) 1 - (1 - r2) * (length(y) - df_int) / rdf else NA_real_
  list(
    n = length(res), p = ncol(X), rank = qr(X)$rank,
    condition_number_raw = kappa(X),
    condition_number_scaled = kappa(Xsfull),
    vif = vif, residuals = res, fitted = fit, standardized_residuals = std,
    cooks_distance = cook, leverage = lev,
    rmse = sqrt(mean(res^2)), mae = mean(abs(res)),
    r_squared = r2,
    adjusted_r_squared = r2adj,
    lack_of_fit = if (inherits(m, "lm")) rsm_lack_of_fit(object) else list(available = FALSE)
  )
}

#' Audit estimability, collinearity, orthogonality and prediction variance
#' @export
rsm_design_audit <- function(object, grid_n = 15, rotatability = TRUE) {
  if (!inherits(object, "rsmFlow_fit")) .rf_stop("object must be an rsmFlow_fit.")
  X <- stats::model.matrix(object$model)
  p <- ncol(X); r <- qr(X)$rank
  eig <- eigen(crossprod(X), symmetric = TRUE, only.values = TRUE)$values
  orth <- rsm_orthogonality(object)
  pv <- try(rsm_prediction_variance(object, n = grid_n, scaled = TRUE), silent = TRUE)
  pv_summary <- if (inherits(pv, "try-error")) NULL else c(
    mean = mean(pv$prediction_variance), median = stats::median(pv$prediction_variance),
    max = max(pv$prediction_variance), min = min(pv$prediction_variance),
    q90 = stats::quantile(pv$prediction_variance, .90, names = FALSE)
  )
  fds <- if (inherits(pv, "try-error")) NULL else {
    spv <- nrow(X) * pv$prediction_variance
    stats::quantile(spv, probs = c(.1,.25,.5,.75,.9,.95,.99), names = TRUE)
  }
  Xni <- X[, colnames(X) != "(Intercept)", drop = FALSE]
  Xs <- scale(Xni)
  good <- apply(Xs, 2, function(z) all(is.finite(z)))
  Xs <- Xs[, good, drop = FALSE]
  corr_info <- if (ncol(Xs)) crossprod(Xs)/(nrow(Xs)-1) else matrix(1,1,1)
  corr_info <- corr_info + diag(1e-12, ncol(corr_info))
  iev <- eigen(corr_info, symmetric = TRUE, only.values = TRUE)$values
  information_indices <- c(
    D_correlation_index = exp(as.numeric(determinant(corr_info, logarithm = TRUE)$modulus)/ncol(corr_info)),
    A_correlation_index = ncol(corr_info)/sum(diag(solve(corr_info))),
    E_correlation_index = min(iev),
    G_efficiency_percent = if (is.null(pv_summary)) NA_real_ else 100 * p/(nrow(X) * pv_summary[["max"]]),
    I_average_scaled_prediction_variance = if (is.null(pv_summary)) NA_real_ else nrow(X) * pv_summary[["mean"]]
  )
  exact_alias <- try(stats::alias(object$model)$Complete, silent = TRUE)
  if (inherits(exact_alias, "try-error")) exact_alias <- NULL
  diag <- rsm_diagnostics(object)
  ks <- diag$condition_number_scaled
  status <- if (r < p) "non-estimable" else if (!is.finite(ks) || ks > 1000) "severe instability" else if (ks > 100) "caution" else if (orth$max_abs_correlation > .8) "caution" else "usable"
  out <- list(
    estimable = r == p, rank = r, parameters = p, residual_df = stats::df.residual(object$model),
    condition_number_raw = diag$condition_number_raw, condition_number_scaled = ks, information_eigenvalues = eig,
    orthogonality = orth, vif = diag$vif, prediction_variance = pv_summary, fds = fds,
    information_indices = information_indices,
    rotatability = if (rotatability && r == p) try(rsm_rotatability(object), silent = TRUE) else NULL,
    exact_alias = exact_alias,
    status = status,
    notes = c(
      if (r < p) "The second-order model is not fully estimable from this design." else NULL,
      if (ks > 100) "Scaled model-matrix conditioning is poor; coefficient interpretation may be unstable. Emphasize prediction variance and consider augmentation." else NULL,
      if (orth$max_abs_correlation > .8) "Strong term correlation indicates substantial non-orthogonality." else NULL
    )
  )
  class(out) <- "rsmFlow_design_audit"
  out
}
