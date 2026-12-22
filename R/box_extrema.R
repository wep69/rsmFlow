#' Exact box-constrained extrema for a low-dimensional quadratic polynomial
#' @param object A fully estimable Gaussian polynomial fit with two or three factors.
#' @param response_price Positive scalar output price, in response units.
#' @param factor_cost Optional named vector of linear marginal costs, in the
#'   units of the fitted factors. Defaults to zero cost.
#' @return Minimum and maximum, including factor coordinates, predicted response,
#'   linear-cost-adjusted objective, and evaluated candidates.
#' @export
rsm_box_extrema <- function(object,response_price=1,factor_cost=NULL) {
  q <- .rf_quadratic(object); f <- object$factors; k <- length(f)
  if(!k %in% c(2L,3L)) .rf_stop("Box enumeration supports two or three factors.")
  if(length(response_price)!=1L || !is.finite(response_price) || response_price<=0) .rf_stop("response_price must be positive.")
  if(is.null(factor_cost)) factor_cost <- setNames(rep(0,k),f)
  if(!is.numeric(factor_cost) || anyDuplicated(names(factor_cost)) || !setequal(names(factor_cost),f) || any(!is.finite(factor_cost))) .rf_stop("Provide one finite named cost per factor.")
  cst <- factor_cost[f]; mid <- object$bounds$upper/2+object$bounds$lower/2
  half <- object$bounds$upper/2-object$bounds$lower/2
  B <- response_price*q$B*outer(half,half)
  g <- half*(response_price*as.vector(q$b+2*q$B%*%mid)-cst)
  if(any(!is.finite(c(B,g))) || any(half<=0)) .rf_stop("Extrema geometry is not finite; fit in coded units.")
  # Each coordinate is free (0) or fixed at its lower (-1) or upper (+1) bound.
  faces <- as.matrix(expand.grid(rep(list(c(-1,0,1)),k)))
  rows <- list(); tol <- 1e-9
  for(i in seq_len(nrow(faces))) {
    z <- as.numeric(faces[i,]); free <- which(z==0); fixed <- which(z!=0)
    if(length(free)) {
      rhs <- g[free]+if(length(fixed)) 2*as.vector(B[free,fixed,drop=FALSE]%*%z[fixed]) else 0
      A <- 2*B[free,free,drop=FALSE]
      if(qr(A)$rank<length(free)) next # singular stationary affine sets meet a lower-dimensional face
      zz <- tryCatch(as.vector(solve(A,-rhs)),error=function(e) rep(NA_real_,length(free)))
      if(any(!is.finite(zz)) || any(abs(zz)>1+tol)) next
      z[free] <- pmin(1,pmax(-1,zz))
    }
    x <- setNames(mid+half*z,f); y <- .rf_predict_scalar(object,x)
    rows[[length(rows)+1L]] <- c(x,predicted=y,objective=response_price*y-sum(cst*x))
  }
  candidates <- as.data.frame(do.call(rbind,rows),check.names=FALSE)
  if(any(!is.finite(as.matrix(candidates)))) .rf_stop("Nonfinite candidate; inspect fit.")
  point <- function(i) list(solution=setNames(as.numeric(unlist(candidates[i,f,drop=FALSE])),f),predicted=candidates$predicted[i],objective=candidates$objective[i])
  list(minimum=point(which.min(candidates$objective)),maximum=point(which.max(candidates$objective)),candidates=candidates,
    note="Quadratic box enumeration; optima may be nonunique. Economic objective excludes constant fixed costs. Factor costs must match analysis units.")
}

#' Bootstrap Gaussian box extrema and stationary-point uncertainty
#' @param object Unweighted Gaussian OLS fit.
#' @param B Number of bootstrap replicates.
#' @param method Residual, parametric Gaussian, or pairs resampling.
#' @param conf Marginal confidence level.
#' @param seed Integer random seed.
#' @param response_price,factor_cost Passed to rsm_box_extrema.
#' @return Replicate-level extrema, stationary classifications, failures and percentile intervals.
#' @export
rsm_bootstrap_extrema <- function(object,B=999L,method=c("residual","parametric","pairs"),conf=.95,seed=123L,response_price=1,factor_cost=NULL) {
  method <- match.arg(method)
  if(!inherits(object,"rsmFlow_fit") || object$estimator!="ols" || !is.null(object$model$weights)) .rf_stop("Requires unweighted Gaussian OLS.")
  if(length(B)!=1L || !is.finite(B) || B<2 || B!=as.integer(B)) .rf_stop("B must be an integer >=2.")
  if(length(conf)!=1L || !is.finite(conf) || conf<=0 || conf>=1) .rf_stop("Invalid confidence level.")
  if(stats::df.residual(object$model)<=0) .rf_stop("Residual degrees of freedom required.")
  if(method=="pairs") .rf_warn("Pairs resampling alters the designed matrix; use only for justified random units or sensitivity analysis.")
  est <- rsm_box_extrema(object,response_price,factor_cost)
  d <- object$data; f <- object$factors; y <- object$response; n <- nrow(d)
  e <- stats::residuals(object$model); mu <- stats::fitted(object$model)
  if(length(e)!=n || length(mu)!=n) .rf_stop("Refit data and fitted rows are not aligned.")
  h <- stats::hatvalues(object$model)
  if(method=="residual" && any(h>=1-sqrt(.Machine$double.eps))) .rf_stop("Residual bootstrap undefined at unit leverage.")
  if(method=="residual") {e <- e/sqrt(1-h); e <- e-mean(e)}
  set.seed(seed)
  cols <- c(paste0("min_",f),"min_predicted","min_objective",paste0("max_",f),"max_predicted","max_objective",paste0("stationary_",f),paste0("eigen_coded_",seq_along(f)),"stationary_predicted")
  vals <- matrix(NA_real_,B,length(cols),dimnames=list(NULL,cols)); status <- rep("ok",B); nature <- rep(NA_character_,B); inside <- rep(NA,B)
  for(i in seq_len(B)) {
    db <- d
    if(method=="pairs") db <- d[sample.int(n,n,replace=TRUE),,drop=FALSE] else db[[y]] <- mu+if(method=="parametric") stats::rnorm(n,sd=stats::sigma(object$model)) else sample(e,n,replace=TRUE)
    z <- tryCatch({fit <- .rf_refit_model(object,db); op <- rsm_box_extrema(fit,response_price,factor_cost); list(fit=fit,op=op)},error=function(e)e)
    if(inherits(z,"error")) {status[i] <- conditionMessage(z); next}
    a <- z$op; vals[i,seq_len(2*(length(f)+2L))] <- c(a$minimum$solution,a$minimum$predicted,a$minimum$objective,a$maximum$solution,a$maximum$predicted,a$maximum$objective)
    ca <- tryCatch(rsm_canonical(z$fit),error=function(e)e)
    if(!inherits(ca,"error")) {nature[i] <- ca$nature; inside[i] <- ca$inside_region; vals[i,paste0("eigen_coded_",seq_along(f))] <- ca$coded_eigenvalues; if(isTRUE(ca$inside_region)) vals[i,c(paste0("stationary_",f),"stationary_predicted")] <- c(ca$stationary_point,ca$predicted_response)}
  }
  alpha <- (1-conf)/2; counts <- colSums(is.finite(vals))
  ci <- t(apply(vals,2,function(x) if(sum(is.finite(x))>=2) stats::quantile(x[is.finite(x)],c(alpha,1-alpha),names=FALSE) else c(NA_real_,NA_real_)))
  colnames(ci) <- c("lower","upper")
  if(any(status!="ok")) .rf_warn("Some replicates failed; inspect status and valid counts.")
  list(estimate=est,intervals=ci,valid_per_statistic=counts,replicates=as.data.frame(vals),status=status,stationary_nature=nature,stationary_inside=inside,B_requested=B,B_valid=sum(status=="ok"),method=method,conf=conf,
    note="Marginal percentile intervals; stationary coordinates conditional on a unique in-box point, not unconditional confidence intervals. Fixed selected specification; model-search uncertainty excluded. Boundary/flat optima may yield nonregular inference.")
}
