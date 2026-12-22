.rf_boot_restore <- function(seed) {
  if(!is.numeric(seed)||length(seed)!=1L||!is.finite(seed)||seed<0||seed>.Machine$integer.max||seed!=floor(seed)) .rf_stop("seed must be a nonnegative integer.")
  old <- RNGkind(); exists_seed <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  state <- if(exists_seed) get(".Random.seed",envir=.GlobalEnv,inherits=FALSE) else NULL
  restore <- function() {do.call(RNGkind,as.list(old)); if(exists_seed) assign(".Random.seed",state,envir=.GlobalEnv) else if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)}
  RNGkind("L'Ecuyer-CMRG",normal.kind="Inversion",sample.kind="Rejection"); set.seed(as.integer(seed)); restore
}

#' Marginal percentile and BCa intervals with explicit failure guards
#' @param estimate Named numeric statistic vector.
#' @param replicates Numeric matrix with columns matching estimate.
#' @param conf Confidence level.
#' @param jackknife Optional delete-one statistic matrix; only supply for a justified iid pairs bootstrap and regular statistic.
#' @param min_valid Minimum fraction of finite replicates for percentile intervals.
#' @return Data frame of marginal intervals, valid counts and status. BCa uses type-6 empirical quantiles; no endpoint clamping.
#' @export
rsm_bootstrap_intervals <- function(estimate,replicates,conf=.95,jackknife=NULL,min_valid=.9) {
  if(!is.numeric(estimate)||!length(estimate)||is.null(names(estimate))||anyNA(names(estimate))||anyDuplicated(names(estimate))) .rf_stop("estimate must be a uniquely named numeric vector.")
  mat <- function(x,label) {x <- as.matrix(x); if(!is.numeric(x)||is.null(colnames(x))||anyDuplicated(colnames(x))||!setequal(colnames(x),names(estimate))) .rf_stop(label," columns must match estimate."); x[,names(estimate),drop=FALSE]}
  R <- mat(replicates,"replicates"); J <- if(is.null(jackknife)) NULL else mat(jackknife,"jackknife")
  if(nrow(R)<20L||(!is.null(J)&&nrow(J)<3L)) .rf_stop("Require at least 20 bootstrap replicates and three jackknife rows when supplied.")
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1||!is.numeric(min_valid)||length(min_valid)!=1L||!is.finite(min_valid)||min_valid<=0||min_valid>1) .rf_stop("Invalid conf or min_valid.")
  a <- c((1-conf)/2,(1+conf)/2)
  rows <- lapply(seq_along(estimate),function(j) {
    t0 <- estimate[j]; v <- R[,j]; v <- v[is.finite(v)]; n <- length(v)
    p <- b <- c(NA_real_,NA_real_); z0 <- acc <- NA_real_; ps <- "available"; bs <- if(is.null(J)) "not_requested" else "unavailable"
    if(!is.finite(t0)) ps <- "undefined_estimate" else if(n<20L||n/nrow(R)<min_valid) ps <- "insufficient_valid_replicates" else {
      p <- stats::quantile(v,a,type=6,names=FALSE)
      if(length(unique(v))==1L) ps <- "degenerate_distribution" else if(n<nrow(R)) ps <- "conditional_on_valid_replicates"
    }
    if(!is.null(J)) {
      if(!is.finite(t0)||n!=nrow(R)||any(!is.finite(J[,j]))) bs <- "incomplete_or_undefined" else if(length(unique(v))==1L) bs <- "degenerate_distribution" else {
        # Strict-less convention as in boot.ci. No fabricated finite bias correction.
        frac <- mean(v<t0); u <- mean(J[,j])-J[,j]; scale <- max(abs(u))
        if(frac<=0||frac>=1) bs <- "infinite_bias_correction" else if(!is.finite(scale)||scale<=0) bs <- "zero_jackknife_variation" else {
          u <- u/scale; acc <- sum(u^3)/(6*sum(u^2)^(3/2)); z0 <- stats::qnorm(frac)
          q <- z0+stats::qnorm(a); den <- 1-acc*q; adj <- stats::pnorm(z0+q/den)
          if(any(!is.finite(adj))||any(den<=0)||adj[1]>=adj[2]||adj[1]<=1/(n+1)||adj[2]>=n/(n+1)) bs <- "unstable_adjusted_tails" else {b <- stats::quantile(v,adj,type=6,names=FALSE); bs <- "available"}
        }
      }
    }
    data.frame(statistic=names(estimate)[j],estimate=unname(t0),valid=n,total=nrow(R),percentile_lower=p[1],percentile_upper=p[2],percentile_status=ps,bca_lower=b[1],bca_upper=b[2],bca_status=bs,bias_correction=z0,acceleration=acc)
  })
  do.call(rbind,rows)
}

.rf_boot_optimum_stat <- function(object,block_level,response_price,factor_cost,fixed_cost,baseline) {
  a <- rsm_efficiency_extrema(object,response_price,factor_cost,fixed_cost,baseline,block_level)
  ca <- rsm_canonical_details(object,block_level=block_level); f <- object$factors
  point <- function(p,prefix) setNames(c(unname(p$solution_original),p$predicted),paste0(prefix,c(f,"_predicted")))
  z <- c(point(a$technical$minimum,"technical_min_"),point(a$technical$maximum,"technical_max_"))
  if(!is.null(a$economic)) for(s in c("minimum","maximum")) {p <- a$economic[[s]]; z <- c(z,point(p,paste0("economic_",s,"_")),setNames(p$profit,paste0("economic_",s,"_profit")))}
  ok <- ca$status=="unique" && isTRUE(ca$representative_inside_box)
  ans <- c(z,setNames(if(ok) unname(ca$stationary_point_original) else rep(NA_real_,length(f)),paste0("stationary_",f)),stationary_predicted=if(ok) ca$stationary_response else NA_real_,setNames(unname(ca$eigenvalues),paste0("eigen_standardized_",seq_along(f))))
  attr(ans,"stationary_status") <- if(ok) "unique_inside" else if(ca$status=="unique") "unique_outside" else ca$status
  ans
}

#' Reproducible bootstrap for fixed Gaussian polynomial specifications
#' @param object Fully estimable unweighted Gaussian OLS fit from rsm_fit_polynomial.
#' @param B Number of replicates (at least 20).
#' @param method Residual, Gaussian parametric, or iid pairs bootstrap.
#' @param conf Marginal confidence level.
#' @param seed Nonnegative integer seed; caller RNG restored.
#' @param statistic Optional deterministic function of one refitted object returning a uniquely named numeric vector. Default includes technical/economic extremes and canonical quantities.
#' @param block_level,response_price,factor_cost,fixed_cost,baseline Passed to default statistic.
#' @param bca Request BCa by iid delete-one jackknife; only unblocked pairs supported.
#' @param regular Explicit assertion that the statistic is regular and iid pairs are scientifically justified. Required for BCa.
#' @param min_valid Minimum proportion of finite replicates for percentile intervals.
#' @return Estimates, replicates, failure statuses, jackknife and marginal intervals.
#' @export
rsm_bootstrap_polynomial <- function(object,B=999L,method=c("residual","parametric","pairs"),conf=.95,seed=123L,statistic=NULL,
                                     block_level=NULL,response_price=NULL,factor_cost=NULL,fixed_cost=0,baseline=NULL,bca=FALSE,regular=FALSE,min_valid=.9) {
  method <- match.arg(method); .rf_ols_contract(object)
  if(is.null(object$polynomial_spec)) .rf_stop("Use rsm_fit_polynomial for fixed-specification bootstrap.")
  if(!is.numeric(B)||length(B)!=1L||!is.finite(B)||B<20||B!=floor(B)||B>.Machine$integer.max) .rf_stop("B must be an integer >=20.")
  if(!is.logical(bca)||length(bca)!=1L||is.na(bca)||!is.logical(regular)||length(regular)!=1L||is.na(regular)) .rf_stop("bca and regular must be logical scalars.")
  if(bca&&(method!="pairs"||!is.null(object$block)||!regular||is.null(statistic))) .rf_stop("BCa requires an explicit regular custom statistic, justified iid unblocked pairs and regular=TRUE; default optimum coordinates can be nonregular.")
  if(method=="pairs"&&!is.null(object$block)) .rf_stop("IID pairs are not supported with fixed blocks in this API; use residual or parametric under appropriate assumptions.")
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1||!is.numeric(min_valid)||length(min_valid)!=1L||!is.finite(min_valid)||min_valid<=0||min_valid>1) .rf_stop("Invalid conf or min_valid.")
  if(is.null(statistic)) statistic <- function(m) .rf_boot_optimum_stat(m,block_level,response_price,factor_cost,fixed_cost,baseline)
  if(!is.function(statistic)) .rf_stop("statistic must be a function.")
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  d <- object$data; y <- object$response; n <- nrow(d); mu <- as.numeric(stats::fitted(object$model)); e <- as.numeric(stats::residuals(object$model)); h <- stats::hatvalues(object$model); sigma <- stats::sigma(object$model)
  if(!is.finite(sigma)||sigma<=0||.rf_poly_fit_status(object$model)!="regular") .rf_stop("Bootstrap requires nondegenerate residual variation.")
  if(method=="residual") {if(any(!is.finite(h)|h>=1-sqrt(.Machine$double.eps))) .rf_stop("Residual bootstrap undefined at unit leverage."); e <- e/sqrt(1-h); e <- e-mean(e)}
  if(method=="pairs") .rf_warn("IID pairs change the design matrix; justify random independent units or interpret as sensitivity analysis.")
  validate <- function(v,cols=NULL) {
    if(!is.numeric(v)||!is.null(dim(v))||!length(v)||is.null(names(v))||anyNA(names(v))||any(!nzchar(names(v)))||anyDuplicated(names(v))||(!is.null(cols)&&!setequal(names(v),cols))) .rf_stop("statistic must return a consistently named numeric vector.")
    st <- attr(v,"stationary_status"); if(!is.null(cols)) v <- v[cols]; v[!is.finite(v)] <- NA_real_; if(!is.null(st)) attr(v,"stationary_status") <- st; v
  }
  est <- validate(statistic(object)); cols <- names(est)
  R <- matrix(NA_real_,B,length(est),dimnames=list(NULL,cols)); status <- rep("ok",B); warnings <- vector("list",B); stationary_status <- rep(NA_character_,B)
  run <- function(db) validate(statistic(.rf_fixed_poly_refit(object,db)),cols)
  # Independent deterministic RNG substreams for each replicate; supports later parallel dispatch.
  stream <- get(".Random.seed",envir=.GlobalEnv)
  for(i in seq_len(B)) {
    assign(".Random.seed",stream,envir=.GlobalEnv); stream <- parallel::nextRNGStream(stream)
    db <- d; if(method=="pairs") db <- d[sample.int(n,n,replace=TRUE),,drop=FALSE] else db[[y]] <- mu+if(method=="residual") sample(e,n,replace=TRUE) else stats::rnorm(n,sd=sigma)
    v <- tryCatch(withCallingHandlers(run(db),warning=function(w) {warnings[[i]] <<- c(warnings[[i]],conditionMessage(w)); invokeRestart("muffleWarning")}),error=function(e)e)
    if(inherits(v,"error")) status[i] <- conditionMessage(v) else {R[i,] <- v; if(!is.null(attr(v,"stationary_status"))) stationary_status[i] <- attr(v,"stationary_status"); if(anyNA(v)) status[i] <- "partial_or_undefined_statistic"}
  }
  J <- NULL; js <- NULL
  if(bca) {
    J <- matrix(NA_real_,n,length(est),dimnames=list(NULL,cols)); js <- rep("ok",n)
    for(i in seq_len(n)) {v <- tryCatch(run(d[-i,,drop=FALSE]),error=function(e)e); if(inherits(v,"error")) js[i] <- conditionMessage(v) else {J[i,] <- v; if(anyNA(v)) js[i] <- "partial_or_undefined_statistic"}}
  }
  ci <- rsm_bootstrap_intervals(est,R,conf,J,min_valid)
  list(estimate=est,replicates=R,status=status,warnings=warnings,stationary_status=stationary_status,intervals=ci,jackknife=J,jackknife_status=js,method=method,seed=seed,B_requested=B,B_complete=sum(status=="ok"),conf=conf,
       note="Fixed selected formula and original declared bounds; no post-selection adjustment. Residual bootstrap assumes exchangeable homoscedastic independent errors; parametric assumes Gaussian errors; pairs assumes iid rows. Percentile intervals with invalid replicates are conditional on success, not unconditional. Stationary coordinates require a unique in-box point. Boundary, tied or flat optima may be nonregular. BCa is limited to explicitly justified regular iid pairs statistics. Execution serial; streams prepared for later parallel support.")
}
