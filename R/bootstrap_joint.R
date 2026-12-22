# One deterministic replicate. Kept in the namespace for PSOCK workers.
.rf_joint_boot_task <- function(stream, ctx) {
  assign('.Random.seed', stream, envir=.GlobalEnv)
  warns <- character()
  result <- tryCatch(withCallingHandlers({
    n <- nrow(ctx$mu); q <- ncol(ctx$mu)
    idx <- if(ctx$method=='pairs') sample.int(n,n,replace=TRUE) else seq_len(n)
    Y <- switch(ctx$method, pairs=NULL, residual=ctx$mu+ctx$errors[sample.int(n,n,replace=TRUE),,drop=FALSE],
      parametric=ctx$mu+matrix(stats::rnorm(n*q),n,q)%*%ctx$root)
    z <- ctx$object
    for(j in seq_len(q)) {
      r <- ctx$rn[j]; m <- z$fits[[r]]; d <- m$data[idx,,drop=FALSE]
      if(ctx$method!='pairs') d[[r]] <- Y[,j]
      # Identical replicate identifiers across responses, including repeated sampled rows.
      rownames(d) <- as.character(seq_len(n))
      z$fits[[r]] <- .rf_fixed_poly_refit(m,d)
    }
    v <- .rf_joint_boot_stat(z,ctx$args,ctx$continuous,ctx$criterion)
    if(!identical(names(v),ctx$columns)) .rf_stop('Inconsistent bootstrap statistic names.')
    list(value=v,status=if(any(!is.finite(v))) 'partial_or_undefined_statistic' else 'ok')
  },warning=function(w) {warns <<- c(warns,conditionMessage(w)); invokeRestart('muffleWarning')}),error=function(e) list(value=setNames(rep(NA_real_,length(ctx$columns)),ctx$columns),status=conditionMessage(e)))
  result$warnings <- warns; result
}
.rf_joint_boot_stat <- function(object,args,continuous,criterion) {
  fn <- if(continuous) rsm_multi_continuous else rsm_multi_compare
  a <- do.call(fn,c(list(object=object),args))
  f <- object$fits[[1L]]$factors; rn <- object$requested_responses
  cols <- c(paste0('opt_',f),paste0('pred_',rn),'desirability','weighted','distance','quadratic_loss')
  if(continuous) {
    z <- a$best[[criterion]]
    if(is.null(z)) return(setNames(rep(NA_real_,length(cols)),cols))
    return(setNames(c(unname(z$original[f]),unname(z$y[rn]),unname(z$s[c('desirability','weighted','distance','quadratic_loss')])),cols))
  }
  i <- a$solutions$candidate[a$solutions$method==criterion]
  if(!length(i)) return(setNames(rep(NA_real_,length(cols)),cols))
  setNames(c(unname(a$original[i,f]),unname(a$predictions[i,rn]),unlist(a$candidates[i,c('desirability','weighted','distance','quadratic_loss')],use.names=FALSE)),cols)
}
#' Joint fixed-formula bootstrap of multiresponse compromise solutions
#' @param object Complete rsm_fit_many result with identical fitted rows in the same order.
#' @param goals,limits,importance Decision specifications as in rsm_multi_scores.
#' @param B Number of replicates, at least 20.
#' @param method Joint residual vectors, multivariate Gaussian errors, or iid row pairs.
#' @param seed Integer seed; caller RNG restored.
#' @param workers Number of workers; PSOCK requires same installed rsmFlow version on workers.
#' @param conf,min_valid Marginal interval confidence level and minimum valid fraction.
#' @param criterion Criterion used for the compromise.
#' @param continuous Use optional continuous multistart refinement.
#' @param search_args Named additional search arguments (e.g. grid_n, region, block_level).
#' @return Original estimate, joint replicates, intervals, failures, covariance and assumptions.
#' @export
rsm_bootstrap_many <- function(object,goals,limits,importance=NULL,B=999L,method=c('residual','parametric','pairs'),seed=123L,workers=1L,conf=.95,min_valid=.9,criterion=c('desirability','weighted','distance','quadratic_loss'),continuous=FALSE,search_args=list()) {
  method <- match.arg(method); criterion <- match.arg(criterion)
  for(v in list(B,workers)) if(!is.numeric(v)||length(v)!=1L||!is.finite(v)||v<1||v!=floor(v)||v>.Machine$integer.max) .rf_stop('B and workers must be positive integers.')
  if(B<20||workers>B) .rf_stop('Require B >=20 and workers <= B.')
  if(!is.logical(continuous)||length(continuous)!=1L||is.na(continuous)) .rf_stop('continuous must be logical.')
  if(!is.numeric(conf)||length(conf)!=1L||!is.finite(conf)||conf<=0||conf>=1||!is.numeric(min_valid)||length(min_valid)!=1L||!is.finite(min_valid)||min_valid<=0||min_valid>1) .rf_stop('Invalid conf or min_valid.')
  if(!is.list(search_args)||(length(search_args)&&(is.null(names(search_args))||anyNA(names(search_args))||any(!nzchar(names(search_args)))||anyDuplicated(names(search_args))||any(names(search_args)%in%c('object','goals','limits','importance'))))) .rf_stop('Invalid search_args.')
  cc <- rsm_multi_contract(object); if(!cc$ready) .rf_stop('Joint contract not ready.')
  rn <- cc$available; fits <- object$fits[rn]; first <- fits[[1L]]; ids <- rownames(first$data)
  for(m in fits) {
    .rf_ols_contract(m)
    if(is.null(m$polynomial_spec)||.rf_poly_fit_status(m$model)!='regular') .rf_stop('Require regular fixed polynomial fits.')
    if(!identical(rownames(m$data),ids)||!identical(m$data[c(cc$factors,cc$block)],first$data[c(cc$factors,cc$block)])) .rf_stop('Use identical fitted rows and settings; refit with sample_policy="common".')
  }
  if(method=='pairs'&&!is.null(cc$block)) .rf_stop('IID pairs are not supported with fixed blocks.')
  if(is.null(search_args$region)) search_args$region <- 'box'
  if(method=='pairs'&&!identical(search_args$region,'box')) .rf_stop('Pairs bootstrap requires a fixed box region; observed hull changes under resampling.')
  if(method=='pairs') {
    .rf_warn('IID pairs require independent random units; for fixed designs interpret as sensitivity.')
    # Retain every original observed candidate even if omitted by a pairs draw.
    obs <- first$data[cc$factors]; if(!is.null(cc$coding)) obs <- rsm_decode(obs,cc$coding)
    attr(obs,'rsmFlow_coding') <- NULL
    if(!is.null(search_args$candidates)) {
      .rf_factor_contract(search_args$candidates,cc$factors)
      if(!is.null(attr(search_args$candidates,'rsmFlow_coding'))) .rf_stop('Candidates must be in original units.')
      obs <- rbind(obs,search_args$candidates[cc$factors])
    }
    search_args$candidates <- unique(obs)
  }
  if(is.null(search_args$grid_n)) search_args$grid_n <- 9L
  args <- c(list(goals=goals,limits=limits,importance=importance),search_args)
  mu <- do.call(cbind,lapply(fits,function(m) as.numeric(stats::fitted(m$model))))
  E <- do.call(cbind,lapply(fits,function(m) as.numeric(stats::residuals(m$model))))
  colnames(mu) <- colnames(E) <- rn
  df <- vapply(fits,function(m) stats::df.residual(m$model),numeric(1))
  S <- crossprod(sweep(E,2,sqrt(df),'/'))
  ee <- eigen(S,symmetric=TRUE); root <- diag(sqrt(pmax(ee$values,0)),nrow=length(rn))%*%t(ee$vectors)
  errors <- E
  if(method=='residual') {
    H <- do.call(cbind,lapply(fits,function(m) stats::hatvalues(m$model)))
    if(any(!is.finite(H)|H>=1-sqrt(.Machine$double.eps))) .rf_stop('Joint residual bootstrap undefined at unit leverage.')
    errors <- E/sqrt(1-H); errors <- sweep(errors,2,colMeans(errors),'-')
    S <- crossprod(errors)/nrow(errors)
  }
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  est <- .rf_joint_boot_stat(object,args,continuous,criterion)
  if(any(!is.finite(est))) .rf_stop('Original compromise not estimable.')
  streams <- vector('list',B); streams[[1L]] <- get('.Random.seed',envir=.GlobalEnv)
  for(i in seq_len(B)[-1L]) streams[[i]] <- parallel::nextRNGStream(streams[[i-1L]])
  ctx <- list(object=object,rn=rn,mu=mu,errors=errors,root=root,method=method,args=args,continuous=continuous,criterion=criterion,columns=names(est))
  if(workers==1L) ans <- lapply(streams,.rf_joint_boot_task,ctx=ctx) else {
    cl <- parallel::makePSOCKcluster(as.integer(workers)); on.exit(parallel::stopCluster(cl),add=TRUE)
    versions <- parallel::clusterCall(cl,function() as.character(utils::packageVersion('rsmFlow')))
    if(!all(unlist(versions)==as.character(utils::packageVersion('rsmFlow')))) .rf_stop('PSOCK workers must have the same installed rsmFlow version.')
    ans <- parallel::parLapply(cl,streams,.rf_joint_boot_task,ctx=ctx)
  }
  R <- do.call(rbind,lapply(ans,`[[`,'value')); colnames(R) <- names(est)
  status <- vapply(ans,`[[`,character(1),'status')
  list(estimate=est,replicates=R,status=status,warnings=lapply(ans,`[[`,'warnings'),intervals=rsm_bootstrap_intervals(est,R,conf,min_valid=min_valid),error_covariance=if(method=='pairs') NULL else S,method=method,criterion=criterion,seed=seed,workers=workers,B_complete=sum(status=='ok'),conf=conf,B_requested=B,zero_desirability=sum(R[,'desirability']==0,na.rm=TRUE),note='Fixed formulas; same complete rows; conditional marginal percentile intervals. Residual vectors assume independent exchangeable homoscedastic units; Gaussian covariance is a PSD plug-in with diagonal residual variance and approximate off-diagonals for differing formulas. Pairs change the design. No simultaneous region, BCa, post-selection correction or global optimum certificate.')
}
