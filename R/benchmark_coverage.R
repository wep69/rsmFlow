#' Plan a bootstrap coverage study on baseline quadratic surfaces
#' @param repetitions Number of independent data sets per scenario.
#' @param seed Master seed for data and bootstrap seeds.
#' @return Baseline task plan with separate reproducible bootstrap seeds.
#' @export
rsm_coverage_plan <- function(repetitions=2L,seed=20261210L) {
  p <- rsm_benchmark_plan(repetitions,seed)
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  # First draw is the same data-seed draw as the baseline plan.
  invisible(sample.int(.Machine$integer.max,nrow(p),replace=FALSE))
  b <- sample.int(.Machine$integer.max,2L*nrow(p),replace=FALSE)
  b <- b[!b %in% p$seed]; if(length(b)<nrow(p)) .rf_stop('Unable to allocate disjoint seeds.')
  p$bootstrap_seed <- b[seq_len(nrow(p))]; p
}

.rf_coverage_truth <- function(task,f,price,cost) {
  t <- .rf_benchmark_truth(task$k,task$geometry); a <- -t$curvature; cen <- t$center
  # Separable economic criterion in the common coded cube; baseline -1.
  profit <- function(z) price*t$mu(matrix(z,nrow=1L))-sum(cost*(z+1))
  ec <- vapply(seq_along(f),function(j) {
    z <- c(-1,1); if(a[j]>0) z <- c(z,max(-1,min(1,cen[j]-cost[j]/(2*price*a[j]))))
    z[which.max(-price*a[j]*(z-cen[j])^2-cost[j]*(z+1))]
  },numeric(1))
  c(setNames(t$maximum,paste0('technical_',f)),technical_value=t$value,
    setNames(ec,paste0('economic_',f)),economic_profit=profit(ec))
}
.rf_coverage_stat <- function(fit,price,cost) {
  a <- rsm_efficiency_extrema(fit,response_price=price,factor_cost=cost)
  f <- fit$factors; t <- a$technical$maximum; e <- a$economic$maximum
  c(setNames(unname(t$solution_original),paste0('technical_',f)),technical_value=t$predicted,
    setNames(unname(e$solution_original),paste0('economic_',f)),economic_profit=e$profit)
}

#' Run a marginal bootstrap coverage and decision stability study
#' @param plan Plan from rsm_coverage_plan, optionally subsetted.
#' @param B Bootstrap replicates per task and method (at least 20).
#' @param schemes Distinct methods: fixed full, selected formula fixed, or selection repeated within bootstrap.
#' @param methods Distinct residual, parametric or pairs resampling schemes.
#' @param conf Marginal confidence level.
#' @param min_valid Required fraction of finite bootstrap replicates.
#' @param selection_method Hierarchical selection criterion used in both selected schemes.
#' @param alpha Partial F threshold.
#' @param response_price Positive output price in simulation units.
#' @param cost_per_factor Nonnegative marginal cost in coded units (common to all factors).
#' @return Long table of task, method, statistic, truth, estimate, endpoints, coverage, stability and failure status.
#' @export
rsm_coverage_run <- function(plan,B=199L,schemes=c('fixed','selected_fixed','selected_reselect'),
                            methods=c('residual','parametric'),conf=.95,min_valid=.9,
                            selection_method='partial_F',alpha=.05,response_price=2,cost_per_factor=.4) {
  allowed <- c('fixed','selected_fixed','selected_reselect'); bs <- c('residual','parametric','pairs')
  valid_set <- function(x,a) is.character(x)&&length(x)>0L&&!anyNA(x)&&!anyDuplicated(x)&&all(x%in%a)
  scalar <- function(x) is.numeric(x)&&length(x)==1L&&is.finite(x)
  if(!valid_set(schemes,allowed)||!valid_set(methods,bs)||!valid_set(selection_method,c('partial_F','AIC','AICc','BIC','PRESS','CV_RMSE'))||length(selection_method)!=1L) .rf_stop('Invalid coverage method or selection scheme.')
  .rf_design_count(B,'B',20L)
  if(!scalar(conf)||conf<=0||conf>=1||!scalar(min_valid)||min_valid<=0||min_valid>1||!scalar(alpha)||alpha<=0||alpha>=1||!scalar(response_price)||response_price<=0||!scalar(cost_per_factor)||cost_per_factor<0) .rf_stop('Invalid coverage controls or prices.')
  if(!is.data.frame(plan)||!nrow(plan)||!all(c('task','seed','bootstrap_seed')%in%names(plan))||anyNA(plan[c('task','seed','bootstrap_seed')])||anyDuplicated(plan$task)||anyDuplicated(c(plan$seed,plan$bootstrap_seed))||!is.numeric(plan$bootstrap_seed)||any(!is.finite(plan$bootstrap_seed)|plan$bootstrap_seed<0|plan$bootstrap_seed>.Machine$integer.max|plan$bootstrap_seed!=floor(plan$bootstrap_seed))||'truth_type'%in%names(plan)) .rf_stop('Use distinct baseline coverage tasks and disjoint seeds.')
  rows <- list()
  for(i in seq_len(nrow(plan))) {
    task <- plan[i,,drop=FALSE]; .rf_benchmark_task(task)
    f <- paste0('x',seq_len(task$k)); cost <- setNames(rep(cost_per_factor,length(f)),f)
    truth <- .rf_coverage_truth(task,f,response_price,cost)
    d <- tryCatch(rsm_benchmark_data(task,grid_n=2L),error=function(e)e)
    for(scheme in schemes) for(method in methods) {
      warnings <- character(); stage <- 'generation'; fit_rank <- NA_integer_
      z <- tryCatch(withCallingHandlers({
        if(inherits(d,'error')) stop(d)
        stage <- 'fit'
        fitfun <- function(dat,select) {
          m <- rsm_fit_polynomial(dat,'y',f,bounds=d$bounds,select=select,selection_method=selection_method,alpha=alpha,na_policy='fail')
          if(select && m$selection_status%in%c('criterion_unavailable','undefined_residual_variance','undefined_partial_tests')) .rf_stop('Incomplete model selection: ',m$selection_status)
          m
        }
        fit <- fitfun(d$train,scheme!='fixed'); fit_rank <- fit$model$rank
        stat <- function(m) .rf_coverage_stat(if(scheme=='selected_reselect') fitfun(m$data,TRUE) else m,response_price,cost)
        stage <- 'bootstrap'
        boot <- rsm_bootstrap_polynomial(fit,B=B,method=method,conf=conf,seed=task$bootstrap_seed,statistic=stat,min_valid=min_valid)
        stage <- 'evaluation'; ci <- boot$intervals; v <- boot$replicates[,names(truth),drop=FALSE]
        if(!identical(as.character(ci$statistic),names(truth))) .rf_stop('Unaligned bootstrap targets.')
        # Boundary mass and coordinate variability describe bootstrap stability, not confidence regions.
        coord <- grepl('^(technical|economic)_x[0-9]+$',names(truth))
        boundary <- vapply(seq_along(truth),function(j) {q <- v[,j]; q <- q[is.finite(q)]; if(coord[j]&&length(q)) mean(abs(q)>=1-1e-8) else NA_real_},numeric(1))
        spread <- vapply(seq_along(truth),function(j) {q <- v[,j]; q <- q[is.finite(q)]; if(length(q)>1L) stats::sd(q) else NA_real_},numeric(1))
        # Numerical allowance only for coordinate endpoints; not a scientific tolerance.
        eps <- ifelse(coord,1e-10,0); available <- is.finite(ci$percentile_lower)&is.finite(ci$percentile_upper)
        covered <- rep(NA, length(truth)); covered[available] <- truth[available]>=ci$percentile_lower[available]-eps[available] & truth[available]<=ci$percentile_upper[available]+eps[available]
        data.frame(statistic=names(truth),truth=unname(truth),estimate=ci$estimate,lower=ci$percentile_lower,upper=ci$percentile_upper,available=available,covered=covered,
                   valid=ci$valid,interval_status=ci$percentile_status,bootstrap_sd=spread,boundary_mass=boundary,B_complete=boot$B_complete)
      },warning=function(w){warnings <<- c(warnings,conditionMessage(w)); invokeRestart('muffleWarning')}),error=function(e)e)
      failed <- inherits(z,'error'); msg <- if(failed) conditionMessage(z) else ''
      if(failed) z <- data.frame(statistic=names(truth),truth=unname(truth),estimate=NA_real_,lower=NA_real_,upper=NA_real_,available=FALSE,covered=NA,valid=0L,interval_status='task_failed',bootstrap_sd=NA_real_,boundary_mass=NA_real_,B_complete=0L)
      rows[[length(rows)+1L]] <- data.frame(task,scheme=scheme,method=method,B=B,conf=conf,selection_method=selection_method,alpha=alpha,response_price=response_price,cost_per_factor=cost_per_factor,min_valid=min_valid,rank=fit_rank,status=if(failed) 'failed' else 'completed',stage=if(failed) stage else '',message=msg,warnings=paste(unique(warnings),collapse=' | '),z,stringsAsFactors=FALSE,row.names=NULL)
    }
  }
  out <- do.call(rbind,rows); rownames(out)<-NULL; out
}

#' Summarize coverage with explicit denominators and Monte Carlo error
#' @param results Long table from rsm_coverage_run.
#' @return Scenario-wise availability, conditional coverage, coverage-and-availability, width, bias, RMSE, bootstrap variability and boundary mass.
#' @export
rsm_coverage_summary <- function(results) {
  keys <- c('scenario','scheme','method','statistic','B','conf','selection_method','alpha','response_price','cost_per_factor','min_valid')
  req <- c(keys,'task','status','available','covered','lower','upper','estimate','truth','bootstrap_sd','boundary_mass')
  if(!is.data.frame(results)||!nrow(results)||!all(req%in%names(results))||anyNA(results[c(keys,'task','status','available')])||anyDuplicated(results[c(keys,'task')])||!is.logical(results$available)||!is.logical(results$covered)||any(results$available!=!is.na(results$covered))) .rf_stop('Invalid coverage results.')
  groups <- split(seq_len(nrow(results)),do.call(interaction,c(unname(as.list(results[keys])),list(drop=TRUE))))
  meanf <- function(x) {x<-x[is.finite(x)]; if(length(x)) mean(x) else NA_real_}
  mc <- function(p,n) if(n>0L) sqrt(p*(1-p)/n) else NA_real_
  out <- lapply(groups,function(ix) {
    d <- results[ix,,drop=FALSE]; n <- nrow(d); m <- sum(d$available); h <- sum(d$covered,na.rm=TRUE); p <- if(m) h/m else NA_real_
    e <- d$estimate-d$truth
    data.frame(d[1L,keys,drop=FALSE],requested=n,available=m,covered=h,task_failures=sum(d$status=='failed'),availability=m/n,availability_mcse=mc(m/n,n),conditional_coverage=p,conditional_mcse=mc(p,m),coverage_and_availability=h/n,coverage_and_availability_mcse=mc(h/n,n),mean_width=meanf(d$upper-d$lower),bias=meanf(e),rmse=sqrt(meanf(e^2)),mean_bootstrap_sd=meanf(d$bootstrap_sd),mean_boundary_mass=meanf(d$boundary_mass),row.names=NULL)
  })
  z <- do.call(rbind,out); rownames(z)<-NULL; z
}
