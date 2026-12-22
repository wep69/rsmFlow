#' Reproducible scenario plan for polynomial response-surface benchmarks
#' @param repetitions Number of independent datasets per scenario (1 to 10000).
#' @param seed Nonnegative integer master seed; caller RNG is restored.
#' @return Data frame of 80 scenarios, crossed with repetitions, with stable task IDs and seeds.
#' @references Morris, White and Crowther (2019), doi:10.1002/sim.8086.
#' @export
rsm_benchmark_plan <- function(repetitions=2L,seed=20261210L) {
  .rf_design_count(repetitions,'repetitions',1L)
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  designs <- data.frame(k=c(2L,2L,3L,3L,3L),design=c('ccf','cci','ccf','cci','bbd'),stringsAsFactors=FALSE)
  s <- merge(designs,expand.grid(geometry=c('interior','boundary','external','saddle'),sigma=c(.1,.3),heteroscedastic=c(FALSE,TRUE),KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE),by=NULL,sort=FALSE)
  s$scenario <- seq_len(nrow(s)); n <- nrow(s)
  p <- s[rep(seq_len(n),each=repetitions),,drop=FALSE]
  p$replicate <- rep(seq_len(repetitions),times=n)
  p$task <- sprintf('S%03d_R%05d',p$scenario,p$replicate)
  p$seed <- sample.int(.Machine$integer.max,nrow(p),replace=FALSE)
  rownames(p) <- NULL; p
}

.rf_benchmark_truth <- function(k,geometry) {
  a <- seq(.8,1.4,length.out=k); center <- seq(.25,-.25,length.out=k)
  if(geometry=='boundary') center[1] <- 1
  if(geometry=='external') center[1] <- 1.4
  if(geometry=='saddle') {a[k] <- -a[k]; center[k] <- -.2}
  # Separable truth; maximum on closed cube is analytic coordinate by coordinate.
  mu <- function(X) 10-rowSums(sweep(sweep(as.matrix(X),2,center,'-')^2,2,a,'*'))
  z <- pmin(1,pmax(-1,center)); convex <- a<0
  z[convex] <- ifelse(center[convex]<0,1,-1)
  list(mu=mu,maximum=z,value=mu(matrix(z,nrow=1)),center=center,curvature=-a)
}
.rf_benchmark_task <- function(task) {
  cols <- c('k','design','geometry','sigma','heteroscedastic','scenario','replicate','task','seed')
  if(!is.data.frame(task)||nrow(task)!=1L||!all(cols%in%names(task))||anyNA(task[cols])) .rf_stop('Supply one complete row from rsm_benchmark_plan.')
  if(!is.numeric(task$k)||!task$k%in%c(2L,3L)||!task$design%in%c('ccf','cci','bbd')||(task$k==2L&&task$design=='bbd')||!task$geometry%in%c('interior','boundary','external','saddle')||!is.numeric(task$sigma)||!is.finite(task$sigma)||task$sigma<=0||!is.logical(task$heteroscedastic)) .rf_stop('Invalid benchmark scenario.')
  for(nm in c('scenario','replicate')) if(!is.numeric(task[[nm]])||!is.finite(task[[nm]])||task[[nm]]<1||task[[nm]]!=floor(task[[nm]])) .rf_stop('Invalid scenario or replicate identifier.')
  if(!is.character(task$task)||!nzchar(task$task)) .rf_stop('Invalid task identifier.')
  if("truth_type" %in% names(task)) {
    if(!is.character(task$truth_type)||is.na(task$truth_type)||!task$truth_type %in% names(.rf_stress_geometries)) .rf_stop('Invalid stress truth type.')
    if(task$geometry != unname(.rf_stress_geometries[task$truth_type])) .rf_stop('Geometry does not match stress truth type.')
  }
  invisible(task)
}

#' Generate training data and independent evaluation targets for a benchmark task
#' @param task One row from rsm_benchmark_plan or rsm_benchmark_stress_plan.
#' @param grid_n Number of evaluation levels per factor (2 to 31).
#' @return Training design and noisy response, fixed cube grid and true mean, analytic box maximum, and task metadata.
#' @export
rsm_benchmark_data <- function(task,grid_n=9L) {
  .rf_benchmark_task(task); .rf_design_count(grid_n,'grid_n',2L)
  if(grid_n>31L) .rf_stop('grid_n must be <=31.')
  restore <- .rf_boot_restore(task$seed); on.exit(restore(),add=TRUE)
  f <- paste0('x',seq_len(task$k)); truth <- .rf_benchmark_task_truth(task)
  d <- as.data.frame(rsm_classical_design(f,task$design,n0=5L))[,f,drop=FALSE]
  mu <- truth$mu(d); s <- task$sigma*if(task$heteroscedastic) exp(.5*d[[f[1L]]]) else 1
  d$y <- mu+stats::rnorm(nrow(d),sd=s)
  grid <- expand.grid(setNames(rep(list(seq(-1,1,length.out=grid_n)),length(f)),f),KEEP.OUT.ATTRS=FALSE)
  list(task=task,train=d,train_mean=mu,train_sd=rep_len(s,nrow(d)),grid=grid,grid_mean=truth$mu(grid),factors=f,
       true_maximum=setNames(truth$maximum,f),true_maximum_value=truth$value,
       bounds=list(lower=setNames(rep(-1,length(f)),f),upper=setNames(rep(1,length(f)),f)),grid_n=grid_n,
       note='Fixed evaluation grid of true means, not noisy observations or training CV. Equal cube region, unequal run counts; some grid points lie outside the design hull.')
}

#' Evaluate predictions and decisions against known simulation truth
#' @param data Result of rsm_benchmark_data.
#' @param prediction Finite predictions for every evaluation grid row in original order.
#' @param optimum Named vector of candidate maximum coordinates in coded cube units.
#' @return Named numeric vector of grid RMSE, MAE, signed bias, optimum distance, regret and true response at the fitted optimum.
#' @export
rsm_benchmark_metrics <- function(data,prediction,optimum) {
  if(!is.list(data)||is.null(data$task)||is.null(data$grid_mean)||is.null(data$true_maximum)) .rf_stop('Supply benchmark data.')
  f <- data$factors; y <- data$grid_mean
  if(!is.numeric(prediction)||length(prediction)!=length(y)||any(!is.finite(prediction))) .rf_stop('Predictions must be finite and aligned to all grid rows.')
  if(!is.numeric(optimum)||is.null(names(optimum))||anyDuplicated(names(optimum))||!setequal(names(optimum),f)||any(!is.finite(optimum))||any(abs(optimum)>1+1e-8)) .rf_stop('Optimum must be a finite named point within the cube.')
  optimum <- pmin(1,pmax(-1,optimum[f])); e <- as.numeric(prediction)-y
  truth <- .rf_benchmark_task_truth(data$task)
  value <- truth$mu(matrix(optimum,nrow=1)); regret <- data$true_maximum_value-value
  if(regret< -1e-10) .rf_stop('Negative regret exceeds numeric tolerance; inspect truth.')
  c(grid_rmse=sqrt(mean(e^2)),grid_mae=mean(abs(e)),grid_bias=mean(e),optimum_distance=sqrt(sum((optimum-data$true_maximum)^2)),regret=max(0,regret),true_response_at_optimum=value)
}

#' Run a paired polynomial benchmark with explicit failures
#' @param plan Data frame from rsm_benchmark_plan; can be subset by task.
#' @param methods Unique selection methods: fixed quadratic, partial_F, AIC, AICc, BIC or PRESS.
#' @param grid_n Evaluation levels per factor.
#' @return Data frame with one row per requested task and method, metrics, fit rank, elapsed time, warning and failure messages. No failed rows are dropped.
#' @export
rsm_benchmark_run <- function(plan,methods=c('fixed','partial_F','AICc','BIC'),grid_n=9L) {
  allowed <- c('fixed','partial_F','AIC','AICc','BIC','PRESS')
  if(!is.data.frame(plan)||!nrow(plan)||!('task'%in%names(plan))||anyNA(plan$task)||anyDuplicated(plan$task)||!('seed'%in%names(plan))||anyNA(plan$seed)||anyDuplicated(plan$seed)) .rf_stop('Supply distinct planned tasks and seeds.')
  if(!is.character(methods)||!length(methods)||anyNA(methods)||anyDuplicated(methods)||!all(methods%in%allowed)) .rf_stop('Invalid benchmark methods.')
  .rf_design_count(grid_n,'grid_n',2L); if(grid_n>31L) .rf_stop('grid_n must be <=31.')
  metric_names <- c('grid_rmse','grid_mae','grid_bias','optimum_distance','regret','true_response_at_optimum')
  rows <- vector('list',nrow(plan)*length(methods)); j <- 0L
  for(i in seq_len(nrow(plan))) {
    task <- plan[i,,drop=FALSE]; .rf_benchmark_task(task)
    d <- tryCatch(rsm_benchmark_data(task,grid_n),error=function(e)e)
    for(method in methods) {
      j <- j+1L; warnings <- character(); rank <- NA_integer_; stage <- 'generation'; start <- proc.time()[['elapsed']]
      z <- tryCatch(withCallingHandlers({
        if(inherits(d,'error')) stop(d)
        stage <- 'fit'
        fit <- rsm_fit_polynomial(d$train,'y',d$factors,type='quadratic',select=method!='fixed',selection_method=if(method=='fixed') 'partial_F' else method,bounds=d$bounds,na_policy='fail')
        rank <- fit$model$rank; stage <- 'selection'
        if(method!='fixed' && fit$selection_status%in%c('criterion_unavailable','undefined_residual_variance','undefined_partial_tests')) .rf_stop('Selection did not complete: ',fit$selection_status)
        stage <- 'prediction'; pr <- stats::predict(fit$model,newdata=d$grid)
        stage <- 'optimization'; opt <- rsm_box_extrema(fit)$maximum$solution
        stage <- 'metrics'; rsm_benchmark_metrics(d,pr,opt)
      },warning=function(w){warnings <<- c(warnings,conditionMessage(w)); invokeRestart('muffleWarning')}),error=function(e)e)
      bad <- inherits(z,'error'); vals <- if(bad) setNames(rep(NA_real_,length(metric_names)),metric_names) else z
      rows[[j]] <- data.frame(task,method=method,n_train=if(inherits(d,'error')) NA_integer_ else nrow(d$train),rank=rank,status=if(bad) 'failed' else 'ok',failure_stage=if(bad) stage else '',message=if(bad) conditionMessage(z) else '',warnings=paste(unique(warnings),collapse=' | '),elapsed_seconds=unname(proc.time()[['elapsed']]-start),as.list(vals),check.names=FALSE,stringsAsFactors=FALSE)
    }
  }
  out <- do.call(rbind,rows); rownames(out) <- NULL; out
}

#' Summarize benchmark metrics and Monte Carlo uncertainty
#' @param results Result of rsm_benchmark_run (one row per task and method).
#' @return Long table of scenario-wise means, Monte Carlo standard errors, requested and valid counts, and failure rate using all requested tasks.
#' @export
rsm_benchmark_summary <- function(results) {
  metrics <- c('grid_rmse','grid_mae','grid_bias','optimum_distance','regret','true_response_at_optimum','elapsed_seconds')
  cols <- c('scenario','task','method','status',metrics)
  if(!is.data.frame(results)||!nrow(results)||!all(cols%in%names(results))||anyNA(results[c('scenario','task','method','status')])||anyDuplicated(results[c('task','method')])||!all(results$status%in%c('ok','failed'))||!all(vapply(results[metrics],is.numeric,logical(1)))) .rf_stop('Invalid benchmark results.')
  groups <- split(seq_len(nrow(results)),interaction(results$scenario,results$method,drop=TRUE))
  rows <- lapply(groups,function(idx) {
    d <- results[idx,,drop=FALSE]; n <- nrow(d); ok <- d$status=='ok'; rate <- mean(!ok)
    vals <- lapply(metrics,function(nm) {x <- d[[nm]][ok & is.finite(d[[nm]])]; m <- length(x)
      data.frame(metric=nm,estimate=if(m) mean(x) else NA_real_,mcse=if(m>1L) stats::sd(x)/sqrt(m) else NA_real_,valid=m,requested=n)})
    a <- do.call(rbind,c(vals,list(data.frame(metric='failure_rate',estimate=rate,mcse=sqrt(rate*(1-rate)/n),valid=n,requested=n))))
    data.frame(scenario=d$scenario[1L],method=d$method[1L],a,stringsAsFactors=FALSE)
  })
  out <- do.call(rbind,rows); rownames(out) <- NULL; out
}
