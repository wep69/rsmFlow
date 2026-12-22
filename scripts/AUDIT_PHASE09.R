# Integration pilot; run after installing the cumulative source package.
# Rscript --vanilla scripts/AUDIT_PHASE09.R NEW_DIRECTORY [B] [local_appendix.csv]
# Not a scientific power/coverage study; does not run R CMD check.
args <- commandArgs(TRUE)
if(length(args)<1L || length(args)>3L) stop('Usage: AUDIT_PHASE09.R NEW_DIRECTORY [B>=20] [local_appendix.csv]')
if(!requireNamespace('rsmFlow',quietly=TRUE)||utils::packageVersion('rsmFlow')<'0.95.0.9004') stop('Install 09E or later first.')
out <- args[1L]; B <- if(length(args)>=2L) suppressWarnings(as.numeric(args[2L])) else 20L
if(!is.finite(B)||B<20||B!=floor(B)||B>.Machine$integer.max) stop('B must be an integer >=20.')
if(file.exists(out)||!dir.create(out,recursive=TRUE)) stop('Choose a new output directory.')
out <- normalizePath(out); library(rsmFlow)
writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
write_csv <- function(x,file) utils::write.csv(x,file.path(out,file),row.names=FALSE,na='NA')
status <- list()
run <- function(id,fun) {
  warns <- character(); start <- proc.time()[['elapsed']]
  ans <- tryCatch(withCallingHandlers(fun(),warning=function(w) {warns <<- c(warns,conditionMessage(w)); invokeRestart('muffleWarning')}),error=function(e)e)
  failed <- inherits(ans,'error'); msg <- if(failed) conditionMessage(ans) else as.character(ans)
  status[[length(status)+1L]] <<- data.frame(module=id,status=if(failed) 'failed' else 'completed',detail=msg,warnings=paste(unique(warns),collapse=' | '),seconds=proc.time()[['elapsed']]-start)
  write_csv(do.call(rbind,status),'status.csv')
}
# one task per dimension and surface type; same requested methods for every task
pick <- function(p,col) p[!duplicated(p[c('k',col)]),,drop=FALSE]
run('09A',function() {
  p <- pick(rsm_benchmark_plan(1L),'geometry'); m <- c('fixed','partial_F','AICc','BIC'); a <- rsm_benchmark_run(p,m)
  write_csv(p,'09A_plan.csv'); write_csv(a,'09A_raw.csv'); write_csv(rsm_benchmark_summary(a),'09A_summary.csv')
  stopifnot(nrow(a)==nrow(p)*length(m),!anyDuplicated(a[c('task','method')]),setequal(a$task,p$task),setequal(a$method,m))
  if(any(a$status!='ok')) stop('Benchmark fit failures; inspect 09A_raw.csv.')
  sprintf('%d complete task-method records',nrow(a))
})
run('09B',function() {
  p <- pick(rsm_benchmark_stress_plan(1L),'truth_type'); m <- c('fixed','partial_F','AIC','AICc','BIC','PRESS'); a <- rsm_benchmark_run(p,m)
  write_csv(p,'09B_plan.csv'); write_csv(a,'09B_raw.csv'); write_csv(rsm_benchmark_summary(a),'09B_summary.csv'); write_csv(rsm_benchmark_paired(a),'09B_paired.csv')
  stopifnot(nrow(a)==nrow(p)*length(m),!anyDuplicated(a[c('task','method')]),setequal(a$task,p$task),setequal(a$method,m))
  if(any(a$status!='ok')) stop('Benchmark fit failures; inspect 09B_raw.csv.')
  sprintf('%d complete task-method records',nrow(a))
})
cv <- function(d,id) {
  f <- grep('^x[1-4]$',names(d),value=TRUE); m <- c('ols','ridge','lasso','ann_l1')
  a <- rsm_regularized_cv(d,'y',f,methods=m,outer=3L,inner=3L,repeats=1L,starts=2L,maxit=300L,seed=20261210L)
  for(nm in c('predictions','partitions','tuning','fold_status','summary')) write_csv(a[[nm]],paste0(id,'_',nm,'.csv'))
  p <- a$predictions; s <- a$fold_status; q <- a$partitions
  stopifnot(nrow(p)==nrow(d)*length(m),!anyDuplicated(p[c('repeat_id','row_id','method')]),nrow(s)==3L*length(m),!anyDuplicated(s[c('repeat_id','fold','method')]),all(vapply(split(q$fold,q$group),function(x) length(unique(x))==1L,logical(1))))
  sprintf('%d/%d finite predictions; %d failed folds; %d iteration-limited folds (review)',sum(is.finite(p$predicted)),nrow(p),sum(s$status=='failed'),sum(s$status=='iteration_limit'))
}
run('09C_synthetic',function() {
  d <- expand.grid(x1=c(-1,0,1),x2=c(-1,0,1),x3=c(-1,0,1)); d$y <- with(d,10+x1-x2^2+.5*x1*x3+.03*sin(seq_len(nrow(d))))
  cv(d,'09C_synthetic')
})
if(length(args)==3L) run('09C_Aftab',function() {
  d <- utils::read.csv(args[3L]); stopifnot(all(c('design','run','x1','x2','x3','x4','y')%in%names(d)),nrow(d)==128L,length(unique(d$design))==4L,all(table(d$design)==32L),!anyDuplicated(d[c('design','run')]))
  ds <- split(d,d$design); ans <- vapply(seq_along(ds),function(i) cv(ds[[i]],paste0('09C_Aftab_',i)),character(1)); writeLines(paste(names(ds),ans),file.path(out,'09C_Aftab_status.txt')); paste(ans,collapse=' | ')
}) else {
  status[[length(status)+1L]] <- data.frame(module='09C_Aftab',status='not_run',detail='Local appendix not supplied',warnings='',seconds=0)
  write_csv(do.call(rbind,status),'status.csv')
}
run('09D',function() {
  p <- pick(rsm_coverage_plan(1L),'geometry'); schemes <- c('fixed','selected_fixed','selected_reselect'); methods <- c('residual','parametric','pairs')
  write_csv(p,'09D_plan.csv'); chunks <- vector('list',nrow(p))
  for(i in seq_len(nrow(p))) {
    chunks[[i]] <- rsm_coverage_run(p[i,,drop=FALSE],B=B,schemes=schemes,methods=methods)
    saveRDS(chunks[[i]],file.path(out,paste0('09D_',p$task[i],'.rds')))
  }
  a <- do.call(rbind,chunks); write_csv(a,'09D_raw.csv'); write_csv(rsm_coverage_summary(a),'09D_summary.csv')
  stopifnot(nrow(a)==sum(2*p$k+2)*length(schemes)*length(methods),!anyDuplicated(a[c('task','scheme','method','statistic')]),all(a$available==!is.na(a$covered)),all(a$lower[a$available]<=a$upper[a$available]))
  if(any(a$status=='failed')) stop('Coverage tasks failed; inspect 09D_raw.csv.')
  sprintf('%d/%d intervals available; no coverage claim from integration pilot',sum(a$available),nrow(a))
})
s <- do.call(rbind,status); print(s); cat('Evidence directory:',out,'\n')
if(any(s$status=='failed')) stop('Integration errors: inspect status.csv and raw outputs.')
cat('Integration script finished. Review all warnings, convergence and unavailable intervals; this is not a scientific or release gate.\n')
