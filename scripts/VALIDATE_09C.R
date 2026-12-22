# Run with Rscript scripts/VALIDATE_09C.R [local_appendix.csv] [output_dir]
# local_appendix.csv: locally extracted using scripts/benchmarks/audit_aftab_2026.py
# Article data not redistributed with this package.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)>2L) stop('Usage: VALIDATE_09C.R [local_appendix.csv] [new output directory]')
if(!requireNamespace('rsmFlow',quietly=TRUE)) stop('Install the source package first.')
if(utils::packageVersion('rsmFlow') < '0.95.0.9002') stop('Requires phase 09C or later.')
out <- if(length(args)>1) args[2] else 'validation09c'; if(file.exists(out)||!dir.create(out,recursive=TRUE)) stop('Choose a new output directory.')
if(length(args)) {
  d <- utils::read.csv(args[1]); stopifnot(all(c('design','run','x1','x2','x3','x4','y') %in% names(d)), nrow(d)==128, length(unique(d$design))==4L, all(table(d$design)==32))
  datasets <- split(d,d$design)
} else {
  d <- expand.grid(x1=c(-1,0,1),x2=c(-1,0,1),x3=c(-1,0,1)); d$y <- with(d,10+x1-x2^2+.5*x1*x3); datasets <- list(synthetic=d)
}
for(i in seq_along(datasets)) {
  d <- datasets[[i]]; factors <- grep('^x[1-4]$',names(d),value=TRUE)
  z <- rsmFlow::rsm_regularized_cv(d,'y',factors,outer=3,inner=3,repeats=1,starts=2,maxit=300,seed=20261210L)
  for(nm in c('predictions','partitions','tuning','fold_status','summary')) utils::write.csv(z[[nm]],file.path(out,paste0('dataset_',i,'_',nm,'.csv')),row.names=FALSE)
}
writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
