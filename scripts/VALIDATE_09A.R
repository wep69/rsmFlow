# Rscript scripts/VALIDATE_09A.R [repetitions] [new output directory]
# This is a smoke test by default. Increase repetitions for scientific studies.
args <- commandArgs(TRUE)
if(length(args)>2L) stop('Usage: Rscript scripts/VALIDATE_09A.R [repetitions] [output-directory]')
reps <- if(length(args)) as.numeric(args[1L]) else 2L
out <- if(length(args)>1L) args[2L] else tempfile('phase09a-',tmpdir=getwd())
if(file.exists(out)) stop('Choose a new output directory.')
if(!requireNamespace('rsmFlow',quietly=TRUE)||utils::packageVersion('rsmFlow')<'0.95.0.9000') stop('Install the cumulative package first.')
library(rsmFlow)
p <- rsm_benchmark_plan(reps); dir.create(out,recursive=TRUE)
if(!dir.exists(out)) stop('Could not create output directory.')
saveRDS(p,file.path(out,'plan.rds')); utils::write.csv(p,file.path(out,'plan.csv'),row.names=FALSE)
writeLines(capture.output(utils::sessionInfo()),file.path(out,'sessionInfo.txt'))
methods <- c('fixed','partial_F','AICc','BIC'); chunks <- vector('list',length(unique(p$scenario)))
for(i in seq_along(chunks)) {
  chunks[[i]] <- rsm_benchmark_run(p[p$scenario==unique(p$scenario)[i],],methods=methods)
  saveRDS(chunks[[i]],file.path(out,sprintf('scenario_%03d.rds',unique(p$scenario)[i])))
}
a <- do.call(rbind,chunks); s <- rsm_benchmark_summary(a)
utils::write.csv(a,file.path(out,'replicate_results.csv'),row.names=FALSE)
utils::write.csv(s,file.path(out,'summary.csv'),row.names=FALSE)
stopifnot(nrow(a)==nrow(p)*length(methods),!anyDuplicated(a[c('task','method')]))
writeLines(c(sprintf('requested=%d',nrow(a)),sprintf('failed=%d',sum(a$status!='ok')),'Pilot results only unless repetition precision is justified.'),file.path(out,'status.txt'))
cat('Evidence:',normalizePath(out),'\n')
if(any(a$status!='ok')) stop('Some benchmark tasks failed; inspect failure records.')
