# Rscript --vanilla scripts/VALIDATE_09D.R [repetitions] [B] [output_dir]
args <- commandArgs(trailingOnly=TRUE)
if(length(args)>3L) stop('Usage: VALIDATE_09D.R [repetitions] [B] [new output directory]')
if(!requireNamespace('rsmFlow',quietly=TRUE)||utils::packageVersion('rsmFlow')<'0.95.0.9003') stop('Install phase 09D or later.')
n <- if(length(args)) as.integer(args[1]) else 1L; B <- if(length(args)>1L) as.integer(args[2]) else 99L
out <- if(length(args)>2L) args[3] else 'validation09d'; if(file.exists(out)||!dir.create(out,recursive=TRUE)) stop('Choose a new output directory.')
p <- rsmFlow::rsm_coverage_plan(n); utils::write.csv(p,file.path(out,'plan.csv'),row.names=FALSE)
# Checkpoint per task, preserving failures, before aggregation.
for(i in seq_len(nrow(p))) {
  z <- rsmFlow::rsm_coverage_run(p[i,],B=B)
  saveRDS(z,file.path(out,paste0(p$task[i],'.rds')))
}
z <- do.call(rbind,lapply(file.path(out,paste0(p$task,'.rds')),readRDS)); utils::write.csv(z,file.path(out,'coverage_raw.csv'),row.names=FALSE)
utils::write.csv(rsmFlow::rsm_coverage_summary(z),file.path(out,'coverage_summary.csv'),row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
