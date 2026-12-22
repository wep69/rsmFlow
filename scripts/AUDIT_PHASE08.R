# Run from the source folder after installing the cumulative package.
# Separate fresh working directory per audit to avoid stale evidence.
args <- commandArgs(FALSE); a <- grep('^--file=',args,value=TRUE)
if(length(a)!=1L) stop('Run using Rscript scripts/AUDIT_PHASE08.R')
scripts <- dirname(normalizePath(sub('^--file=','',a),mustWork=TRUE))
for(p in c('rsmFlow','ggplot2','plotly','htmlwidgets','officer','flextable','openxlsx')) if(!requireNamespace(p,quietly=TRUE)) stop('Missing required validation dependency: ',p)
stopifnot(utils::packageVersion('rsmFlow') >= '0.9.0.9004')
root <- tempfile('phase08-',tmpdir=getwd()); dir.create(root); root <- normalizePath(root)
old <- getwd(); setwd(root)
rscript <- file.path(R.home('bin'),if(.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
files <- c('VALIDATE_07D08A.R','VALIDATE_08B.R','VALIDATE_08C.R','VALIDATE_08D.R','VALIDATE_08E.R')
status <- lapply(files,function(f) {
  log <- paste0(tools::file_path_sans_ext(f),'.log')
  code <- tryCatch(system2(rscript,c('--vanilla',shQuote(file.path(scripts,f))),stdout=log,stderr=log),error=function(e) {writeLines(conditionMessage(e),log); 127L})
  txt <- readLines(log,warn=FALSE)
  data.frame(script=f,exit_code=code,warning_lines=sum(grepl('warning',txt,ignore.case=TRUE)),log=log)
})
status <- do.call(rbind,status); utils::write.csv(status,'status.csv',row.names=FALSE)
paths <- list.files('validation',recursive=TRUE,full.names=TRUE); paths <- paths[file.exists(paths)&!dir.exists(paths)]
manifest <- data.frame(path=paths,size=file.info(paths)$size,md5=unname(tools::md5sum(paths)))
utils::write.csv(manifest,'artifacts.csv',row.names=FALSE)
setwd(old); print(status); cat('Evidence directory:',root,'\n')
if(any(status$exit_code!=0L)||!nrow(manifest)||any(manifest$size<=0)) stop('At least one computational or artifact gate failed.')
cat('Subprocess and nonempty-file gates passed. Review all warning logs, static figures, interactive widgets and table layouts before approval.\n')
