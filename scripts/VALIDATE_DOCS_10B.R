# Run from the extracted source root after installing this exact version.
# Main examples only; supplementary recipes are parsed but not evaluated.
main <- function() {
  root <- normalizePath(getwd(),mustWork=TRUE)
  desc <- read.dcf(file.path(root,'DESCRIPTION'))
  if(desc[1,'Package']!='rsmFlow') stop('Run from the source root.')
  ver <- desc[1,'Version']
  for(p in c('rsmFlow','knitr','rmarkdown')) if(!requireNamespace(p,quietly=TRUE)) stop('Install ',p)
  if(as.character(utils::packageVersion('rsmFlow'))!=ver) stop('Installed version differs from ',ver)
  if(!rmarkdown::pandoc_available()) stop('Pandoc required.')
  out <- tempfile('docs10b-',tmpdir=file.path(root,'validation'))
  if(!dir.create(out,recursive=TRUE)) stop('Cannot create fresh evidence directory.')
  writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
  map <- utils::read.csv(file.path(root,'docs','10B','api_coverage.csv'),check.names=FALSE,stringsAsFactors=FALSE)
  api <- sort(getNamespaceExports('rsmFlow'))
  if(!identical(api,sort(map[['function']]))) stop('Installed exports differ from audited API.')
  ok <- vapply(api,function(x) length(utils::help(x,package='rsmFlow',help_type='text'))>0L,logical(1))
  utils::write.csv(data.frame(symbol=api,available=ok),file.path(out,'help_status.csv'),row.names=FALSE)
  src <- file.path(root,'vignettes'); files <- sort(list.files(src,pattern='\\.Rmd$'))
  if(length(files)<1L) stop('No vignette sources found.')
  scratch <- file.path(out,'source-copy'); dir.create(scratch)
  if(!all(file.copy(list.files(src,full.names=TRUE),scratch,recursive=TRUE))) stop('Source copy failed.')
  # Each render uses a fresh Rscript process, so chunk state and objects cannot leak.
  worker <- file.path(out,'render_one.R')
  writeLines(c('a <- commandArgs(TRUE)',
               'setwd(dirname(a[1]))',
               'knitr::purl(basename(a[1]),output=a[3],documentation=0,quiet=TRUE)',
               'invisible(parse(file=a[3]))',
               'cat("PARSE_OK\\n")',
               'options(warn=1)',
               'rmarkdown::render(basename(a[1]),output_format="html_vignette",output_dir=a[2],envir=new.env(parent=globalenv()),quiet=TRUE)',
               'cat("RENDER_OK\\n")'),worker)
  rs <- file.path(R.home('bin'),if(.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
  # Preserve installed package search path across subprocesses.
  old <- Sys.getenv('R_LIBS',unset=NA_character_)
  on.exit(if(is.na(old)) Sys.unsetenv('R_LIBS') else Sys.setenv(R_LIBS=old),add=TRUE)
  Sys.setenv(R_LIBS=paste(.libPaths(),collapse=.Platform$path.sep))
  records <- lapply(files,function(f) {
    stem <- tools::file_path_sans_ext(f); script <- file.path(out,paste0(stem,'.R')); log <- file.path(out,paste0(stem,'.log'))
    status <- system2(rs,args=c('--vanilla',shQuote(worker),shQuote(file.path(scratch,f)),shQuote(out),shQuote(script)),stdout=log,stderr=log)
    lines <- if(file.exists(log)) readLines(log,warn=FALSE) else character()
    html <- file.path(out,paste0(stem,'.html'))
    data.frame(vignette=f,exit_code=status,parsed=any(lines=='PARSE_OK'),rendered=status==0L&&any(lines=='RENDER_OK')&&file.exists(html)&&file.info(html)$size>0,
               warning_lines=sum(grepl('warning',lines,ignore.case=TRUE) & grepl('^Warning|^\\[WARNING\\]|^Warning message',trimws(lines),ignore.case=TRUE)),log=basename(log),stringsAsFactors=FALSE)
  })
  tab <- do.call(rbind,records); utils::write.csv(tab,file.path(out,'render_status.csv'),row.names=FALSE)
  print(tab); cat('Evidence: ',out,'\n',sep='')
  if(any(!ok)||any(!tab$parsed|!tab$rendered|tab$warning_lines>0L)) stop('Documentation gate requires review; inspect logs.')
  cat('Main examples and HTML render completed. Supplementary recipes, optional exporters, visual review, PDF and R CMD check remain separate gates.\n')
}
main()
