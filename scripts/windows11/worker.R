# Worker executed by VALIDATE_WINDOWS11.R in a separate vanilla R process.
a <- commandArgs(TRUE)
stopifnot(length(a) >= 3L)
mode <- a[1]; root <- normalizePath(a[2],mustWork=TRUE); out <- normalizePath(a[3],mustWork=TRUE)
options(warn=1, repos=c(CRAN=Sys.getenv('RSMFLOW_CRAN', 'https://cloud.r-project.org')))
setwd(root)
d <- read.dcf('DESCRIPTION'); ver <- d[1,'Version']; lib <- Sys.getenv('R_LIBS_USER')
if(!nzchar(lib)||!dir.exists(lib)) stop('Isolated library not found.')
.libPaths(c(lib,.Library),include.site=FALSE)
write_info <- function() writeLines(c(capture.output(sessionInfo()),'Library paths:',.libPaths()),file.path(out,'sessionInfo.txt'))
if(mode=='dependencies') {
  fields <- intersect(c('Depends','Imports','LinkingTo','Suggests'),colnames(d))
  specs <- trimws(unlist(strsplit(paste(d[1,fields],collapse=','),',')))
  specs <- specs[nzchar(specs)]; pk <- sub('\\s*\\(.*$','',specs); specs <- specs[pk!='R']; pk <- pk[pk!='R']
  specs <- c(specs,'pkgbuild','roxygen2'); pk <- c(pk,'pkgbuild','roxygen2')
  installed <- function(p) tryCatch(as.character(utils::packageVersion(p)),error=function(e) NA_character_)
  satisfies <- function(s,p) {
    v <- installed(p); if(is.na(v)) return(FALSE)
    if(!grepl('(',s,fixed=TRUE)) return(TRUE)
    m <- regmatches(s,regexec('\\((>=|<=|==|>|<)\\s*([^ )]+)\\)',s))[[1]]
    if(length(m)!=3L) stop('Unsupported dependency version constraint: ',s)
    x <- package_version(v); y <- package_version(m[3]); switch(m[2],'>='=x>=y,'<='=x<=y,'=='=x==y,'>'=x>y,'<'=x<y)
  }
  ready <- function() mapply(satisfies,specs,pk,USE.NAMES=FALSE)
  need <- unique(pk[!ready()]); if(length(need)&&identical(a[4],'install')) utils::install.packages(need,lib=lib,dependencies=NA)
  present <- ready(); loadable <- vapply(pk,requireNamespace,logical(1),quietly=TRUE)
  utils::write.csv(data.frame(spec=specs,package=pk,version=vapply(pk,installed,character(1)),version_ok=present,loadable=loadable),file.path(out,'dependencies.csv'),row.names=FALSE)
  utils::write.csv(as.data.frame(utils::installed.packages()[,c('Package','Version','LibPath','Built'),drop=FALSE]),file.path(out,'installed_packages.csv'),row.names=FALSE)
  write_info(); if(!all(present&loadable)) stop('Missing, incompatible or unloadable dependencies.')
} else if(mode=='tools') {
  stopifnot(.Platform$OS.type=='windows',getRversion()>='4.2.0')
  tc <- pkgbuild::has_build_tools(debug=TRUE); pd <- rmarkdown::pandoc_available(); xe <- Sys.which('xelatex'); pdf <- Sys.which('pdflatex')
  utils::write.csv(data.frame(tool=c('Rtools compiler','Pandoc','XeLaTeX','pdfLaTeX'),available=c(tc,pd,nzchar(xe),nzchar(pdf)),detail=c(R.version.string,if(pd) as.character(rmarkdown::pandoc_version()) else '',xe,pdf)),file.path(out,'tools.csv'),row.names=FALSE)
  write_info(); if(!tc||!pd||!nzchar(xe)||!nzchar(pdf)) stop('Required toolchain missing; inspect tools.csv.')
} else if(mode=='parse') {
  f <- c(list.files('R',pattern='\\.[Rr]$',full.names=TRUE,recursive=TRUE),list.files('tests',pattern='\\.[Rr]$',full.names=TRUE,recursive=TRUE),list.files('inst',pattern='\\.[Rr]$',full.names=TRUE,recursive=TRUE),list.files('scripts',pattern='\\.[Rr]$',full.names=TRUE,recursive=TRUE))
  res <- lapply(f,function(p) {err <- tryCatch({parse(file=p,encoding='UTF-8');''},error=function(e)conditionMessage(e)); data.frame(file=p,ok=!nzchar(err),message=err)})
  tab <- do.call(rbind,res); utils::write.csv(tab,file.path(out,'parse.csv'),row.names=FALSE); if(!nrow(tab)||!all(tab$ok)) stop('R parser failures.')
} else if(mode=='tests') {
  library(rsmFlow); stopifnot(as.character(packageVersion('rsmFlow'))==ver)
  res <- testthat::test_dir('tests/testthat',reporter='summary',stop_on_failure=FALSE,stop_on_warning=FALSE,load_package='installed',package='rsmFlow')
  tab <- as.data.frame(res); saveRDS(res,file.path(out,'test_results.rds'))
  cols <- c('file','test','failed','error','warning','skipped','passed'); stopifnot(all(cols%in%names(tab)))
  utils::write.csv(tab[cols],file.path(out,'test_results.csv'),row.names=FALSE)
  write_info(); if(nrow(tab)<177L||any(tab$failed>0|tab$error|tab$warning>0|tab$skipped)) stop('Test gate not passed; inspect test_results.csv.')
} else if(mode=='pdf_one') {
  library(rsmFlow); stopifnot(as.character(packageVersion('rsmFlow'))==ver)
  src <- normalizePath(a[4],mustWork=TRUE); setwd(dirname(src))
  ans <- rmarkdown::render(basename(src),output_format=rmarkdown::pdf_document(latex_engine='xelatex'),output_dir=out,envir=new.env(parent=globalenv()),quiet=TRUE)
  stopifnot(file.exists(ans),file.info(ans)$size>0); cat('PDF_RENDER_OK\n')
 } else if(mode=='binary_install') {
  file <- normalizePath(a[4],mustWork=TRUE); target <- normalizePath(a[5],mustWork=TRUE)
  stopifnot(.Platform$OS.type=='windows',ver=='1.0.0')
  withCallingHandlers(utils::install.packages(file,lib=target,repos=NULL,type='win.binary'),warning=function(w) stop(conditionMessage(w)))
  stopifnot(as.character(utils::packageVersion('rsmFlow',lib.loc=target))==ver)
} else if(mode=='binary_smoke') {
  target <- normalizePath(a[4],mustWork=TRUE)
  .libPaths(c(target,lib,.Library),include.site=FALSE)
  library(rsmFlow,lib.loc=target)
  stopifnot(as.character(packageVersion('rsmFlow'))==ver,
            normalizePath(find.package('rsmFlow'))==normalizePath(file.path(target,'rsmFlow')))
  source(file.path(root,'scripts','SMOKE_TEST.R'),local=new.env(parent=globalenv()))
  cat('BINARY_SMOKE_OK\n')
} else if(mode=='roxygen') {
  # Audit on a disposable copy only; never overwrite hand-maintained Rd/NAMESPACE.
  scratch <- file.path(out,'roxygen-copy'); dir.create(scratch)
  for(p in c('DESCRIPTION','NAMESPACE','R','man')) if(!all(file.copy(p,scratch,recursive=TRUE))) stop('Copy failed: ',p)
  roxygen2::roxygenise(scratch,roclets=c('rd','namespace'))
  before <- c('NAMESPACE',list.files('man',full.names=TRUE)); after <- c('NAMESPACE',list.files(file.path(scratch,'man'),full.names=FALSE)); after <- c('NAMESPACE',file.path('man',setdiff(after,'NAMESPACE')))
  paths <- sort(union(before,after)); h <- function(base,p) {x<-file.path(base,p); if(file.exists(x)) unname(tools::md5sum(x)) else NA_character_}
  x <- vapply(paths,function(p)h(root,p),character(1)); y <- vapply(paths,function(p)h(scratch,p),character(1))
  utils::write.csv(data.frame(path=paths,original=x,generated=y,identical=!is.na(x)&!is.na(y)&x==y),file.path(out,'roxygen_diff.csv'),row.names=FALSE)
  cat('Generated files require manual review; original preserved.\n')
} else stop('Unknown worker mode: ',mode)
