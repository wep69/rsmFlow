# Run using the supplied PowerShell launcher, in the extracted source root.
main <- function() {
  a <- commandArgs(TRUE); if(length(a)<2L||length(a)>3L) stop('Usage: VALIDATE_WINDOWS11.R EVIDENCE_DIR install|noinstall [appendix.csv]')
  root <- normalizePath(getwd(),mustWork=TRUE); d <- read.dcf('DESCRIPTION'); ver <- d[1,'Version']; stopifnot(d[1,'Package']=='rsmFlow')
  out <- normalizePath(a[1],mustWork=TRUE); mode <- match.arg(a[2],c('install','noinstall'))
  if(file.exists(file.path(out,'gates.csv'))) stop('Use a fresh run.')
  appendix <- if(length(a)==3L) normalizePath(a[3],mustWork=TRUE) else NULL
  lib <- Sys.getenv('R_LIBS_USER'); stopifnot(nzchar(lib),dir.exists(lib)); .libPaths(c(lib,.Library),include.site=FALSE)
  Sys.setenv(R_LIBS=lib,R_LIBS_USER=lib,R_LIBS_SITE=Sys.getenv('R_LIBS_SITE'),`_R_CHECK_FORCE_SUGGESTS_`='true')
  r <- file.path(R.home('bin'),if(.Platform$OS.type=='windows') 'R.exe' else 'R'); rs <- file.path(R.home('bin'),if(.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
  worker <- file.path(root,'scripts','windows11','worker.R'); gates <- data.frame(gate=character(),status=character(),detail=character(),log=character())
  record <- function(id,status,detail='',log='') {
    gates <<- rbind(gates,data.frame(gate=id,status=status,detail=detail,log=log)); utils::write.csv(gates,file.path(out,'gates.csv'),row.names=FALSE)
    cat(id,': ',status,' ',detail,'\n',sep='')
  }
  dir.create(file.path(out,'logs')); writeLines(c(capture.output(sessionInfo()),'Library paths:',.libPaths()),file.path(out,'sessionInfo.txt'))
  q <- function(x) shQuote(x)
  exec <- function(id,cmd,args,wd=root) {
    log <- file.path(out,'logs',paste0(id,'.log')); old <- getwd(); on.exit(setwd(old),add=TRUE); setwd(wd)
    code <- tryCatch(system2(cmd,args,stdout=log,stderr=log),error=function(e){writeLines(conditionMessage(e),log);127L})
    lines <- if(file.exists(log)) readLines(log,warn=FALSE) else character()
    list(code=as.integer(code),log=log,lines=lines,warn=any(grepl('^\\s*(Warning( message[s]?)?:|Warning in |WARNING:|\\[WARNING\\])',lines,ignore.case=TRUE)))
  }
  status <- function(id,z,review=FALSE) {s<-if(z$code!=0L) 'FAIL' else if(z$warn||review) 'REVIEW' else 'PASS'; record(id,s,paste('exit',z$code),z$log); s}
  w <- function(id,m,args=character()) exec(id,rs,c('--vanilla',q(worker),q(m),q(root),q(out),q(args)))
  script <- function(id,f,args=character()) exec(id,rs,c('--vanilla',q(file.path(root,'scripts',f)),q(args)))
  pass <- function(id) any(gates$gate==id & gates$status=='PASS')
  usable <- function(id) any(gates$gate==id & gates$status%in%c('PASS','REVIEW'))
  blocked <- function(id,reason) record(id,'BLOCKED',reason)
  if(.Platform$OS.type!='windows'||getRversion()<'4.2.0') {record('G01_environment','FAIL','Requires Windows and R >= 4.2.0'); return(2L)}
  record('G01_environment','PASS',R.version.string)
  status('G02_parse',w('G02_parse','parse'))
  status('G03_dependencies',w('G03_dependencies','dependencies',mode))
  if(usable('G03_dependencies')) status('G04_toolchain',w('G04_toolchain','tools')) else blocked('G04_toolchain','Dependencies unavailable')
  # First install source for diagnostics. The canonical build and check are distinct gates.
  if(usable('G03_dependencies')&&pass('G02_parse')) {
    z <- exec('G05_install_source',r,c('CMD','INSTALL',q(paste0('--library=',lib)),q(root))); status('G05_install_source',z)
  } else blocked('G05_install_source','Parse/dependencies prerequisite')
  builddir <- file.path(out,'build'); dir.create(builddir); tarball <- file.path(builddir,paste0('rsmFlow_',ver,'.tar.gz'))
  if(usable('G05_install_source')&&usable('G04_toolchain')) {
    z <- exec('G06_build',r,c('CMD','build',q(root)),builddir)
    if(z$code==0L&&(!file.exists(tarball)||file.info(tarball)$size<=0)) z$code<-1L
    status('G06_build',z)
  } else blocked('G06_build','Install/toolchain prerequisite')
  if(usable('G06_build')) {
    status('G07_install_tar',exec('G07_install_tar',r,c('CMD','INSTALL',q(paste0('--library=',lib)),q(tarball))))
    checkdir <- file.path(out,'check'); dir.create(checkdir)
    z <- exec('G08_check',r,c('CMD','check','--as-cran',q(tarball)),checkdir)
    chk <- file.path(checkdir,'rsmFlow.Rcheck','00check.log'); l <- if(file.exists(chk)) readLines(chk,warn=FALSE) else character(); s <- grep('^Status:',l,value=TRUE)
    ok <- length(s)==1L&&identical(trimws(s),'Status: OK')
    bad <- !length(s)||any(grepl('ERROR|WARNING',s))||z$code!=0L
    record('G08_check',if(bad) 'FAIL' else if(ok&&!z$warn) 'PASS' else 'REVIEW',paste(c(paste('exit',z$code),s),collapse='; '),chk)
  } else {blocked('G07_install_tar','Build unavailable'); blocked('G08_check','Build unavailable')}
  # A source-installed package may still be diagnosed if build failed, never considered a release.
  installed <- usable('G07_install_tar')||usable('G05_install_source')
  if(installed&&!usable('G07_install_tar')) writeLines('Diagnostic tests may use source installation; tarball installation gate is not passed.',file.path(out,'SOURCE_INSTALL_ONLY.txt'))
  if(installed) {
    status('G09_tests',w('G09_tests','tests'))
    status('G10_smoke',script('G10_smoke','SMOKE_TEST.R'))
    status('G11_psock',script('G11_psock','VALIDATE_06D07C.R'))
    status('G12_graphics',script('G12_graphics','AUDIT_PHASE08.R'),review=TRUE)
    arg09 <- c(file.path(out,'phase09'),'20',appendix)
    status('G13_benchmarks',script('G13_benchmarks','AUDIT_PHASE09.R',arg09),review=TRUE)
    status('G14_vignettes_html',script('G14_vignettes_html','VALIDATE_DOCS_10B.R'))
    # Separate PDF renders, each in a fresh R process and a disposable source copy.
    pdfdir <- file.path(out,'vignettes-pdf'); dir.create(pdfdir); scratch <- file.path(pdfdir,'source-copy'); dir.create(scratch)
    copied <- all(file.copy(list.files('vignettes',full.names=TRUE),scratch,recursive=TRUE))
    fs <- sort(list.files(scratch,pattern='\\.Rmd$',full.names=TRUE)); codes <- list()
    if(copied&&length(fs)>0L) for(i in seq_along(fs)) {
      stem <- tools::file_path_sans_ext(basename(fs[i])); z<-exec(paste0('pdf_',i),rs,c('--vanilla',q(worker),'pdf_one',q(root),q(pdfdir),q(fs[i])))
      p<-file.path(pdfdir,paste0(stem,'.pdf')); codes[[i]]<-data.frame(vignette=stem,exit=z$code,rendered=z$code==0L&&file.exists(p)&&file.info(p)$size>0&&any(z$lines=='PDF_RENDER_OK'),warning=z$warn,log=z$log)
    }
    if(length(codes)==length(fs)&&length(fs)>0L) { tab<-do.call(rbind,codes); utils::write.csv(tab,file.path(out,'pdf_status.csv'),row.names=FALSE); record('G15_vignettes_pdf',if(!all(tab$rendered)) 'FAIL' else if(any(tab$warning)) 'REVIEW' else 'PASS',paste(sum(tab$rendered),'/',nrow(tab),' rendered',sep='')) } else record('G15_vignettes_pdf','FAIL','Source copy or inventory failure')
    status('G16_materials',script('G16_materials','VALIDATE_MATERIALS_10C.R'))
    status('G17_shiny_server',script('G17_shiny_server','VALIDATE_SHINY_10D.R',file.path(out,'shiny')))
    status('G18_roxygen_audit',w('G18_roxygen_audit','roxygen'),review=TRUE)
  } else for(id in c('G09_tests','G10_smoke','G11_psock','G12_graphics','G13_benchmarks','G14_vignettes_html','G15_vignettes_pdf','G16_materials','G17_shiny_server','G18_roxygen_audit')) blocked(id,'Package installation unavailable')
  record('G19_browser','PENDING','Manual browser checks of both interfaces, including downloads')
  record('G20_visual','PENDING','Manual PDF, HTML, Word, Excel, LaTeX and Plotly review; compile exported TeX')
  record('G21_science','PENDING','Confirmatory inference and convergence review, restrictions or experimental labels; see protocol 09E')
  record('G22_recipes','PENDING','Review supplementary vignette recipes and all warnings/notes; document decisions')
  if (identical(unname(ver),'1.0.0') && pass('G06_build') && pass('G07_install_tar') && usable('G08_check')) {
    bindir <- file.path(out,'binary'); dir.create(bindir)
    blib <- tempfile('binary-library-',tmpdir=dirname(out)); dir.create(blib)
    binfile <- file.path(bindir,'rsmFlow_1.0.0.zip')
    zb <- exec('binary_build',r,c('CMD','INSTALL','--build',q(paste0('--library=',blib)),q(tarball)),bindir)
    # Do not accept an installation from the source as proof of binary installation.
    testlib <- tempfile('binary-test-',tmpdir=dirname(out)); dir.create(testlib)
    zi <- list(code=127L,warn=FALSE); zs <- zi
    if(zb$code==0L && file.exists(binfile) && file.info(binfile)$size>0) {
      zi <- w('binary_install','binary_install',c(binfile,testlib))
      if(zi$code==0L) zs <- w('binary_smoke','binary_smoke',testlib)
    }
    good <- zb$code==0L && zi$code==0L && zs$code==0L && !any(c(zb$warn,zi$warn,zs$warn))
    utils::write.csv(data.frame(status=if(good) 'PASS' else 'FAIL',build=zb$code,install=zi$code,smoke=zs$code),file.path(out,'binary_status.csv'),row.names=FALSE)
  }
  record('G23_release','BLOCKED','Local release requires a separate signed-off review and exact candidate evidence')
  # Copy phase validators' outputs which use the source directory, not the evidence directory.
  for(p in c('validation',list.files(root,pattern='^phase08-',full.names=FALSE))) if(dir.exists(file.path(root,p))) {
    dest<-file.path(out,'source-validator-artifacts'); dir.create(dest,showWarnings=FALSE); if(!all(file.copy(file.path(root,p),dest,recursive=TRUE))) record('artifact_copy','FAIL',p)
  }
  writeLines(c(paste('Version:',ver),'Release status: NOT APPROVED',paste('PASS:',sum(gates$status=='PASS')),paste('FAIL:',sum(gates$status=='FAIL')),paste('REVIEW:',sum(gates$status=='REVIEW')),paste('BLOCKED:',sum(gates$status=='BLOCKED')),paste('PENDING:',sum(gates$status=='PENDING')),'Read gates.csv and logs. No automatic promotion.'),file.path(out,'SUMMARY.txt'))
  if(any(gates$status=='FAIL')) 2L else 3L
}
quit(save='no',status=main())
