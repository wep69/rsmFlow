# Run from the source root after installing this exact version in a clean R library.
main <- function() {
  root <- normalizePath(getwd(), mustWork=TRUE)
  desc <- read.dcf(file.path(root, "DESCRIPTION"))
  if(desc[1,"Package"] != "rsmFlow") stop("Run from the rsmFlow source root.")
  ver <- desc[1,"Version"]
  for(p in c("rsmFlow", "knitr", "rmarkdown"))
    if(!requireNamespace(p, quietly=TRUE)) stop("Missing package: ", p)
  if(as.character(utils::packageVersion("rsmFlow")) != ver) stop("Installed version differs from source: ", ver)
  if(!rmarkdown::pandoc_available()) stop("Pandoc is required.")
  out <- file.path(root,"validation",paste0("docs-",format(Sys.time(),"%Y%m%d-%H%M%S")))
  if(dir.exists(out)) stop("Output already exists: ",out)
  dir.create(out,recursive=TRUE)
  writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
  writeLines(capture.output(utils::citation("rsmFlow")),file.path(out,"citation.txt"))
  map <- utils::read.csv(file.path(root,"docs","10A","api_coverage.csv"),stringsAsFactors=FALSE,check.names=FALSE)
  api <- sort(getNamespaceExports("rsmFlow")); expected <- sort(map[["function"]])
  if(!identical(api,expected)) stop("Installed exports and static map differ.")
  help_ok <- vapply(api,function(f) length(utils::help(f,package="rsmFlow",help_type="text"))>0L,logical(1))
  utils::write.csv(data.frame(symbol=api,help_available=help_ok),file.path(out,"help_status.csv"),row.names=FALSE)
  files <- list.files(file.path(root,"vignettes"),pattern="\\.Rmd$",full.names=TRUE)
  if(!length(files)) stop("No vignette sources found.")
  # Copy the source directory so that knitting cannot modify the original files.
  scratch <- file.path(out,"source-copy");dir.create(scratch)
  if(!all(file.copy(list.files(file.path(root,"vignettes"),full.names=TRUE),scratch,recursive=TRUE))) stop("Source copy failed.")
  report <- lapply(basename(files),function(f) {
    msg <- character(); err <- NULL
    h <- tryCatch(withCallingHandlers({
      knitr::opts_chunk$set(error=FALSE)
      rmarkdown::render(file.path(scratch,f),output_format="html_vignette",output_dir=out,
                        envir=new.env(parent=globalenv()),quiet=TRUE)
    },warning=function(w){msg <<- c(msg,conditionMessage(w));invokeRestart("muffleWarning")}),error=function(e){err <<- conditionMessage(e);NA_character_})
    ok <- is.null(err)&&length(h)==1L&&!is.na(h)&&file.exists(h)&&file.info(h)$size>0
    data.frame(vignette=f,status=if(!ok) "error" else if(length(msg)) "warning" else "rendered",warnings=paste(msg,collapse=" | "),error=if(is.null(err)) "" else err,html=if(ok) basename(h) else "",stringsAsFactors=FALSE)
  })
  tab <- do.call(rbind,report);utils::write.csv(tab,file.path(out,"render_status.csv"),row.names=FALSE)
  cat("Evidence: ",out,"\n",sep="")
  if(any(!help_ok)||any(tab$status!="rendered")) stop("Documentation gate requires review; see CSV logs.")
  cat("Render and installed-help checks passed; visual inspection, examples and R CMD check remain separate gates.\n")
}
main()
