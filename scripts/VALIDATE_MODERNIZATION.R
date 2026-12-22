# Run from the package source root using Rscript --vanilla scripts/VALIDATE_MODERNIZATION.R
main <- function() {
  root <- normalizePath(getwd(), mustWork=TRUE)
  desc <- read.dcf(file.path(root,"DESCRIPTION"))
  if(desc[1,"Package"]!="rsmFlow") stop("Run from rsmFlow source root.")
  version <- desc[1,"Version"]
  out <- file.path(root,"validation",paste0("modernization-",format(Sys.time(),"%Y%m%d-%H%M%S")))
  dir.create(out,recursive=TRUE)
  writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
  # No stale tarballs or check directories can satisfy this gate.
  old <- getwd(); on.exit(setwd(old)); setwd(out)
  r <- file.path(R.home("bin"),if(.Platform$OS.type=="windows") "R.exe" else "R")
  run <- function(args,log) {
    ans <- system2(r,args,stdout=TRUE,stderr=TRUE)
    writeLines(ans,file.path(out,log)); status <- attr(ans,"status")
    if(is.null(status)) 0L else as.integer(status)
  }
  if(run(c("CMD","build",shQuote(root)),"build.log")!=0L) stop("Build failed; see build.log")
  tarball <- file.path(out,paste0("rsmFlow_",version,".tar.gz"))
  if(!file.exists(tarball)) stop("Expected versioned tarball was not generated.")
  code <- run(c("CMD","check","--as-cran",shQuote(tarball)),"check-console.log")
  log <- file.path(out,"rsmFlow.Rcheck","00check.log")
  if(!file.exists(log)) stop("Missing R CMD check log.")
  lines <- readLines(log,warn=FALSE)
  if(code!=0L || any(grepl("(ERROR|WARNING)$",lines)) || !any(grepl("^Status: (OK|[0-9]+ NOTE[S]?)$",lines))) stop("Check gate not satisfied; review ",log)
  cat("Build/check gate: no errors or warnings detected; review NOTES and numerical tests before release.\n",out,"\n")
}
main()
