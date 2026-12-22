# Run with installed candidate: Rscript --vanilla validate_aftab_2026.R local_data.csv independent_reference.csv output.csv
# The source PDF is supplied locally by the user; the four-factor legacy fitter is intentional.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)!=3L) stop("Supply extracted local CSV, independent reference CSV and output CSV.")
d <- read.csv(args[1],stringsAsFactors=FALSE); ref <- read.csv(args[2],stringsAsFactors=FALSE)
stopifnot(nrow(d)==128L,nrow(ref)==4L,setequal(unique(d$design),ref$design))
rows <- lapply(seq_len(nrow(ref)),function(i) {
  a <- d[d$design==ref$design[i],]; stopifnot(nrow(a)==32L,identical(sort(a$run),1:32))
  f <- rsmFlow::rsm_fit(a,"y",paste0("x",1:4))
  s <- rsmFlow::rsm_fit_statistics(f); l <- s$lack_of_fit
  got <- c(rank=f$model$rank,unique=l$unique_settings,df_PE=unname(l$pure_error["df"]),df_LOF=unname(l$lack_of_fit["df"]),SSE=sum(resid(f$model)^2),SS_PE=unname(l$pure_error["SS"]),SS_LOF=unname(l$lack_of_fit["SS"]),p_LOF=unname(l$lack_of_fit["p.value"]),R2=unname(s$statistics["R2"]))
  expected <- as.numeric(unlist(ref[i,names(got)],use.names=FALSE))
  data.frame(design=ref$design[i],metric=names(got),observed=unname(got),reference=expected,absolute_error=abs(got-expected),pass=is.finite(got) & abs(got-expected)<=1e-7*pmax(1,abs(expected)))
})
out <- do.call(rbind,rows); write.csv(out,args[3],row.names=FALSE)
if(!all(out$pass)) stop("Aftab appendix benchmark failed; see output CSV.")
