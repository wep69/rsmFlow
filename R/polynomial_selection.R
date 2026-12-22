# Information criteria use the Gaussian ML variance parameter as well as coefficients.
.rf_selection_scores <- function(m, tol=sqrt(.Machine$double.eps)) {
  n <- stats::nobs(m); p <- m$rank; k <- p+1L
  out <- c(AIC=NA_real_, AICc=NA_real_, BIC=NA_real_, PRESS=NA_real_, CV_RMSE=NA_real_)
  if(m$rank<ncol(stats::model.matrix(m)) || stats::df.residual(m)<=0L) return(out)
  e <- stats::residuals(m); h <- stats::hatvalues(m)
  if(.rf_poly_fit_status(m)=="regular") {
    k <- attr(stats::logLik(m),"df")
    out["AIC"] <- stats::AIC(m); out["BIC"] <- stats::BIC(m)
    if(n>k+1L) out["AICc"] <- out["AIC"]+2*k*(k+1)/(n-k-1)
  }
  if(all(is.finite(h) & 1-h>tol)) {
    out["PRESS"] <- sum((e/(1-h))^2)
    out["CV_RMSE"] <- sqrt(out["PRESS"]/n)
  }
  out[!is.finite(out)] <- NA_real_
  out
}

.rf_hierarchical_subsets <- function(parents,hierarchy) {
  active <- names(parents); p <- length(active)
  sets <- lapply(0:(2^p-1), function(mask) active[as.logical(intToBits(as.integer(mask))[seq_len(p)])])
  Filter(function(s) all(vapply(s,function(t) {
    pr <- parents[[t]]
    if(hierarchy=="strong" || length(pr)<=1L) all(pr %in% s) else any(pr %in% s)
  },logical(1))),sets)
}

# Search all admissible subsets on the exact same rows and coding.
.rf_select_by_score <- function(m,fit_for,parents,hierarchy,criterion) {
  sets <- .rf_hierarchical_subsets(parents,hierarchy)
  rows <- lapply(seq_along(sets),function(i) {
    s <- sets[[i]]
    z <- tryCatch(fit_for(s),error=function(e)e)
    bad <- inherits(z,"error")
    score <- if(bad) setNames(rep(NA_real_,5L),c("AIC","AICc","BIC","PRESS","CV_RMSE")) else .rf_selection_scores(z)
    status <- if(bad) conditionMessage(z) else if(z$rank<ncol(z$x) || stats::df.residual(z)<=0L) "not_estimable" else if(!is.finite(score[[criterion]])) "criterion_unavailable" else "ok"
    data.frame(candidate=i,terms=paste(s,collapse=" + "),n_terms=length(s),n=if(bad) NA_integer_ else stats::nobs(z),rank=if(bad) NA_integer_ else z$rank,as.list(score),status=status,stringsAsFactors=FALSE,check.names=FALSE)
  })
  tab <- do.call(rbind,rows); tab$delta <- NA_real_; tab$selected <- FALSE
  tab$akaike_weight <- NA_real_
  eligible <- which(tab$status=="ok")
  if(!length(eligible)) return(list(model=m,active=names(parents),table=tab,status="criterion_unavailable"))
  best_score <- min(tab[[criterion]][eligible]); tab$delta[eligible] <- tab[[criterion]][eligible]-best_score
  if(criterion %in% c("AIC","AICc")) {
    w <- exp(-tab$delta[eligible]/2); tab$akaike_weight[eligible] <- w/sum(w)
  }
  # Absolute tolerance for IC, relative for squared-error measures (scale dependent).
  tol <- if(criterion %in% c("AIC","AICc","BIC")) 1e-8 else 1e-8*max(abs(best_score),.Machine$double.xmin)
  ties <- eligible[tab$delta[eligible]<=tol]
  best <- ties[order(tab$rank[ties],tab$candidate[ties])][1L]
  tab$selected[best] <- TRUE
  tab <- tab[order(is.na(tab$delta),tab$delta,tab$rank,tab$candidate),,drop=FALSE]; rownames(tab) <- NULL
  list(model=fit_for(sets[[best]]),active=sets[[best]],table=tab,status="criterion_minimized")
}
