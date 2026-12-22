# Check that a supplied CV result is aligned with the same fitted sample and responses.
.rf_check_multi_cv <- function(cv,a) {
  p <- cv$predictions; part <- cv$partitions
  if(!is.data.frame(p) || !all(c("response","repeat_id","fold","row_id","observed","predicted","training_mean","group") %in% names(p)) ||
     !is.data.frame(part) || !all(c("repeat_id","row_id","fold","group") %in% names(part)) ||
     !identical(cv$requested,a$requested) || !identical(cv$failed,a$failed) || !setequal(unique(p$response),names(a$fits))) .rf_stop("CV response contract differs from fitted result.")
  if(!nrow(p) || anyNA(p[c("response","repeat_id","fold","row_id","observed")]) || anyDuplicated(p[c("response","repeat_id","row_id")]) || anyDuplicated(part[c("repeat_id","row_id")])) .rf_stop("Invalid CV row identifiers.")
  valid_id <- function(x) is.numeric(x) && all(is.finite(x) & x>=1 & x==floor(x))
  if(!valid_id(part$repeat_id) || !valid_id(part$fold) || !valid_id(p$repeat_id) || !valid_id(p$fold) ||
     anyNA(part[c("row_id","group")]) || anyNA(p$group) || any(!nzchar(as.character(part$group))) ||
     !is.numeric(p$predicted) || !is.numeric(p$training_mean)) .rf_stop("Invalid CV fold or group metadata.")
  rr <- unique(part$repeat_id)
  if(anyNA(rr) || !length(rr) || !setequal(unique(p$repeat_id),rr)) .rf_stop("Invalid CV repeats.")
  for(k in rr) {
    pp <- part[part$repeat_id==k,,drop=FALSE]
    if(!setequal(pp$row_id,a$ids)) .rf_stop("CV partitions do not match fitted rows.")
    keys <- a$keys[match(pp$row_id,a$ids)]
    if(any(vapply(split(pp$fold,pp$group),function(x) length(unique(x))!=1L,logical(1))) ||
       any(vapply(split(pp$group,keys),function(x) length(unique(x))!=1L,logical(1)))) .rf_stop("CV partitions split a group or identical factor settings.")
    for(r in names(a$fits)) {
      z <- a$fits[[r]]; d <- p[p$response==r & p$repeat_id==k,,drop=FALSE]
      ids <- rownames(z$data)
      if(!setequal(d$row_id,ids) || !identical(as.numeric(d$observed),as.numeric(z$data[[r]][match(d$row_id,ids)])) ||
         any(d$fold!=pp$fold[match(d$row_id,pp$row_id)]) ||
         any(as.character(d$group)!=as.character(pp$group[match(d$row_id,pp$row_id)]))) .rf_stop("CV observations or fold assignments do not match fitted rows.")
      for(f in unique(d$fold)) {
        train <- z$data[[r]][pp$fold[match(ids,pp$row_id)]!=f]
        expected <- if(length(train)) mean(train) else NA_real_
        actual <- d$training_mean[d$fold==f]
        if(!isTRUE(all.equal(actual,rep(expected,length(actual)),tolerance=1e-12,check.attributes=FALSE))) .rf_stop("CV training mean does not match held-out partition.")
      }
    }
  }
  invisible(TRUE)
}

.rf_dependence_matrix <- function(E,method,sample) {
  m <- ncol(E); nm <- colnames(E); common <- stats::complete.cases(E)
  if(sample=="common") E <- E[common,,drop=FALSE]
  n <- matrix(0L,m,m,dimnames=list(nm,nm)); C <- R <- matrix(NA_real_,m,m,dimnames=list(nm,nm))
  for(i in seq_len(m)) for(j in seq_len(i)) {
    ok <- is.finite(E[,i]) & is.finite(E[,j]); n[i,j] <- n[j,i] <- sum(ok)
    if(sum(ok)<2L) next
    x <- E[ok,i]; y <- E[ok,j]
    C[i,j] <- C[j,i] <- stats::cov(x,y)
    if(all(x==x[1L]) || all(y==y[1L])) next
    R[i,j] <- R[j,i] <- stats::cor(x,y,method=method)
  }
  psd <- function(M) {
    if(any(!is.finite(M))) return(NA)
    ev <- eigen(M,symmetric=TRUE,only.values=TRUE)$values
    min(ev)>= -1e-10*max(abs(ev),.Machine$double.xmin)
  }
  list(correlation=R,covariance=C,n=n,n_common=sum(common),correlation_psd=psd(R),covariance_psd=psd(C))
}

#' Describe dependence between aligned response residuals or held-out errors
#' @param object Result of rsm_fit_many().
#' @param sample Use all common complete rows or pairwise available rows.
#' @param method Pearson or Spearman correlation. Covariance always uses raw errors.
#' @param cv Optional result of rsm_cv_many(); errors are evaluated separately for each repeat.
#' @param allow_partial Explicitly permit omission of failed requested fits.
#' @return Aligned errors and dependence matrices, overlap counts and positive-semidefinite status.
#' @export
rsm_response_dependence <- function(object,sample=c("common","pairwise"),method=c("pearson","spearman"),cv=NULL,allow_partial=FALSE) {
  sample <- match.arg(sample); method <- match.arg(method); a <- .rf_multi_rows(object,allow_partial)
  if(length(a$fits)<2L) .rf_stop("At least two successful responses are required.")
  nm <- names(a$fits)
  blank <- function() matrix(NA_real_,length(a$ids),length(nm),dimnames=list(a$ids,nm))
  st <- vapply(a$fits,function(z) .rf_poly_fit_status(z$model),character(1))
  if(is.null(cv)) {
    E <- blank()
    for(r in nm) {
      z <- a$fits[[r]]
      if(st[r]=="regular") E[match(rownames(z$data),a$ids),r] <- as.numeric(stats::residuals(z$model))
    }
    aligned <- list(fitted=E); source <- "fitted_residuals"
  } else {
    .rf_check_multi_cv(cv,a); p <- cv$predictions
    aligned <- lapply(sort(unique(p$repeat_id)),function(k) {
      E <- blank(); d <- p[p$repeat_id==k,,drop=FALSE]
      for(r in nm) {
        v <- d[d$response==r,,drop=FALSE]; e <- v$observed-v$predicted
        E[match(v$row_id,a$ids),r] <- ifelse(is.finite(e),e,NA_real_)
      }
      E
    }); names(aligned) <- paste0("repeat_",sort(unique(p$repeat_id))); source <- "held_out_errors"
  }
  out <- lapply(aligned,.rf_dependence_matrix,method=method,sample=sample)
  list(source=source,sample=sample,method=method,matrices=out,errors=aligned,fit_status=st,failed=a$failed,
       note="Descriptive association only; no independence assumption or significance tests. Fitted numerically exact/constant residual columns are excluded. Held-out errors are split by repeat; missing predictions are unavailable. Pairwise covariance/correlation may not be positive semidefinite. These matrices are not a joint bootstrap error model.")
}

#' Publication-oriented numeric comparison table for response models
#' @param object Result of rsm_fit_many().
#' @param cv Optional aligned result of rsm_cv_many().
#' @return Data frame containing every requested response, fit and diagnostic status, model and fit statistics, optional CV coverage and prediction scores.
#' @export
rsm_multi_summary <- function(object,cv=NULL) {
  requested <- object$requested_responses
  if(!is.character(requested) || !length(requested) || anyNA(requested) || anyDuplicated(requested) || !is.data.frame(object$status) || !identical(object$status$response,requested)) .rf_stop("Supply a result of rsm_fit_many().")
  t <- object$status; names(t)[names(t)=="fit_status"] <- "adjustment_status"
  s <- object$summary
  if(!is.data.frame(s) || (nrow(s) && (anyDuplicated(s$response) || !all(s$response %in% requested)))) .rf_stop("Invalid fit summary.")
  cols <- c("model","n","rank","df_residual","R2","R2_adjusted","PRESS","R2_predicted","AIC","AICc","BIC","RMSE","n_omitted","fit_status","selection_status","selection_method")
  ix <- match(requested,s$response)
  chars <- c("model","fit_status","selection_status","selection_method")
  for(v in cols) t[[v]] <- if(v %in% names(s)) s[[v]][ix] else if(v %in% chars) rep(NA_character_,length(requested)) else rep(NA_real_,length(requested))
  if(is.matrix(object$row_eligibility) && identical(colnames(object$row_eligibility),requested)) t$n_eligible <- colSums(object$row_eligibility)
  if(!is.null(cv)) {
    a <- .rf_multi_rows(object,TRUE); .rf_check_multi_cv(cv,a)
    # Derive the summary from aligned predictions, not potentially stale cached metrics.
    p <- cv$predictions; common <- rownames(a$membership)[rowSums(a$membership)==ncol(a$membership)]
    add <- function(prefix,common_only) {
      metrics <- lapply(requested,function(r) {
        d <- p[p$response==r,,drop=FALSE]; if(common_only) d <- d[d$row_id %in% common,,drop=FALSE]
        good <- is.finite(d$predicted); score <- .rf_cv_metrics(d[good,,drop=FALSE]); if(!nrow(d) || !all(good)) score[] <- NA_real_
        c(n_test=if(r %in% names(a$fits)) nrow(d) else NA_real_,coverage=if(nrow(d)) mean(good) else NA_real_,score)
      })
      mat <- do.call(rbind,metrics); colnames(mat) <- paste0(prefix,colnames(mat)); as.data.frame(mat)
    }
    t <- cbind(t,add("CV_",FALSE),add("CV_common_",TRUE))
  }
  rownames(t) <- NULL; t
}
