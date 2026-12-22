# Validate original-row alignment independently of optimization feasibility.
.rf_multi_rows <- function(object, allow_partial=FALSE) {
  if(!is.logical(allow_partial) || length(allow_partial)!=1L || is.na(allow_partial)) .rf_stop("allow_partial must be TRUE or FALSE.")
  requested <- object$requested_responses; membership <- object$row_membership
  if(!is.character(requested) || !length(requested) || anyNA(requested) || anyDuplicated(requested) ||
     !is.matrix(membership) || !is.logical(membership) || anyNA(membership) || !identical(colnames(membership),requested) ||
     is.null(rownames(membership)) || anyDuplicated(rownames(membership)) || !is.list(object$fits)) .rf_stop("Supply an aligned rsm_fit_many result.")
  available <- names(object$fits); failed <- setdiff(requested,available)
  if(!length(available) || anyDuplicated(available) || !all(available %in% requested) || (length(failed) && !allow_partial)) .rf_stop("Requested fits missing or invalid; explicitly allow_partial to use successful responses.")
  fits <- object$fits[intersect(requested,available)]
  f <- fits[[1L]]$factors; b <- fits[[1L]]$block; coding <- fits[[1L]]$coding
  ids <- rownames(membership); keys <- rep(NA_character_,length(ids)); blocks <- rep(NA_character_,length(ids))
  for(r in names(fits)) {
    z <- fits[[r]]; .rf_ols_contract(z); rid <- rownames(z$data)
    if(!identical(z$response,r) || !identical(z$factors,f) || !identical(z$block,b) || !identical(z$coding,coding) ||
       !setequal(rid,ids[membership[,r]])) .rf_stop("Incompatible response identity, coding or row membership: ",r)
    ix <- match(rid,ids); k <- .rf_condition_key(z$data,f); overlap <- !is.na(keys[ix])
    if(any(keys[ix][overlap]!=k[overlap])) .rf_stop("Factor settings disagree on shared row identifiers.")
    keys[ix] <- k
    if(!is.null(b)) {
      v <- as.character(z$data[[b]]); overlap <- !is.na(blocks[ix]); if(any(blocks[ix][overlap]!=v[overlap])) .rf_stop("Blocks disagree on shared rows.")
      blocks[ix] <- v
    }
  }
  use <- !is.na(keys)
  list(fits=fits,requested=requested,failed=failed,ids=ids[use],keys=keys[use],membership=membership[use,names(fits),drop=FALSE])
}

.rf_cv_metrics <- function(d) {
  if(!nrow(d)) return(c(RMSE=NA_real_,MAE=NA_real_,R2=NA_real_,Q2_training_mean=NA_real_))
  e <- d$observed-d$predicted; ss <- sum(e^2); den <- sum((d$observed-mean(d$observed))^2); base <- sum((d$observed-d$training_mean)^2)
  c(RMSE=sqrt(mean(e^2)),MAE=mean(abs(e)),R2=if(den>0) 1-ss/den else NA_real_,Q2_training_mean=if(base>0) 1-ss/base else NA_real_)
}

.rf_multi_cv_refit <- function(z,tr,te,selection) {
  if(!nrow(tr)) .rf_stop("No training rows for response.")
  if(!is.null(z$block) && any(!as.character(te[[z$block]]) %in% as.character(tr[[z$block]]))) .rf_stop("Unseen fixed block level.")
  spec <- z$polynomial_spec
  if(selection=="fixed") fit <- .rf_fixed_poly_refit(z,tr) else {
    if(is.null(spec)) .rf_stop("Reselection requires polynomial metadata.")
    attr(tr,"rsmFlow_coding") <- z$coding
    fit <- rsm_fit_polynomial(tr,z$response,z$factors,block=z$block,type=spec$type,select=isTRUE(spec$selected),alpha=spec$alpha,
      hierarchy=z$hierarchy,bounds=z$bounds,na_policy="fail",selection_method=spec$selection_method %||% "partial_F")
  }
  pr <- as.numeric(stats::predict(fit$model,newdata=te))
  if(length(pr)!=nrow(te) || any(!is.finite(pr))) .rf_stop("Nonfinite or misaligned predictions.")
  list(predicted=pr,formula=paste(deparse(fit$formula),collapse=" "),reason="")
}

#' Synchronized grouped cross-validation of multiple response surfaces
#' @param object Result of rsm_fit_many().
#' @param folds,repeats Number of group folds and repeated partitions.
#' @param selection Fixed fitted formula or repeat each response's original selection procedure in training.
#' @param seed Nonnegative integer seed; caller RNG state is restored.
#' @param group NULL for exact factor settings, or named vector of group labels keyed by fitted original row IDs. Custom groups cannot split identical settings.
#' @param allow_partial Explicitly allow failed requested fits to be omitted.
#' @return Shared partitions, held-out predictions, fold statuses, response metrics and common-row metrics.
#' @export
rsm_cv_many <- function(object,folds=5L,repeats=1L,selection=c("reselect","fixed"),seed=123L,group=NULL,allow_partial=FALSE) {
  selection <- match.arg(selection); a <- .rf_multi_rows(object,allow_partial)
  is_int <- function(x,min) is.numeric(x) && length(x)==1L && is.finite(x) && x>=min && x<=.Machine$integer.max && x==floor(x)
  if(!is_int(folds,2) || !is_int(repeats,1) || !is_int(seed,0)) .rf_stop("folds, repeats and seed must be valid integers.")
  if(is.null(group)) gv <- a$keys else {
    if(!is.atomic(group) || !is.null(dim(group)) || is.null(names(group)) || anyDuplicated(names(group)) || !all(a$ids %in% names(group))) .rf_stop("Custom group must be named by original fitted row IDs.")
    gv <- as.character(group[match(a$ids,names(group))]); if(anyNA(gv) || any(!nzchar(gv))) .rf_stop("Group labels must be nonmissing and nonempty.")
    if(any(vapply(split(gv,a$keys),function(x) length(unique(x))!=1L,logical(1)))) .rf_stop("Custom groups cannot split identical factor settings.")
  }
  ug <- unique(gv); if(folds>length(ug)) .rf_stop("folds cannot exceed the number of groups.")
  old <- if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) get(".Random.seed",envir=.GlobalEnv) else NULL
  on.exit(if(is.null(old)) {if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)} else assign(".Random.seed",old,envir=.GlobalEnv),add=TRUE)
  set.seed(seed); partitions <- predictions <- statuses <- list(); i <- j <- 0L
  for(rr in seq_len(repeats)) {
    fid <- sample(rep(seq_len(folds),length.out=length(ug)))[match(gv,ug)]
    partitions[[rr]] <- data.frame(repeat_id=rr,row_id=a$ids,group=gv,fold=fid,stringsAsFactors=FALSE)
    for(r in names(a$fits)) {
      z <- a$fits[[r]]; d <- z$data; ix <- match(rownames(d),a$ids); ff <- fid[ix]
      for(f in seq_len(folds)) {
        te <- d[ff==f,,drop=FALSE]; tr <- droplevels(d[ff!=f,,drop=FALSE]); j <- j+1L
        if(!nrow(te)) {statuses[[j]] <- data.frame(response=r,repeat_id=rr,fold=f,n_train=nrow(tr),n_test=0L,status="not_applicable",reason="No eligible test rows",formula=NA_character_); next}
        res <- tryCatch(.rf_multi_cv_refit(z,tr,te,selection),error=function(e) list(predicted=rep(NA_real_,nrow(te)),formula=NA_character_,reason=conditionMessage(e)))
        i <- i+1L; predictions[[i]] <- data.frame(response=r,repeat_id=rr,fold=f,row_id=rownames(te),group=gv[ix][ff==f],observed=te[[r]],predicted=res$predicted,training_mean=if(nrow(tr)) mean(tr[[r]]) else NA_real_,stringsAsFactors=FALSE)
        statuses[[j]] <- data.frame(response=r,repeat_id=rr,fold=f,n_train=nrow(tr),n_test=nrow(te),status=if(nzchar(res$reason)) "failed" else "ok",reason=res$reason,formula=res$formula,stringsAsFactors=FALSE)
      }
    }
  }
  p <- do.call(rbind,predictions); s <- do.call(rbind,statuses)
  common <- rownames(a$membership)[rowSums(a$membership)==ncol(a$membership)]
  metric_row <- function(d,r,rr=NA_integer_) {
    good <- is.finite(d$predicted); partial <- .rf_cv_metrics(d[good,,drop=FALSE]); full <- partial
    if(!nrow(d) || !all(good)) full[] <- NA_real_
    data.frame(response=r,repeat_id=rr,n_test=nrow(d),n_predicted=sum(good),coverage=if(nrow(d)) mean(good) else NA_real_,as.list(full),stringsAsFactors=FALSE)
  }
  metrics <- do.call(rbind,lapply(names(a$fits),function(r) metric_row(p[p$response==r,,drop=FALSE],r)))
  matched <- do.call(rbind,lapply(names(a$fits),function(r) metric_row(p[p$response==r & p$row_id %in% common,,drop=FALSE],r)))
  per_repeat <- do.call(rbind,lapply(seq_len(repeats),function(rr) do.call(rbind,lapply(names(a$fits),function(r) metric_row(p[p$response==r & p$repeat_id==rr,,drop=FALSE],r,rr)))))
  list(partitions=do.call(rbind,partitions),predictions=p,fold_status=s,metrics=metrics,common_metrics=matched,per_repeat=per_repeat,common_row_ids=common,requested=a$requested,failed=a$failed,selection=selection,seed=seed,
    note="Shared group folds; response-specific eligible training rows. Common metrics use the same eligible test rows, not necessarily the same training rows. Failed predictions invalidate the affected aggregate. Repeats are descriptive, not independent. Fixed selection is conditional on full-data formula; reselect repeats the recorded procedure with fixed design coding.")
}
