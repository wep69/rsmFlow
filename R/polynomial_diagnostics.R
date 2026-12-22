# Common validation for classical unweighted OLS diagnostics.
.rf_ols_contract <- function(object) {
  if (!inherits(object, "rsmFlow_fit") || !identical(object$estimator, "ols") ||
      !inherits(object$model, "lm") || !is.null(object$model$weights))
    .rf_stop("Requires an unweighted Gaussian OLS rsmFlow_fit.")
  m <- object$model; X <- stats::model.matrix(m)
  if (m$rank != ncol(X) || stats::df.residual(m) <= 0L ||
      !all(is.finite(X)) || !all(is.finite(stats::coef(m))))
    .rf_stop("Full rank, finite coefficients and residual degrees of freedom required.")
  if (nrow(object$data) != nrow(X) || !identical(rownames(object$data), rownames(X)))
    .rf_stop("Stored data and fitted rows are not aligned.")
  if (sum(attr(X,"assign") == 0L) != 1L) .rf_stop("An intercept is required.")
  X
}

#' Collinearity diagnostics for Gaussian polynomial surfaces
#' @param object Fully estimable unweighted Gaussian OLS fit.
#' @param tol Relative numerical rank threshold for SVD diagnostics.
#' @return Individual VIF, term and component GVIF, condition numbers and variance proportions.
#' @export
rsm_collinearity <- function(object, tol=sqrt(.Machine$double.eps)) {
  X <- .rf_ols_contract(object)
  if (length(tol)!=1L || !is.finite(tol) || tol<=0 || tol>=1) .rf_stop("tol must be in (0,1).")
  a <- attr(X,"assign"); labs <- attr(stats::terms(object$model),"term.labels")
  cond <- function(d) if (tail(d,1L)<=tol*d[1L]) Inf else d[1L]/tail(d,1L)
  raw <- svd(X,nu=0,nv=0)$d
  norms <- sqrt(colSums(X^2))
  if(any(!is.finite(norms) | norms<=0)) .rf_stop("Invalid model-matrix column norms; fit in coded units.")
  U <- sweep(X,2,norms,"/"); s <- svd(U,nu=0)
  vp <- matrix(NA_real_,nrow=ncol(X),ncol=ncol(X),dimnames=list(colnames(X),paste0("dimension_",seq_len(ncol(X)))))
  if(is.finite(cond(s$d))) {
    w <- sweep(s$v^2,2,s$d^2,"/")
    vp[] <- w/rowSums(w)
  }
  j <- which(a!=0L); Z <- X[,j,drop=FALSE]
  vif <- setNames(rep(NA_real_,length(j)),colnames(Z))
  groups <- .rf_poly_terms(object); kinds <- vapply(groups,function(z) z$kind,character(1))
  logdet <- function(M) { if(!ncol(M)) return(0); 2*sum(log(svd(M,nu=0,nv=0)$d)) }
  stable <- TRUE; centered_cond <- 1
  if(length(j)) {
    Z <- sweep(Z,2,colMeans(Z),"-"); scales <- sqrt(colSums(Z^2))
    if(any(!is.finite(scales) | scales<=0)) .rf_stop("Invalid centered model-matrix columns.")
    Z <- sweep(Z,2,scales,"/"); zsv <- svd(Z,nu=0)
    centered_cond <- cond(zsv$d); stable <- is.finite(centered_cond)
    if(stable) vif[] <- rowSums(sweep(zsv$v^2,2,zsv$d^2,"/"))
  }
  gv <- function(labels, ids) {
    if(!length(labels)) return(data.frame(group=character(),df=integer(),GVIF=numeric(),adjusted_GVIF=numeric()))
    do.call(rbind,lapply(seq_along(labels),function(i) {
      ix <- which(ids==labels[i]); d <- length(ix)
      g <- if(stable) exp(max(0,logdet(Z[,ix,drop=FALSE])+logdet(Z[,-ix,drop=FALSE])-logdet(Z))) else NA_real_
      data.frame(group=labels[i],df=d,GVIF=g,adjusted_GVIF=g^(1/(2*d)))
    }))
  }
  terms <- labs[a[j]]; components <- kinds[a[j]]
  list(vif=vif,term_gvif=gv(unique(terms),terms),component_gvif=gv(unique(components),components),
       condition=c(raw=cond(raw),unit_length=cond(s$d),centered_predictors=centered_cond),
       condition_indices=ifelse(s$d<=tol*s$d[1L],Inf,s$d[1L]/s$d),variance_proportions=vp,
       numerical_rank=sum(s$d>tol*s$d[1L]),status=if(stable && is.finite(cond(s$d))) "available" else "near_singular",
       note="GVIF compares coefficient subspaces in the current basis; translation can mix polynomial components. Unit-length condition indices include the intercept. Thresholds are numerical, not tests.")
}

#' Observation-level influence and predictive residuals
#' @param object Fully estimable unweighted Gaussian OLS fit.
#' @param tol Tolerance for unit leverage and negligible deletion variance.
#' @return Row diagnostics, PRESS, flags, coefficient DFBETAS, and block summaries.
#' @export
rsm_influence <- function(object,tol=sqrt(.Machine$double.eps)) {
  X <- .rf_ols_contract(object); m <- object$model
  if(length(tol)!=1L || !is.finite(tol) || tol<=0 || tol>=1) .rf_stop("tol must be in (0,1).")
  y <- as.numeric(stats::model.response(stats::model.frame(m))); e <- as.numeric(stats::residuals(m)); n <- length(y); p <- m$rank
  h <- as.numeric(stats::hatvalues(m)); df <- stats::df.residual(m); rss <- sum(e^2); mse <- rss/df
  valid <- is.finite(h) & 1-h>tol
  pr <- rep(NA_real_,n); pr[valid] <- e[valid]/(1-h[valid])
  std <- stud <- cook <- dff <- rep(NA_real_,n)
  fit_status <- .rf_poly_fit_status(m)
  if(fit_status=="regular" && is.finite(mse) && mse>0) {
    std[valid] <- e[valid]/sqrt(mse*(1-h[valid])); cook[valid] <- std[valid]^2*h[valid]/(p*(1-h[valid]))
    if(df>1L) {
      deleted_rss <- rss-e[valid]^2/(1-h[valid]); ok <- which(valid)[is.finite(deleted_rss) & deleted_rss>tol*rss]
      stud[ok] <- e[ok]/sqrt((rss-e[ok]^2/(1-h[ok]))/(df-1L)*(1-h[ok])); dff[ok] <- stud[ok]*sqrt(h[ok]/(1-h[ok]))
    }
  }
  db <- matrix(NA_real_,n,p,dimnames=list(rownames(X),colnames(X)))
  if(any(is.finite(stud))) {
    v <- suppressWarnings(tryCatch(stats::dfbetas(m),error=function(e) NULL))
    if(!is.null(v) && identical(dim(v),dim(db))) db[] <- v
    db[!is.finite(stud),] <- NA_real_; db[!is.finite(db)] <- NA_real_
  }
  row <- data.frame(row_id=rownames(X),observed=y,fitted=as.numeric(stats::fitted(m)),residual=e,leverage=h,
    standardized=std,studentized=stud,cooks=cook,dffits=dff,press_residual=pr,press_contribution=pr^2,
    high_leverage=h>2*p/n,large_studentized=abs(stud)>3,large_cook=cook>4/n,
    large_dffits=abs(dff)>2*sqrt(p/n),deletion_estimable=valid,stringsAsFactors=FALSE)
  group <- if(is.null(object$block)) rep("all",n) else as.character(object$data[[object$block]])
  block_summary <- do.call(rbind,lapply(split(seq_len(n),group),function(i) data.frame(block=group[i[1L]],n=length(i),RMSE=sqrt(mean(e[i]^2)),MAE=mean(abs(e[i])),mean_residual=mean(e[i]),PRESS=if(all(valid[i])) sum(pr[i]^2) else NA_real_)))
  press <- if(all(valid)) sum(pr^2) else NA_real_; tss <- sum((y-mean(y))^2)
  list(rows=row,dfbetas=db,block_summary=block_summary,PRESS=press,R2_predicted=if(tss>0 && fit_status!="constant_response") 1-press/tss else NA_real_,fit_status=fit_status,
       thresholds=c(leverage=2*p/n,studentized=3,cook=4/n,dffits=2*sqrt(p/n)),
       note="Flags are screening heuristics, never deletion rules. PRESS is conditional on the fitted formula; unit leverage makes leave-one-out non-estimable. Block summaries are descriptive, not independent block tests.")
}

.rf_condition_key <- function(data,factors) {
  .rf_assert_numeric_factors(data,factors)
  if(any(!is.finite(as.matrix(data[factors])))) .rf_stop("Condition factors must be finite.")
  do.call(paste,c(lapply(data[factors],function(z) {z[z==0] <- 0; sprintf("%a",z)}),sep="|"))
}

#' Grouped cross-validation for Gaussian polynomial surfaces
#' @param object Fully estimable unweighted Gaussian OLS fit.
#' @param folds Number of group folds; cannot exceed the number of groups.
#' @param repeats Number of repeated partitions.
#' @param group NULL groups exact factor settings across blocks; otherwise a column or vector of group labels.
#' @param selection Fixed formula or repeat hierarchical selection in training folds.
#' @param seed Nonnegative integer random seed, preserving the caller's RNG state.
#' @return Predictions for all held-out rows, fold status, coverage and metrics.
#' @export
rsm_cv_polynomial <- function(object,folds=5L,repeats=1L,group=NULL,selection=c("fixed","reselect"),seed=123L) {
  .rf_ols_contract(object); selection <- match.arg(selection)
  is_int <- function(x,min) is.numeric(x) && length(x)==1L && is.finite(x) && x>=min && x<=.Machine$integer.max && x==floor(x)
  if(!is_int(folds,2) || !is_int(repeats,1) || !is_int(seed,0)) .rf_stop("folds, repeats and seed must be valid integers.")
  if(selection=="reselect" && is.null(object$polynomial_spec)) .rf_stop("Reselection requires rsm_fit_polynomial metadata.")
  dat <- object$data; n <- nrow(dat)
  gv <- if(is.null(group)) .rf_condition_key(dat,object$factors) else if(is.character(group) && length(group)==1L && group %in% names(dat)) dat[[group]] else group
  if(!is.atomic(gv) || !is.null(dim(gv)) || length(gv)!=n || anyNA(gv)) .rf_stop("group must have one nonmissing label per fitted row.")
  gv <- as.character(gv); ug <- unique(gv); ng <- length(ug)
  if(folds>ng) .rf_stop("folds cannot exceed the number of groups.")
  old <- if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) get(".Random.seed",envir=.GlobalEnv) else NULL
  on.exit(if(is.null(old)) {if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)} else assign(".Random.seed",old,envir=.GlobalEnv),add=TRUE)
  set.seed(seed); predictions <- status <- list(); i <- 0L
  for(r in seq_len(repeats)) {
    fid <- sample(rep(seq_len(folds),length.out=ng))[match(gv,ug)]
    for(f in seq_len(folds)) {
      i <- i+1L; idx <- which(fid==f); tr <- droplevels(dat[-idx,,drop=FALSE]); te <- dat[idx,,drop=FALSE]
      result <- tryCatch({
        if(!is.null(object$block) && any(!as.character(te[[object$block]]) %in% as.character(tr[[object$block]]))) stop("Unseen fixed block level; cannot predict its effect.")
        if(selection=="fixed") model <- .rf_fixed_poly_refit(object,tr) else {
          attr(tr,"rsmFlow_coding") <- object$coding
          model <- rsm_fit_polynomial(tr,object$response,object$factors,block=object$block,type=object$polynomial_spec$type,
            select=isTRUE(object$polynomial_spec$selected),alpha=object$polynomial_spec$alpha,hierarchy=object$hierarchy,bounds=object$bounds,
            selection_method=if(is.null(object$polynomial_spec$selection_method)) "partial_F" else object$polynomial_spec$selection_method)
        }
        pr <- as.numeric(stats::predict(model$model,newdata=te))
        if(length(pr)!=nrow(te) || any(!is.finite(pr))) stop("Nonfinite or misaligned fold predictions.")
        list(predicted=pr,formula=paste(deparse(model$formula),collapse=" "),error="")
      },error=function(e) list(predicted=rep(NA_real_,nrow(te)),formula=NA_character_,error=conditionMessage(e)))
      predictions[[i]] <- data.frame(repeat_id=r,fold=f,row_id=rownames(te),group=gv[idx],observed=te[[object$response]],predicted=result$predicted,training_mean=mean(tr[[object$response]]),stringsAsFactors=FALSE)
      status[[i]] <- data.frame(repeat_id=r,fold=f,n_train=nrow(tr),n_test=nrow(te),status=if(nzchar(result$error)) "failed" else "ok",reason=result$error,formula=result$formula,stringsAsFactors=FALSE)
    }
  }
  pred <- do.call(rbind,predictions); folds_table <- do.call(rbind,status)
  metric <- function(d) {
    if(!nrow(d)) return(c(RMSE=NA_real_,MAE=NA_real_,R2=NA_real_,Q2_training_mean=NA_real_))
    e <- d$observed-d$predicted; ss <- sum(e^2); den <- sum((d$observed-mean(d$observed))^2); baseline <- sum((d$observed-d$training_mean)^2)
    c(RMSE=sqrt(mean(e^2)),MAE=mean(abs(e)),R2=if(den>0) 1-ss/den else NA_real_,Q2_training_mean=if(baseline>0) 1-ss/baseline else NA_real_)
  }
  good <- is.finite(pred$predicted); complete <- all(good)
  per_repeat <- do.call(rbind,lapply(split(pred,pred$repeat_id),function(d) {
    ok <- is.finite(d$predicted); z <- metric(d[ok,,drop=FALSE]); if(!all(ok)) z[] <- NA_real_
    data.frame(repeat_id=d$repeat_id[1L],coverage=mean(ok),as.list(z))
  }))
  primary <- metric(pred[good,,drop=FALSE]); if(!complete) primary[] <- NA_real_
  list(metrics=primary,partial_metrics=metric(pred[good,,drop=FALSE]),predictions=pred,fold_status=folds_table,per_repeat=per_repeat,
       coverage=mean(good),failed_folds=sum(folds_table$status=="failed"),grouped=TRUE,group=group,selection=selection,seed=seed,
       note="Default groups are exact factor settings across blocks. Fixed formula scores are conditional on model selection; reselect repeats selection inside training. Coding is held fixed as design metadata. Incomplete folds invalidate primary metrics; partial metrics are descriptive only. New fixed blocks are not predictable.")
}
