# Validate shared defaults and strictly named, partial per-response overrides.
.rf_multi_specs <- function(responses,type,select,alpha,hierarchy,response_options,selection_method="partial_F") {
  defaults <- list(type=type,select=select,alpha=alpha,hierarchy=hierarchy,selection_method=selection_method)
  validate <- function(z) {
    if(!is.character(z$type) || length(z$type)!=1L || anyNA(z$type) || !is.character(z$hierarchy) || length(z$hierarchy)!=1L || anyNA(z$hierarchy)) .rf_stop("type and hierarchy must be scalar character values.")
    z$type <- match.arg(z$type,c("quadratic","linear","interaction","pure_quadratic"))
    z$hierarchy <- match.arg(z$hierarchy,c("strong","weak"))
    if(!is.logical(z$select) || length(z$select)!=1L || is.na(z$select)) .rf_stop("select must be TRUE or FALSE.")
    if(!is.numeric(z$alpha) || length(z$alpha)!=1L || !is.finite(z$alpha) || z$alpha<=0 || z$alpha>=1) .rf_stop("alpha must be between zero and one.")
    if(!is.character(z$selection_method) || length(z$selection_method)!=1L || anyNA(z$selection_method)) .rf_stop("selection_method must be a scalar character value.")
    z$selection_method <- match.arg(z$selection_method,c("partial_F","AIC","AICc","BIC","PRESS","CV_RMSE"))
    z
  }
  defaults <- validate(defaults)
  if(is.null(response_options)) response_options <- list()
  if(!is.list(response_options) || (length(response_options) && (is.null(names(response_options)) || anyNA(names(response_options)) || anyDuplicated(names(response_options)) || !all(names(response_options) %in% responses)))) .rf_stop("response_options must be a named list keyed by requested response.")
  setNames(lapply(responses,function(r) {
    z <- defaults; opt <- response_options[[r]]
    if(!is.null(opt)) {
      if(!is.list(opt) || (length(opt) && (is.null(names(opt)) || anyNA(names(opt)) || anyDuplicated(names(opt)) || !all(names(opt) %in% names(defaults))))) .rf_stop("Invalid response options for ",r,"; use type, select, alpha, hierarchy or selection_method.")
      if(any(vapply(opt,is.null,logical(1)))) .rf_stop("NULL override for ",r," is not supported.")
      z[names(opt)] <- opt
    }
    validate(z)
  }),responses)
}

.rf_multi_box <- function(boxes,factors) {
  lo <- Reduce(pmax,lapply(boxes,function(b) b$lower[factors]))
  hi <- Reduce(pmin,lapply(boxes,function(b) b$upper[factors]))
  list(lower=setNames(lo,factors),upper=setNames(hi,factors),nonempty=all(lo<=hi),positive_width=all(lo<hi))
}

#' Inspect compatibility of fitted multiple-response surfaces
#' @param object Result of rsm_fit_many().
#' @param allow_partial Explicitly allow use of only successful requested fits.
#' @return Compatibility status, reasons, common rectangular bounds in both units,
#'   per-response observed boxes, shared fixed blocks, and fitted-row overlap counts.
#' @export
rsm_multi_contract <- function(object,allow_partial=FALSE) {
  if(!is.logical(allow_partial) || length(allow_partial)!=1L || is.na(allow_partial)) .rf_stop("allow_partial must be TRUE or FALSE.")
  if(!is.list(object) || !is.list(object$fits) || is.null(object$requested_responses)) .rf_stop("Supply a result from the current rsm_fit_many().")
  requested <- object$requested_responses; fits <- object$fits; fn <- names(fits)
  if(!is.character(requested) || !length(requested) || anyNA(requested) || anyDuplicated(requested) || (length(fits) && (is.null(fn) || anyNA(fn) || anyDuplicated(fn) || !all(fn %in% requested)))) .rf_stop("Invalid response identifiers.")
  failed <- setdiff(requested,fn); reasons <- character()
  if(length(failed) && !allow_partial) reasons <- c(reasons,"requested_fit_failed")
  if(length(fits)<2L) reasons <- c(reasons,"fewer_than_two_fits")
  if(!length(fits)) return(list(ready=FALSE,reasons=reasons,requested=requested,available=character(),failed=failed))
  fits <- fits[intersect(requested,fn)]; f <- fits[[1L]]$factors; block <- fits[[1L]]$block
  if(!all(vapply(seq_along(fits),function(i) {
    z <- fits[[i]]; .rf_ols_contract(z)
    identical(z$response,names(fits)[i]) && identical(z$factors,f) && identical(z$block,block)
  },logical(1)))) .rf_stop("Response identities, ordered factors and block column must agree.")
  coding <- lapply(fits,function(z) if(is.null(z$coding)) NULL else .rf_validate_coding(z$coding,f))
  if(!all(vapply(coding,function(z) identical(z,coding[[1L]]),logical(1)))) .rf_stop("Incompatible factor coding.")
  coding <- coding[[1L]]
  model_boxes <- lapply(fits,function(z) .rf_bounds(z$data,f,z$bounds))
  observed_boxes <- lapply(fits,function(z) .rf_bounds(z$data,f))
  model_common <- .rf_multi_box(model_boxes,f); observed_common <- .rf_multi_box(observed_boxes,f)
  if(!model_common$positive_width) reasons <- c(reasons,"no_positive_width_common_model_box")
  blocks <- if(is.null(block)) NULL else lapply(fits,function(z) levels(z$data[[block]]))
  common_blocks <- if(is.null(block)) NULL else Reduce(intersect,blocks)
  if(!is.null(block) && !length(common_blocks)) reasons <- c(reasons,"no_common_fixed_block")
  natural <- function(b) {
    if(!is.null(coding)) {b$lower <- b$lower*coding$scale+coding$center; b$upper <- b$upper*coding$scale+coding$center}
    if(any(!is.finite(c(b$lower,b$upper)))) .rf_stop("Original-unit bounds overflow.")
    b
  }
  rows <- lapply(fits,function(z) rownames(z$data))
  overlap <- outer(seq_along(rows),seq_along(rows),Vectorize(function(i,j) length(intersect(rows[[i]],rows[[j]]))))
  dimnames(overlap) <- list(names(fits),names(fits))
  list(ready=!length(reasons),reasons=reasons,requested=requested,available=names(fits),failed=failed,
       factors=f,block=block,coding=coding,common_blocks=common_blocks,blocks_by_response=blocks,
       model_common=model_common,observed_common=observed_common,model_common_original=natural(model_common),observed_common_original=natural(observed_common),
       model_boxes=model_boxes,observed_boxes=observed_boxes,row_overlap=overlap,
       common_row_ids=Reduce(intersect,rows),
       note="Rectangles are bounding boxes, not convex hulls or evidence of local support. Positive-width intersection is required for joint box optimization. Row overlap refers to original row identifiers within this fit_many result, not independent replication.")
}

#' Predict all compatible fitted responses at common candidate settings
#' @param object Result of rsm_fit_many().
#' @param newdata Data frame of candidate factor settings and explicit fixed block, if fitted.
#' @param units Units of input factors: original or analysis coordinates.
#' @param interval Type of marginal OLS interval.
#' @param level Confidence level for intervals.
#' @param outside Warn, error, or flag when any row lies outside a model or observed box.
#' @param allow_partial Explicitly permit predictions for successful requested responses only.
#' @return List with original and analysis coordinates, long prediction table and contract.
#' @export
rsm_predict_many <- function(object,newdata,units=c("original","analysis"),interval=c("none","confidence","prediction"),level=.95,outside=c("warn","error","flag"),allow_partial=FALSE) {
  units <- match.arg(units); interval <- match.arg(interval); outside <- match.arg(outside)
  if(!is.numeric(level) || length(level)!=1L || !is.finite(level) || level<=0 || level>=1) .rf_stop("level must be between zero and one.")
  contract <- rsm_multi_contract(object,allow_partial)
  if(!contract$ready) .rf_stop("Joint prediction contract not ready: ",paste(contract$reasons,collapse="; "))
  f <- contract$factors; b <- contract$block; coding <- contract$coding
  .rf_factor_contract(newdata,f)
  if(!nrow(newdata) || any(!is.finite(as.matrix(newdata[f])))) .rf_stop("Candidate factor settings must be nonempty and finite.")
  input_coding <- attr(newdata,"rsmFlow_coding")
  if(!is.null(input_coding) && (units=="original" || is.null(coding) || !identical(.rf_validate_coding(input_coding,f),coding))) .rf_stop("Candidate coding metadata conflict with requested units.")
  if(!is.null(b) && (!b %in% names(newdata) || anyNA(newdata[[b]]) || any(!as.character(newdata[[b]]) %in% contract$common_blocks))) .rf_stop("Supply an explicit fixed block from the shared observed block levels.")
  nd <- as.data.frame(newdata[,c(f,b),drop=FALSE]); attr(nd,"rsmFlow_coding") <- NULL
  if(units=="original" && !is.null(coding)) nd <- rsm_code(nd,f,coding$center,coding$scale)
  if(!is.null(coding)) attr(nd,"rsmFlow_coding") <- coding
  original <- if(is.null(coding)) nd else rsm_decode(nd,coding)
  in_box <- function(box) {
    x <- as.matrix(nd[f]); lo <- matrix(box$lower[f],nrow(x),length(f),byrow=TRUE); hi <- matrix(box$upper[f],nrow(x),length(f),byrow=TRUE)
    tol <- 64*.Machine$double.eps*pmax(abs(lo),abs(hi),1)
    rowSums(x<lo-tol | x>hi+tol)==0L
  }
  flags <- lapply(contract$available,function(r) list(model=in_box(contract$model_boxes[[r]]),observed=in_box(contract$observed_boxes[[r]])))
  noutside <- sum(vapply(flags,function(z) sum(!z$model | !z$observed),numeric(1)))
  if(noutside && outside!="flag") {
    msg <- paste0(noutside," response-candidate combination(s) outside a model or observed bounding box; this is not a convex-hull check.")
    if(outside=="error") .rf_stop(msg) else .rf_warn(msg)
  }
  result <- lapply(seq_along(contract$available),function(i) {
    r <- contract$available[i]; z <- object$fits[[r]]; st <- .rf_poly_fit_status(z$model)
    # Suppress undefined marginal intervals for degenerate fits, not point predictions.
    available <- interval!="none" && st=="regular"
    pr <- if(available) stats::predict(z$model,newdata=nd,interval=interval,level=level) else stats::predict(z$model,newdata=nd)
    fit <- if(available) pr[,"fit"] else as.numeric(pr)
    if(length(fit)!=nrow(nd) || any(!is.finite(fit))) .rf_stop("Nonfinite or misaligned predictions for ",r)
    lower <- if(available) pr[,"lwr"] else rep(NA_real_,nrow(nd)); upper <- if(available) pr[,"upr"] else rep(NA_real_,nrow(nd))
    if(available && any(!is.finite(c(lower,upper)))) .rf_stop("Nonfinite prediction intervals for ",r)
    data.frame(candidate=seq_len(nrow(nd)),response=r,predicted=unname(fit),lower=unname(lower),upper=unname(upper),
      interval_status=if(interval=="none") "not_requested" else if(available) "available" else st,
      inside_model_box=flags[[i]]$model,inside_observed_box=flags[[i]]$observed,stringsAsFactors=FALSE)
  })
  list(predictions=do.call(rbind,result),original=original,analysis=nd,contract=contract,interval=interval,level=level,
       note="Intervals are marginal, conditional on model and fixed block; not simultaneous or post-selection adjusted. Inside a box does not establish interpolation within the observed convex hull.")
}
