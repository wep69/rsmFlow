# Validate and align coding vectors by factor name, never silently recycle.
.rf_coding_vector <- function(x, factors, label, positive=FALSE) {
  if (!is.numeric(x) || length(x)!=length(factors) || any(!is.finite(x))) .rf_stop(label," must contain one finite number per factor.")
  if (!is.null(names(x))) {
    if(anyDuplicated(names(x)) || !setequal(names(x),factors)) .rf_stop(label," names must match factors.")
    x <- x[factors]
  }
  if(positive && any(x<=0)) .rf_stop(label," must be strictly positive.")
  setNames(as.numeric(x),factors)
}
.rf_validate_coding <- function(coding,factors) {
  if(!is.list(coding) || is.null(coding$center) || is.null(coding$scale)) .rf_stop("coding must contain center and scale.")
  list(center=.rf_coding_vector(coding$center,factors,"center"),scale=.rf_coding_vector(coding$scale,factors,"scale",TRUE))
}
.rf_factor_contract <- function(data,factors) {
  if(!is.data.frame(data) || !is.character(factors) || !length(factors) || anyNA(factors) || any(!nzchar(factors)) || anyDuplicated(factors) || anyDuplicated(names(data))) .rf_stop("Supply a data frame with unique columns and distinct factor names.")
  .rf_assert_numeric_factors(data,factors)
  if(any(vapply(data[factors],function(x) any(is.infinite(x)),logical(1)))) .rf_stop("Infinite factor levels are unsupported.")
}
#' Predict an RSM fit using natural factor units
#' @param object Gaussian polynomial fit with coding metadata.
#' @param newdata Data frame in original factor units; include block if applicable.
#' @param ... Additional arguments to predict(), including intervals.
#' @return Prediction in response units.
#' @export
rsm_predict_original <- function(object,newdata,...) {
  if(!inherits(object,"rsmFlow_fit") || is.null(object$coding)) .rf_stop("A coded Gaussian polynomial fit is required.")
  coding <- .rf_validate_coding(object$coding,object$factors)
  nd <- rsm_code(newdata,object$factors,coding$center,coding$scale)
  if(!is.null(object$block) && !object$block %in% names(nd)) .rf_stop("Specify the block in newdata; original-unit prediction does not silently select a block.")
  stats::predict(object,newdata=nd,...)
}
# Map each model term to its polynomial component, without stripping names.
.rf_poly_terms <- function(object) {
  labs <- attr(stats::terms(object$model),"term.labels")
  f <- lapply(object$factors,as.name)
  pairs <- utils::combn(seq_along(f),2L,simplify=FALSE)
  lapply(labs,function(label) {
    e <- str2lang(label)
    if(!is.null(object$block) && identical(e,as.name(object$block))) return(list(kind="block",index=integer()))
    for(i in seq_along(f)) {
      if(identical(e,f[[i]])) return(list(kind="linear",index=i))
      if(identical(e,call("I",call("^",f[[i]],2)))) return(list(kind="quadratic",index=i))
    }
    for(ij in pairs) if(identical(e,call(":",f[[ij[1]]],f[[ij[2]]])) || identical(e,call(":",f[[ij[2]]],f[[ij[1]]]))) return(list(kind="interaction",index=ij))
    .rf_stop("Unsupported polynomial term: ",label)
  })
}
#' Transform polynomial coefficients and their covariance to original units
#' @param object Fully estimable unweighted Gaussian polynomial fit.
#' @param units Output basis: original or analysis units.
#' @return Coefficients, covariance, transformation matrix and standard errors.
#' @export
rsm_polynomial_coefficients <- function(object,units=c("original","analysis")) {
  units <- match.arg(units)
  if(!inherits(object,"rsmFlow_fit") || object$estimator!="ols" || !is.null(object$model$weights)) .rf_stop("Requires unweighted Gaussian OLS.")
  X <- .rf_ols_contract(object); m <- object$model; beta <- stats::coef(m)
  if(any(!is.finite(beta)) || m$rank<ncol(X) || stats::df.residual(m)<=0) .rf_stop("Fully estimable polynomial and residual degrees of freedom required.")
  f <- object$factors; k <- length(f); pairs <- utils::combn(seq_len(k),2L,simplify=FALSE)
  coding <- if(units=="original" && !is.null(object$coding)) .rf_validate_coding(object$coding,f) else list(center=rep(0,k),scale=rep(1,k))
  a <- -coding$center/coding$scale; d <- 1/coding$scale
  terms <- .rf_poly_terms(object); assign <- attr(X,"assign")
  block_cols <- which(assign %in% which(vapply(terms,function(z) z$kind=="block",logical(1))))
  labels <- c("(Intercept)",paste0("linear:",f),paste0("quadratic:",f),vapply(pairs,function(ij) paste0("interaction:",deparse1(as.name(f[ij[1]]),backtick=TRUE),":",deparse1(as.name(f[ij[2]]),backtick=TRUE)),character(1)),if(length(block_cols)) paste0("block:",names(beta)[block_cols]) else character())
  T <- matrix(0,length(labels),length(beta),dimnames=list(labels,names(beta)))
  T[1,assign==0L] <- 1
  for(j in which(assign>0L)) {
    z <- terms[[assign[j]]]; i <- z$index[1]
    if(z$kind=="block") {T[1+2*k+length(pairs)+match(j,block_cols),j] <- 1; next}
    if(z$kind=="linear") {T[1,j] <- a[i]; T[1+i,j] <- d[i]}
    if(z$kind=="quadratic") {T[1,j] <- a[i]^2; T[1+i,j] <- 2*a[i]*d[i]; T[1+k+i,j] <- d[i]^2}
    if(z$kind=="interaction") {
      l <- z$index[2]; h <- which(vapply(pairs,function(p) identical(p,z$index),logical(1)))
      T[1,j] <- a[i]*a[l]; T[1+i,j] <- d[i]*a[l]; T[1+l,j] <- d[l]*a[i]; T[1+2*k+h,j] <- d[i]*d[l]
    }
  }
  estimate <- as.vector(T%*%beta); covariance <- T%*%stats::vcov(m)%*%t(T)
  if(any(!is.finite(c(estimate,covariance)))) .rf_stop("Coefficient transformation overflow; retain coded representation.")
  list(coefficients=data.frame(term=labels,estimate=estimate,std_error=sqrt(pmax(0,diag(covariance))),row.names=NULL),covariance=covariance,transformation=T,units=units, note="Full basis expansion; absent terms may be structural zeros or induced by translation. Block contrast coefficients are unchanged. Inference is conditional on the fitted model.")
}
#' Sequential polynomial-component ANOVA and adjusted component tests
#' @param object Fully estimable unweighted Gaussian polynomial fit.
#' @return Sequential decomposition, partial component tests and lack of fit.
#' @export
rsm_polynomial_anova <- function(object) {
  if(!inherits(object,"rsmFlow_fit") || object$estimator!="ols" || !is.null(object$model$weights)) .rf_stop("Requires unweighted Gaussian OLS.")
  X <- .rf_ols_contract(object); m <- object$model; y <- stats::model.response(stats::model.frame(m)); a <- attr(X,"assign")
  if(m$rank<ncol(X) || stats::df.residual(m)<=0) .rf_stop("Full rank and residual degrees of freedom required.")
  terms <- .rf_poly_terms(object); kind <- vapply(terms,function(z) z$kind,character(1))
  groups <- c("block","linear","interaction","quadratic")
  ssr <- sum(stats::residuals(m)^2); df <- stats::df.residual(m); mse <- ssr/df
  fit_status <- .rf_poly_fit_status(m)
  calc <- function(cols) {z <- stats::lm.fit(X[,cols,drop=FALSE],y); c(ss=sum(z$residuals^2),rank=z$rank)}
  cols <- which(a==0L); previous <- calc(cols); rows <- partial <- list()
  make <- function(group,ss,d) {
    ss <- max(0,ss); ms <- if(d>0) ss/d else NA_real_; F <- if(d>0 && mse>0 && fit_status=="regular") ms/mse else NA_real_
    data.frame(component=group,df=d,SS=ss,MS=ms,F=F,p_value=if(is.finite(F)) stats::pf(F,d,df,lower.tail=FALSE) else NA_real_)
  }
  for(g in groups) {
    ix <- which(a %in% which(kind==g)); if(!length(ix)) next
    cols <- c(cols,ix); current <- calc(cols)
    rows[[g]] <- make(g,previous["ss"]-current["ss"],current["rank"]-previous["rank"])
    previous <- current
    reduced <- calc(setdiff(seq_len(ncol(X)),ix))
    partial[[g]] <- make(g,reduced["ss"]-ssr,m$rank-reduced["rank"])
  }
  rows$residual <- data.frame(component="residual",df=df,SS=ssr,MS=mse,F=NA_real_,p_value=NA_real_)
  rows$total <- data.frame(component="corrected_total",df=length(y)-1L,SS=sum((y-mean(y))^2),MS=NA_real_,F=NA_real_,p_value=NA_real_)
  list(sequential=do.call(rbind,rows),partial=if(length(partial)) do.call(rbind,partial) else data.frame(),lack_of_fit=rsm_lack_of_fit(object),fit_status=fit_status,note="Sequential order: block, linear, interaction, pure quadratic. Partial tests remove a whole component from the full fitted model; they can violate hierarchy and are descriptive, not selection rules.")
}
