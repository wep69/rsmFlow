#' Detailed canonical geometry of a Gaussian polynomial response surface
#' @param object Fully estimable unweighted Gaussian polynomial fit with two or three factors.
#' @param tol Relative threshold for near-zero standardized curvature and gradient.
#' @param block_level Explicit fixed block level for the response intercept, if applicable.
#' @return Centered canonical form, eigenvectors, stationary geometry, coordinate maps and interpretation.
#' @export
rsm_canonical_details <- function(object,tol=1e-7,block_level=NULL) {
  .rf_ols_contract(object)
  if(!is.numeric(tol) || length(tol)!=1L || !is.finite(tol) || tol<=0 || tol>=1) .rf_stop("tol must lie between zero and one.")
  f <- object$factors; k <- length(f)
  if(!k %in% c(2L,3L)) .rf_stop("Detailed canonical geometry supports two or three factors.")
  b <- object$block
  if(!is.null(b)) {
    lev <- object$model$xlevels[[b]]
    if(length(block_level)!=1L || is.na(block_level) || !as.character(block_level) %in% lev) .rf_stop("Specify an observed block_level for the canonical response intercept.")
    block_level <- as.character(block_level)
  } else if(!is.null(block_level)) .rf_stop("No fixed block was fitted.")
  q <- .rf_quadratic(object); bounds <- .rf_bounds(object$data,f,object$bounds)
  mid <- bounds$lower/2+bounds$upper/2; half <- bounds$upper/2-bounds$lower/2
  if(any(!is.finite(c(mid,half))) || any(half<=0)) .rf_stop("Nonfinite or zero-width bounds.")
  B <- q$B*outer(half,half); g <- half*as.vector(q$b+2*q$B%*%mid)
  if(any(!is.finite(c(B,g)))) .rf_stop("Nonfinite canonical geometry; use coded factors.")
  nd <- as.data.frame(as.list(mid),check.names=FALSE)
  if(!is.null(b)) nd[[b]] <- factor(block_level,levels=lev)
  y0 <- as.numeric(stats::predict(object$model,newdata=nd))
  if(length(y0)!=1L || !is.finite(y0)) .rf_stop("Nonfinite response at region center.")
  e <- eigen(B,symmetric=TRUE); lam <- e$values; V <- e$vectors
  # Fix signs for reproducible presentation; repeated eigenvectors remain nonunique.
  for(j in seq_len(k)) if(V[which.max(abs(V[,j])),j]<0) V[,j] <- -V[,j]
  axes <- paste0("w",seq_len(k)); dimnames(V) <- list(f,axes); names(lam) <- axes
  h <- setNames(as.vector(crossprod(V,g)),axes)
  floor0 <- 100*.Machine$double.eps*max(abs(stats::fitted(object$model)),abs(y0),.Machine$double.xmin)
  lt <- max(tol*max(abs(lam)),floor0); gt <- max(tol*max(abs(c(g,lam))),floor0)
  nonzero <- abs(lam)>lt; null <- !nonzero; rank <- sum(nonzero)
  w <- setNames(numeric(k),axes); w[nonzero] <- -h[nonzero]/(2*lam[nonzero])
  no_stationary <- any(abs(h[null])>gt)
  z <- as.vector(V%*%w); x <- setNames(mid+half*z,f)
  res <- g+2*as.vector(B%*%z)
  ok <- !no_stationary && all(is.finite(c(x,res))) && max(abs(res))<=max(gt,100*.Machine$double.eps*max(abs(c(g,B))*max(1,max(abs(z)))))
  status <- if(!ok) "no_stationary_at_tolerance" else if(rank==k) "unique" else "stationary_set_at_tolerance"
  curvature <- if(any(lam>lt) && any(lam< -lt)) "indefinite" else if(all(lam< -lt)) "negative_definite" else if(all(lam>lt)) "positive_definite" else if(any(lam< -lt)) "negative_semidefinite" else if(any(lam>lt)) "positive_semidefinite" else "flat"
  nature <- if(!ok) "none" else switch(curvature,negative_definite="maximum",positive_definite="minimum",indefinite="saddle",negative_semidefinite="nonunique_maximum",positive_semidefinite="nonunique_minimum",flat="flat")
  coding <- if(is.null(object$coding)) list(center=setNames(rep(0,k),f),scale=setNames(rep(1,k),f)) else .rf_validate_coding(object$coding,f)
  original <- function(x) setNames(x*coding$scale+coding$center,f)
  directions_analysis <- V*half; directions_original <- directions_analysis*coding$scale
  if(any(!is.finite(c(original(mid),directions_original)))) .rf_stop("Original coordinate conversion overflow.")
  if(!ok) {x[] <- NA_real_; w[] <- NA_real_}
  orig <- original(x); if(ok && any(!is.finite(orig))) .rf_stop("Stationary original coordinates overflow.")
  inside <- if(ok) all(abs(z)<=1+tol) else NA
  ys <- if(ok) y0+sum(h*w)+sum(lam*w^2) else NA_real_
  if(ok && !is.finite(ys)) .rf_stop("Stationary response overflow.")
  list(status=status,nature=nature,curvature=curvature,rank=rank,block_level=block_level,
       center_analysis=mid,center_original=original(mid),half_range_analysis=half,intercept=y0,
       standardized_B=B,standardized_gradient=setNames(g,f),eigenvalues=lam,hessian_eigenvalues=2*lam,
       eigenvectors=V,canonical_linear=h,canonical_quadratic=lam,
       directions_analysis=directions_analysis,directions_original=directions_original,
       null_directions_original=directions_original[,null,drop=FALSE],
       representative_analysis=x,representative_original=orig,representative_canonical=w,
       stationary_response=ys,representative_inside_box=inside,
       stationary_point_original=if(status=="unique") orig else setNames(rep(NA_real_,k),f),
       gradient_residual=setNames(res,f),curvature_tol=lt,gradient_tol=gt,
       repeated_or_near_eigenvalues=any(abs(diff(lam))<=lt),
       interpretation=paste("Stationarity:",status,"; curvature:",curvature,"; nature:",nature,
         if(isTRUE(inside)) "; representative within declared box." else if(identical(inside,FALSE)) "; representative outside declared box." else "; no representative."),
       note="w = V' standardized coordinates about box midpoint; response = intercept + sum(canonical_linear*w + canonical_quadratic*w^2). Stationary sets are tolerance-based; their representative is not a constrained optimum and its location does not establish whether the set intersects the box. Repeated eigenvalues have nonunique eigenvectors. No convex-hull or uncertainty claim.")
}
