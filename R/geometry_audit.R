#' Audit consistency of canonical, ridge and box extrema calculations
#' @param object Gaussian OLS polynomial fit.
#' @param radii Radii in standardized box units.
#' @param block_level Explicit fixed block level when fitted.
#' @param tol Numerical tolerance for scaled residuals.
#' @return Diagnostic table and detailed component results; no global certificate.
#' @export
rsm_geometry_audit <- function(object,radii=c(0,.5,1),block_level=NULL,tol=1e-7) {
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<1e-12||tol>1e-4) .rf_stop("Invalid tol.")
  a <- rsm_canonical_details(object,block_level=block_level)
  e <- rsm_efficiency_extrema(object,block_level=block_level,tol=tol)
  r <- rsm_ridge_restricted(object,radii,block_level=block_level,tol=tol)
  f <- object$factors; B <- a$standardized_B; g <- a$standardized_gradient
  scale <- max(abs(c(B,g)),.Machine$double.xmin)
  prediction_error <- function(x,y) {
    nd <- as.data.frame(x); names(nd) <- f
    if(!is.null(object$block)) nd[[object$block]] <- block_level
    ref <- as.numeric(stats::predict(object$model,newdata=nd))
    max(abs(ref-y)/pmax(abs(ref),abs(y),scale,.Machine$double.xmin))
  }
  kkt <- function(p,s) {
    z <- p$standardized; grad <- s*(g+2*as.vector(B%*%z))/scale
    # For maximization the gradient must point outwards at active bounds.
    max(ifelse(z>=1-tol,pmax(0,-grad),ifelse(z<=-1+tol,pmax(0,grad),abs(grad))))
  }
  lo <- e$technical$minimum; hi <- e$technical$maximum
  z <- rbind(lo$solution_analysis,hi$solution_analysis,r$minimum$analysis,r$maximum$analysis)
  y <- c(lo$predicted,hi$predicted,r$minimum$summary$predicted,r$maximum$summary$predicted)
  off <- function(z) as.vector(z%*%g)+rowSums((z%*%B)*z)
  ridge <- off(rbind(r$minimum$standardized,r$maximum$standardized)); limits <- off(rbind(lo$standardized,hi$standardized))
  v <- c(prediction=prediction_error(z,y),canonical=max(abs(B-a$eigenvectors%*%diag(a$eigenvalues,nrow=length(f))%*%t(a$eigenvectors)))/scale,
    minimum_kkt=kkt(lo,-1),maximum_kkt=kkt(hi,1),ridge_radius=max(c(r$minimum$summary$radius_error,r$maximum$summary$radius_error)),
    ridge_box=max(c(r$minimum$summary$box_violation,r$maximum$summary$box_violation)),
    ridge_range=max(0,limits[1]-min(ridge),max(ridge)-limits[2])/scale)
  tab <- data.frame(check=names(v),error=unname(v),passed=unname(is.finite(v)&v<=tol))
  list(checks=tab,passed=all(tab$passed),canonical=a,extrema=e,ridge=r,
       note="Checks are consistency and necessary first-order conditions, not a proof of global optimality or inferential validity.")
}
