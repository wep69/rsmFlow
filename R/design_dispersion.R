# Shared evaluation helpers for unblocked quadratic designs.
.rf_design_region <- function(factors,region,radius) {
  .rf_design_factor_names(factors)
  if(!is.numeric(radius)||length(radius)!=1L||!is.finite(radius)||radius<=0) .rf_stop('radius must be positive.')
  list(k=length(factors),region=region,radius=radius,P=.rf_design_powers(length(factors)))
}
.rf_design_coordinates <- function(d,factors,g) {
  if(!is.data.frame(d)) .rf_stop('Each design must be a data frame.')
  .rf_assert_numeric_factors(d,factors); Z <- as.matrix(d[factors])
  if(!nrow(Z)||any(!is.finite(Z))) .rf_stop('Empty or nonfinite design.')
  if((g$region=='cube'&&any(abs(Z)>1+1e-9))||(g$region=='sphere'&&any(sqrt(rowSums(Z^2))>g$radius+1e-9))) .rf_stop('Design or reference outside region.')
  Z
}
.rf_design_cov <- function(X) {
  p <- ncol(X); s <- svd(X,nu=0,nv=min(nrow(X),p)); rank <- sum(s$d>max(s$d)*sqrt(.Machine$double.eps))
  list(rank=rank,V=if(rank==p) s$v%*%diag(1/s$d^2,nrow=p)%*%t(s$v) else NULL,logdet=if(rank==p) 2*sum(log(s$d)) else -Inf)
}
.rf_design_uniform <- function(n,g) {
  if(g$region=='cube') return(matrix(stats::runif(n*g$k,-1,1),n,g$k))
  U <- matrix(stats::rnorm(n*g$k),n,g$k); U/sqrt(rowSums(U^2))*(g$radius*stats::runif(n)^(1/g$k))
}
.rf_design_moments_matrix <- function(g) {
  P <- g$P; p <- nrow(P)
  outer(seq_len(p),seq_len(p),Vectorize(function(i,j) .rf_design_moment(P[i,]+P[j,],g$region,g$radius)))
}

#' Common-region FDS, VDG, DFDS and DVDG for quadratic designs
#' @param designs Uniquely named list of coded design data frames.
#' @param factors Two to four factor names.
#' @param region Unit cube or sphere.
#' @param radius Sphere radius.
#' @param reference Named coded reference point, default center.
#' @param samples Number of uniform volume samples.
#' @param radii Radial shells; cube restricted to inscribed unit ball, sphere up to radius.
#' @param directions Number of uniformly sampled directions per shell.
#' @param seed Reproducible seed; caller RNG restored.
#' @return Curves, pointwise variances, radial summaries, rank status and metadata.
#' @export
rsm_design_dispersion <- function(designs,factors,region=c('cube','sphere'),radius=sqrt(length(factors)),reference=NULL,samples=5000L,radii=NULL,directions=1000L,seed=123L) {
  region <- match.arg(region); g <- .rf_design_region(factors,region,radius)
  .rf_design_count(samples,'samples',100L); .rf_design_count(directions,'directions',100L)
  if(!is.list(designs)||!length(designs)||is.null(names(designs))||anyNA(names(designs))||any(!nzchar(names(designs)))||anyDuplicated(names(designs))) .rf_stop('Require uniquely named designs.')
  if(is.null(reference)) reference <- setNames(rep(0,g$k),factors)
  if(!is.numeric(reference)||is.null(names(reference))||anyDuplicated(names(reference))||!setequal(names(reference),factors)) .rf_stop('reference must be named by factors.')
  ref <- .rf_design_coordinates(as.data.frame(as.list(reference[factors]),check.names=FALSE),factors,g)
  limit <- if(region=='cube') 1 else radius
  if(is.null(radii)) radii <- seq(0,limit,length.out=21L)
  if(!is.numeric(radii)||!length(radii)||any(!is.finite(radii))||any(radii<0|radii>limit)||anyDuplicated(radii)) .rf_stop('Use distinct radii within [0,1] for cube or [0,radius] for sphere.')
  radii <- sort(radii); restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  Z <- .rf_design_uniform(samples,g); F <- .rf_design_basis(Z,g$P); f0 <- as.numeric(.rf_design_basis(ref,g$P)); D <- sweep(F,2,f0,'-')
  U <- matrix(stats::rnorm(directions*g$k),directions,g$k); U <- U/sqrt(rowSums(U^2))
  shells <- lapply(radii,function(r) .rf_design_basis(r*U,g$P)); curves <- radial <- values <- status <- list()
  for(nm in names(designs)) {
    z <- .rf_design_coordinates(designs[[nm]],factors,g); X <- .rf_design_basis(z,g$P); info <- .rf_design_cov(X)
    status[[nm]] <- data.frame(design=nm,runs=nrow(z),rank=info$rank,parameters=ncol(X),status=if(is.null(info$V)) 'rank_deficient' else 'ok')
    if(is.null(info$V)) next
    v <- function(A) pmax(0,nrow(z)*rowSums((A%*%info$V)*A))
    a <- v(F); b <- v(D)
    values[[nm]] <- data.frame(design=nm,point=seq_len(samples),variance=a,difference_variance=b)
    curves[[nm]] <- rbind(data.frame(design=nm,kind='FDS',fraction=seq_len(samples)/samples,value=sort(a)),data.frame(design=nm,kind='DFDS',fraction=seq_len(samples)/samples,value=sort(b)))
    radial[[nm]] <- do.call(rbind,lapply(seq_along(radii),function(i) {
      A <- shells[[i]]; B <- sweep(A,2,f0,'-')
      summarize <- function(x,kind) data.frame(design=nm,kind=kind,radius=radii[i],minimum=min(x),q05=unname(stats::quantile(x,.05)),mean=mean(x),q95=unname(stats::quantile(x,.95)),maximum=max(x))
      rbind(summarize(v(A),'VDG'),summarize(v(B),'DVDG'))
    }))
  }
  list(curves=do.call(rbind,curves),radial=do.call(rbind,radial),values=do.call(rbind,values),points=`colnames<-`(Z,factors),status=do.call(rbind,status),reference=reference[factors],region=region,radius=radius,radii=radii,seed=seed,note='Scaled by run count and unit error variance. DFDS/DVDG evaluate variance of predicted response minus predicted reference response, including covariance. FDS volume covers full region; cube VDG shells cover only the inscribed ball. Sampled extrema are not certified bounds.')
}
