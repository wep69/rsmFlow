#' Compare quadratic information on a common standardized design region
#' @param designs Named list of data frames containing factor columns.
#' @param factors Two or three distinct quantitative factor names.
#' @param bounds Common rectangular region in natural units; required.
#' @param grid_n Number of equally spaced points per factor for grid G/FDS.
#' @return Table of D/A information criteria, approximate G, exact uniform-box I
#'   criterion and a common-grid FDS table. No optimal-design denominator is assumed.
#' @export
rsm_design_efficiency <- function(designs,factors,bounds,grid_n=31L) {
  if(!is.list(designs)||!length(designs)||is.null(names(designs))||anyDuplicated(names(designs))||any(!nzchar(names(designs)))) .rf_stop("Supply a named list of designs.")
  if(!length(factors) %in% c(2L,3L)||anyDuplicated(factors)) .rf_stop("Use two or three distinct factors.")
  if(is.null(bounds)) .rf_stop("Specify common bounds explicitly.")
  if(length(grid_n)!=1L||!is.finite(grid_n)||grid_n<3||grid_n>100||grid_n!=as.integer(grid_n)) .rf_stop("grid_n must be an integer between 3 and 100.")
  b <- .rf_bounds(designs[[1]],factors,bounds); mid <- (b$lower+b$upper)/2; half <- (b$upper-b$lower)/2
  k <- length(factors); pairs <- utils::combn(seq_len(k),2L,simplify=FALSE)
  powers <- rbind(rep(0,k),diag(k),do.call(rbind,lapply(pairs,function(j) as.numeric(seq_len(k)%in%j))),2*diag(k))
  basis <- function(z) matrix(vapply(seq_len(nrow(powers)),function(i) apply(sweep(z,2,powers[i,],"^"),1,prod),numeric(nrow(z))),nrow=nrow(z),ncol=nrow(powers))
  p <- nrow(powers)
  # Analytic moments for independent uniform coordinates on [-1,1].
  moments <- outer(seq_len(p),seq_len(p),Vectorize(function(i,j) {a <- powers[i,]+powers[j,]; if(any(a%%2==1)) 0 else prod(1/(a+1))}))
  g <- as.matrix(expand.grid(rep(list(seq(-1,1,length.out=grid_n)),k))); G <- basis(g)
  rows <- list(); fds <- list()
  for(nm in names(designs)) {
    d <- designs[[nm]]; .rf_assert_numeric_factors(d,factors)
    z <- sweep(sweep(as.matrix(d[,factors,drop=FALSE]),2,mid,"-"),2,half,"/")
    if(!nrow(z)||any(!is.finite(z))) .rf_stop("Design contains missing or nonfinite settings: ",nm)
    if(any(abs(z)>1+1e-9)) .rf_stop("Design outside common region: ",nm)
    X <- basis(z); s <- svd(X,nu=0,nv=p); rank <- sum(s$d>max(s$d)*sqrt(.Machine$double.eps)); full <- rank==p
    D <- A <- G_eff <- I <- cond <- NA_real_; vp <- rep(NA_real_,nrow(G))
    if(full) {
      M_inv <- s$v %*% diag(nrow(X)/s$d^2,nrow=p) %*% t(s$v)
      D <- exp(mean(log(s$d^2/nrow(X)))); A <- p/sum(diag(M_inv)); I <- sum(M_inv*moments)
      vp <- rowSums((G%*%M_inv)*G); G_eff <- 100*p/max(vp); cond <- max(s$d)/min(s$d)
    }
    rows[[nm]] <- data.frame(design=nm,runs=nrow(X),rank=rank,parameters=p,D_information=D,A_information=A,G_grid_percent=G_eff,I_uniform=I,condition_number=cond)
    fds[[nm]] <- data.frame(design=nm,fraction=seq(0,1,length.out=length(vp)),scaled_variance=sort(vp,na.last=TRUE))
  }
  list(summary=do.call(rbind,rows),fds=do.call(rbind,fds),bounds=b,
    note="Unblocked homoscedastic quadratic model in common coded units. D/A are information criteria, not efficiencies relative to an optimal design. G is grid-approximate; FDS uses equally weighted grid points. I is analytic uniform-box average scaled prediction variance.")
}
