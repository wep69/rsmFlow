.rf_design_powers <- function(k) rbind(rep(0,k),diag(k),do.call(rbind,lapply(utils::combn(k,2L,simplify=FALSE),function(j) as.numeric(seq_len(k)%in%j))),2*diag(k))
.rf_design_basis <- function(Z,P) matrix(vapply(seq_len(nrow(P)),function(j) apply(sweep(Z,2,P[j,],'^'),1,prod),numeric(nrow(Z))),nrow(Z),nrow(P))
.rf_design_moment <- function(a,region,radius) {
  if(any((a%%2L)!=0)) return(0)
  if(region=='cube') return(prod(1/(a+1)))
  k <- length(a); exp(sum(a)*log(radius)+lgamma(1+k/2)-lgamma(1+(k+sum(a))/2)+sum(lgamma((a+1)/2)-lgamma(.5)))
}
# Algebraic rotational symmetry of the quadratic prediction-variance polynomial.
.rf_rotatability_defect <- function(V,P) {
  k <- ncol(P); pp <- nrow(P); ex <- do.call(rbind,lapply(seq_len(pp),function(i) sweep(P,2,P[i,],'+')))
  keys <- apply(ex,1,paste,collapse=','); co <- tapply(as.vector(V),keys,sum)
  key <- function(a) paste(a,collapse=',')
  getc <- function(a) {v <- co[key(a)]; if(is.na(v)) 0 else unname(v)}
  c2 <- mean(vapply(seq_len(k),function(i) getc(2*diag(k)[i,]),numeric(1)))
  c4 <- mean(vapply(seq_len(k),function(i) getc(4*diag(k)[i,]),numeric(1)))
  expected <- vapply(strsplit(names(co),',',fixed=TRUE),function(a) {
    a <- as.integer(a); if(sum(a)==0) getc(a) else if(sum(a)==2&&all(a%%2==0)) c2 else if(sum(a)==4&&all(a%%2==0)) if(max(a)==4) c4 else 2*c4 else 0
  },numeric(1))
  max(abs(co-expected))/max(abs(co),.Machine$double.xmin)
}
#' Quadratic design information criteria on a common coded cube or sphere
#' @param designs Named list of unblocked coded design data frames.
#' @param factors Two to four factor names in common coded units.
#' @param region Unit cube or ball of radius radius.
#' @param radius Sphere radius, ignored for cube.
#' @param samples Number of uniform evaluation points (G and FDS are approximate).
#' @param seed Reproducible sampling seed; caller RNG restored.
#' @return Summary, FDS, coefficient variance/correlation/VIF, and radial variance spread.
#' @export
rsm_design_criteria <- function(designs,factors,region=c('cube','sphere'),radius=sqrt(length(factors)),samples=10000L,seed=123L) {
  .rf_design_factor_names(factors); region <- match.arg(region); k <- length(factors); .rf_design_count(samples,'samples',100L)
  if(!is.numeric(radius)||length(radius)!=1L||!is.finite(radius)||radius<=0) .rf_stop('radius must be positive.')
  if(!is.list(designs)||!length(designs)||is.null(names(designs))||anyNA(names(designs))||any(!nzchar(names(designs)))||anyDuplicated(names(designs))) .rf_stop('Supply a uniquely named list of designs.')
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  P <- .rf_design_powers(k); p <- nrow(P); basis <- function(z) .rf_design_basis(z,P)
  moment <- outer(seq_len(p),seq_len(p),Vectorize(function(i,j) .rf_design_moment(P[i,]+P[j,],region,radius)))
  # Mean squared prediction differences to center (not a difference of variances).
  f0 <- c(1,rep(0,p-1L)); mf <- apply(P,1,.rf_design_moment,region=region,radius=radius)
  md <- moment-outer(mf,f0)-outer(f0,mf)+outer(f0,f0)
  U <- matrix(stats::rnorm(samples*k),samples,k); U <- U/sqrt(rowSums(U^2))
  G <- if(region=='cube') matrix(stats::runif(samples*k,-1,1),samples,k) else U*(radius*stats::runif(samples)^(1/k))
  extra <- if(region=='cube') .rf_subset_matrix(k,k) else rbind(radius*U,.rf_subset_matrix(k,1L,radius))
  F <- basis(G); FG <- basis(rbind(G,extra)); dirs <- U[seq_len(min(1000L,samples)),,drop=FALSE]
  rad <- (if(region=='cube') 1 else radius)*c(.25,.5,1)
  rows <- fds <- coeff <- radial <- list()
  for(nm in names(designs)) {
    d <- designs[[nm]]; .rf_assert_numeric_factors(d,factors); Z <- as.matrix(d[factors]); n <- nrow(Z)
    if(!n||any(!is.finite(Z))) .rf_stop('Nonfinite or empty design: ',nm)
    if((region=='cube'&&any(abs(Z)>1+1e-9))||(region=='sphere'&&any(sqrt(rowSums(Z^2))>radius+1e-9))) .rf_stop('Design outside declared region: ',nm)
    X <- basis(Z); sv <- svd(X,nu=0,nv=p); rank <- sum(sv$d>max(sv$d)*sqrt(.Machine$double.eps)); unique_n <- nrow(unique(Z))
    r <- data.frame(design=nm,runs=n,unique_settings=unique_n,rank=rank,parameters=p,df_pure_error=n-unique_n,df_lack_of_fit=unique_n-rank,D_loss=NA_real_,A_loss=NA_real_,E_loss=NA_real_,G_sample=NA_real_,G_efficiency_upper_bound=NA_real_,I_loss=NA_real_,ID_loss=NA_real_,N_mean_abs_correlation=NA_real_,max_abs_correlation=NA_real_,condition_number=NA_real_,radial_relative_spread=NA_real_,rotatability_defect=NA_real_,rotatable_numeric=NA)
    if(rank==p) {
      V <- sv$v%*%diag(n/sv$d^2,nrow=p)%*%t(sv$v); C <- stats::cov2cor(V); vc <- C[upper.tri(C)]
      variance <- function(A) rowSums((A%*%V)*A)
      v <- variance(F); g <- max(variance(FG),variance(X)); r$D_loss <- exp(-mean(log(sv$d^2/n))); r$A_loss <- sum(diag(V)); r$E_loss <- n/min(sv$d)^2
      r$G_sample <- g; r$G_efficiency_upper_bound <- 100*p/g; r$I_loss <- sum(V*moment); r$ID_loss <- sum(V*md); r$N_mean_abs_correlation <- mean(abs(vc)); r$max_abs_correlation <- max(abs(vc)); r$condition_number <- max(sv$d)/min(sv$d)
      fds[[nm]] <- data.frame(design=nm,fraction=seq_len(samples)/samples,scaled_variance=sort(v))
      # VIF of each non-intercept column based on centered correlation matrix.
      XX <- X[,-1,drop=FALSE]; vif <- diag(V)[-1]*colSums(sweep(XX,2,colMeans(XX),"-")^2)/n
      term <- apply(P,1,function(a) if(!any(a!=0)) '(Intercept)' else paste(paste0(factors[a>0],ifelse(a[a>0]==2,'^2','')),collapse=':'))
      coeff[[nm]] <- list(variance=setNames(diag(V)/n,term),correlation=`dimnames<-`(C,list(term,term)),vif=setNames(vif,term[-1]))
      radial[[nm]] <- do.call(rbind,lapply(rad,function(t) {v0 <- variance(basis(t*dirs)); data.frame(design=nm,radius=t,min=min(v0),mean=mean(v0),max=max(v0),relative_spread=(max(v0)-min(v0))/mean(v0))}))
      r$radial_relative_spread <- max(radial[[nm]]$relative_spread)
      r$rotatability_defect <- .rf_rotatability_defect(V,P); r$rotatable_numeric <- r$rotatability_defect<=1e-8
    }
    rows[[nm]] <- r
  }
  list(summary=do.call(rbind,rows),fds=do.call(rbind,fds),coefficients=coeff,radial=do.call(rbind,radial),region=region,radius=radius,samples=samples,seed=seed,note='M=XtX/n, all losses smaller is better. D=det(M)^(-1/p), A=tr(M^-1), E=largest eigenvalue(M^-1), I=uniform mean scaled prediction variance, ID=uniform mean scaled variance of prediction difference to center. G sampled lower bound, efficiency upper bound, not exact. N is mean absolute coefficient correlation (explicit convention, not necessarily Aftab N). Radial spread is empirical; rotatability_defect compares polynomial coefficients with radial symmetry (relative tolerance 1e-8). Unblocked independent homoscedastic errors; pure error groups exact settings. Compare only same basis and region.')
}
