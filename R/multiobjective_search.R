# Compute supporting half-spaces of a full-dimensional observed hull in 2D/3D.
# Cap 3D enumeration explicitly rather than silently approximating large designs.
.rf_hull_halfspaces <- function(X,tol) {
  X <- unique(as.matrix(X)); k <- ncol(X)
  if(nrow(X)<=k||qr(sweep(X,2,X[1,],"-"),tol=tol)$rank<k) return(NULL)
  if(k==3L&&nrow(X)>100L) .rf_stop("3D hull enumeration limited to 100 distinct settings per response; use region='box' to omit hull analysis.")
  if(k==2L) {
    ix <- grDevices::chull(X); pairs <- cbind(ix,c(ix[-1],ix[1]))
  } else pairs <- t(utils::combn(nrow(X),3L))
  A <- list(); b <- numeric()
  for(i in seq_len(nrow(pairs))) {
    p <- X[pairs[i,1],]; v <- X[pairs[i,2],]-p
    if(k==2L) n <- c(-v[2],v[1]) else {
      u <- X[pairs[i,3],]-p
      n <- c(v[2]*u[3]-v[3]*u[2],v[3]*u[1]-v[1]*u[3],v[1]*u[2]-v[2]*u[1])
    }
    len <- sqrt(sum(n^2)); if(len<=tol) next
    n <- n/len; h <- sum(n*p); delta <- as.vector(X%*%n)-h
    if(max(delta)<=tol) {} else if(min(delta)>=-tol) {n <- -n; h <- -h} else next
    # Outer supporting offset includes all observed points despite roundoff.
    A[[length(A)+1L]] <- n; b <- c(b,max(as.vector(X%*%n)))
  }
  if(!length(A)) return(NULL)
  H <- cbind(do.call(rbind,A),b)
  H <- H[!duplicated(round(H,digits=12)),,drop=FALSE]
  list(A=H[,seq_len(k),drop=FALSE],b=H[,k+1L])
}
.rf_nondominated <- function(U) {
  front <- integer()
  for(i in seq_len(nrow(U))) {
    if(length(front)) {
      d <- sweep(U[front,,drop=FALSE],2,U[i,],"-")
      if(any(rowSums(d>=0)==ncol(U)&rowSums(d>0)>0)) next
      front <- front[!(rowSums(d<=0)==ncol(U)&rowSums(d<0)>0)]
    }
    front <- c(front,i)
  }
  front
}

#' Compare multiobjective solutions on a shared experimental candidate set
#' @param object Result of rsm_fit_many().
#' @inheritParams rsm_multi_scores
#' @param grid_n Integer number of grid levels per factor (2 to 25).
#' @param candidates Optional additional factor settings in original units.
#' @param block_level Explicit common fixed block level when fitted.
#' @param region box omits hull analysis, flag_hull reports pooled observed hulls, hull restricts to their intersection.
#' @param linear Optional list A (factor-named columns in original units) and b, imposing A x <= b.
#' @param radius Optional radius about the common box center, in half-range units.
#' @param response_bounds Optional named list of two-element lower/upper response bounds (infinite endpoints allowed).
#' @param tol Geometric tolerance in standardized coordinates; response bounds are exact.
#' @return Shared candidate table, solutions by criterion, sampled Pareto front and feasibility diagnostics.
#' @export
rsm_multi_compare <- function(object,goals,limits,importance=NULL,grid_n=17L,candidates=NULL,block_level=NULL,
                              region=c("flag_hull","hull","box"),linear=NULL,radius=NULL,response_bounds=NULL,tol=1e-8) {
  region <- match.arg(region)
  if(!is.numeric(grid_n)||length(grid_n)!=1L||!is.finite(grid_n)||grid_n!=floor(grid_n)||grid_n<2||grid_n>25) .rf_stop("grid_n must be an integer from 2 to 25.")
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<1e-12||tol>1e-4) .rf_stop("Invalid tol.")
  cc <- rsm_multi_contract(object); if(!cc$ready) .rf_stop("Joint contract not ready: ",paste(cc$reasons,collapse="; "))
  f <- cc$factors; k <- length(f); rn <- cc$available
  if(!k%in%c(2L,3L)) .rf_stop("Only two or three factors supported.")
  if(!is.null(cc$block)) {
    if(length(block_level)!=1L||is.na(block_level)||!as.character(block_level)%in%cc$common_blocks) .rf_stop("Specify a common block_level.")
  } else if(!is.null(block_level)) .rf_stop("No fixed block fitted.")
  # Work in common analysis coordinates normalized by the common box.
  lo <- cc$model_common$lower; hi <- cc$model_common$upper
  mid <- lo/2+hi/2; half <- hi/2-lo/2
  if(any(!is.finite(c(mid,half)))||any(half<=0)) .rf_stop("Invalid common box.")
  norm <- function(X) sweep(sweep(as.matrix(X),2,mid,"-"),2,half,"/")
  obs <- lapply(rn,function(r) norm(object$fits[[r]]$data[f])); names(obs) <- rn
  Z <- as.matrix(expand.grid(rep(list(seq(-1,1,length.out=grid_n)),k))); colnames(Z) <- f
  Z <- rbind(Z,do.call(rbind,obs),matrix(0,1,k))
  if(!is.null(candidates)) {
    .rf_factor_contract(candidates,f)
    if(!is.null(attr(candidates,"rsmFlow_coding"))) .rf_stop("Additional candidates must be in original units without coding metadata.")
    X <- as.matrix(candidates[f]); if(any(!is.finite(X))) .rf_stop("Nonfinite additional candidates.")
    if(!is.null(cc$coding)) X <- sweep(sweep(X,2,cc$coding$center,"-"),2,cc$coding$scale,"/")
    Z <- rbind(Z,norm(X))
  }
  Z <- unique(Z); colnames(Z) <- f
  # Keep exact box feasibility by clipping only within tolerance.
  in_box <- apply(abs(Z)<=1+tol,1,all); Z <- Z[in_box,,drop=FALSE]; Z <- pmax(pmin(Z,1),-1); Z <- unique(Z)
  X <- sweep(sweep(Z,2,half,"*"),2,mid,"+")
  original <- if(is.null(cc$coding)) X else sweep(sweep(X,2,cc$coding$scale,"*"),2,cc$coding$center,"+")
  if(any(!is.finite(original))) .rf_stop("Nonfinite original coordinates.")
  hull <- matrix(NA,nrow(Z),length(rn),dimnames=list(NULL,rn))
  if(region!="box") for(j in seq_along(rn)) {
    H <- .rf_hull_halfspaces(obs[[j]],tol)
    if(is.null(H)) {if(region=="hull") .rf_stop("Observed hull is not full dimensional for ",rn[j]); next}
    hull[,j] <- TRUE
    for(i in seq_len(nrow(H$A))) hull[,j] <- hull[,j] & (as.vector(Z%*%H$A[i,])<=H$b[i]+tol)
  }
  inside <- apply(hull,1,function(x) if(any(!is.na(x)&!x)) FALSE else if(anyNA(x)) NA else TRUE)
  feasible <- rep(TRUE,nrow(Z)); if(region=="hull") feasible <- feasible & !is.na(inside)&inside
  if(!is.null(radius)) {
    if(!is.numeric(radius)||length(radius)!=1L||!is.finite(radius)||radius<0) .rf_stop("radius must be finite and nonnegative.")
    feasible <- feasible & sqrt(rowSums(Z^2))<=radius+tol
  }
  if(!is.null(linear)) {
    if(!is.list(linear)||is.null(linear$A)||is.null(linear$b)) .rf_stop("linear requires A and b.")
    A <- as.matrix(linear$A); b <- linear$b
    if(!is.numeric(A)||!nrow(A)||is.null(colnames(A))||anyDuplicated(colnames(A))||!setequal(colnames(A),f)||!is.numeric(b)||length(b)!=nrow(A)||any(!is.finite(c(A,b)))) .rf_stop("Invalid linear constraints.")
    # Exact comparison in original units; no scale-dependent relaxation.
    lhs <- original%*%t(A[,f,drop=FALSE]); if(any(!is.finite(lhs))) .rf_stop("Linear constraint overflow.")
    feasible <- feasible & rowSums(sweep(lhs,2,b,"<="))==nrow(A)
  }
  nd <- as.data.frame(X); names(nd) <- f
  if(!is.null(cc$block)) nd[[cc$block]] <- as.character(block_level)
  pr <- rsm_predict_many(object,nd,units="analysis",outside="flag")$predictions
  Y <- do.call(cbind,lapply(rn,function(r) pr$predicted[pr$response==r])); colnames(Y) <- rn
  if(!is.null(response_bounds)) {
    if(!is.list(response_bounds)||is.null(names(response_bounds))||anyNA(names(response_bounds))||anyDuplicated(names(response_bounds))||!all(names(response_bounds)%in%rn)) .rf_stop("response_bounds must be a named list keyed by response.")
    for(r in names(response_bounds)) {
      b <- response_bounds[[r]]
      if(!is.numeric(b)||length(b)!=2L||anyNA(b)||b[1]>b[2]) .rf_stop("Invalid response bounds for ",r)
      feasible <- feasible & Y[,r]>=b[1]&Y[,r]<=b[2]
    }
  }
  scores <- rsm_multi_scores(Y,goals,limits,importance)
  ids <- which(feasible); best <- setNames(integer(),character()); pareto <- integer()
  if(length(ids)) {
    s <- scores$scores[ids,,drop=FALSE]
    best <- setNames(ids[c(which.max(s$desirability),which.max(s$weighted),which.min(s$distance),which.min(s$quadratic_loss))],names(s))
    pareto <- ids[.rf_nondominated(scores$pareto_utility[ids,,drop=FALSE])]
  }
  tab <- data.frame(candidate=seq_len(nrow(Z)),feasible=feasible,inside_all_observed_hulls=inside,scores$scores)
  list(status=if(!length(ids)) "no_feasible_candidate_found" else if(max(scores$scores$desirability[ids])==0) "no_positive_desirability_found" else "sampled_solutions",
       candidates=tab,original=original,analysis=X,predictions=Y,individual=scores$individual,inside_hull_by_response=hull,
       solutions=data.frame(method=as.character(names(best)),candidate=unname(best)),pareto=pareto,block_level=block_level,region=region,
       note="Finite shared candidate search only; no global optimum or infeasibility certificate. Hulls pool fitted settings across blocks, not local support or a block-specific hull. Pareto uses raw max/min responses and negative normalized deviations for target/interval; zero-importance responses excluded from dominance but not explicit constraints.")
}
