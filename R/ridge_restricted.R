# Stationary candidates on a unit sphere. All secular intervals are considered,
# not just the two exterior roots, since a box can remove the global sphere optimum.
.rf_sphere_candidates <- function(B,g,tol) {
  k <- length(g); out <- list()
  add <- function(u) {if(all(is.finite(u)) && abs(sum(u^2)-1)<=10*tol) out[[length(out)+1L]] <<- u/sqrt(sum(u^2))}
  if(k==1L) return(list(c(-1),c(1)))
  sc <- max(abs(c(B,g)))
  if(sc==0) return(lapply(seq_len(k),function(j) diag(k)[,j]))
  B <- B/sc; g <- g/sc
  e <- eigen(B,symmetric=TRUE); l <- e$values; V <- e$vectors
  a <- as.vector(crossprod(V,g))/2
  etol <- 64*.Machine$double.eps*max(1,max(abs(l)))
  # Collapse numerically repeated eigenvalues, retaining the full eigenspace.
  groups <- split(seq_len(k),cumsum(c(TRUE,abs(diff(l))>etol)))
  for(j in groups) l[j] <- mean(l[j])
  active <- abs(a)>etol; a[!active] <- 0
  poles <- sort(unique(l[active]))
  fun <- function(t) sum((a[active]/(t-l[active]))^2)-1
  der <- function(t) -2*sum(a[active]^2/(t-l[active])^3)
  roots <- numeric()
  root_between <- function(lo,hi) {
    if(lo>=hi) return(NULL)
    fl <- fun(lo); fh <- fun(hi)
    if(!is.finite(fl) || !is.finite(fh)) return(NULL)
    if(abs(fl)<=tol^2) roots <<- c(roots,lo)
    if(abs(fh)<=tol^2) roots <<- c(roots,hi)
    if(sign(fl)!=sign(fh)) roots <<- c(roots,stats::uniroot(fun,c(lo,hi),tol=4*.Machine$double.eps,maxiter=1000)$root)
  }
  if(length(poles)) {
    outer <- max(abs(l))+sqrt(sum(a^2))+1
    delta <- 8*.Machine$double.eps*pmax(1,abs(poles))
    root_between(-outer,poles[1]-delta[1])
    root_between(tail(poles,1)+tail(delta,1),outer)
    if(length(poles)>1L) for(j in seq_len(length(poles)-1L)) {
      lo <- poles[j]+delta[j]; hi <- poles[j+1L]-delta[j+1L]
      if(lo>=hi) next
      dl <- der(lo); dh <- der(hi)
      if(is.finite(dl) && is.finite(dh) && dl<0 && dh>0) {
        mid <- stats::uniroot(der,c(lo,hi),tol=4*.Machine$double.eps,maxiter=1000)$root
        if(abs(fun(mid))<=tol^2) roots <- c(roots,mid)
        root_between(lo,mid); root_between(mid,hi)
      } else root_between(lo,hi)
    }
  }
  for(t in roots) {
    w <- numeric(k); w[active] <- a[active]/(t-l[active])
    add(as.vector(V%*%w))
  }
  # Singular multiplier (hard case): zero projected linear term in eigenspace.
  # Its objective is constant over the remaining eigensphere. If it meets a
  # box face, that face is independently enumerated by the caller.
  for(j in groups) if(!any(active[j])) {
    other <- setdiff(seq_len(k),j); w <- numeric(k)
    w[other] <- a[other]/(l[j[1]]-l[other])
    rem <- 1-sum(w^2)
    if(rem >= -tol) for(h in j) for(s in c(-1,1)) {
      v <- w; v[h] <- s*sqrt(max(0,rem)); add(as.vector(V%*%v))
    }
  }
  out
}

.rf_ridge_candidates <- function(B,g,r,tol) {
  k <- length(g); rows <- list(); origins <- character()
  add <- function(z,source) {
    if(all(is.finite(z)) && max(abs(z))<=1+tol && abs(sqrt(sum(z^2))-r)<=tol) {
      rows[[length(rows)+1L]] <<- z; origins <<- c(origins,source)
    }
  }
  if(r==0) return(list(z=matrix(0,1,k),source="center"))
  faces <- as.matrix(expand.grid(rep(list(c(-1,0,1)),k)))
  for(i in seq_len(nrow(faces))) {
    z <- as.numeric(faces[i,]); free <- which(z==0); fixed <- which(z!=0)
    rr <- r^2-length(fixed)
    if(rr < -tol || rr > length(free)+tol) next
    if(!length(free) || rr<=0) {add(z,"face_point"); next}
    rad <- sqrt(rr); m <- length(free)
    gf <- g[free]+if(length(fixed)) 2*as.vector(B[free,fixed,drop=FALSE]%*%z[fixed]) else 0
    BF <- B[free,free,drop=FALSE]
    for(u in .rf_sphere_candidates(rad^2*BF,rad*gf,tol)) {z[free] <- rad*u; add(z,"stationary_face")}
    # Always retain deterministic feasible candidates, even in numerical hard cases.
    signs <- as.matrix(expand.grid(rep(list(c(-1,1)),m)))
    for(j in seq_len(nrow(signs))) {z[free] <- rad/sqrt(m)*signs[j,]; add(z,"feasible_seed")}
  }
  if(!length(rows)) .rf_stop("No numerically feasible ridge candidate.")
  list(z=do.call(rbind,rows),source=origins)
}

#' Ridge extrema on spheres clipped by the declared factor box
#' @param object Fully estimable Gaussian OLS polynomial with two or three factors.
#' @param radii Nonnegative radii in box-half-range standardized coordinates.
#' @param block_level Observed fixed block level when applicable.
#' @param tol Absolute numerical feasibility tolerance in standardized coordinates.
#' @return Minimum and maximum paths, candidate diagnostics and coordinate matrices.
#' @export
rsm_ridge_restricted <- function(object,radii=seq(0,1,by=.1),block_level=NULL,tol=1e-8) {
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<1e-12||tol>1e-4) .rf_stop("tol must be in [1e-12,1e-4].")
  a <- rsm_canonical_details(object,block_level=block_level); f <- object$factors; k <- length(f)
  if(!is.numeric(radii)||!length(radii)||any(!is.finite(radii)|radii<0|radii>sqrt(k))) .rf_stop("radii must lie in [0,sqrt(number of factors)].")
  B <- a$standardized_B; g <- a$standardized_gradient
  coding <- if(is.null(object$coding)) list(scale=setNames(rep(1,k),f)) else .rf_validate_coding(object$coding,f)
  original_half <- a$half_range_analysis*coding$scale
  candidates <- lapply(radii,function(r) {
    cs <- .rf_ridge_candidates(B,g,r,tol); z <- cs$z; colnames(z) <- f
    offset <- as.vector(z%*%g)+rowSums((z%*%B)*z)
    if(any(!is.finite(offset+a$intercept))) .rf_stop("Nonfinite ridge prediction.")
    # Compare centered objectives, avoiding loss of precision from a large intercept.
    list(z=z,source=cs$source,offset=offset,minimum=which.min(offset),maximum=which.max(offset))
  })
  path <- function(goal) {
    inds <- vapply(candidates,function(s) s[[goal]],integer(1))
    z <- do.call(rbind,lapply(seq_along(inds),function(i) candidates[[i]]$z[inds[i],,drop=FALSE]))
    x <- sweep(sweep(z,2,original_half,"*"),2,a$center_original,"+")
    analysis <- sweep(sweep(z,2,a$half_range_analysis,"*"),2,a$center_analysis,"+")
    if(any(!is.finite(c(x,analysis)))) .rf_stop("Nonfinite ridge coordinates.")
    tab <- data.frame(radius=radii,predicted=a$intercept+vapply(seq_along(inds),function(i) candidates[[i]]$offset[inds[i]],numeric(1)),radius_error=abs(sqrt(rowSums(z^2))-radii),box_violation=pmax(0,apply(abs(z),1,max)-1),boundary=apply(abs(z)>=1-tol,1,any),source=vapply(seq_along(inds),function(i) candidates[[i]]$source[inds[i]],character(1)),candidate_count=vapply(candidates,function(s)nrow(s$z),integer(1)))
    list(summary=tab,original=x,analysis=analysis,standardized=z)
  }
  list(minimum=path("minimum"),maximum=path("maximum"),block_level=block_level,tolerance=tol,
       status="numerical_candidate_search",note="Radius measured from box midpoint in half-range units. Faces and stationary secular roots enumerated numerically; near-degenerate roots can be missed. No certified global bound, convex-hull guarantee or confidence interval. Multiple extrema may share the same response.")
}
