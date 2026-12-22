#' Loss of experimental runs in unblocked quadratic designs
#' @param design Coded design data frame.
#' @param factors Two to four factor names.
#' @param region Unit cube or sphere.
#' @param radius Sphere radius.
#' @param losses Number of deleted runs (one or two).
#' @param max_scenarios Maximum scenarios; if exceeded, sample without replacement.
#' @param seed Seed for sampling scenarios; caller RNG restored.
#' @return Scenario-level variance inflation, relative information and estimability; summary.
#' @export
rsm_design_run_loss <- function(design,factors,region=c('cube','sphere'),radius=sqrt(length(factors)),losses=1L,max_scenarios=2000L,seed=123L) {
  region <- match.arg(region); g <- .rf_design_region(factors,region,radius); Z <- .rf_design_coordinates(design,factors,g); n <- nrow(Z)
  .rf_design_count(max_scenarios,'max_scenarios',1L)
  if(!is.numeric(losses)||length(losses)!=1L||!is.finite(losses)||!losses%in%1:2||n<=losses||n>500L) .rf_stop('Require one or two losses and at most 500 runs.')
  X <- .rf_design_basis(Z,g$P); base <- .rf_design_cov(X); p <- ncol(X); M <- .rf_design_moments_matrix(g)
  if(is.null(base$V)) .rf_stop('Original design is rank deficient.')
  A0 <- sum(diag(base$V)); I0 <- sum(base$V*M)
  ids <- utils::combn(n,losses); total <- ncol(ids); restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  if(total>max_scenarios) ids <- ids[,sort(sample.int(total,max_scenarios)),drop=FALSE]
  rows <- lapply(seq_len(ncol(ids)),function(j) {
    gone <- ids[,j]; rem <- setdiff(seq_len(n),gone); cur <- .rf_design_cov(X[rem,,drop=FALSE]); u <- nrow(unique(Z[rem,,drop=FALSE])); ok <- !is.null(cur$V)
    data.frame(deleted=paste(gone,collapse=','),rank=cur$rank,estimable=ok,df_pure_error=length(rem)-u,df_lack_of_fit=u-cur$rank,D_efficiency=if(ok) exp((cur$logdet-base$logdet)/p) else 0,A_inflation=if(ok) sum(diag(cur$V))/A0 else Inf,I_inflation=if(ok) sum(cur$V*M)/I0 else Inf)
  }); tab <- do.call(rbind,rows)
  list(scenarios=tab,summary=data.frame(runs=n,losses=losses,total_scenarios=total,evaluated=nrow(tab),exhaustive=nrow(tab)==total,rank_failure_fraction=mean(!tab$estimable),worst_D_efficiency=min(tab$D_efficiency),worst_A_inflation=max(tab$A_inflation),worst_I_inflation=max(tab$I_inflation)),note='Absolute information loss without renormalizing remaining run count; singular cases count as zero D efficiency and infinite A/I inflation. Worst values apply to evaluated scenarios only.')
}

#' Finite-candidate D or I optimal design by coordinate exchange
#' @param candidates Coded candidate data frame, duplicate settings removed.
#' @param factors Two to four factor names.
#' @param runs Number of experimental runs (replication permitted).
#' @param criterion D or I.
#' @param region Unit cube or sphere.
#' @param radius Sphere radius.
#' @param starts Number of initial designs.
#' @param max_iter Maximum exchange sweeps per start.
#' @param seed Reproducible seed.
#' @param tol Relative objective improvement tolerance.
#' @return Design, objective history and convergence diagnostics; no global certificate.
#' @export
rsm_design_exchange <- function(candidates,factors,runs,criterion=c('D','I'),region=c('cube','sphere'),radius=sqrt(length(factors)),starts=3L,max_iter=10L,seed=123L,tol=1e-8) {
  criterion <- match.arg(criterion); region <- match.arg(region); g <- .rf_design_region(factors,region,radius)
  Z <- unique(.rf_design_coordinates(candidates,factors,g)); F <- .rf_design_basis(Z,g$P); p <- ncol(F); m <- nrow(F)
  .rf_design_count(runs,'runs',p); .rf_design_count(starts,'starts',1L); .rf_design_count(max_iter,'max_iter',1L)
  if(runs>200L||m>1000L||starts*max_iter*runs*m>2e6) .rf_stop('Exchange search exceeds computational budget; reduce candidates, runs, starts or sweeps.')
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<=0) .rf_stop('tol must be positive.')
  if(is.null(.rf_design_cov(F)$V)) .rf_stop('Candidate matrix cannot estimate a full quadratic model.')
  M <- .rf_design_moments_matrix(g); restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  objective <- function(ids) {a <- .rf_design_cov(F[ids,,drop=FALSE]); if(is.null(a$V)) Inf else if(criterion=='D') exp(-a$logdet/p) else sum(a$V*M)}
  results <- vector('list',starts); histories <- list(); best <- Inf; best_ids <- NULL; best_start <- NA_integer_
  for(s in seq_len(starts)) {
    perm <- sample.int(m); piv <- perm[qr(t(F[perm,,drop=FALSE]),LAPACK=TRUE)$pivot[seq_len(p)]]
    ids <- c(piv,if(runs>p) sample.int(m,runs-p,replace=TRUE) else integer()); val <- objective(ids)
    if(!is.finite(val)) .rf_stop('Rank-revealing initial design failed.')
    initial <- val; histories[[s]] <- data.frame(start=s,sweep=0L,objective=val); converged <- FALSE
    for(iter in seq_len(max_iter)) {
      changed <- FALSE
      for(i in sample.int(runs)) {
        v <- vapply(seq_len(m),function(j) {trial <- ids; trial[i] <- j; objective(trial)},numeric(1)); j <- which.min(v)
        if(v[j]<val-tol*max(abs(val),.Machine$double.xmin)) {ids[i] <- j; val <- v[j]; changed <- TRUE}
      }
      histories[[s]] <- rbind(histories[[s]],data.frame(start=s,sweep=iter,objective=val))
      if(!changed) {converged <- TRUE; break}
    }
    results[[s]] <- data.frame(start=s,initial=initial,final=val,sweeps=iter,converged=converged)
    if(val<best) {best <- val; best_ids <- ids; best_start <- s}
  }
  design <- .rf_design_finish(Z[best_ids,,drop=FALSE],rep('exchange',runs),factors,FALSE,seed,paste0(criterion,'_exchange'))
  list(design=design,criterion=criterion,objective=best,best_start=best_start,starts=do.call(rbind,results),history=do.call(rbind,histories),candidate_indices=best_ids,candidates=`colnames<-`(Z,factors),note='Finite candidate point exchange, local search with replacement. D=det(XtX)^(-1/p), I=uniform mean unscaled prediction variance. No block allocation, fixed center quota or global certificate; audit pure error and lack of fit separately.')
}
