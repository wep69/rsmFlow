#' Multistart continuous multiresponse optimization
#' @param object Result of rsm_fit_many().
#' @inheritParams rsm_multi_compare
#' @param starts Number of candidate starting points per criterion.
#' @param maxeval Maximum objective evaluations per solver call.
#' @return Sampled search, best feasible solutions, solver log and scope notes.
#' @export
rsm_multi_continuous <- function(object,goals,limits,importance=NULL,grid_n=9L,candidates=NULL,block_level=NULL,
                                  region=c("flag_hull","hull","box"),linear=NULL,radius=NULL,response_bounds=NULL,tol=1e-8,
                                  starts=6L,maxeval=500L) {
  region <- match.arg(region)
  if(!requireNamespace("nloptr",quietly=TRUE)) .rf_stop("Install optional package nloptr for continuous optimization.")
  for(v in list(starts,maxeval)) if(!is.numeric(v)||length(v)!=1L||!is.finite(v)||v<1||v!=floor(v)||v>.Machine$integer.max) .rf_stop("starts and maxeval must be positive integers.")
  grid <- rsm_multi_compare(object,goals,limits,importance,grid_n,candidates,block_level,region,linear,radius,response_bounds,tol)
  cc <- rsm_multi_contract(object); f <- cc$factors; rn <- cc$available; k <- length(f)
  lo <- cc$model_common$lower; hi <- cc$model_common$upper; mid <- lo/2+hi/2; half <- hi/2-lo/2
  Z <- sweep(sweep(grid$analysis,2,mid,"-"),2,half,"/"); Z <- pmax(pmin(Z,1),-1)
  H <- if(region=="box") rep(list(NULL),length(rn)) else lapply(rn,function(r) .rf_hull_halfspaces(sweep(sweep(as.matrix(object$fits[[r]]$data[f]),2,mid,"-"),2,half,"/"),tol))
  geom <- lapply(object$fits[rn],rsm_canonical_details,block_level=block_level)
  evaluate <- function(z) {
    x <- setNames(mid+half*z,f); original <- if(is.null(cc$coding)) x else x*cc$coding$scale+cc$coding$center
    y <- vapply(geom,function(a) {w <- (x-a$center_analysis)/a$half_range_analysis; a$intercept+sum(a$standardized_gradient*w)+sum(w*as.vector(a$standardized_B%*%w))},numeric(1))
    # Independently recheck actual model predictions when retaining a solution.
    h <- vapply(H,function(a) if(is.null(a)) NA else all(as.vector(a$A%*%z)<=a$b+tol),logical(1))
    con <- c(abs(z)-1)
    if(region=="hull") for(a in H) con <- c(con,as.vector(a$A%*%z)-a$b-tol)
    if(!is.null(radius)) con <- c(con,sqrt(sum(z^2))-radius-tol)
    if(!is.null(linear)) con <- c(con,(as.vector(as.matrix(linear$A)[,f,drop=FALSE]%*%original)-linear$b)/pmax(1,abs(linear$b)))
    if(!is.null(response_bounds)) for(r in names(response_bounds)) {
      b <- response_bounds[[r]]; if(is.finite(b[1])) con <- c(con,(b[1]-y[r])/max(1,abs(b[1])))
      if(is.finite(b[2])) con <- c(con,(y[r]-b[2])/max(1,abs(b[2])))
    }
    s <- rsm_multi_scores(matrix(y,1,dimnames=list(NULL,rn)),goals,limits,importance)$scores
    list(x=x,original=original,y=y,s=unlist(s,use.names=TRUE),g=con,h=h)
  }
  exact <- function(z) {
    a <- evaluate(z)
    nd <- as.data.frame(as.list(a$x)); if(!is.null(cc$block)) nd[[cc$block]] <- as.character(block_level)
    a$y <- vapply(object$fits[rn],function(m) as.numeric(stats::predict(m$model,newdata=nd)),numeric(1))
    a$s <- unlist(rsm_multi_scores(matrix(a$y,1,dimnames=list(NULL,rn)),goals,limits,importance)$scores,use.names=TRUE)
    ok <- all(abs(z)<=1) && (region!="hull"||all(a$h)) && (is.null(radius)||sqrt(sum(z^2))<=radius+tol)
    if(!is.null(linear)) ok <- ok && all(as.vector(as.matrix(linear$A)[,f,drop=FALSE]%*%a$original)<=linear$b)
    if(!is.null(response_bounds)) for(r in names(response_bounds)) ok <- ok && a$y[r]>=response_bounds[[r]][1] && a$y[r]<=response_bounds[[r]][2]
    a$feasible <- ok; a
  }
  methods <- names(grid$candidates)[-(1:3)]; direction <- c(desirability=-1,weighted=-1,distance=1,quadratic_loss=1)
  logs <- list(); best <- list(); rows <- list()
  # Rank feasible seeds by the criterion; also allow infeasible seeds for narrow regions.
  for(m in methods) {
    sgn <- direction[[m]]; vals <- grid$candidates[[m]]*sgn
    idx <- order(!grid$candidates$feasible,vals,seq_along(vals)); idx <- head(idx,starts)
    winner <- NULL; consider <- function(z,source) {
      a <- tryCatch(exact(pmax(-1,pmin(1,z))),error=function(e) NULL)
      if(!is.null(a)&&isTRUE(a$feasible)&&(is.null(winner)||sgn*a$s[m]<sgn*winner$s[m])) {a$source <- source; winner <<- a}
      !is.null(a)&&isTRUE(a$feasible)
    }
    gi <- grid$solutions$candidate[grid$solutions$method==m]
    if(length(gi)) {
      j <- gi[1]; winner <- list(x=setNames(grid$analysis[j,],f),original=setNames(grid$original[j,],f),
        y=setNames(grid$predictions[j,],rn),s=unlist(grid$candidates[j,methods,drop=FALSE]),
        h=grid$inside_hull_by_response[j,],feasible=TRUE,source="grid")
    }
    for(j in idx) {
      consider(Z[j,],"grid")
      ans <- tryCatch(nloptr::nloptr(x0=Z[j,],eval_f=function(z) sgn*evaluate(z)$s[m],lb=rep(-1,k),ub=rep(1,k),
        eval_g_ineq=function(z) evaluate(z)$g,opts=list(algorithm="NLOPT_LN_COBYLA",xtol_rel=tol,maxeval=as.integer(maxeval),print_level=0L)),error=function(e)e)
      if(inherits(ans,"error")) logs[[length(logs)+1L]] <- data.frame(method=m,start=j,status=NA_integer_,message=conditionMessage(ans),feasible=FALSE) else {
        ok <- length(ans$solution)==k && all(is.finite(ans$solution)) && all(abs(ans$solution)<=1+tol) && consider(ans$solution,"continuous")
        logs[[length(logs)+1L]] <- data.frame(method=m,start=j,status=ans$status,message=ans$message,feasible=ok)
      }
    }
    if(!is.null(winner)) {
      best[[m]] <- winner
      rows[[length(rows)+1L]] <- data.frame(method=m,score=unname(winner$s[m]),source=winner$source,inside_all_hulls=if(any(!is.na(winner$h)&!winner$h)) FALSE else if(anyNA(winner$h)) NA else TRUE)
    }
  }
  list(status=if(length(best)) "feasible_candidates_found" else "no_feasible_candidate_found",solutions=if(length(rows)) do.call(rbind,rows) else data.frame(method=character(),score=numeric(),source=character(),inside_all_hulls=logical()),best=best,solver_log=do.call(rbind,logs),grid=grid,
       note="Multistart local COBYLA, not a global certificate. Solver termination codes are reported separately from feasibility. Original linear and response limits are rechecked exactly; hull/radius use tol. Pareto front remains sampled. Zero desirability may indicate no positive compromise found, not proof of impossibility.")
}

#' Compare multiresponse decision scenarios
#' @param object Result of rsm_fit_many().
#' @param scenarios Named list of argument lists for rsm_multi_compare or rsm_multi_continuous.
#' @param continuous Use optional continuous multistart refinement.
#' @return Per-scenario results, errors and criterion values (not directly comparable across changed scales).
#' @export
rsm_multi_sensitivity <- function(object,scenarios,continuous=FALSE) {
  if(!is.list(scenarios)||!length(scenarios)||is.null(names(scenarios))||anyNA(names(scenarios))||any(!nzchar(names(scenarios)))||anyDuplicated(names(scenarios))) .rf_stop("scenarios must be a uniquely named list.")
  if(!is.logical(continuous)||length(continuous)!=1L||is.na(continuous)) .rf_stop("continuous must be TRUE or FALSE.")
  fn <- if(continuous) rsm_multi_continuous else rsm_multi_compare
  out <- lapply(scenarios,function(a) tryCatch({if(!is.list(a)||is.null(names(a))||anyNA(names(a))||anyDuplicated(names(a))||"object"%in%names(a)) .rf_stop("Use named scenario arguments without object."); do.call(fn,c(list(object=object),a))},error=function(e)e))
  status <- vapply(out,function(a) if(inherits(a,"error")) conditionMessage(a) else a$status,character(1))
  list(results=out,status=data.frame(scenario=names(out),status=unname(status)),note="Compare coordinates and predicted responses; scalar scores can have different meanings when limits, goals or importance change.")
}
