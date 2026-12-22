# Enumerate stationary points of each face of a standardized box. Singular
# affine stationary sets either have a feasible representative or meet a face.
.rf_efficiency_box <- function(B,g,tol) {
  k <- length(g); sc <- max(abs(c(B,g))); rows <- list()
  if(!is.finite(sc)) .rf_stop("Nonfinite economic geometry.")
  if(sc>0) {B <- B/sc; g <- g/sc}
  faces <- as.matrix(expand.grid(rep(list(c(-1,0,1)),k)))
  for(i in seq_len(nrow(faces))) {
    z <- as.numeric(faces[i,]); free <- which(z==0); fixed <- which(z!=0)
    if(length(free)) {
      rhs <- g[free]+if(length(fixed)) 2*as.vector(B[free,fixed,drop=FALSE]%*%z[fixed]) else 0
      e <- eigen(2*B[free,free,drop=FALSE],symmetric=TRUE)
      nz <- abs(e$values)>64*.Machine$double.eps*max(abs(e$values),.Machine$double.xmin)
      h <- as.vector(crossprod(e$vectors,rhs)); w <- numeric(length(free))
      if(any(abs(h[!nz])>tol)) next
      w[nz] <- -h[nz]/e$values[nz]; v <- as.vector(e$vectors%*%w)
      if(any(!is.finite(v))||any(abs(v)>1+tol)) next
      z[free] <- pmax(-1,pmin(1,v))
    }
    rows[[length(rows)+1L]] <- z
  }
  do.call(rbind,rows)
}
.rf_economic_named <- function(x,f,label,nonnegative=FALSE) {
  if(!is.numeric(x)||length(x)!=length(f)||is.null(names(x))||anyDuplicated(names(x))||!setequal(names(x),f)||any(!is.finite(x))||(nonnegative&&any(x<0))) .rf_stop(label," must contain one finite ",if(nonnegative) "nonnegative " else "","named value per factor.")
  x[f]
}

#' Technical and economic extrema in original factor units
#' @param object Fully estimable Gaussian OLS polynomial fit with two or three factors.
#' @param response_price Positive output price per response unit; NULL for technical extrema only.
#' @param factor_cost Named nonnegative marginal costs per original factor unit.
#' @param fixed_cost Constant cost (nonnegative).
#' @param baseline Named cost reference in original units; defaults to lower bounds.
#' @param block_level Observed fixed block level if applicable.
#' @param tol Numerical feasibility and near-tie tolerance.
#' @return Technical and optional economic extrema, candidates, original-unit price ratios and reference baseline.
#' @export
rsm_efficiency_extrema <- function(object,response_price=NULL,factor_cost=NULL,fixed_cost=0,baseline=NULL,block_level=NULL,tol=1e-8) {
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<1e-12||tol>1e-4) .rf_stop("tol must be in [1e-12,1e-4].")
  a <- rsm_canonical_details(object,block_level=block_level); f <- object$factors; k <- length(f)
  B <- a$standardized_B; g <- a$standardized_gradient
  coding <- if(is.null(object$coding)) list(scale=setNames(rep(1,k),f)) else .rf_validate_coding(object$coding,f)
  half <- a$half_range_analysis*coding$scale; mid <- a$center_original
  if(any(!is.finite(c(half,mid-half,mid+half)))||any(half<=0)) .rf_stop("Invalid original-unit region.")
  economic <- !is.null(response_price)
  if(!is.numeric(fixed_cost)||length(fixed_cost)!=1L||!is.finite(fixed_cost)||fixed_cost<0) .rf_stop("fixed_cost must be finite and nonnegative.")
  if(!economic && (!is.null(factor_cost)||!is.null(baseline)||fixed_cost!=0)) .rf_stop("Economic costs require response_price.")
  if(economic) {
    if(!is.numeric(response_price)||length(response_price)!=1L||!is.finite(response_price)||response_price<=0) .rf_stop("response_price must be finite and positive.")
    cst <- .rf_economic_named(factor_cost,f,"factor_cost",TRUE)
    base <- if(is.null(baseline)) setNames(mid-half,f) else .rf_economic_named(baseline,f,"baseline")
    if(any(base>mid-half+tol*half)) .rf_warn("Baseline exceeds at least one lower bound; incremental costs may be negative.")
    ratio <- cst/response_price; ge <- g-ratio*half
    if(any(!is.finite(c(ratio,ge)))) .rf_stop("Nonfinite price ratio or standardized costs.")
  }
  evaluate <- function(z,criterion) {
    colnames(z) <- f
    x <- sweep(sweep(z,2,half,"*"),2,mid,"+")
    analysis <- sweep(sweep(z,2,a$half_range_analysis,"*"),2,a$center_analysis,"+")
    offset <- as.vector(z%*%g)+rowSums((z%*%B)*z); y <- a$intercept+offset
    metric <- if(criterion=="technical") offset else offset-as.vector(z%*%(ratio*half))
    if(any(!is.finite(c(x,analysis,y,metric)))) .rf_stop("Nonfinite candidate objective or coordinates.")
    detail <- data.frame(predicted=y,boundary=apply(abs(z)>=1-tol,1,any))
    if(economic) {
      detail$revenue <- response_price*y
      detail$variable_cost <- as.vector(sweep(x,2,base,"-")%*%cst)
      detail$fixed_cost <- fixed_cost
      detail$profit <- detail$revenue-detail$variable_cost-fixed_cost
      if(any(!is.finite(as.matrix(detail)))) .rf_stop("Nonfinite revenue or cost.")
    }
    point <- function(i) {
      near <- abs(metric-metric[i])<=tol*max(abs(metric),.Machine$double.xmin)
      # Deduplicate repeated face candidates in standardized coordinates.
      tied <- z[near,,drop=FALSE]; tied <- unique(round(tied,digits=max(0,ceiling(-log10(tol)))))
      list(solution_original=setNames(x[i,],f),solution_analysis=setNames(analysis[i,],f),standardized=setNames(z[i,],f),predicted=y[i],boundary=detail$boundary[i],near_tied_candidates=nrow(tied),
           revenue=if(economic) detail$revenue[i] else NULL,variable_cost=if(economic) detail$variable_cost[i] else NULL,fixed_cost=if(economic) fixed_cost else NULL,profit=if(economic) detail$profit[i] else NULL)
    }
    list(minimum=point(which.min(metric)),maximum=point(which.max(metric)),candidates=list(original=x,analysis=analysis,standardized=z,values=detail))
  }
  technical <- evaluate(.rf_efficiency_box(B,g,tol),"technical")
  econ <- if(economic) evaluate(.rf_efficiency_box(B,ge,tol),"economic") else NULL
  list(technical=technical,economic=econ,price_ratio=if(economic) ratio else NULL,baseline=if(economic) base else NULL,block_level=block_level,
       note="Technical efficiency here means fitted response extrema, not output/input ratios or DEA. Profit is output price times response minus incremental linear cost relative to baseline and fixed cost. Original means input units when no coding metadata are available. Box face enumeration is numerical, not a convex-hull check or a certified global bound. Near ties do not prove uniqueness. No uncertainty intervals.")
}

#' Paired economic price scenarios for a fitted response surface
#' @inheritParams rsm_efficiency_extrema
#' @param response_prices Positive vector of output prices.
#' @param factor_cost Named cost vector or numeric matrix/data frame with one row per scenario and columns named by factor.
#' @return Scenario table, original-coordinate matrices and price ratios, with detailed extrema per scenario.
#' @export
rsm_economic_sensitivity <- function(object,response_prices,factor_cost,fixed_cost=0,baseline=NULL,block_level=NULL,tol=1e-8) {
  f <- object$factors
  if(!is.numeric(response_prices)||!length(response_prices)||any(!is.finite(response_prices)|response_prices<=0)) .rf_stop("response_prices must be finite and positive.")
  if(is.matrix(factor_cost)||is.data.frame(factor_cost)) {
    costs <- as.matrix(factor_cost)
    if(!is.numeric(costs)||!nrow(costs)||is.null(colnames(costs))||anyDuplicated(colnames(costs))||!setequal(colnames(costs),f)||any(!is.finite(costs)|costs<0)) .rf_stop("Cost matrix requires finite nonnegative columns named by factor.")
    costs <- costs[,f,drop=FALSE]
  } else costs <- matrix(.rf_economic_named(factor_cost,f,"factor_cost",TRUE),nrow=1L,dimnames=list(NULL,f))
  n <- max(length(response_prices),nrow(costs))
  if(!length(response_prices)%in%c(1L,n)||!nrow(costs)%in%c(1L,n)) .rf_stop("Supply one price/cost row or matching scenario lengths; no implicit recycling.")
  prices <- rep(response_prices,length.out=n); costs <- costs[rep(seq_len(nrow(costs)),length.out=n),,drop=FALSE]
  runs <- lapply(seq_len(n),function(i) rsm_efficiency_extrema(object,prices[i],setNames(costs[i,],f),fixed_cost,baseline,block_level,tol))
  tab <- do.call(rbind,lapply(seq_len(n),function(i) {
    a <- runs[[i]]; e <- a$economic; t <- a$technical$maximum
    data.frame(scenario=i,response_price=prices[i],minimum_profit=e$minimum$profit,maximum_profit=e$maximum$profit,
      response_at_max_profit=e$maximum$predicted,technical_max_response=t$predicted,profit_at_technical_max=t$profit,
      gain_vs_technical=e$maximum$profit-t$profit,boundary=e$maximum$boundary,near_tied_candidates=e$maximum$near_tied_candidates)
  }))
  coordinates <- function(goal) do.call(rbind,lapply(runs,function(a) a$economic[[goal]]$solution_original))
  list(summary=tab,maximum_original=coordinates("maximum"),minimum_original=coordinates("minimum"),factor_cost=costs,price_ratio=do.call(rbind,lapply(runs,`[[`,"price_ratio")),scenarios=runs,
       note="Scenarios are paired; form a Cartesian product explicitly if required. Prices and costs are fixed assumptions, not probability distributions; no bootstrap intervals.")
}
