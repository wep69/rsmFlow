#' Evaluate common multiresponse decision criteria
#' @param predictions Numeric matrix or data frame with one named column per response.
#' @param goals Named character vector of max, min, target or interval goals.
#' @param limits Named list of low, high, optional target and optional shape per response.
#' @param importance Named nonnegative response importance; NULL gives equal weights.
#' @return Individual desirabilities, normalized deviations, all scores (smaller loss and distance are better), and normalized importance.
#' @export
rsm_multi_scores <- function(predictions,goals,limits,importance=NULL) {
  Y <- as.matrix(predictions); rn <- colnames(Y)
  if(!is.numeric(Y)||!nrow(Y)||ncol(Y)<2L||is.null(rn)||anyNA(rn)||any(!nzchar(rn))||anyDuplicated(rn)||any(!is.finite(Y))) .rf_stop("Require finite numeric predictions with unique named response columns.")
  named <- function(x) !is.null(names(x))&&!anyNA(names(x))&&!anyDuplicated(names(x))&&setequal(names(x),rn)
  if(!is.character(goals)||!named(goals)||anyNA(goals)||any(!goals%in%c("max","min","target","interval"))) .rf_stop("goals must be named by response and specify max, min, target or interval.")
  if(!is.list(limits)||!named(limits)) .rf_stop("limits must be named by response.")
  if(is.null(importance)) importance <- setNames(rep(1,length(rn)),rn)
  if(!is.numeric(importance)||!named(importance)||any(!is.finite(importance)|importance<0)||!any(importance>0)) .rf_stop("importance must be named, nonnegative, finite, with positive total.")
  w <- importance[rn]/max(importance); w <- w/sum(w); active <- w>0
  D <- Q <- U <- matrix(0,nrow(Y),ncol(Y),dimnames=dimnames(Y))
  for(j in seq_along(rn)) {
    r <- rn[j]; lim <- limits[[r]]; goal <- goals[[r]]; y <- Y[,j]
    if(!is.list(lim)||is.null(lim$low)||is.null(lim$high)) .rf_stop("Missing limits for ",r)
    lo <- lim$low; hi <- lim$high; tar <- lim$target; shape <- lim$shape %||% 1
    if(!is.numeric(lo)||!is.numeric(hi)||length(lo)!=1L||length(hi)!=1L||!is.finite(hi-lo)||hi<=lo) .rf_stop("Invalid limits for ",r)
    if(!is.numeric(shape)) .rf_stop("shape must be numeric.")
    if(goal=="target"&&(!is.numeric(tar)||length(tar)!=1L||!is.finite(tar)||tar<=lo||tar>=hi)) .rf_stop("Invalid target for ",r)
    D[,j] <- rsm_desirability(y,goal,lo,hi,tar,shape)
    Q[,j] <- switch(goal,max=pmax(0,(hi-y)/(hi-lo)),min=pmax(0,(y-lo)/(hi-lo)),
      target=ifelse(y<=tar,(tar-y)/(tar-lo),(y-tar)/(hi-tar)),interval=pmax(0,lo-y,y-hi)/(hi-lo))
    # Pareto objectives preserve improvements beyond desirability saturation for max/min.
    U[,j] <- switch(goal,max=y,min=-y,target=-Q[,j],interval=-Q[,j])
  }
  if(any(!is.finite(Q))) .rf_stop("Nonfinite normalized deviation; inspect response scale and limits.")
  da <- D[,active,drop=FALSE]; qa <- Q[,active,drop=FALSE]; wa <- w[active]
  glob <- apply(da,1,function(d) if(any(d==0)) 0 else exp(sum(wa*log(d))))
  loss <- as.vector((qa^2)%*%wa)
  if(any(!is.finite(loss))) .rf_stop("Quadratic loss overflow.")
  # Distance to ideal on clipped utility scale, distinct from unbounded quadratic loss.
  distance <- sqrt(as.vector((pmin(qa,1)^2)%*%wa))
  list(individual=D,deviation=Q,pareto_utility=U[,active,drop=FALSE],importance=w,
       scores=data.frame(desirability=glob,weighted=as.vector(da%*%wa),distance=distance,quadratic_loss=loss))
}
