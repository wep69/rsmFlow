.rf_reg_inputs <- function(data,factors,response=NULL) {
  if(!is.data.frame(data)||nrow(data)<1L||!is.character(factors)||length(factors)<2L||length(factors)>4L||anyNA(factors)||anyDuplicated(factors)||!all(factors%in%names(data))) .rf_stop('Require two to four distinct numeric factors.')
  if(!is.null(response)&&(!is.character(response)||length(response)!=1L||is.na(response)||response%in%factors||!response%in%names(data))) .rf_stop('Invalid response column.')
  cols <- c(factors,response)
  if(!all(vapply(data[cols],is.numeric,logical(1)))||any(!is.finite(as.matrix(data[cols])))) .rf_stop('All requested columns must contain finite numeric values.')
  as.matrix(data[factors])
}
.rf_reg_scale <- function(X) {
  center <- colMeans(X); scale <- apply(X,2,stats::sd)
  scale[!is.finite(scale)|scale==0] <- 1
  list(x=sweep(sweep(X,2,center,'-'),2,scale,'/'),center=center,scale=scale)
}
.rf_reg_features <- function(X) {
  k <- ncol(X); pairs <- utils::combn(k,2L)
  cross <- matrix(vapply(seq_len(ncol(pairs)),function(i) X[,pairs[1,i]]*X[,pairs[2,i]],numeric(nrow(X))),nrow=nrow(X),ncol=ncol(pairs))
  cbind(X,X^2,cross)
}
.rf_reg_soft <- function(x,t) sign(x)*pmax(abs(x)-t,0)
.rf_reg_prox <- function(par,loss,lambda,penalty,maxit,tol) {
  obj <- function(p,v) v+lambda*sum(abs(p[penalty]))
  old <- loss(par); val <- obj(par,old$value); step <- 1; status <- 'iteration_limit'; mapping <- Inf
  if(!is.finite(val)||any(!is.finite(old$gradient))) .rf_stop('Nonfinite initial objective.')
  for(i in seq_len(maxit)) {
    accepted <- FALSE
    for(bt in seq_len(45L)) {
      candidate <- par-step*old$gradient
      candidate[penalty] <- .rf_reg_soft(candidate[penalty],step*lambda)
      dx <- candidate-par; new <- loss(candidate); nv <- obj(candidate,new$value)
      bound <- old$value+sum(old$gradient*dx)+sum(dx^2)/(2*step)
      if(is.finite(nv)&&all(is.finite(new$gradient))&&new$value<=bound+1e-13*max(1,abs(old$value))&&nv<=val+1e-13*max(1,abs(val))) {accepted <- TRUE; break}
      step <- step/2
    }
    if(!accepted) {status <- 'line_search_failed'; break}
    mapping <- sqrt(sum(dx^2))/step; par <- candidate; old <- new; val <- nv
    if(mapping <= tol*(1+sqrt(sum(par^2)))) {status <- 'stationary_tolerance'; break}
    step <- min(1,step*1.2)
  }
  list(par=par,objective=val,iterations=as.integer(i),status=status,mapping=mapping)
}
.rf_reg_nn <- function(X,par,h,y=NULL) {
  k <- ncol(X); a <- k*h; W <- matrix(par[seq_len(a)],k,h)
  b <- par[a+seq_len(h)]; v <- par[a+h+seq_len(h)]; c0 <- par[a+2L*h+1L]
  Z <- sweep(X%*%W,2,b,'+'); H <- pmax(Z,0); pred <- as.numeric(H%*%v+c0)
  if(is.null(y)) return(pred)
  e <- pred-y; n <- length(y); d <- (Z>0)*tcrossprod(e,v)/n
  list(value=sum(e^2)/(2*n),gradient=c(as.numeric(crossprod(X,d)),colSums(d),as.numeric(crossprod(H,e)/n),mean(e)))
}

#' Regularized predictive response-surface metamodels
#' @param data Complete finite training data; no automatic deletion.
#' @param response Numeric response column.
#' @param factors Two to four numeric factor columns.
#' @param method Quadratic OLS, ridge or LASSO polynomial, or ReLU neural network with L1 weight penalty.
#' @param lambda Positive regularization strength for penalized methods, zero for OLS.
#' @param hidden Number of hidden neurons (1 to 10).
#' @param starts Number of deterministic-seeded neural initializations.
#' @param maxit,tol Maximum proximal iterations and mapping tolerance.
#' @param seed Seed; caller RNG restored.
#' @return Predictive model list with training-only scaling, coefficients and optimization diagnostics.
#' @export
rsm_regularized_fit <- function(data,response,factors,method=c('ols','ridge','lasso','ann_l1'),lambda=NULL,hidden=3L,starts=3L,maxit=500L,tol=1e-5,seed=123L) {
  method <- match.arg(method); X <- .rf_reg_inputs(data,factors,response); y <- data[[response]]
  if(nrow(X)<3L) .rf_stop('At least three observations required.')
  if(is.null(lambda)) lambda <- if(method=='ols') 0 else .01
  if(!is.numeric(lambda)||length(lambda)!=1L||!is.finite(lambda)||(if(method=='ols') lambda!=0 else lambda<=0)) .rf_stop('Invalid lambda for method.')
  .rf_design_count(hidden,'hidden',1L); .rf_design_count(starts,'starts',1L); .rf_design_count(maxit,'maxit',1L)
  if(hidden>10L||starts>100L||!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<=0) .rf_stop('Invalid optimization controls.')
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  sx <- .rf_reg_scale(X); ym <- mean(y); ys <- stats::sd(y); if(!is.finite(ys)||ys==0) ys <- 1
  z <- (y-ym)/ys; A <- sx$x; sf <- NULL; runs <- NULL
  if(method=='ann_l1') {
    k <- ncol(A); h <- hidden; a <- k*h; p <- a+2L*h+1L
    penal <- c(seq_len(a),a+h+seq_len(h)); loss <- function(w) .rf_reg_nn(A,w,h,z)
    results <- lapply(seq_len(starts),function(i) tryCatch(.rf_reg_prox(c(stats::rnorm(a,sd=sqrt(2/k)),rep(0,h),stats::rnorm(h,sd=1/sqrt(h)),0),loss,lambda,penal,maxit,tol),error=function(e) list(par=NULL,objective=Inf,iterations=0L,status=conditionMessage(e),mapping=NA_real_)))
    runs <- data.frame(start=seq_len(starts),objective=vapply(results,`[[`,numeric(1),'objective'),iterations=vapply(results,`[[`,integer(1),'iterations'),status=vapply(results,`[[`,character(1),'status'),mapping=vapply(results,`[[`,numeric(1),'mapping'))
    eligible <- which(is.finite(runs$objective)&runs$status!='line_search_failed'); if(!length(eligible)) .rf_stop('All neural starts failed.')
    chosen <- eligible[which.min(runs$objective[eligible])]; ans <- results[[chosen]]; runs$selected <- runs$start==chosen
  } else {
    sf <- .rf_reg_scale(.rf_reg_features(A)); M <- sf$x; p <- ncol(M)
    if(method=='ols') {
      q <- qr(cbind(1,M)); if(q$rank!=p+1L) .rf_stop('Quadratic OLS is not estimable in this training set.')
      b <- qr.coef(q,z); ans <- list(par=b,objective=mean((cbind(1,M)%*%b-z)^2)/2,iterations=0L,status='closed_form',mapping=0)
    } else if(method=='ridge') {
      # Augmented QR avoids explicitly forming the normal equations.
      b <- qr.solve(rbind(M,sqrt(nrow(M)*lambda)*diag(p)),c(z,rep(0,p)))
      ans <- list(par=c(0,b),objective=mean((M%*%b-z)^2)/2+lambda*sum(b^2)/2,iterations=0L,status='closed_form',mapping=0)
    } else {
      loss <- function(w) {e <- as.numeric(M%*%w-z); list(value=mean(e^2)/2,gradient=as.numeric(crossprod(M,e)/length(e)))}
      ans <- .rf_reg_prox(rep(0,p),loss,lambda,seq_len(p),maxit,tol)
      if(ans$status=='line_search_failed') .rf_stop('Polynomial LASSO line search failed.')
      ans$par <- c(0,ans$par)
    }
  }
  structure(list(method=method,response=response,factors=factors,lambda=lambda,hidden=hidden,parameters=ans$par,n_parameters=length(ans$par),n_nonzero=sum(abs(ans$par)>1e-10),x_center=sx$center,x_scale=sx$scale,feature_center=sf$center,feature_scale=sf$scale,y_center=ym,y_scale=ys,diagnostics=ans[c('objective','iterations','status','mapping')],starts=runs,seed=seed,n=nrow(X),note='Predictive only; no classical coefficient tests, hierarchy guarantee, or global optimum certificate. Biases not penalized.'),class='rsmFlow_regularized')
}

#' Predict from a regularized metamodel on original factor units
#' @param object Result of rsm_regularized_fit.
#' @param newdata Finite numeric factor columns in original units.
#' @return Numeric predictions on original response scale.
#' @export
rsm_regularized_predict <- function(object,newdata) {
  if(!inherits(object,'rsmFlow_regularized')) .rf_stop('Supply a regularized fit.')
  X <- .rf_reg_inputs(newdata,object$factors); A <- sweep(sweep(X,2,object$x_center,'-'),2,object$x_scale,'/')
  if(object$method=='ann_l1') p <- .rf_reg_nn(A,object$parameters,object$hidden) else {
    M <- sweep(sweep(.rf_reg_features(A),2,object$feature_center,'-'),2,object$feature_scale,'/')
    p <- as.numeric(cbind(1,M)%*%object$parameters)
  }
  out <- object$y_center+object$y_scale*p; if(any(!is.finite(out))) .rf_stop('Nonfinite prediction.'); out
}
.rf_reg_folds <- function(g,k) {
  u <- unique(g); if(length(u)<k) .rf_stop('Not enough distinct groups.')
  f <- sample(rep(seq_len(k),length.out=length(u))); f[match(g,u)]
}

#' Nested grouped predictive comparison for small experimental datasets
#' @param data,response,factors Complete data and column names as in rsm_regularized_fit.
#' @param methods Unique methods from ols, ridge, lasso and ann_l1.
#' @param lambdas Positive tuning grid shared by penalized methods.
#' @param outer,inner Number of outer and inner grouped folds.
#' @param repeats Number of repeated outer partitions.
#' @param group Optional labels, one per row; cannot split identical settings.
#' @param hidden,starts,maxit,tol Training controls as in rsm_regularized_fit.
#' @param seed Seed; caller RNG restored.
#' @return List with outer predictions, inner tuning, fold status, partitions and complete/common coverage summaries. No foldwise independence inference.
#' @export
rsm_regularized_cv <- function(data,response,factors,methods=c('ols','ridge','lasso','ann_l1'),lambdas=c(.001,.01,.1),outer=3L,inner=3L,repeats=1L,group=NULL,hidden=3L,starts=2L,maxit=300L,tol=1e-5,seed=123L) {
  X <- .rf_reg_inputs(data,factors,response); n <- nrow(X); y <- data[[response]]
  if(!is.character(methods)||!length(methods)||anyNA(methods)||anyDuplicated(methods)||!all(methods%in%c('ols','ridge','lasso','ann_l1'))) .rf_stop('Invalid methods.')
  if(!is.numeric(lambdas)||!length(lambdas)||any(!is.finite(lambdas)|lambdas<=0)||anyDuplicated(lambdas)) .rf_stop('Invalid tuning grid.')
  .rf_design_count(outer,'outer',2L); .rf_design_count(inner,'inner',2L); .rf_design_count(repeats,'repeats',1L)
  key <- .rf_condition_key(data,factors); g <- if(is.null(group)) key else group
  if(!is.atomic(g)||!is.null(dim(g))||length(g)!=n||anyNA(g)||any(!nzchar(as.character(g)))) .rf_stop('Invalid group labels.')
  g <- as.character(g); if(any(vapply(split(g,key),function(v) length(unique(v))!=1L,logical(1)))) .rf_stop('Identical factor settings cannot be split.')
  ng <- length(unique(g)); if(outer>ng||ng-ceiling(ng/outer)<inner) .rf_stop('Too few groups for nested folds.')
  restore <- .rf_boot_restore(seed); on.exit(restore(),add=TRUE)
  fitpred <- function(tr,te,m,l,s) tryCatch({
    fit <- rsm_regularized_fit(data[tr,,drop=FALSE],response,factors,m,l,hidden,starts,maxit,tol,s)
    list(pred=rsm_regularized_predict(fit,data[te,,drop=FALSE]),status=fit$diagnostics$status,message='',n_parameters=fit$n_parameters)
  },error=function(e) list(pred=rep(NA_real_,length(te)),status='failed',message=conditionMessage(e),n_parameters=NA_integer_))
  P <- T <- S <- F <- list()
  for(r in seq_len(repeats)) {
    fo <- .rf_reg_folds(g,outer); F[[r]] <- data.frame(repeat_id=r,row_id=seq_len(n),group=g,fold=fo)
    for(o in seq_len(outer)) {
      tr <- which(fo!=o); te <- which(fo==o); fi <- .rf_reg_folds(g[tr],inner)
      # Identical inner partitions and starting seeds across candidates/methods.
      seeds <- sample.int(.Machine$integer.max,inner+1L)
      for(m in methods) {
        grid <- if(m=='ols') 0 else sort(lambdas,decreasing=TRUE); scores <- rep(NA_real_,length(grid))
        if(m!='ols') for(j in seq_along(grid)) {
          err <- rep(NA_real_,length(tr)); states <- messages <- character(inner)
          for(h in seq_len(inner)) {v <- which(fi==h); z <- fitpred(tr[fi!=h],tr[v],m,grid[j],seeds[h]); err[v] <- z$pred-y[tr[v]]; states[h] <- z$status; messages[h] <- z$message}
          if(all(is.finite(err))) scores[j] <- sqrt(mean(err^2))
          T[[length(T)+1L]] <- data.frame(repeat_id=r,fold=o,method=m,lambda=grid[j],inner_rmse=scores[j],failed=sum(states=='failed'),iteration_limited=sum(states=='iteration_limit'),messages=paste(unique(messages[nzchar(messages)]),collapse=' | '))
        }
        eligible <- which(is.finite(scores)); chosen <- if(m=='ols') 0 else if(length(eligible)) grid[eligible[which.min(scores[eligible])]] else NA_real_
        z <- if(is.na(chosen)) list(pred=rep(NA_real_,length(te)),status='failed',message='All inner candidates incomplete.',n_parameters=NA_integer_) else fitpred(tr,te,m,chosen,seeds[inner+1L])
        S[[length(S)+1L]] <- data.frame(repeat_id=r,fold=o,method=m,lambda=chosen,status=z$status,message=z$message,n_parameters=z$n_parameters)
        P[[length(P)+1L]] <- data.frame(repeat_id=r,fold=o,method=m,row_id=te,group=g[te],observed=y[te],predicted=z$pred,training_mean=mean(y[tr]))
      }
    }
  }
  p <- do.call(rbind,P); s <- do.call(rbind,S); tuning <- if(length(T)) do.call(rbind,T) else data.frame(); f <- do.call(rbind,F)
  common <- aggregate(is.finite(p$predicted),p[c('repeat_id','row_id')],all); names(common)[3L] <- 'common'
  p <- merge(p,common,by=c('repeat_id','row_id'),sort=FALSE)
  metrics <- function(d,keep,full) {e <- d$predicted[keep]-d$observed[keep]; den <- sum((d$observed[keep]-d$training_mean[keep])^2); c(n=sum(keep),RMSE=if(full&&length(e)) sqrt(mean(e^2)) else NA_real_,MAE=if(full&&length(e)) mean(abs(e)) else NA_real_,Q2=if(full&&length(e)&&den>0) 1-sum(e^2)/den else NA_real_)}
  summary <- do.call(rbind,lapply(split(p,interaction(p$repeat_id,p$method,drop=TRUE)),function(d) {
    a <- metrics(d,is.finite(d$predicted),all(is.finite(d$predicted))); b <- metrics(d,d$common,TRUE); names(b) <- paste0('common_',names(b)); data.frame(repeat_id=d$repeat_id[1],method=d$method[1],requested=n,as.list(a),as.list(b),check.names=FALSE)
  }))
  rownames(summary) <- NULL
  list(predictions=p,partitions=f,tuning=tuning,fold_status=s,summary=summary,note='Outer test responses never enter scaling or tuning. Grouped by condition. Finite iteration-limited estimators are retained and explicitly flagged. Common metrics conditional on common success; repeats are descriptive. No block inference.')
}
