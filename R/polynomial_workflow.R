#' Fit and select Gaussian response-surface models
#'
#' @param data Data frame containing numeric responses and factors.
#' @param response Name of a numeric response.
#' @param factors Two or three distinct quantitative factor names.
#' @param block Optional additive fixed block column.
#' @param type Polynomial family: first order, two-factor interactions, pure
#'   quadratic, or full quadratic.
#' @param select Whether to perform model selection.
#' @param selection_method Partial F backward elimination, or exhaustive hierarchical
#'   minimization of AIC, AICc, BIC, PRESS or leave-one-row-out CV_RMSE.
#' @param alpha Significance threshold for backward selection.
#' @param hierarchy Strong or weak hierarchy for interaction terms. Squares
#'   always require their linear parent.
#' @param bounds Rectangular region in the units of input data.
#' @param coding NULL preserves input units; 'auto' codes from bounds (or complete
#'   rows), or supply named center and scale for natural input data.
#' @param na_policy Omit and report incomplete/nonfinite rows, or fail.
#' @return An rsmFlow_fit object with selection history and fixed term specification.
#' @export
rsm_fit_polynomial <- function(data, response, factors, block=NULL,
                               type=c("quadratic", "linear", "interaction", "pure_quadratic"),
                               select=FALSE, alpha=.05, hierarchy=c("strong","weak"), bounds=NULL, coding=NULL, na_policy=c("omit","fail"), selection_method=c("partial_F","AIC","AICc","BIC","PRESS","CV_RMSE")) {
  type <- match.arg(type); hierarchy <- match.arg(hierarchy); na_policy <- match.arg(na_policy); selection_method <- match.arg(selection_method)
  if(!is.logical(select) || length(select)!=1L || is.na(select)) .rf_stop("select must be TRUE or FALSE.")
  if (!is.character(factors) || anyNA(factors) || any(!nzchar(factors)) || !length(factors) %in% c(2L,3L) || anyDuplicated(factors)) .rf_stop("Use two or three distinct factors.")
  if (!is.character(response) || length(response)!=1L || anyNA(response) || (!is.null(block) && (!is.character(block) || length(block)!=1L || anyNA(block))) || anyDuplicated(c(response,factors,block)) || !all(c(response,factors,block) %in% names(data))) .rf_stop("Response, factors and block must be distinct existing columns.")
  if (any(grepl("`", c(response,factors,block), fixed=TRUE))) .rf_stop("Backticks in column names are unsupported.")
  if (!is.numeric(alpha) || length(alpha)!=1L || !is.finite(alpha) || alpha<=0 || alpha>=1) .rf_stop("alpha must be between zero and one.")
  original <- as.data.frame(data)
  input_coding <- attr(data,"rsmFlow_coding")
  if(!is.null(input_coding) && !is.null(coding)) .rf_stop("Data already coded; coding must be NULL.")
  if(anyDuplicated(names(original))) .rf_stop("Data column names must be unique.")
  dat <- original[,c(response,factors,block),drop=FALSE]
  .rf_assert_numeric_factors(dat,c(response,factors))
  row_audit <- .rf_poly_row_audit(dat,response,factors,block)
  keep <- row_audit$included
  if(na_policy=="fail" && any(!keep)) .rf_stop("Incomplete or nonfinite observations: ",sum(!keep)," row(s).")
  dat <- dat[keep,,drop=FALSE]
  if (!nrow(dat)) .rf_stop("No complete finite observations.")
  if(any(vapply(dat[factors],function(x) length(unique(x))<2L,logical(1)))) .rf_stop("Every factor must vary among fitted rows.")
  if (!is.null(block)) {dat[[block]] <- factor(dat[[block]]); if(nlevels(dat[[block]])<2L) .rf_stop("Block must have at least two observed levels.")}
  b <- .rf_bounds(dat,factors,bounds)
  if(!is.null(coding)) {
    if(identical(coding,"auto")) coding <- list(center=b$lower/2+b$upper/2,scale=b$upper/2-b$lower/2)
    coding <- .rf_validate_coding(coding,factors)
    dat <- rsm_code(dat,factors,coding$center,coding$scale)
    b <- .rf_bounds(dat,factors,list(lower=(b$lower-coding$center)/coding$scale,upper=(b$upper-coding$center)/coding$scale))
  } else if(!is.null(input_coding)) coding <- .rf_validate_coding(input_coding,factors)
  q <- function(x) paste0("`",x,"`")
  parents <- setNames(lapply(factors,function(x) character()),q(factors))
  if (type %in% c("interaction","quadratic")) for (pair in utils::combn(factors,2L,simplify=FALSE)) parents[[paste(q(pair),collapse=":")]] <- q(pair)
  if (type %in% c("pure_quadratic","quadratic")) for (v in factors) parents[[paste0("I(",q(v),"^2)")]] <- q(v)
  active <- names(parents)
  formula_for <- function(terms) stats::as.formula(paste(q(response),"~",paste(c(if(!is.null(block)) q(block), terms, "1"),collapse=" + ")))
  fit_for <- function(terms) stats::lm(formula_for(terms),data=dat,na.action=stats::na.fail,x=TRUE,y=TRUE,model=TRUE)
  m <- fit_for(active)
  if (m$rank<ncol(m$x) || stats::df.residual(m)<=0 || any(!is.finite(stats::coef(m)))) .rf_stop("Starting model lacks full rank or residual degrees of freedom (n=",nrow(dat),", columns=",ncol(m$x),", rank=",m$rank,"); choose an explicitly simpler model or revise design.")
  history <- data.frame(step=integer(),term=character(),p_value=numeric(),stringsAsFactors=FALSE)
  trials <- list(); selection_status <- if(select) "no_removable_terms" else "not_requested"
  candidate_table <- NULL
  if (select && selection_method!="partial_F") {
    if(.rf_poly_fit_status(m)!="regular") selection_status <- "undefined_residual_variance" else {
      search <- .rf_select_by_score(m,fit_for,parents,hierarchy,selection_method)
      m <- search$model; active <- search$active; candidate_table <- search$table; selection_status <- search$status
    }
  }
  if (select && selection_method=="partial_F") repeat {
    if(.rf_poly_fit_status(m)!="regular") {selection_status <- "undefined_residual_variance"; break}
    allowed <- .rf_hierarchy_allowed(active,parents,hierarchy)
    candidates <- active[allowed]
    if (!length(candidates)) {selection_status <- "no_removable_terms"; break}
    pv <- vapply(candidates,function(t) {
      reduced <- fit_for(setdiff(active,t)); df <- stats::df.residual(reduced)-stats::df.residual(m)
      if(df<=0L) return(NA_real_)
      rss <- sum(stats::residuals(m)^2); delta <- sum(stats::residuals(reduced)^2)-rss
      if(!is.finite(delta) || !is.finite(rss) || rss<=0 || delta < -1e-8*max(rss,abs(delta))) return(NA_real_)
      stats::pf(max(0,delta)/df/(rss/stats::df.residual(m)),df,stats::df.residual(m),lower.tail=FALSE)
    },numeric(1))
    valid <- which(is.finite(pv) & pv > alpha)
    j <- if(length(valid)) valid[which.max(pv[valid])] else NA_integer_
    tt <- data.frame(step=nrow(history)+1L,term=active,eligible=allowed,p_value=NA_real_,removed=FALSE,stringsAsFactors=FALSE)
    tt$p_value[allowed] <- pv
    if(!is.na(j)) tt$removed[match(candidates[j],active)] <- TRUE
    trials[[length(trials)+1L]] <- tt
    if (!length(valid)) {selection_status <- if(any(!is.finite(pv))) "undefined_partial_tests" else "threshold_reached"; break}
    term <- candidates[j]
    history <- rbind(history,data.frame(step=nrow(history)+1L,term=term,p_value=pv[j]))
    active <- setdiff(active,term); m <- fit_for(active)
  }
  used <- original[keep,,drop=FALSE]; used[factors] <- dat[factors]; if(!is.null(block)) used[[block]] <- dat[[block]]
  attr(used,"rsmFlow_coding") <- coding
  structure(list(call=match.call(), data=used, response=response, factors=factors,
    block=block, order=if(any(lengths(parents[active])>0L)) 2L else 1L,
    estimator="ols", model=m, formula=stats::formula(m), bounds=b,
    coding=coding, analysis_units=if(is.null(coding)) "input" else "coded",
    original_bounds=if(is.null(coding)) b else list(lower=b$lower*coding$scale+coding$center,upper=b$upper*coding$scale+coding$center), hierarchy=hierarchy,
    polynomial_spec=list(terms=active,type=type,alpha=alpha,selected=isTRUE(select),selection_method=selection_method),
    selection_method=selection_method,selection_candidates=candidate_table,
    selection_history=history, selection_tests=if(length(trials)) do.call(rbind,trials) else data.frame(step=integer(),term=character(),eligible=logical(),p_value=numeric(),removed=logical()),
    selection_status=selection_status, fit_status=.rf_poly_fit_status(m), na_policy=na_policy, row_audit=row_audit, omitted_rows=which(!keep)),class="rsmFlow_fit")
}

.rf_fixed_poly_refit <- function(object,data) {
  if(!is.null(object$block)) {
    levels0 <- object$model$xlevels[[object$block]]
    if(is.null(levels0)) levels0 <- levels(object$data[[object$block]])
    if(!setequal(as.character(data[[object$block]]),levels0)) .rf_stop("Refit must retain every fitted fixed block level.")
    data[[object$block]] <- factor(data[[object$block]],levels=levels0)
  }
  m <- stats::lm(object$formula,data=data,na.action=stats::na.fail,x=TRUE,y=TRUE,model=TRUE,contrasts=object$model$contrasts)
  if(m$rank<ncol(m$x) || stats::df.residual(m)<=0 || any(!is.finite(stats::coef(m)))) .rf_stop("Refit is not estimable.")
  object$model <- m; object$data <- data; object$omitted_rows <- integer()
  object$row_audit <- .rf_poly_row_audit(data,object$response,object$factors,object$block)
  object$fit_status <- .rf_poly_fit_status(m)
  object$selection_candidates <- NULL
  object$selection_status <- "fixed_refit"; if(!is.null(object$selection_history)) object$selection_history <- object$selection_history[0,,drop=FALSE]; if(!is.null(object$selection_tests)) object$selection_tests <- object$selection_tests[0,,drop=FALSE]
  object
}

#' Gaussian polynomial fit statistics and ANOVA
#' @param object An unweighted Gaussian OLS rsmFlow_fit.
#' @return List of fit statistics, sequential ANOVA, lack-of-fit and row diagnostics.
#' @export
rsm_fit_statistics <- function(object) {
  if (!inherits(object,"rsmFlow_fit") || object$estimator!="ols" || !is.null(object$model$weights)) .rf_stop("Fit statistics require unweighted OLS.")
  m <- object$model; influence <- rsm_influence(object); collinearity <- rsm_collinearity(object)
  e <- influence$rows$residual; status <- .rf_poly_fit_status(m); components <- rsm_polynomial_anova(object)
  y <- stats::model.response(stats::model.frame(m)); tss <- sum((y-mean(y))^2)
  r2 <- if(status=="constant_response" || tss<=0) NA_real_ else 1-sum(e^2)/tss
  r2a <- if(is.finite(r2)) 1-(1-r2)*(length(y)-1)/stats::df.residual(m) else NA_real_
  av <- if(status=="regular") stats::anova(m) else suppressWarnings(stats::anova(m))
  if(status!="regular") for(col in intersect(c("F value","Pr(>F)"),names(av))) av[[col]][] <- NA_real_
  list(vif=collinearity$vif,statistics=c(n=length(e),rank=m$rank,df_residual=stats::df.residual(m),
      R2=r2,R2_adjusted=r2a,PRESS=influence$PRESS,R2_predicted=influence$R2_predicted,
      AIC=if(status=="regular") stats::AIC(m) else NA_real_,BIC=if(status=="regular") stats::BIC(m) else NA_real_,AICc=unname(.rf_selection_scores(m)["AICc"]),RMSE=sqrt(mean(e^2))),
      anova=av,components=components,lack_of_fit=components$lack_of_fit,
      residuals=influence$rows,collinearity=collinearity,influence=influence,fit_status=status,
      row_audit=object$row_audit,selection_status=object$selection_status,selection_method=object$selection_method,selection_candidates=object$selection_candidates)
}

#' Fit a separate polynomial for each response
#' @inheritParams rsm_fit_polynomial
#' @param responses Character vector of distinct response names.
#' @param sample_policy Response-specific complete rows or common complete rows across responses.
#' @param response_options Optional named list of per-response overrides (type, select, alpha, hierarchy, selection_method).
#' @return List of successful fits, comparison table, status, membership and named errors.
#' @export
rsm_fit_many <- function(data,responses,factors,block=NULL,type="quadratic",
                         select=TRUE,alpha=.05,hierarchy="strong",bounds=NULL,coding=NULL,na_policy=c("omit","fail"),sample_policy=c("response","common"),response_options=NULL,selection_method="partial_F") {
  na_policy <- match.arg(na_policy); sample_policy <- match.arg(sample_policy)
  if(!is.character(responses) || !length(responses) || anyNA(responses) || any(!nzchar(responses)) || anyDuplicated(responses)) .rf_stop("Supply distinct responses.")
  if(!is.character(factors) || !length(factors) %in% c(2L,3L) || anyNA(factors) || any(!nzchar(factors)) || anyDuplicated(factors)) .rf_stop("Use two or three distinct factors.")
  if(!is.null(block) && (!is.character(block) || length(block)!=1L || anyNA(block) || !nzchar(block))) .rf_stop("block must be NULL or a single column name.")
  specs <- .rf_multi_specs(responses,type,select,alpha,hierarchy,response_options,selection_method)
  input_coding <- attr(data,"rsmFlow_coding")
  data <- as.data.frame(data)
  if(!nrow(data)) .rf_stop("Supply at least one experimental row.")
  if(!is.null(input_coding)) {
    if(!is.null(coding)) .rf_stop("Data already coded; coding must be NULL.")
    input_coding <- .rf_validate_coding(input_coding,factors)
  }
  if(anyDuplicated(names(data)) || !all(c(responses,factors,block) %in% names(data)) || anyDuplicated(c(responses,factors,block))) .rf_stop("Responses, factors and block must be distinct existing columns.")
  .rf_assert_numeric_factors(data,c(responses,factors))
  audits <- setNames(lapply(responses,function(r) .rf_poly_row_audit(data,r,factors,block)),responses)
  if(sample_policy=="common") {
    common_rows <- Reduce(`&`,lapply(audits,function(a) a$included))
    if(na_policy=="fail" && any(!common_rows)) .rf_stop("Common sample contains incomplete or nonfinite observations.")
    if(!any(common_rows)) .rf_stop("No common complete finite observations.")
  } else common_rows <- rep(TRUE,nrow(data))
  if(identical(coding,"auto")) {
    .rf_assert_numeric_factors(data,factors)
    common <- Reduce(`&`,lapply(data[factors],is.finite))
    if(!any(common)) .rf_stop("No jointly finite factor rows.")
    if(is.null(bounds)) bounds <- .rf_bounds(data[common,,drop=FALSE],factors)
    b0 <- .rf_bounds(data[common,,drop=FALSE],factors,bounds)
    coding <- list(center=b0$lower/2+b0$upper/2,scale=b0$upper/2-b0$lower/2)
  }
  if(!is.null(coding)) coding <- .rf_validate_coding(coding,factors)
  fits <- errors <- diagnostic_errors <- list(); rows <- list()
  status <- data.frame(response=responses,fit_status=rep("not_attempted",length(responses)),diagnostic_status=rep("not_attempted",length(responses)),message=rep("",length(responses)),stringsAsFactors=FALSE)
  dat <- data[common_rows,,drop=FALSE]; attr(dat,"rsmFlow_coding") <- input_coding
  for (response in responses) {
    a <- audits[[response]]
    if(sample_policy=="common") {a$reason[a$included & !common_rows] <- "missing_in_other_response"; a$included <- common_rows; audits[[response]] <- a}
    opt <- specs[[response]]; i <- match(response,responses)
    z <- tryCatch(rsm_fit_polynomial(dat,response,factors,block,opt$type,opt$select,opt$alpha,opt$hierarchy,bounds,coding,na_policy,selection_method=opt$selection_method),error=function(e)e)
    if(inherits(z,"error")) {errors[[response]] <- conditionMessage(z); status$fit_status[i] <- "failed"; status$message[i] <- errors[[response]]; next}
    z$row_audit <- a; z$omitted_rows <- which(!a$included)
    fits[[response]] <- z; status$fit_status[i] <- "ok"
    st <- tryCatch(rsm_fit_statistics(z)$statistics,error=function(e)e)
    if(inherits(st,"error")) {
      diagnostic_errors[[response]] <- conditionMessage(st)
      status$diagnostic_status[i] <- "failed"; status$message[i] <- diagnostic_errors[[response]]
      st <- setNames(rep(NA_real_,11L),c("n","rank","df_residual","R2","R2_adjusted","PRESS","R2_predicted","AIC","BIC","AICc","RMSE"))
      st[c("n","rank","df_residual")] <- c(nrow(z$data),z$model$rank,stats::df.residual(z$model))
    } else status$diagnostic_status[i] <- "ok"
    rows[[response]] <- data.frame(response=response,model=paste(deparse(z$formula),collapse=" "),as.list(st),n_omitted=sum(!a$included),fit_status=z$fit_status,selection_status=z$selection_status,selection_method=z$selection_method,check.names=FALSE)
  }
  eligibility <- matrix(unlist(lapply(audits,function(a) a$included),use.names=FALSE),nrow=nrow(data),ncol=length(responses),dimnames=list(rownames(data),responses))
  membership <- eligibility; failed <- setdiff(responses,names(fits))
  if(length(failed)) membership[,failed] <- FALSE
  list(fits=fits,summary=if(length(rows)) do.call(rbind,rows) else data.frame(),errors=errors,
    row_audits=audits,sample_policy=sample_policy,diagnostic_errors=diagnostic_errors,status=status,
    requested_responses=responses,response_options=specs,factors=factors,block=block,
    row_eligibility=eligibility,row_membership=membership,
    inference_note="Selection is exploratory; ordinary p-values and intervals do not account for model search.")
}
