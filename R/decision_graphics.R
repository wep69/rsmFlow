.rf_decision_grid <- function(object) {
  g <- if(!is.null(object$grid)) object$grid else object
  if(!is.list(g)||!all(c('candidates','predictions','original','individual','pareto','solutions')%in%names(g))) .rf_stop('Use rsm_multi_compare or rsm_multi_continuous output.')
  n <- nrow(g$candidates)
  if(is.null(n)||!n||!identical(as.integer(g$candidates$candidate),seq_len(n))||!is.logical(g$candidates$feasible)||anyNA(g$candidates$feasible)||any(vapply(list(g$predictions,g$original,g$individual),function(x) !is.matrix(x)||!is.numeric(x)||nrow(x)!=n||is.null(colnames(x))||anyDuplicated(colnames(x))||any(!is.finite(x)),logical(1)))) .rf_stop('Invalid candidate alignment.')
  if(anyNA(g$pareto)||any(!g$pareto%in%which(g$candidates$feasible))||anyNA(g$solutions$candidate)||any(!g$solutions$candidate%in%which(g$candidates$feasible))) .rf_stop('Invalid feasible solution indices.')
  g
}
.rf_decision_finish <- function(p,interactive) {
  if(!is.logical(interactive)||length(interactive)!=1L||is.na(interactive)) .rf_stop('interactive must be logical.')
  p <- p+rsm_publication_theme()
  if(interactive) {.rf_graphics_required('plotly'); return(plotly::ggplotly(p))}; p
}

#' Plot sampled Pareto solutions or desirability in factor space
#' @param object Output of rsm_multi_compare or rsm_multi_continuous.
#' @param kind Pareto response projection or desirability factor projection.
#' @param axes Two distinct response names or factor names. Defaults to first two.
#' @param response Individual desirability response; NULL uses global desirability.
#' @param language Portuguese or English.
#' @param interactive Convert to plotly.
#' @return ggplot or plotly widget.
#' @export
rsm_plot_multiobjective <- function(object,kind=c('pareto','desirability'),axes=NULL,response=NULL,language=c('pt','en'),interactive=FALSE) {
  .rf_graphics_required('ggplot2'); kind <- match.arg(kind); language <- match.arg(language); g <- .rf_decision_grid(object)
  tr <- function(pt,en) .rf_plot_text(language,pt,en)
  x <- y <- score <- method <- NULL
  M <- if(kind=='pareto') g$predictions else g$original
  if(is.null(axes)) axes <- head(colnames(M),2L)
  if(!is.character(axes)||length(axes)!=2L||anyNA(axes)||anyDuplicated(axes)||!all(axes%in%colnames(M))) .rf_stop('axes must identify two distinct available columns.')
  if(!is.null(response)&&(kind!='desirability'||!is.character(response)||length(response)!=1L||is.na(response)||!response%in%colnames(g$individual))) .rf_stop('response must name an individual desirability for kind="desirability".')
  ok <- g$candidates$feasible; d <- data.frame(x=M[,axes[1]],y=M[,axes[2]])
  cap <- tr('Candidatos amostrados; sem certificado de \u00f3timo global.','Sampled candidates; no global optimum certificate.')
  p <- ggplot2::ggplot(d,ggplot2::aes(x=x,y=y))+ggplot2::geom_point(data=d[!ok,,drop=FALSE],shape=4,colour='grey65',size=1.3)
  if(kind=='pareto') {
    p <- p+ggplot2::geom_point(data=d[ok,,drop=FALSE],colour='grey45',alpha=.35,size=1.4)+ggplot2::geom_point(data=d[g$pareto,,drop=FALSE],colour='#0072B2',size=2)
    cap <- paste(cap,tr('Cinza: vi\u00e1veis; cruzes: invi\u00e1veis; azul: Pareto amostral em todos os objetivos ativos. Proje\u00e7\u00e3o sem recalcular domin\u00e2ncia.','Grey: feasible; crosses: infeasible; blue: sampled Pareto in all active objectives. Projection without recomputing dominance.'))
    ttl <- tr('Fronteira de Pareto amostral','Sampled Pareto front')
  } else {
    d$score <- if(is.null(response)) g$candidates$desirability else g$individual[,response]
    if(length(d$score)!=nrow(d)||any(!is.finite(d$score)|d$score<0|d$score>1)) .rf_stop('Invalid desirability values.')
    p <- p+ggplot2::geom_point(data=d[ok,,drop=FALSE],ggplot2::aes(colour=score),size=2,alpha=.8)+ggplot2::scale_colour_viridis_c(limits=c(0,1),name=tr('Desejabilidade','Desirability'))
    ttl <- if(is.null(response)) tr('Desejabilidade global','Global desirability') else paste(tr('Desejabilidade individual:','Individual desirability:'),response)
    cap <- paste(cap,tr('Cruzes: invi\u00e1veis; pontos coloridos: vi\u00e1veis.','Crosses: infeasible; coloured points: feasible.'))
    if(ncol(M)>2L) cap <- paste(cap,tr('Proje\u00e7\u00e3o: n\u00edveis do terceiro fator podem se sobrepor; n\u00e3o \u00e9 um corte.','Projection: third-factor levels may overlap; not a slice.'))
  }
  if(!is.null(object$grid)) {
    rows <- lapply(names(object$best),function(m) {a <- object$best[[m]]; v <- if(kind=='pareto') a$y else a$original; if(!all(axes%in%names(v))||any(!is.finite(v[axes]))) .rf_stop('Invalid compromise coordinates.'); data.frame(x=unname(v[axes[1]]),y=unname(v[axes[2]]),method=m)})
    marks <- if(length(rows)) do.call(rbind,rows) else NULL
  } else marks <- data.frame(x=M[g$solutions$candidate,axes[1]],y=M[g$solutions$candidate,axes[2]],method=g$solutions$method)
  if(!is.null(marks)&&nrow(marks)) p <- p+ggplot2::geom_point(data=marks,ggplot2::aes(x=x,y=y,shape=method),inherit.aes=FALSE,colour='black',fill='white',size=3,stroke=1)+ggplot2::scale_shape_manual(values=setNames(c(21,22,23,24),c('desirability','weighted','distance','quadratic_loss')),name=tr('Crit\u00e9rio','Criterion'))
  if(!is.null(g$region)&&g$region!='hull') cap <- paste(cap,tr('Viabilidade conforme restri\u00e7\u00f5es da busca; n\u00e3o garante suporte no casco observado.','Feasibility follows search constraints; observed hull support is not guaranteed.'))
  if(!any(ok)) cap <- paste(cap,tr('Nenhum candidato vi\u00e1vel encontrado.','No feasible candidate found.'))
  .rf_decision_finish(p+ggplot2::labs(title=ttl,x=axes[1],y=axes[2],caption=cap),interactive)
}

#' Plot deterministic multiresponse scenario sensitivity
#' @param object Result of rsm_multi_sensitivity.
#' @param kind Plot predicted responses or original factor coordinates.
#' @param language Portuguese or English.
#' @param interactive Convert to plotly.
#' @return Faceted ggplot or plotly widget; failed scenarios remain on the axis.
#' @export
rsm_plot_multi_sensitivity <- function(object,kind=c('responses','factors'),language=c('pt','en'),interactive=FALSE) {
  .rf_graphics_required('ggplot2'); kind <- match.arg(kind); language <- match.arg(language)
  if(!is.list(object)||!is.list(object$results)||!length(object$results)||is.null(names(object$results))||anyDuplicated(names(object$results))) .rf_stop('Use output from rsm_multi_sensitivity.')
  tr <- function(pt,en) .rf_plot_text(language,pt,en); scenario <- value <- method <- variable <- NULL
  rows <- list(); failed <- character()
  for(s in names(object$results)) {
    a <- object$results[[s]]; if(inherits(a,'error')) {failed <- c(failed,s); next}
    g <- .rf_decision_grid(a); M <- if(kind=='responses') g$predictions else g$original
    if(!is.null(a$grid)) {
      for(m in names(a$best)) {v <- if(kind=='responses') a$best[[m]]$y else a$best[[m]]$original; rows[[length(rows)+1L]] <- data.frame(scenario=s,method=m,variable=names(v),value=unname(v))}
      if(!length(a$best)) failed <- c(failed,s)
    } else {
      for(i in seq_len(nrow(g$solutions))) {v <- M[g$solutions$candidate[i],]; rows[[length(rows)+1L]] <- data.frame(scenario=s,method=g$solutions$method[i],variable=names(v),value=unname(v))}
      if(!nrow(g$solutions)) failed <- c(failed,s)
    }
  }
  if(!length(rows)) .rf_stop('No feasible scenario solutions to plot.')
  d <- do.call(rbind,rows); d$scenario <- factor(d$scenario,levels=names(object$results))
  cap <- tr('Escalas separadas por vari\u00e1vel. Cen\u00e1rios determin\u00edsticos, sem intervalos de confian\u00e7a.','Separate scales per variable. Deterministic scenarios, no confidence intervals.')
  if(length(failed)) cap <- paste(cap,tr('Sem solu\u00e7\u00e3o:','No solution:'),paste(failed,collapse=', '))
  p <- ggplot2::ggplot(d,ggplot2::aes(x=scenario,y=value,colour=method,shape=method))+ggplot2::geom_point(position=ggplot2::position_dodge(width=.45),size=2.4)+ggplot2::facet_wrap(~variable,scales='free_y')+ggplot2::scale_x_discrete(drop=FALSE)+ggplot2::scale_colour_viridis_d(end=.85)+ggplot2::labs(title=tr('Sensibilidade multiobjetivo','Multiobjective sensitivity'),x=tr('Cen\u00e1rio','Scenario'),y=if(kind=='responses') tr('Resposta predita','Predicted response') else tr('Coordenada original','Original coordinate'),colour=tr('Crit\u00e9rio','Criterion'),shape=tr('Crit\u00e9rio','Criterion'),caption=cap)
  .rf_decision_finish(p,interactive)
}

#' Plot deterministic economic scenarios
#' @param object Result of rsm_economic_sensitivity.
#' @param kind Profit comparison or optimal factor coordinates.
#' @param language Portuguese or English.
#' @param interactive Convert to plotly.
#' @return ggplot or plotly widget, without inferred price probabilities.
#' @export
rsm_plot_economic_sensitivity <- function(object,kind=c('profit','factors'),language=c('pt','en'),interactive=FALSE) {
  .rf_graphics_required('ggplot2'); kind <- match.arg(kind); language <- match.arg(language)
  if(!is.list(object)||!is.data.frame(object$summary)||!is.matrix(object$maximum_original)||!all(c('scenario','maximum_profit','profit_at_technical_max')%in%names(object$summary))||nrow(object$summary)!=nrow(object$maximum_original)||!nrow(object$summary)) .rf_stop('Use output from rsm_economic_sensitivity.')
  tr <- function(pt,en) .rf_plot_text(language,pt,en); scenario <- value <- series <- variable <- NULL
  t <- object$summary
  if(kind=='profit') {
    d <- rbind(data.frame(scenario=t$scenario,value=t$maximum_profit,series=tr('M\u00e1ximo econ\u00f4mico','Economic maximum')),data.frame(scenario=t$scenario,value=t$profit_at_technical_max,series=tr('M\u00e1ximo t\u00e9cnico','Technical maximum')))
    p <- ggplot2::ggplot(d,ggplot2::aes(x=factor(scenario),y=value,colour=series,shape=series))+ggplot2::geom_point(position=ggplot2::position_dodge(width=.45),size=2.6)+ggplot2::scale_colour_manual(values=c('#0072B2','#D55E00'))+ggplot2::labs(y=tr('Lucro estimado','Estimated profit'),colour=NULL,shape=NULL)
  } else {
    M <- object$maximum_original; d <- do.call(rbind,lapply(seq_len(ncol(M)),function(j) data.frame(scenario=t$scenario,variable=colnames(M)[j],value=M[,j])))
    p <- ggplot2::ggplot(d,ggplot2::aes(x=factor(scenario),y=value))+ggplot2::geom_point(colour='#0072B2',size=2.5)+ggplot2::facet_wrap(~variable,scales='free_y')+ggplot2::labs(y=tr('Coordenada original','Original coordinate'))
  }
  .rf_decision_finish(p+ggplot2::labs(title=tr('Sensibilidade econ\u00f4mica','Economic sensitivity'),x=tr('Cen\u00e1rio de pre\u00e7os','Price scenario'),caption=tr('Pre\u00e7os e custos fixados por cen\u00e1rio; sem incerteza probabil\u00edstica.','Prices and costs fixed per scenario; no probabilistic uncertainty.')),interactive)
}

#' Plot marginal bootstrap distributions or intervals
#' @param object Output from rsm_bootstrap_polynomial or rsm_bootstrap_many.
#' @param statistics Names of statistics; default all (up to 30).
#' @param kind Empirical CDF or interval display.
#' @param interval Percentile or BCa intervals already computed in object.
#' @param language Portuguese or English.
#' @param interactive Convert to plotly.
#' @return Faceted ggplot or plotly widget; absent intervals are not fabricated.
#' @export
rsm_plot_bootstrap <- function(object,statistics=NULL,kind=c('ecdf','interval'),interval=c('percentile','bca'),language=c('pt','en'),interactive=FALSE) {
  .rf_graphics_required('ggplot2'); kind <- match.arg(kind); interval <- match.arg(interval); language <- match.arg(language)
  if(!is.list(object)||!is.matrix(object$replicates)||!is.numeric(object$replicates)||!is.numeric(object$estimate)||!is.data.frame(object$intervals)) .rf_stop('Use a polynomial or joint bootstrap result.')
  R <- object$replicates; tab <- object$intervals; avail <- names(object$estimate)
  need <- c('statistic','estimate','valid','total',paste0(interval,c('_lower','_upper','_status')))
  if(!nrow(R)||is.null(avail)||anyDuplicated(avail)||is.null(colnames(R))||anyDuplicated(colnames(R))||!setequal(colnames(R),avail)||!all(need%in%names(tab))||anyDuplicated(tab$statistic)||!setequal(tab$statistic,avail)) .rf_stop('Invalid bootstrap statistic alignment.')
  if(is.null(statistics)) statistics <- avail
  if(!is.character(statistics)||!length(statistics)||length(statistics)>30L||anyNA(statistics)||anyDuplicated(statistics)||!all(statistics%in%avail)) .rf_stop('Choose 1 to 30 distinct statistic names.')
  tr <- function(pt,en) .rf_plot_text(language,pt,en); value <- probability <- estimate <- lower <- upper <- panel <- NULL
  t <- tab[match(statistics,tab$statistic),,drop=FALSE]; R <- R[,statistics,drop=FALSE]
  counts <- colSums(is.finite(R)); if(anyNA(t$valid)||anyNA(t$total)||any(t$valid!=counts)||any(t$total!=nrow(R))||!isTRUE(all.equal(unname(t$estimate),unname(object$estimate[statistics]),check.attributes=FALSE))) .rf_stop('Bootstrap counts or estimates do not agree.')
  t$panel <- factor(paste0(statistics,' (',counts,'/',nrow(R),')'),levels=paste0(statistics,' (',counts,'/',nrow(R),')'))
  t$lower <- t[[paste0(interval,'_lower')]]; t$upper <- t[[paste0(interval,'_upper')]]
  cap <- tr('Pain\u00e9is: r\u00e9plicas finitas / solicitadas. Distribui\u00e7\u00f5es e intervalos marginais condicionais \u00e0s r\u00e9plicas v\u00e1lidas; n\u00e3o simult\u00e2neos.','Panels: finite / requested replicates. Marginal distributions and intervals conditional on valid replicates; not simultaneous.')
  if(kind=='ecdf') {
    rows <- lapply(seq_along(statistics),function(j) {v <- sort(R[is.finite(R[,j]),j]); if(!length(v)) return(NULL); data.frame(panel=t$panel[j],value=c(v[1],v),probability=c(0,seq_along(v)/length(v)))})
    d <- do.call(rbind,rows); if(is.null(d)) d <- data.frame(panel=t$panel[FALSE],value=numeric(),probability=numeric())
    p <- ggplot2::ggplot(d,ggplot2::aes(x=value,y=probability))+ggplot2::geom_step(colour='#0072B2',direction='hv',linewidth=.65)+ggplot2::geom_blank(data=t,ggplot2::aes(x=ifelse(is.finite(estimate),estimate,0),y=0),inherit.aes=FALSE)+ggplot2::geom_vline(data=t[is.finite(t$estimate),,drop=FALSE],ggplot2::aes(xintercept=estimate),linetype=2,colour='#D55E00')+ggplot2::facet_wrap(~panel,scales='free_x',drop=FALSE)+ggplot2::scale_y_continuous(limits=c(0,1))+ggplot2::labs(x=tr('Valor da estat\u00edstica','Statistic value'),y=tr('Probabilidade acumulada','Cumulative probability'))
    cap <- paste(cap,tr('Tracejado: estimativa original.','Dashed: original estimate.'))
  } else {
    good <- is.finite(t$lower)&is.finite(t$upper)&t$lower<=t$upper
    p <- ggplot2::ggplot(t,ggplot2::aes(x=1,y=estimate))+ggplot2::geom_blank(ggplot2::aes(y=ifelse(is.finite(estimate),estimate,0)))+ggplot2::geom_errorbar(data=t[good,,drop=FALSE],ggplot2::aes(ymin=lower,ymax=upper),width=.15,colour='#0072B2',linewidth=.7)+ggplot2::geom_point(data=t[is.finite(t$estimate),,drop=FALSE],colour='#D55E00',size=2.5)+ggplot2::facet_wrap(~panel,scales='free_y',drop=FALSE)+ggplot2::scale_x_continuous(breaks=NULL)+ggplot2::labs(x=NULL,y=tr('Estimativa e intervalo','Estimate and interval'))
    cap <- paste(cap,if(interval=='bca') 'BCa.' else tr('Percentil.','Percentile.'))
    if(!is.null(object$conf)) cap <- paste(cap,paste0(100*object$conf,'%'))
    if(any(!good)) cap <- paste(cap,tr('Intervalos indispon\u00edveis:','Unavailable intervals:'),paste(paste0(statistics[!good],' [',t[[paste0(interval,'_status')]][!good],']'),collapse=', '))
  }
  .rf_decision_finish(p+ggplot2::labs(title=tr('Incerteza bootstrap','Bootstrap uncertainty'),caption=cap),interactive)
}
