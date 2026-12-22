#' Prepare a two-factor publication surface and experimental support
#' @param object Fully estimable Gaussian OLS polynomial fit with two factors.
#' @param n Number of equally spaced coordinates per axis (11 to 201).
#' @param units Original or analysis factor coordinates.
#' @param block_level Explicit observed fixed block, when applicable.
#' @param region Display the declared box or mask nodes outside the pooled observed hull.
#' @param response_range Optional ordered lower/upper predicted-response limits; infinite endpoints allowed.
#' @param tol Tolerance in standardized box coordinates for hull membership.
#' @return A list of grid predictions, display mask, observed runs, hull, and labeled technical box extrema and unique stationary point.
#' @export
rsm_surface2d_data <- function(object,n=81L,units=c('original','analysis'),block_level=NULL,
                               region=c('box','hull'),response_range=NULL,tol=1e-8) {
  .rf_ols_contract(object); f <- object$factors
  if(length(f)!=2L) .rf_stop('Use a two-factor polynomial fit.')
  units <- match.arg(units); region <- match.arg(region)
  if(!is.numeric(n)||length(n)!=1L||!is.finite(n)||n!=floor(n)||n<11||n>201) .rf_stop('n must be an integer from 11 to 201.')
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<1e-12||tol>1e-4) .rf_stop('Invalid tol.')
  if(!is.null(response_range)&&(!is.numeric(response_range)||length(response_range)!=2L||anyNA(response_range)||response_range[1]>response_range[2])) .rf_stop('response_range must contain ordered lower and upper limits.')
  ca <- rsm_canonical_details(object,block_level=block_level)
  mid <- ca$center_analysis; half <- ca$half_range_analysis
  co <- if(is.null(object$coding)) list(center=setNames(c(0,0),f),scale=setNames(c(1,1),f)) else .rf_validate_coding(object$coding,f)
  convert <- function(X) if(units=='original') sweep(sweep(X,2,co$scale,'*'),2,co$center,'+') else X
  normalize <- function(X) sweep(sweep(X,2,mid,'-'),2,half,'/')
  axis <- seq(-1,1,length.out=n); Z <- as.matrix(expand.grid(axis,axis)); X <- sweep(sweep(Z,2,half,'*'),2,mid,'+'); colnames(X) <- f
  displayed <- convert(X); if(any(!is.finite(displayed))||length(unique(displayed[,1]))!=n||length(unique(displayed[,2]))!=n) .rf_stop('Display grid is not representable in requested units.')
  obs <- as.matrix(object$data[f]); oz <- normalize(obs)
  H <- .rf_hull_halfspaces(oz,tol)
  if(is.null(H)&&region=='hull') .rf_stop('Observed hull is not full dimensional.')
  in_hull <- function(Q) if(is.null(H)) rep(NA,nrow(Q)) else rowSums(sweep(Q%*%t(H$A),2,H$b,'-')<=tol)==nrow(H$A)
  inside <- in_hull(Z); shown <- if(region=='box') rep(TRUE,nrow(X)) else inside
  nd <- as.data.frame(X); names(nd) <- f; if(!is.null(object$block)) nd[[object$block]] <- factor(as.character(block_level),levels=object$model$xlevels[[object$block]])
  pred <- as.numeric(stats::predict(object$model,newdata=nd)); if(any(!is.finite(pred))) .rf_stop('Nonfinite grid predictions.')
  feasible <- if(is.null(response_range)) shown else shown & pred>=response_range[1] & pred<=response_range[2]
  g <- data.frame(x=displayed[,1],y=displayed[,2],predicted=pred,inside_hull=inside,shown=shown,feasible=feasible,display=ifelse(shown,pred,NA_real_))
  # Hull is pooled across fitted blocks, while displayed observations belong to the selected block.
  hx <- if(is.null(H)) matrix(numeric(),0,2) else {ix <- grDevices::chull(oz); convert(obs[c(ix,ix[1]),,drop=FALSE])}
  hull <- data.frame(x=hx[,1],y=hx[,2]); keep <- if(is.null(object$block)) rep(TRUE,nrow(obs)) else as.character(object$data[[object$block]])==as.character(block_level)
  keep <- keep & apply(abs(oz)<=1+tol,1,all)
  o <- convert(obs[keep,,drop=FALSE]); observed <- data.frame(x=o[,1],y=o[,2],observed=object$data[[object$response]][keep],row_id=rownames(object$data)[keep])
  extrema <- rsm_efficiency_extrema(object,block_level=block_level)$technical
  a <- rbind(extrema$maximum$solution_analysis[f],extrema$minimum$solution_analysis[f],ca$representative_analysis[f]); colnames(a) <- f
  kind <- c('box_maximum','box_minimum','stationary'); p <- c(extrema$maximum$predicted,extrema$minimum$predicted,ca$stationary_response)
  valid <- c(TRUE,TRUE,ca$status=='unique') & apply(is.finite(a),1,all) & is.finite(p)
  a <- a[valid,,drop=FALSE]; z <- normalize(a); d <- convert(a); ib <- apply(abs(z)<=1+tol,1,all); ih <- in_hull(z)
  if(any(!is.finite(d))) .rf_stop('Point conversion overflow; use analysis units.')
  points <- data.frame(kind=kind[valid],x=d[,1],y=d[,2],predicted=p[valid],inside_box=ib,inside_hull=ih,
                       shown=ib & (if(region=='box') TRUE else ih),
                       meets_response_range=if(is.null(response_range)) rep(NA,length(p[valid])) else p[valid]>=response_range[1] & p[valid]<=response_range[2],stringsAsFactors=FALSE)
  structure(list(grid=g,observed=observed,hull=hull,points=points,factors=f,response=object$response,units=units,region=region,
                 block_level=block_level,n=as.integer(n),response_range=response_range,observations_omitted=sum(!keep),canonical_status=ca$status,
                 note='Hull pools all fitted blocks. Grid mask and response feasibility are sampled at nodes, not certified continuous regions. Extrema are box extrema, not hull-constrained optima. Nonunique or outside-box stationary points are not drawn.'),class='rsmFlow_surface2d')
}

#' Publication plots of a two-factor response surface
#' @param object Result of rsm_surface2d_data().
#' @param kind Contour, feasibility map, or interactive 3D surface.
#' @param language Portuguese or English.
#' @param interactive Convert a 2D ggplot to plotly; surface always uses plotly.
#' @param bins Number of contour intervals.
#' @param labels Optional named character vector of factor and response axis labels, including units if desired.
#' @return A ggplot or plotly widget.
#' @export
rsm_plot_surface2d <- function(object,kind=c('contour','feasible','surface'),language=c('pt','en'),interactive=FALSE,bins=10L,labels=NULL) {
  if(!inherits(object,'rsmFlow_surface2d')) .rf_stop('Use rsm_surface2d_data().')
  kind <- match.arg(kind); language <- match.arg(language)
  if(!is.logical(interactive)||length(interactive)!=1L||is.na(interactive)) .rf_stop('interactive must be logical.')
  if(!is.numeric(bins)||length(bins)!=1L||!is.finite(bins)||bins!=floor(bins)||bins<2||bins>30) .rf_stop('bins must be an integer from 2 to 30.')
  names0 <- c(object$factors,object$response); labs <- setNames(names0,names0)
  if(!is.null(labels)) {
    if(!is.character(labels)||is.null(names(labels))||anyNA(labels)||anyDuplicated(names(labels))||!all(names(labels)%in%names0)) .rf_stop('labels must be named by factor or response.')
    labs[names(labels)] <- labels
  }
  tr <- function(pt,en) .rf_plot_text(language,pt,en)
  ax <- labs[object$factors]; ay <- unname(labs[object$response]); unit <- if(object$units=='analysis') tr('coordenadas de ajuste','analysis coordinates') else tr('unidades originais','original units')
  title <- if(is.null(object$block_level)) ay else paste0(ay,' (',tr('bloco','block'),': ',object$block_level,')')
  cap <- paste(tr('Casco convexo de todos os blocos; pontos observados do bloco selecionado.','Observed hull pooled across blocks; observations from selected block.'),
               tr('Extremos da caixa, n\u00e3o do casco; m\u00e1scara discreta.','Box extrema, not hull extrema; discrete mask.'))
  if(kind=='feasible') cap <- paste(cap,tr('Marcadores n\u00e3o implicam viabilidade.','Markers do not imply feasibility.'))
  d <- object$grid; obs <- object$observed; pts <- object$points[object$points$shown,,drop=FALSE]; h <- object$hull
  type <- c(box_maximum=tr('M\u00e1ximo da caixa','Box maximum'),box_minimum=tr('M\u00ednimo da caixa','Box minimum'),stationary=tr('Estacion\u00e1rio','Stationary'))
  pts$label <- factor(unname(type[pts$kind]),levels=unname(type)); obslabel <- tr('Observado','Observed')
  if(!any(d$shown)) .rf_stop('No displayed grid nodes; increase n or use region="box".')
  if(kind=='surface') {
    .rf_graphics_required('plotly')
    # expand.grid varies x first; Plotly rows correspond to y and columns to x.
    zz <- t(matrix(d$display,nrow=object$n,ncol=object$n))
    p <- plotly::plot_ly(x=unique(d$x),y=unique(d$y),z=zz,type='surface',colorscale='Viridis',connectgaps=FALSE,colorbar=list(title=ay),name=ay,showscale=TRUE)
    if(nrow(obs)) p <- plotly::add_trace(p,x=obs$x,y=obs$y,z=obs$observed,type='scatter3d',mode='markers',name=obslabel,marker=list(color='#222222',size=3),inherit=FALSE)
    for(j in seq_len(nrow(pts))) p <- plotly::add_trace(p,x=pts$x[j],y=pts$y[j],z=pts$predicted[j],type='scatter3d',mode='markers',name=as.character(pts$label[j]),marker=list(size=5,color=c(box_maximum='#D55E00',box_minimum='#0072B2',stationary='#CC79A7')[[pts$kind[j]]],symbol='diamond'),inherit=FALSE)
    return(plotly::layout(p,title=title,scene=list(xaxis=list(title=ax[1]),yaxis=list(title=ax[2]),zaxis=list(title=ay)),annotations=list(list(text=paste(unit,cap),xref='paper',yref='paper',x=0,y=-.12,showarrow=FALSE)),margin=list(b=100)))
  }
  .rf_graphics_required('ggplot2'); x <- y <- display <- feasible <- label <- NULL
  p <- ggplot2::ggplot(d,ggplot2::aes(x=x,y=y))
  if(kind=='feasible') {
    if(is.null(object$response_range)) .rf_stop('Specify response_range to draw a feasibility map.')
    d$feasible <- factor(ifelse(!d$shown,NA,ifelse(d$feasible,'yes','no')),levels=c('yes','no'))
    p <- p+ggplot2::geom_raster(data=d,ggplot2::aes(fill=feasible))+ggplot2::scale_fill_manual(values=c(yes='#009E73',no='#E69F00'),labels=c(yes=tr('Vi\u00e1vel','Feasible'),no=tr('N\u00e3o vi\u00e1vel','Not feasible')),na.value='transparent',na.translate=FALSE,name=tr('Resposta predita','Predicted response'))
  } else {
    p <- p+ggplot2::geom_raster(ggplot2::aes(fill=display))+ggplot2::scale_fill_viridis_c(name=ay,na.value='transparent')
    if(diff(range(d$display,na.rm=TRUE))>100*.Machine$double.eps*max(abs(d$display),na.rm=TRUE)) p <- p+ggplot2::geom_contour(ggplot2::aes(z=display),bins=bins,colour='white',linewidth=.35,na.rm=TRUE)
  }
  if(nrow(h)) p <- p+ggplot2::geom_path(data=h,ggplot2::aes(x=x,y=y),inherit.aes=FALSE,colour='black',linetype=2,linewidth=.55)
  if(nrow(obs)) p <- p+ggplot2::geom_point(data=obs,ggplot2::aes(x=x,y=y),inherit.aes=FALSE,shape=21,fill='white',colour='black',size=2)
  if(nrow(pts)) p <- p+ggplot2::geom_point(data=pts,ggplot2::aes(x=x,y=y,shape=label),inherit.aes=FALSE,colour='black',fill='#F0E442',size=3,stroke=1)+ggplot2::scale_shape_manual(values=setNames(c(24,25,23),unname(type)),name=NULL)
  p <- p+ggplot2::coord_cartesian(xlim=range(d$x),ylim=range(d$y),expand=FALSE)+ggplot2::labs(x=ax[1],y=ax[2],title=title,subtitle=unit,caption=paste(cap,tr('C\u00edrculos: ensaios; tracejado: casco.','Circles: runs; dashed line: hull.')))+rsm_publication_theme()
  if(interactive) {.rf_graphics_required('plotly'); return(plotly::ggplotly(p))}; p
}
