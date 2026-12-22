#' Prepare three-factor response grids and exact planar cuts
#' @param object Fully estimable Gaussian OLS polynomial with three factors.
#' @param n Integer grid size per axis (11 to 61).
#' @param units Original or analysis coordinates.
#' @param slice_factor Factor held fixed in planar cuts (default: third factor).
#' @param slice_levels Up to 12 distinct cut levels in requested units; default low, center and high.
#' @param block_level Explicit observed fixed block when fitted.
#' @param region Box (no hull computation), flag_hull (box with hull flags), or hull (mask outside pooled hull).
#' @param response_range Optional ordered lower/upper predicted-response limits (infinite endpoints allowed).
#' @param tol Geometric tolerance in normalized box coordinates.
#' @return A list of volume nodes, planar cuts, observations, slice observations and labeled box extrema and stationary points.
#' @export
rsm_surface3d_data <- function(object,n=31L,units=c('original','analysis'),slice_factor=NULL,slice_levels=NULL,
                               block_level=NULL,region=c('flag_hull','hull','box'),response_range=NULL,tol=1e-8) {
  .rf_ols_contract(object); f <- object$factors
  if(length(f)!=3L) .rf_stop('Use a three-factor polynomial fit.')
  units <- match.arg(units); region <- match.arg(region)
  if(!is.numeric(n)||length(n)!=1L||!is.finite(n)||n!=floor(n)||n<11||n>61) .rf_stop('n must be an integer from 11 to 61.')
  if(!is.numeric(tol)||length(tol)!=1L||!is.finite(tol)||tol<1e-12||tol>1e-4) .rf_stop('Invalid tol.')
  if(!is.null(response_range)&&(!is.numeric(response_range)||length(response_range)!=2L||anyNA(response_range)||response_range[1]>response_range[2])) .rf_stop('response_range must contain ordered lower and upper limits.')
  if(is.null(slice_factor)) slice_factor <- f[3L]
  if(!is.character(slice_factor)||length(slice_factor)!=1L||is.na(slice_factor)||!slice_factor%in%f) .rf_stop('slice_factor must name one fitted factor.')
  order <- c(setdiff(f,slice_factor),slice_factor); ca <- rsm_canonical_details(object,block_level=block_level)
  mid <- ca$center_analysis[order]; half <- ca$half_range_analysis[order]
  co <- if(is.null(object$coding)) list(center=setNames(rep(0,3),f),scale=setNames(rep(1,3),f)) else .rf_validate_coding(object$coding,f)
  center <- co$center[order]; scale <- co$scale[order]
  if(units=='analysis') {center[] <- 0; scale[] <- 1}
  convert <- function(X) sweep(sweep(X,2,scale,'*'),2,center,'+')
  normalize <- function(X) sweep(sweep(X,2,mid,'-'),2,half,'/')
  to_analysis <- function(Z) sweep(sweep(Z,2,half,'*'),2,mid,'+')
  axis <- seq(-1,1,length.out=n); axes <- convert(to_analysis(cbind(axis,axis,axis)))
  if(any(!is.finite(axes))||any(vapply(seq_len(3),function(j) length(unique(axes[,j]))!=n,logical(1)))) .rf_stop('Display grid is not representable in requested units.')
  if(is.null(slice_levels)) slice_levels <- convert(to_analysis(cbind(c(-1,0,1),c(-1,0,1),c(-1,0,1))))[,3]
  if(!is.numeric(slice_levels)||!length(slice_levels)||length(slice_levels)>12L||any(!is.finite(slice_levels))||anyDuplicated(slice_levels)) .rf_stop('slice_levels must contain 1 to 12 distinct finite coordinates.')
  slice_levels <- sort(as.numeric(slice_levels))
  if(any(slice_levels<axes[1,3]|slice_levels>axes[n,3])) .rf_stop('slice_levels must be inside the declared box.')
  cut <- ((slice_levels-center[3])/scale[3]-mid[3])/half[3]
  if(any(!is.finite(cut))||any(abs(cut)>1+tol)||anyDuplicated(cut)) .rf_stop('Slice conversion is not representable.')
  cut <- pmax(-1,pmin(1,cut))
  obs <- as.matrix(object$data[order]); oz <- normalize(obs)
  H <- if(region=='box') NULL else .rf_hull_halfspaces(oz,tol)
  if(is.null(H)&&region=='hull') .rf_stop('Observed hull is not full dimensional.')
  # Work by faces, avoiding a potentially huge nodes-by-faces allocation.
  inside <- function(Z) {
    if(is.null(H)) return(rep(NA,nrow(Z)))
    ok <- rep(TRUE,nrow(Z)); for(i in seq_len(nrow(H$A))) ok <- ok & (as.vector(Z%*%H$A[i,])<=H$b[i]+tol)
    ok
  }
  prepare <- function(Z) {
    X <- to_analysis(Z); D <- convert(X); nd <- as.data.frame(X); names(nd) <- order
    if(!is.null(object$block)) nd[[object$block]] <- factor(as.character(block_level),levels=object$model$xlevels[[object$block]])
    p <- as.numeric(stats::predict(object$model,newdata=nd)); if(any(!is.finite(p))) .rf_stop('Nonfinite grid predictions.')
    ih <- inside(Z); shown <- if(region=='hull') ih else rep(TRUE,nrow(Z))
    feasible <- if(is.null(response_range)) shown else shown & p>=response_range[1] & p<=response_range[2]
    data.frame(x=D[,1],y=D[,2],z=D[,3],predicted=p,inside_hull=ih,shown=shown,feasible=feasible,display=ifelse(shown,p,NA_real_))
  }
  grid <- prepare(as.matrix(expand.grid(axis,axis,axis,KEEP.OUT.ATTRS=FALSE)))
  planar <- as.matrix(expand.grid(axis,axis,KEEP.OUT.ATTRS=FALSE)); cuts <- lapply(seq_along(cut),function(i) {
    p <- prepare(cbind(planar,cut[i])); p$slice_id <- i; p
  })
  slices <- do.call(rbind,cuts)
  keep <- if(is.null(object$block)) rep(TRUE,nrow(obs)) else as.character(object$data[[object$block]])==as.character(block_level)
  keep <- keep & apply(abs(oz)<=1+tol,1,all)
  d <- convert(obs[keep,,drop=FALSE]); observed <- data.frame(x=d[,1],y=d[,2],z=d[,3],observed=object$data[[object$response]][keep],row_id=rownames(object$data)[keep])
  on_cuts <- function(d,Z) {
    out <- lapply(seq_along(cut),function(i) {a <- d[abs(Z-cut[i])<=tol,,drop=FALSE]; a$slice_id <- rep.int(i,nrow(a)); a})
    do.call(rbind,out)
  }
  obs_slices <- on_cuts(observed,oz[keep,3])
  extrema <- rsm_efficiency_extrema(object,block_level=block_level)$technical
  a <- rbind(extrema$maximum$solution_analysis[order],extrema$minimum$solution_analysis[order],ca$representative_analysis[order]); colnames(a) <- order
  kind <- c('box_maximum','box_minimum','stationary'); p <- c(extrema$maximum$predicted,extrema$minimum$predicted,ca$stationary_response)
  valid <- c(TRUE,TRUE,ca$status=='unique') & apply(is.finite(a),1,all) & is.finite(p)
  a <- a[valid,,drop=FALSE]; q <- normalize(a); d <- convert(a); ib <- apply(abs(q)<=1+tol,1,all); ih <- inside(q)
  if(any(!is.finite(d))) .rf_stop('Point conversion overflow; use analysis units.')
  pts <- data.frame(kind=kind[valid],x=d[,1],y=d[,2],z=d[,3],predicted=p[valid],inside_box=ib,inside_hull=ih,
                    shown=ib & (if(region=='hull') ih else TRUE),stringsAsFactors=FALSE)
  point_slices <- on_cuts(pts[pts$shown,,drop=FALSE],q[pts$shown,3])
  structure(list(grid=grid,slices=slices,observed=observed,observed_slices=obs_slices,points=pts,point_slices=point_slices,
    factors=order,response=object$response,units=units,region=region,block_level=block_level,n=as.integer(n),axes=axes,
    slice_factor=slice_factor,slice_levels=slice_levels,response_range=response_range,observations_omitted=sum(!keep),hull_available=!is.null(H),
    note='Pooled observed hull; exact cuts in requested units; markers only on cut within normalized tolerance. Node-based masks are approximate. Box extrema are not hull extrema. Volume and isosurface rendering use the full box only.'),class='rsmFlow_surface3d')
}

#' Plot three-factor planar cuts or interactive response volumes
#' @param object Prepared rsm_surface3d_data object.
#' @param kind Slice contour, slice feasibility, volume, isosurface or feasible nodes.
#' @param language Portuguese or English.
#' @param interactive Convert planar plots to plotly; 3D kinds always use plotly.
#' @param bins Number of contour intervals (2 to 30).
#' @param labels Named factor and response axis labels.
#' @param iso_range Ordered finite iso-value endpoints; defaults to inner grid range.
#' @param surface_count Number of levels in volumetric rendering (2 to 25).
#' @return A ggplot or plotly widget.
#' @export
rsm_plot_surface3d <- function(object,kind=c('slices','feasible','volume','isosurface','nodes'),language=c('pt','en'),interactive=FALSE,
                               bins=10L,labels=NULL,iso_range=NULL,surface_count=8L) {
  if(!inherits(object,'rsmFlow_surface3d')) .rf_stop('Use rsm_surface3d_data().')
  kind <- match.arg(kind); language <- match.arg(language)
  if(!is.logical(interactive)||length(interactive)!=1L||is.na(interactive)) .rf_stop('interactive must be logical.')
  if(!is.numeric(bins)||length(bins)!=1L||!is.finite(bins)||bins!=floor(bins)||bins<2||bins>30) .rf_stop('bins must be an integer from 2 to 30.')
  if(!is.numeric(surface_count)||length(surface_count)!=1L||!is.finite(surface_count)||surface_count!=floor(surface_count)||surface_count<2||surface_count>25) .rf_stop('surface_count must be an integer from 2 to 25.')
  nm <- c(object$factors,object$response); labs <- setNames(nm,nm)
  if(!is.null(labels)) {
    if(!is.character(labels)||is.null(names(labels))||anyNA(labels)||anyDuplicated(names(labels))||!all(names(labels)%in%nm)) .rf_stop('labels must be named by factor or response.')
    labs[names(labels)] <- labels
  }
  tr <- function(pt,en) .rf_plot_text(language,pt,en); ax <- unname(labs[object$factors]); ay <- unname(labs[object$response])
  unit <- if(object$units=='original') tr('Unidades originais','Original units') else tr('Coordenadas de ajuste','Analysis coordinates')
  title <- if(is.null(object$block_level)) ay else paste0(ay,' (',tr('bloco','block'),': ',object$block_level,')')
  cap <- paste(unit,tr('Malha discreta; extremos da caixa, n\u00e3o do casco.','Discrete grid; box extrema, not hull extrema.'))
  if(object$region=='flag_hull') cap <- paste(cap,tr('Caixa exibida sem recorte pelo casco.','Box displayed without hull clipping.'))
  if(object$region!='box') cap <- paste(cap,if(object$hull_available) tr('Casco observado de todos os blocos.','Observed hull pooled across blocks.') else tr('Casco indispon\u00edvel.','Hull unavailable.'))
  type <- c(box_maximum=tr('M\u00e1ximo da caixa','Box maximum'),box_minimum=tr('M\u00ednimo da caixa','Box minimum'),stationary=tr('Estacion\u00e1rio','Stationary'))
  if(kind%in%c('volume','isosurface','nodes')) {
    .rf_graphics_required('plotly'); d <- object$grid
    if(kind!='nodes') {
      if(object$region!='box') .rf_stop('For volume/isosurface use region="box"; use slices or nodes for hull-aware display.')
      r <- range(d$predicted); if(diff(r)<=100*.Machine$double.eps*max(abs(r),.Machine$double.xmin)) .rf_stop('Constant response field: no distinct isosurfaces.')
      if(is.null(iso_range)) iso_range <- r[1]+diff(r)*c(.1,.9)
      if(!is.numeric(iso_range)||length(iso_range)!=2L||any(!is.finite(iso_range))||iso_range[1]>=iso_range[2]||iso_range[1]<r[1]||iso_range[2]>r[2]) .rf_stop('iso_range must be increasing within the sampled response range.')
      p <- plotly::plot_ly(x=d$x,y=d$y,z=d$z,value=d$predicted,type=kind,isomin=iso_range[1],isomax=iso_range[2],
        surface=list(count=as.integer(surface_count)),opacity=if(kind=='volume') .12 else .45,colorscale='Viridis',colorbar=list(title=ay),name=ay,
        caps=list(x=list(show=FALSE),y=list(show=FALSE),z=list(show=FALSE)))
      cap <- paste(cap,tr('Caixa completa; n\u00e3o recortada por limites da resposta ou casco.','Full box; not clipped to response limits or hull.'))
    } else {
      d <- d[d$feasible,,drop=FALSE]; if(!nrow(d)) .rf_stop('No feasible sampled nodes.')
      p <- plotly::plot_ly(x=d$x,y=d$y,z=d$z,type='scatter3d',mode='markers',name=tr('N\u00f3s vi\u00e1veis','Feasible nodes'),marker=list(size=2,color=d$predicted,colorscale='Viridis',showscale=TRUE,colorbar=list(title=ay),opacity=.6))
      cap <- paste(cap,tr('N\u00f3s, n\u00e3o volume cont\u00ednuo; marcadores n\u00e3o implicam viabilidade.','Nodes, not a continuous volume; markers do not imply feasibility.'))
    }
    o <- object$observed; pts <- object$points[object$points$shown,,drop=FALSE]
    if(nrow(o)) p <- plotly::add_trace(p,x=o$x,y=o$y,z=o$z,text=paste(ay,o$observed),type='scatter3d',mode='markers',name=tr('Observado','Observed'),marker=list(size=3,color='#222222'),inherit=FALSE)
    for(i in seq_len(nrow(pts))) p <- plotly::add_trace(p,x=pts$x[i],y=pts$y[i],z=pts$z[i],text=paste(ay,pts$predicted[i]),type='scatter3d',mode='markers',name=unname(type[pts$kind[i]]),marker=list(size=5,symbol='diamond',color=c(box_maximum='#D55E00',box_minimum='#0072B2',stationary='#CC79A7')[[pts$kind[i]]]),inherit=FALSE)
    return(plotly::layout(p,title=title,scene=list(xaxis=list(title=ax[1],range=range(object$axes[,1])),yaxis=list(title=ax[2],range=range(object$axes[,2])),zaxis=list(title=ax[3],range=range(object$axes[,3])),aspectmode='cube'),annotations=list(list(text=cap,xref='paper',yref='paper',x=0,y=-.1,showarrow=FALSE)),margin=list(b=95)))
  }
  .rf_graphics_required('ggplot2'); x <- y <- display <- feasible <- label <- panel <- NULL
  d <- object$slices; o <- object$observed_slices; pts <- object$point_slices
  lev <- paste0(ax[3],' = ',format(object$slice_levels,digits=15,trim=TRUE),' [',seq_along(object$slice_levels),']')
  d$panel <- factor(lev[d$slice_id],levels=lev); o$panel <- factor(lev[o$slice_id],levels=lev); pts$panel <- factor(lev[pts$slice_id],levels=lev)
  pts$label <- factor(unname(type[pts$kind]),levels=unname(type)); if(!any(d$shown)) .rf_stop('No displayed slice nodes; change cuts or region.')
  p <- ggplot2::ggplot(d,ggplot2::aes(x=x,y=y))
  if(kind=='feasible') {
    d$feasible <- factor(ifelse(!d$shown,NA,ifelse(d$feasible,'yes','no')),levels=c('no','yes')); p <- ggplot2::ggplot(d,ggplot2::aes(x=x,y=y))+ggplot2::geom_tile(ggplot2::aes(fill=feasible))+ggplot2::scale_fill_manual(values=c(no='#D9D9D9',yes='#009E73'),labels=c(tr('N\u00e3o','No'),tr('Sim','Yes')),na.value='white',na.translate=FALSE,name=tr('Vi\u00e1vel','Feasible'),drop=FALSE)
    cap <- paste(cap,tr('Marcadores n\u00e3o implicam viabilidade.','Markers do not imply feasibility.'))
  } else {
    r <- range(d$display,na.rm=TRUE); p <- p+ggplot2::geom_tile(ggplot2::aes(fill=display))+ggplot2::scale_fill_viridis_c(name=ay,na.value='white',limits=r)
    if(diff(r)>100*.Machine$double.eps*max(abs(r),.Machine$double.xmin)) {
      br <- seq(r[1],r[2],length.out=bins+1L)[-c(1,bins+1L)]; n <- object$n; a <- seq_len(n-1L); b <- a+1L
      has_crossing <- vapply(seq_along(lev),function(i) {
        z <- matrix(d$display[d$slice_id==i],nrow=n); u <- z[a,a,drop=FALSE]; v <- z[b,a,drop=FALSE]; w <- z[a,b,drop=FALSE]; t <- z[b,b,drop=FALSE]
        lo <- pmin(u,v,w,t); hi <- pmax(u,v,w,t)
        any(vapply(br,function(q) any(lo<q & hi>q,na.rm=TRUE),logical(1)))
      },logical(1))
      if(any(has_crossing)) p <- p+ggplot2::geom_contour(data=d[d$slice_id%in%which(has_crossing),,drop=FALSE],ggplot2::aes(z=display),breaks=br,colour='grey20',linewidth=.3,na.rm=TRUE)
    }
  }
  if(nrow(o)) p <- p+ggplot2::geom_point(data=o,ggplot2::aes(x=x,y=y),inherit.aes=FALSE,shape=21,fill='white',colour='black',size=1.8)
  if(nrow(pts)) p <- p+ggplot2::geom_point(data=pts,ggplot2::aes(x=x,y=y,shape=label),inherit.aes=FALSE,colour='black',fill='#F0E442',size=3)+ggplot2::scale_shape_manual(values=setNames(c(24,25,23),unname(type)),name=NULL)
  p <- p+ggplot2::facet_wrap(~panel,drop=FALSE)+ggplot2::coord_cartesian(xlim=range(object$axes[,1]),ylim=range(object$axes[,2]),expand=FALSE)+ggplot2::labs(x=ax[1],y=ax[2],title=title,caption=paste(cap,tr('C\u00edrculos: ensaios no corte (toler\u00e2ncia geom\u00e9trica).','Circles: runs on the cut (geometric tolerance).')))+rsm_publication_theme()
  if(interactive) {.rf_graphics_required('plotly'); return(plotly::ggplotly(p))}; p
}
