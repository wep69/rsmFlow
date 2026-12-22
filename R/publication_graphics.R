.rf_graphics_required <- function(package) {
  if(!requireNamespace(package,quietly=TRUE)) .rf_stop('Install optional package ',package,' to use this graphical function.')
}
.rf_plot_language <- function(language) match.arg(language,c('pt','en'))
.rf_plot_text <- function(language,pt,en) if(language=='pt') pt else en

#' Publication-oriented ggplot2 theme
#' @param base_size Base text size in points.
#' @param base_family Font family; empty uses the device default.
#' @return A ggplot2 theme, with white background, readable axes and top legend.
#' @export
rsm_publication_theme <- function(base_size=11,base_family='') {
  .rf_graphics_required('ggplot2')
  if(!is.numeric(base_size)||length(base_size)!=1L||!is.finite(base_size)||base_size<=0||!is.character(base_family)||length(base_family)!=1L||is.na(base_family)) .rf_stop('Invalid base_size or base_family.')
  ggplot2::theme_bw(base_size=base_size,base_family=base_family)+ggplot2::theme(panel.grid.minor=ggplot2::element_blank(),panel.grid.major=ggplot2::element_line(colour='grey90'),legend.position='top',legend.title=ggplot2::element_text(face='bold'),plot.title=ggplot2::element_text(face='bold'),plot.caption=ggplot2::element_text(hjust=0,colour='grey30'),strip.background=ggplot2::element_rect(fill='grey95'),strip.text=ggplot2::element_text(face='bold'))
}

#' Publication plots of design dispersion, with Portuguese or English labels
#' @param object Result of rsm_design_dispersion.
#' @param kind FDS, DFDS, VDG or DVDG.
#' @param language Portuguese (pt) or English (en).
#' @param interactive Return a plotly widget rather than ggplot.
#' @param base_size,base_family Theme font settings.
#' @return ggplot object or plotly widget. Radial plots facet by design.
#' @export
rsm_plot_design_dispersion <- function(object,kind=c('FDS','VDG','DFDS','DVDG'),language=c('pt','en'),interactive=FALSE,base_size=11,base_family='') {
  .rf_graphics_required('ggplot2'); kind <- match.arg(kind); language <- .rf_plot_language(language[1L]);
  if(!is.logical(interactive)||length(interactive)!=1L||is.na(interactive)) .rf_stop('interactive must be logical.')
  if(!is.list(object)||is.null(object$status)||!all(c('curves','radial','region')%in%names(object))) .rf_stop('Use output from rsm_design_dispersion.')
  fraction <- value <- design <- radius <- q05 <- q95 <- mean <- minimum <- maximum <- NULL
  tr <- function(pt,en) .rf_plot_text(language,pt,en)
  is_diff <- kind%in%c('DFDS','DVDG')
  y <- if(is_diff) tr('Vari\u00e2ncia escalada da diferen\u00e7a','Scaled variance of response difference') else tr('Vari\u00e2ncia de predi\u00e7\u00e3o escalada','Scaled prediction variance')
  title <- switch(kind,FDS=tr('Fra\u00e7\u00e3o do espa\u00e7o experimental (FDS)','Fraction of design space (FDS)'),DFDS=tr('Fra\u00e7\u00e3o do espa\u00e7o: diferen\u00e7as (DFDS)','Difference fraction of design space (DFDS)'),VDG=tr('Dispers\u00e3o da vari\u00e2ncia (VDG)','Variance dispersion graph (VDG)'),DVDG=tr('Dispers\u00e3o da vari\u00e2ncia de diferen\u00e7as (DVDG)','Difference variance dispersion graph (DVDG)'))
  if(kind%in%c('FDS','DFDS')) {
    d <- object$curves; if(is.null(d)||!nrow(d)) .rf_stop('No estimable design curves.')
    d <- d[d$kind==kind,,drop=FALSE]; ltypes <- rep(c('solid','dashed','dotted','dotdash','longdash','twodash'),length.out=length(unique(d$design)))
    p <- ggplot2::ggplot(d,ggplot2::aes(x=fraction,y=value,colour=design,linetype=design))+ggplot2::geom_step(linewidth=.65,direction='vh')+ggplot2::scale_colour_viridis_d(end=.88)+ggplot2::scale_linetype_manual(values=ltypes)+ggplot2::scale_x_continuous(limits=c(0,1),breaks=seq(0,1,.2))+ggplot2::labs(x=tr('Fra\u00e7\u00e3o do espa\u00e7o','Fraction of design space'),colour=tr('Delineamento','Design'),linetype=tr('Delineamento','Design'))
    cap <- tr('Distribui\u00e7\u00e3o emp\u00edrica em pontos comuns; menor vari\u00e2ncia \u00e9 prefer\u00edvel.','Empirical distribution on shared points; lower variance is preferable.')
  } else {
    d <- object$radial; if(is.null(d)||!nrow(d)) .rf_stop('No estimable radial curves.')
    d <- d[d$kind==kind,,drop=FALSE]
    p <- ggplot2::ggplot(d,ggplot2::aes(x=radius,y=mean))+ggplot2::geom_ribbon(ggplot2::aes(ymin=q05,ymax=q95),fill='#0072B2',alpha=.22)+ggplot2::geom_line(colour='#0072B2',linewidth=.75)+ggplot2::geom_point(colour='#0072B2',size=1.1)+ggplot2::geom_line(ggplot2::aes(y=minimum),linetype=2,colour='grey35',linewidth=.45)+ggplot2::geom_line(ggplot2::aes(y=maximum),linetype=2,colour='grey35',linewidth=.45)+ggplot2::facet_wrap(~design)+ggplot2::labs(x=tr('Raio (unidades codificadas)','Radius (coded units)'))
    cap <- tr('Linha: m\u00e9dia; faixa: quantis 5% e 95%; tracejado: extremos amostrados.','Line: mean; band: 5th and 95th percentiles; dashed: sampled extremes.')
    if(object$region=='cube') cap <- paste(cap,tr('Apenas esfera inscrita.','Inscribed ball only.'))
  }
  if(any(object$status$status!='ok')) cap <- paste(cap,tr('Delineamentos deficientes em posto omitidos.','Rank-deficient designs omitted.'))
  p <- p+ggplot2::labs(title=title,y=y,caption=cap)+rsm_publication_theme(base_size,base_family)
  if(interactive) {.rf_graphics_required('plotly'); return(plotly::ggplotly(p))}; p
}

#' Export a static publication plot
#' @param plot A ggplot object.
#' @param filename Output filename with pdf, png or tif/tiff extension.
#' @param width,height Dimensions in inches.
#' @param dpi Raster resolution; ignored for vector PDF.
#' @param overwrite Permit overwriting an existing file.
#' @return Invisibly, normalized file path. Device availability is platform dependent.
#' @export
rsm_save_figure <- function(plot,filename,width=7,height=5,dpi=600,overwrite=FALSE) {
  .rf_graphics_required('ggplot2')
  if(!inherits(plot,'ggplot')) .rf_stop('plot must be a static ggplot object.')
  if(!is.character(filename)||length(filename)!=1L||is.na(filename)||!nzchar(filename)) .rf_stop('Specify a filename.')
  for(x in list(width,height,dpi)) if(!is.numeric(x)||length(x)!=1L||!is.finite(x)||x<=0) .rf_stop('Dimensions and DPI must be positive.')
  if(!is.logical(overwrite)||length(overwrite)!=1L||is.na(overwrite)) .rf_stop('overwrite must be logical.')
  ext <- tolower(tools::file_ext(filename)); if(!ext%in%c('pdf','png','tif','tiff')) .rf_stop('Use PDF, PNG or TIFF.')
  if(file.exists(filename)&&!overwrite) .rf_stop('File exists; set overwrite=TRUE to replace.')
  if(!dir.exists(dirname(filename))) .rf_stop('Output directory does not exist.')
  device <- if(ext=='tif') 'tiff' else ext
  ggplot2::ggsave(filename=filename,plot=plot,device=device,width=width,height=height,units='in',dpi=dpi,bg='white')
  if(!file.exists(filename)||is.na(file.info(filename)$size)||file.info(filename)$size<=0) .rf_stop('Graphic export produced no nonempty file.')
  invisible(normalizePath(filename,mustWork=TRUE))
}
