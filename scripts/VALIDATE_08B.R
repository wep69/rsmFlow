library(rsmFlow)
stopifnot(packageVersion('rsmFlow') >= '0.9.0.9001')
if(!requireNamespace('ggplot2',quietly=TRUE)||!requireNamespace('plotly',quietly=TRUE)) stop('Install ggplot2 and plotly for the graphical gates.')
d <- expand.grid(x=seq(-1,1,.5),z=seq(-1,1,.5)); d <- d[abs(d$x)+abs(d$z)<=1,]
d$N <- 100+40*d$x; d$P <- 50+10*d$z; d$yield <- 10-(d$x-.7)^2-2*(d$z-.7)^2+.15*d$x*d$z
m <- rsm_fit_polynomial(d,'yield',c('N','P'),coding='auto')
out <- file.path(getwd(),'validation','08B'); dir.create(out,recursive=TRUE,showWarnings=FALSE)
for(region in c('box','hull')) {
 s <- rsm_surface2d_data(m,n=61,region=region,response_range=c(9,Inf))
 stopifnot(nrow(s$grid)==61^2,all(is.finite(s$grid$predicted)))
 for(lang in c('pt','en')) {
  for(k in c('contour','feasible')) {
   p <- rsm_plot_surface2d(s,k,lang,labels=c(N='N (kg/ha)',P='P (kg/ha)'))
   for(ext in c('pdf','png','tiff')) rsm_save_figure(p,file.path(out,paste(region,k,lang,ext,sep='.')),width=6,height=4,dpi=600,overwrite=TRUE)
  }
  p <- plotly::plotly_build(rsm_plot_surface2d(s,'surface',lang))
  stopifnot(inherits(p,'plotly'))
  if(requireNamespace('htmlwidgets',quietly=TRUE)) htmlwidgets::saveWidget(p,file.path(out,paste(region,lang,'html',sep='.')),selfcontained=FALSE)
 }
}
cat('08B validator completed. Inspect all figures and widgets manually.\n')
