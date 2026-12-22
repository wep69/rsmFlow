library(rsmFlow)
stopifnot(packageVersion('rsmFlow') >= '0.9.0.9002')
if(!requireNamespace('ggplot2',quietly=TRUE)||!requireNamespace('plotly',quietly=TRUE)) stop('Install ggplot2 and plotly for graphical gates.')
d <- expand.grid(a=seq(-1,1,.5),b=seq(-1,1,.5),c=seq(-1,1,.5)); d <- d[abs(d$a)+abs(d$b)+abs(d$c)<=1,]
d$N <- 100+40*d$a; d$P <- 50+10*d$b; d$K <- 30+5*d$c; d$yield <- 10-(d$a-.2)^2-2*(d$b-.4)^2-3*(d$c+.3)^2+.15*d$a*d$b
m <- rsm_fit_polynomial(d,'yield',c('N','P','K'),coding='auto')
out <- file.path(getwd(),'validation','08C'); dir.create(out,recursive=TRUE,showWarnings=FALSE)
for(region in c('box','hull')) {
 s <- rsm_surface3d_data(m,n=31,slice_levels=c(27,30,33),region=region,response_range=c(9,Inf)); stopifnot(nrow(s$grid)==31^3,nrow(s$slices)==3*31^2)
 for(lang in c('pt','en')) {
  for(k in c('slices','feasible')) {
   p <- rsm_plot_surface3d(s,k,lang,labels=c(N='N (kg/ha)',P='P (kg/ha)',K='K (kg/ha)'))
   for(ext in c('pdf','png','tiff')) rsm_save_figure(p,file.path(out,paste(region,k,lang,ext,sep='.')),width=8,height=5,dpi=600,overwrite=TRUE)
  }
  for(k in if(region=='box') c('volume','isosurface','nodes') else 'nodes') {
   p <- plotly::plotly_build(rsm_plot_surface3d(s,k,lang)); stopifnot(inherits(p,'plotly'))
   if(requireNamespace('htmlwidgets',quietly=TRUE)) htmlwidgets::saveWidget(p,file.path(out,paste(region,k,lang,'html',sep='.')),selfcontained=FALSE)
  }
 }
}
cat('08C validator completed. Inspect figures and WebGL widgets manually.\n')
