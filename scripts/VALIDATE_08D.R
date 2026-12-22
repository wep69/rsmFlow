library(rsmFlow)
stopifnot(packageVersion('rsmFlow') >= '0.9.0.9003')
if(!requireNamespace('ggplot2',quietly=TRUE)||!requireNamespace('plotly',quietly=TRUE)) stop('Install ggplot2 and plotly for graphical gates.')
d <- expand.grid(N=seq(0,100,25),P=seq(0,50,12.5))
d$a <- 10-((d$N-60)/50)^2-((d$P-20)/25)^2+.03*sin(seq_len(nrow(d)))
d$b <- 8-((d$N-30)/50)^2-((d$P-40)/25)^2+.02*cos(seq_len(nrow(d)))
m <- rsm_fit_many(d,c('a','b'),c('N','P'),coding='auto',select=FALSE)
g <- c(a='max',b='max'); l <- list(a=list(low=6,high=10),b=list(low=4,high=8))
a <- rsm_multi_compare(m,g,l,grid_n=11,region='box')
s <- rsm_multi_sensitivity(m,list(equal=list(goals=g,limits=l,region='box',grid_n=11),yield=list(goals=g,limits=l,importance=c(a=3,b=1),region='box',grid_n=11),infeasible=list(goals=g,limits=l,response_bounds=list(a=c(100,Inf)),region='box',grid_n=11)))
e <- rsm_economic_sensitivity(m$fits$a,c(1,2,3),c(N=.01,P=.02))
b <- rsm_bootstrap_many(m,g,l,B=99,workers=1,seed=123,search_args=list(region='box',grid_n=7))
out <- file.path(getwd(),'validation','08D'); dir.create(out,recursive=TRUE,showWarnings=FALSE)
for(lang in c('pt','en')) {
 p <- list(pareto=rsm_plot_multiobjective(a,'pareto',language=lang),global=rsm_plot_multiobjective(a,'desirability',language=lang),individual=rsm_plot_multiobjective(a,'desirability',response='a',language=lang),sensitivity=rsm_plot_multi_sensitivity(s,language=lang),coordinates=rsm_plot_multi_sensitivity(s,'factors',lang),profit=rsm_plot_economic_sensitivity(e,language=lang),economic_factors=rsm_plot_economic_sensitivity(e,'factors',lang),ecdf=rsm_plot_bootstrap(b,c('opt_N','opt_P','desirability'),language=lang),interval=rsm_plot_bootstrap(b,c('opt_N','opt_P','desirability'),'interval',language=lang))
 for(n in names(p)) {
  stopifnot(inherits(p[[n]],'ggplot')); ggplot2::ggplot_build(p[[n]])
  for(ext in c('pdf','png','tiff')) rsm_save_figure(p[[n]],file.path(out,paste(n,lang,ext,sep='.')),width=8,height=5,dpi=600,overwrite=TRUE)
  w <- plotly::plotly_build(plotly::ggplotly(p[[n]])); stopifnot(inherits(w,'plotly'))
  if(requireNamespace('htmlwidgets',quietly=TRUE)) htmlwidgets::saveWidget(w,file.path(out,paste(n,lang,'html',sep='.')),selfcontained=FALSE)
 }
}
cat('08D graphical validator completed; inspect output and warnings manually.\n')
