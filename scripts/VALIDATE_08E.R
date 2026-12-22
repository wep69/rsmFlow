library(rsmFlow)
stopifnot(packageVersion('rsmFlow') >= '0.9.0.9004')
for(p in c('officer','flextable','openxlsx')) if(!requireNamespace(p,quietly=TRUE)) stop('Install ',p,' for the 08E export gate.')
d <- expand.grid(N=seq(0,100,25),P=seq(0,50,12.5)); d <- rbind(d,d[13,]); d$a <- 10-((d$N-60)/50)^2-((d$P-20)/25)^2+.03*sin(seq_len(nrow(d))); d$b <- 8-((d$N-30)/50)^2-((d$P-40)/25)^2+.02*cos(seq_len(nrow(d)))
m <- rsm_fit_many(d,c('a','b'),c('N','P'),coding='auto',select=FALSE)
g <- c(a='max',b='max'); l <- list(a=list(low=6,high=10),b=list(low=4,high=8))
a <- rsm_multi_compare(m,g,l,grid_n=7,region='box')
b <- rsm_bootstrap_many(m,g,l,B=39,workers=1,seed=123,search_args=list(region='box',grid_n=5))
x <- c('x','z','w'); designs <- list(CCF=rsm_classical_design(x,'ccf'),BBD=rsm_classical_design(x,'bbd')); dc <- rsm_design_criteria(designs,x,samples=1000)
out <- file.path(getwd(),'validation','08E'); dir.create(out,recursive=TRUE,showWarnings=FALSE)
# Each report is exported in all three formats. Select focused columns for very wide reports.
for(lang in c('pt','en')) {
  reports <- c(rsm_report_tables(m$fits$a,'fit',language=lang),rsm_report_tables(m,'multi',language=lang),rsm_report_tables(dc,'design',language=lang),rsm_report_tables(b,'bootstrap',language=lang),rsm_report_tables(a,'multiobjective',language=lang))
  for(n in names(reports)) {
    t <- reports[[n]]; stopifnot(inherits(t,'rsmFlow_table')); stem <- file.path(out,paste(n,lang,sep='_'))
    rsm_export_table(t,paste0(stem,'.xlsx'),overwrite=TRUE)
    if(ncol(t$raw)>9L) {
      # Paginate columns into independent, explicitly labeled views; keep first ID on each page.
      pages <- split(seq.int(2L,ncol(t$raw)),ceiling(seq_len(ncol(t$raw)-1L)/8L));
    } else pages <- list(seq.int(2L,ncol(t$raw)))
    for(k in seq_along(pages)) {
      cols <- if(ncol(t$raw)==1L) 1L else c(1L,pages[[k]])
      sub <- rsm_scientific_table(t$raw,title=paste0(t$title,if(length(pages)>1L) paste0(' (',k,'/',length(pages),')') else ''),notes=t$notes,language=lang,labels=t$labels,columns=names(t$raw)[cols])
      for(ext in c('docx','tex')) rsm_export_table(sub,paste0(stem,'_',k,'.',ext),overwrite=TRUE)
    }
  }
}
cat('08E table validator completed; inspect Word layout, Excel data and LaTeX compilation.\n')
