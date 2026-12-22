# rsmFlow 0.99.0.9002; simulated data; R runtime not validated.
library(rsmFlow)
set.seed(101)
d <- expand.grid(N=c(0,25,50,75,100),
                 P=c(0,12.5,25,37.5,50), rep=1:2)
d$a <- with(d,10-((N-60)/50)^2-((P-20)/25)^2) +
  rnorm(nrow(d),0,.08)
d$b <- with(d,8-((N-30)/50)^2-((P-40)/25)^2) +
  rnorm(nrow(d),0,.08)
f <- rsm_fit_polynomial(d,'a',c('N','P'),
                       coding='auto',select=FALSE)

rsm_design_audit(f)
rsm_polynomial_anova(f)
rsm_fit_statistics(f)
cv <- rsm_cv_polynomial(f,folds=5,seed=101)
cv$fold_status
rsm_predict_original(f,data.frame(N=50,P=25),
                     interval='confidence')

rsm_canonical_details(f)
rsm_ridge_restricted(f,radii=c(0,.5,1))
e <- rsm_efficiency_extrema(f,response_price=1000,
                          factor_cost=c(N=3,P=2))
e$technical$maximum
e$economic$maximum
b <- rsm_bootstrap_polynomial(f,B=99,seed=104)
b$intervals
table(b$status)

m <- rsm_fit_many(d,c('a','b'),c('N','P'),
                  coding='auto',select=FALSE,
                  sample_policy='common')
g <- c(a='max',b='max')
L <- list(a=list(low=6,high=10),
          b=list(low=4,high=8))
s <- rsm_multi_compare(m,g,L,grid_n=7,region='hull')
s$solutions
rsm_multi_contract(m)
rsm_response_dependence(m,sample='common')$matrices

out <- Sys.getenv('RSMFLOW_MANUAL_OUT',unset=tempdir())
s2 <- rsm_surface2d_data(f,n=31,region='hull')
tabs <- rsm_report_tables(f,'fit',language='pt')
if (requireNamespace('ggplot2',quietly=TRUE) &&
    packageVersion('ggplot2') >= '3.4.0') {
  p <- rsm_plot_surface2d(s2,'contour','pt',
       labels=c(N='N (kg/ha)',P='P (kg/ha)'))
  rsm_save_figure(p,file.path(out,'rsm-contour.pdf'),
                  overwrite=TRUE)
} else message('SKIP: ggplot2 >= 3.4.0 required')
if (requireNamespace('openxlsx',quietly=TRUE)) {
  rsm_export_table(tabs[[1]],
    file.path(out,'rsm-table.xlsx'),overwrite=TRUE)
} else message('SKIP: openxlsx required')

r <- rsm_regularized_fit(d,'a',c('N','P'),
                         method='ridge',lambda=.01)
rsm_regularized_predict(r,d[1:3,])
rcv <- rsm_regularized_cv(d,'a',c('N','P'),
          methods=c('ols','ridge','lasso'),
          lambdas=c(.01,.1),outer=3,inner=2,seed=111)
rcv$summary
rcv$fold_status
sessionInfo()
