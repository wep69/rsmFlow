.rf_08d_fixture <- function() {
  d <- expand.grid(N=seq(0,100,25),P=seq(0,50,12.5))
  d$a <- 10-((d$N-60)/50)^2-((d$P-20)/25)^2+.03*sin(seq_len(nrow(d)))
  d$b <- 8-((d$N-30)/50)^2-((d$P-40)/25)^2+.02*cos(seq_len(nrow(d)))
  m <- rsm_fit_many(d,c('a','b'),c('N','P'),coding='auto',select=FALSE)
  list(m=m,g=c(a='max',b='max'),l=list(a=list(low=6,high=10),b=list(low=4,high=8)))
}
test_that('Pareto plot preserves sampled membership and candidate alignment', {
  skip_if_not_installed('ggplot2','3.4.0'); f <- .rf_08d_fixture()
  a <- rsm_multi_compare(f$m,f$g,f$l,grid_n=7,region='box',response_bounds=list(a=c(8,Inf)))
  p <- rsm_plot_multiobjective(a,'pareto',axes=c('b','a'),language='en')
  expect_equal(p$layers[[3]]$data$x,unname(a$predictions[a$pareto,'b']))
  expect_equal(nrow(p$layers[[1]]$data),sum(!a$candidates$feasible)); expect_no_error(ggplot2::ggplot_build(p))
  a$pareto <- which(!a$candidates$feasible)[1]; expect_error(rsm_plot_multiobjective(a),'indices')
})
test_that('desirability keeps a common zero to one scale and original factor axes', {
  skip_if_not_installed('ggplot2','3.4.0'); f <- .rf_08d_fixture(); a <- rsm_multi_compare(f$m,f$g,f$l,grid_n=7,region='box')
  for(r in list(NULL,'a')) {p <- rsm_plot_multiobjective(a,'desirability',axes=c('P','N'),response=r)
    expect_equal(p$layers[[2]]$data$score,if(is.null(r)) a$candidates$desirability else unname(a$individual[,'a']))
    expect_equal(p$scales$get_scales('colour')$limits,c(0,1)); expect_no_error(ggplot2::ggplot_build(p))}
  expect_error(rsm_plot_multiobjective(a,'desirability',axes=c('N','N')),'distinct')
})
test_that('sensitivity preserves failed scenarios and does not compare incompatible scores', {
  skip_if_not_installed('ggplot2','3.4.0'); f <- .rf_08d_fixture(); a <- rsm_multi_sensitivity(f$m,list(base=list(goals=f$g,limits=f$l,grid_n=5,region='box'),failure=list(goals=f$g,limits=f$l,grid_n=5,region='box',response_bounds=list(a=c(100,Inf)))))
  for(k in c('responses','factors')) {p <- rsm_plot_multi_sensitivity(a,k,'en'); expect_equal(levels(p$data$scenario),c('base','failure')); expect_equal(nrow(p$data),8L); expect_match(p$labels$caption,'failure'); expect_no_error(ggplot2::ggplot_build(p))}
})
test_that('economic sensitivity displays both profit evaluations', {
  skip_if_not_installed('ggplot2','3.4.0'); f <- .rf_08d_fixture(); a <- rsm_economic_sensitivity(f$m$fits$a,c(1,2),c(N=.01,P=.02))
  p <- rsm_plot_economic_sensitivity(a,'profit','en'); expect_equal(p$data$value,c(a$summary$maximum_profit,a$summary$profit_at_technical_max)); expect_no_error(ggplot2::ggplot_build(p))
  q <- rsm_plot_economic_sensitivity(a,'factors'); expect_equal(nrow(q$data),4L); expect_no_error(ggplot2::ggplot_build(q))
})
test_that('bootstrap plots preserve atoms, failures and unavailable BCa intervals', {
  skip_if_not_installed('ggplot2','3.4.0'); R <- cbind(D=c(rep(0,10),rep(1,12),NA_real_),empty=rep(NA_real_,23),flat=rep(2,23)); est <- c(D=.5,empty=NA_real_,flat=2)
  a <- list(estimate=est,replicates=R,intervals=rsm_bootstrap_intervals(est,R,min_valid=.9),conf=.95)
  p <- rsm_plot_bootstrap(a,kind='ecdf'); expect_true('empty (0/23)'%in%levels(p$layers[[2]]$data$panel)); expect_equal(max(p$data$probability[p$data$panel=='D (22/23)' & p$data$value==0]),10/22); expect_no_error(ggplot2::ggplot_build(p))
  q <- rsm_plot_bootstrap(a,kind='interval'); expect_equal(nrow(q$layers[[2]]$data),2L); expect_no_error(ggplot2::ggplot_build(q))
  b <- rsm_plot_bootstrap(a,kind='interval',interval='bca'); expect_equal(nrow(b$layers[[2]]$data),0L); expect_no_error(ggplot2::ggplot_build(b))
  a$intervals$valid[1] <- 1; expect_error(rsm_plot_bootstrap(a),'counts')
})
test_that('optional interactive conversion preserves plotly object', {
  skip_if_not_installed('ggplot2','3.4.0'); skip_if_not_installed('plotly'); f <- .rf_08d_fixture(); a <- rsm_multi_compare(f$m,f$g,f$l,grid_n=5,region='box')
  expect_s3_class(plotly::plotly_build(rsm_plot_multiobjective(a,interactive=TRUE)),'plotly')
})
