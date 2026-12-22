.rf_08c_fixture <- function(block=FALSE) {
  d <- expand.grid(a=seq(-1,1,.5),b=seq(-1,1,.5),c=seq(-1,1,.5)); d <- d[abs(d$a)+abs(d$b)+abs(d$c)<=1,]
  if(block) {d <- rbind(d,d); d$block <- rep(c('A','B'),each=nrow(d)/2)}
  d$N <- 100+40*d$a; d$P <- 50+10*d$b; d$K <- 30+5*d$c
  d$yield <- 10-(d$a-.2)^2-2*(d$b-.4)^2-3*(d$c+.3)^2+.15*d$a*d$b
  if(block) d$yield <- d$yield+2*(d$block=='B')
  list(data=d,fit=rsm_fit_polynomial(d,'yield',c('N','P','K'),block=if(block)'block' else NULL,coding='auto'))
}
test_that('volume and exact off-grid cuts preserve factor ordering and predictions', {
  a <- .rf_08c_fixture(); s <- rsm_surface3d_data(a$fit,n=11,slice_factor='N',slice_levels=c(93,100),region='box')
  expect_equal(s$factors,c('P','K','N')); expect_equal(nrow(s$grid),1331L); expect_equal(nrow(s$slices),242L)
  expect_equal(s$grid$x[1:11],seq(40,60,length.out=11)); expect_equal(unique(s$slices$z),c(93,100),tolerance=1e-10)
  for(g in list(s$grid,s$slices)) {
    x <- (g$z-100)/40; y <- (g$x-50)/10; z <- (g$y-30)/5
    expect_equal(g$predicted,10-(x-.2)^2-2*(y-.4)^2-3*(z+.3)^2+.15*x*y,tolerance=1e-9)
  }
  expect_equal(unique(s$observed_slices$slice_id),2L); expect_true(all(is.na(s$grid$inside_hull)))
})
test_that('hull and response limits are distinct node masks', {
  a <- .rf_08c_fixture(); s <- rsm_surface3d_data(a$fit,n=11,units='analysis',region='hull',response_range=c(9,Inf))
  g <- s$grid; h <- abs(g$x)+abs(g$y)+abs(g$z)<=1+1e-8
  expect_equal(g$inside_hull,h); expect_equal(is.na(g$display),!h)
  expect_equal(g$feasible,h & g$predicted>=9); expect_true(s$hull_available)
  f <- rsm_surface3d_data(a$fit,n=11,units='analysis',region='flag_hull'); expect_true(all(f$grid$shown)); expect_equal(f$grid$inside_hull,h)
})
test_that('blocks and units preserve response and markers', {
  a <- .rf_08c_fixture(TRUE); expect_error(rsm_surface3d_data(a$fit,n=11),'block_level')
  s <- rsm_surface3d_data(a$fit,n=11,region='box',block_level='A'); t <- rsm_surface3d_data(a$fit,n=11,units='analysis',region='box',block_level='B')
  expect_equal(t$grid$predicted-s$grid$predicted,rep(2,1331),tolerance=1e-9)
  expect_equal(s$grid$z,30+5*t$grid$z,tolerance=1e-9)
  expect_equal(t$observed$observed-s$observed$observed,rep(2,nrow(s$observed)),tolerance=1e-9)
  expect_true(all(s$point_slices$slice_id%in%1:3))
})
test_that('input guards reject invalid slices and grids', {
  a <- .rf_08c_fixture(); expect_error(rsm_surface3d_data(a$fit,n=62),'n must')
  expect_error(rsm_surface3d_data(a$fit,n=11,slice_factor='bad'),'slice_factor')
  expect_error(rsm_surface3d_data(a$fit,n=11,slice_levels=99),'inside')
  expect_error(rsm_surface3d_data(a$fit,n=11,slice_levels=c(30,30)),'distinct')
})
test_that('faceted cut and feasibility plots build with a shared colour scale', {
  skip_if_not_installed('ggplot2','3.4.0'); a <- .rf_08c_fixture(); s <- rsm_surface3d_data(a$fit,n=21,region='hull',slice_levels=c(28,30,32))
  for(l in c('pt','en')) for(k in c('slices','feasible')) {
    p <- rsm_plot_surface3d(s,k,l,labels=c(N='N (kg/ha)')); expect_s3_class(p,'ggplot'); expect_no_error(ggplot2::ggplot_build(p)); expect_equal(p$labels$x,'N (kg/ha)')
  }
})
test_that('plotly volume, iso and feasible node traces use factor axes', {
  skip_if_not_installed('plotly'); a <- .rf_08c_fixture(); s <- rsm_surface3d_data(a$fit,n=11,region='box')
  for(k in c('volume','isosurface','nodes')) {
    p <- plotly::plotly_build(rsm_plot_surface3d(s,k,'en')); expect_s3_class(p,'plotly'); tr <- p$x$data[[1]]
    expect_equal(as.numeric(tr$x),s$grid$x); expect_equal(as.numeric(tr$z),s$grid$z)
    if(k!='nodes') {expect_equal(tr$type,k); expect_equal(as.numeric(tr$value),s$grid$predicted)}
  }
  h <- rsm_surface3d_data(a$fit,n=11,region='hull'); expect_error(rsm_plot_surface3d(h,'volume'),'region=')
  d <- a$data; d$yield <- 1; m <- rsm_fit_polynomial(d,'yield',c('N','P','K'),coding='auto'); expect_error(rsm_plot_surface3d(rsm_surface3d_data(m,n=11,region='box'),'isosurface'),'Constant')
})
