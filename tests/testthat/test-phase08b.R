.rf_08b_fixture <- function(block=FALSE) {
  d <- expand.grid(x=seq(-1,1,.5),z=seq(-1,1,.5)); d <- d[abs(d$x)+abs(d$z)<=1,]
  if(block) {d <- rbind(d,d); d$block <- rep(c('A','B'),each=nrow(d)/2)}
  d$N <- 100+40*d$x; d$P <- 50+10*d$z
  d$yield <- 10-(d$x-.7)^2-2*(d$z-.7)^2+.15*d$x*d$z
  if(block) d$yield <- d$yield+2*(d$block=='B')
  list(data=d,fit=rsm_fit_polynomial(d,'yield',c('N','P'),block=if(block)'block' else NULL,coding='auto'))
}
test_that('two-factor grid preserves coding, orientation and analytical predictions', {
  a <- .rf_08b_fixture(); s <- rsm_surface2d_data(a$fit,n=21,response_range=c(9,Inf)); t <- rsm_surface2d_data(a$fit,n=21,units='analysis')
  expect_equal(nrow(s$grid),441L); expect_equal(s$grid$x,100+40*t$grid$x,tolerance=1e-9); expect_equal(s$grid$y,50+10*t$grid$y,tolerance=1e-9)
  x <- t$grid$x; z <- t$grid$y; y <- 10-(x-.7)^2-2*(z-.7)^2+.15*x*z
  expect_equal(s$grid$predicted,y,tolerance=1e-9); expect_equal(s$grid$feasible[abs(y-9)>1e-8],(y>=9)[abs(y-9)>1e-8])
  zz <- t(matrix(s$grid$predicted,nrow=21)); expect_equal(zz[4,8],y[8+(4-1)*21])
  expect_equal(s$observed$observed,a$data$yield)
})
test_that('hull mask differs from box and extrema remain honestly labeled', {
  a <- .rf_08b_fixture(); s <- rsm_surface2d_data(a$fit,n=21,units='analysis',region='hull')
  expect_equal(s$grid$inside_hull,abs(s$grid$x)+abs(s$grid$y)<=1+1e-9)
  expect_equal(is.na(s$grid$display),!s$grid$inside_hull)
  expect_false(s$points$shown[s$points$kind=='box_maximum'])
  expect_false(s$points$inside_hull[s$points$kind=='stationary'])
  expect_equal(nrow(s$observed),nrow(a$data))
})
test_that('block is explicit and predictions and observed responses are block-specific', {
  a <- .rf_08b_fixture(TRUE); expect_error(rsm_surface2d_data(a$fit),'block_level')
  s <- rsm_surface2d_data(a$fit,n=11,block_level='A'); t <- rsm_surface2d_data(a$fit,n=11,block_level='B')
  expect_equal(t$grid$predicted-s$grid$predicted,rep(2,121),tolerance=1e-9)
  expect_equal(t$observed$observed-s$observed$observed,rep(2,nrow(s$observed)),tolerance=1e-9)
  expect_equal(s$hull,t$hull); expect_error(rsm_surface2d_data(a$fit,block_level='C'),'block_level')
})
test_that('outside stationary and nonunique stationary are not drawn', {
  d <- expand.grid(x=-1:1,z=-1:1); d$y <- -(d$x-2)^2-d$z^2
  m <- rsm_fit_polynomial(d,'y',c('x','z')); s <- rsm_surface2d_data(m,n=11)
  expect_false(s$points$shown[s$points$kind=='stationary'])
  d$y <- -d$x^2; m <- rsm_fit_polynomial(d,'y',c('x','z')); s <- rsm_surface2d_data(m,n=11)
  expect_false('stationary'%in%s$points$kind); expect_error(rsm_surface2d_data(m,n=5),'n must')
})
test_that('publication contour and feasibility plots build in both languages', {
  skip_if_not_installed('ggplot2','3.4.0'); a <- .rf_08b_fixture(); s <- rsm_surface2d_data(a$fit,n=21,response_range=c(9,Inf),region='hull')
  for(k in c('contour','feasible')) for(l in c('pt','en')) {
    p <- rsm_plot_surface2d(s,k,l,labels=c(N='N (kg/ha)',P='P (kg/ha)')); expect_s3_class(p,'ggplot'); expect_no_error(ggplot2::ggplot_build(p))
    expect_equal(unname(p$labels$x),'N (kg/ha)')
  }
  d <- a$data; d$yield <- 1; m <- rsm_fit_polynomial(d,'yield',c('N','P'),coding='auto'); expect_no_error(ggplot2::ggplot_build(rsm_plot_surface2d(rsm_surface2d_data(m,n=11))))
})
test_that('interactive surface builds with correctly ordered matrix', {
  skip_if_not_installed('plotly'); a <- .rf_08b_fixture(); s <- rsm_surface2d_data(a$fit,n=11)
  p <- plotly::plotly_build(rsm_plot_surface2d(s,'surface','en')); expect_s3_class(p,'plotly')
  z <- p$x$data[[1]]$z; expect_equal(unname(z),t(matrix(s$grid$display,nrow=11)),ignore_attr=TRUE)
})
