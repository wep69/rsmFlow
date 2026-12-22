test_that('dispersion uses common points and covariance of response differences', {
  f <- c('x','z'); d <- rsm_classical_design(f,'ccf'); set.seed(41); old <- .Random.seed
  a <- rsm_design_dispersion(list(a=d,b=d),f,samples=100,directions=100,radii=c(0,.5,1),seed=7)
  expect_identical(old,.Random.seed)
  expect_equal(a$values$variance[a$values$design=='a'],a$values$variance[a$values$design=='b'])
  expect_equal(a$radial$maximum[a$radial$kind=='DVDG' & a$radial$radius==0],c(0,0))
  X <- model.matrix(~ x+z+x:z+I(x^2)+I(z^2),d); Z <- as.data.frame(a$points)
  F <- model.matrix(~ x+z+x:z+I(x^2)+I(z^2),Z); F0 <- matrix(c(1,0,0,0,0,0),nrow=1)
  D <- sweep(F,2,F0[1,],'-'); V <- solve(crossprod(X))
  expect_equal(a$values$difference_variance[a$values$design=='a'],unname(nrow(X)*rowSums((D%*%V)*D)),tolerance=1e-8)
  expect_error(rsm_design_dispersion(list(a=d),f,radii=1.1),'radii')
})
test_that('reference can be away from center and rank failures remain visible', {
  f <- c('x','z'); d <- rsm_classical_design(f,'ccf'); bad <- d[rep(1,8),]
  a <- rsm_design_dispersion(list(a=d,bad=bad),f,reference=c(z=.3,x=.2),samples=100,directions=100,radii=0)
  expect_equal(a$status$status,c('ok','rank_deficient'))
  expect_true(all(a$radial$maximum[a$radial$kind=='DVDG']>0))
  expect_equal(unname(a$reference),c(.2,.3))
})
test_that('run deletion uses unnormalized information and handles rank loss', {
  f <- c('x','z'); d <- rsm_classical_design(f,'ccf'); a <- rsm_design_run_loss(d,f)
  expect_equal(nrow(a$scenarios),nrow(d)); expect_true(a$summary$exhaustive)
  X <- model.matrix(~x+z+x:z+I(x^2)+I(z^2),d); h <- rowSums((X%*%solve(crossprod(X)))*X)
  expect_equal(unname(a$scenarios$D_efficiency),unname((1-h)^(1/ncol(X))),tolerance=1e-8)
  expect_true(all(a$scenarios$A_inflation>=1-1e-10)); expect_true(all(a$scenarios$I_inflation>=1-1e-10))
  s <- expand.grid(x=-1:1,z=-1:1)[c(1,2,3,4,5,7),]
  b <- rsm_design_run_loss(s,f); expect_equal(b$summary$rank_failure_fraction,1); expect_true(all(is.infinite(b$scenarios$I_inflation)))
})
test_that('two-run loss samples without replacement reproducibly', {
  f <- c('x','z'); d <- rsm_classical_design(f,'ccf')
  a <- rsm_design_run_loss(d,f,losses=2,max_scenarios=10,seed=11)
  b <- rsm_design_run_loss(d,f,losses=2,max_scenarios=10,seed=11)
  expect_identical(a,b); expect_false(a$summary$exhaustive); expect_equal(anyDuplicated(a$scenarios$deleted),0L)
})
test_that('D/I exchange improves objectives and retains requested run count', {
  f <- c('x','z'); d <- expand.grid(x=-1:1,z=-1:1); set.seed(42); old <- .Random.seed
  for(cr in c('D','I')) {
    a <- rsm_design_exchange(d,f,runs=9,criterion=cr,starts=2,max_iter=3)
    expect_identical(old,.Random.seed); expect_equal(nrow(a$design),9L)
    expect_true(all(a$starts$final<=a$starts$initial))
    expect_true(all(vapply(split(a$history$objective,a$history$start),function(x) all(diff(x)<=1e-12),logical(1))))
    expect_equal(a$objective,min(a$starts$final))
  }
})
test_that('publication plot has bilingual labels and can export PDF', {
  skip_if_not_installed('ggplot2','3.4.0'); f <- c('x','z'); d <- rsm_classical_design(f,'ccf')
  a <- rsm_design_dispersion(list(CCF=d),f,samples=100,directions=100,radii=c(0,1))
  for(k in c('FDS','DFDS','VDG','DVDG')) {
    p <- rsm_plot_design_dispersion(a,k,'pt'); e <- rsm_plot_design_dispersion(a,k,'en')
    expect_true(inherits(p,'ggplot')); expect_false(identical(p$labels$title,e$labels$title))
    expect_no_error(ggplot2::ggplot_build(p))
  }
  path <- tempfile(fileext='.pdf'); on.exit(unlink(path),add=TRUE)
  rsm_save_figure(p,path,width=4,height=3); expect_gt(file.info(path)$size,0)
  expect_error(rsm_save_figure(p,path),'File exists')
})
