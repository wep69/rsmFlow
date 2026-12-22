test_that('coverage plan has reproducible disjoint seeds', {
  set.seed(19); old <- .Random.seed
  p <- rsm_coverage_plan(1, 123); expect_identical(.Random.seed, old)
  expect_equal(nrow(p), 80); expect_identical(p,rsm_coverage_plan(1,123))
  expect_equal(anyDuplicated(c(p$seed,p$bootstrap_seed)),0L)
})
test_that('separable technical and economic truths agree with dense evaluation', {
  p <- rsm_coverage_plan(1, 123)
  for (geom in unique(p$geometry)) {
    t <- p[p$geometry==geom & p$k==2,][1,]
    v <- rsmFlow:::.rf_coverage_truth(t,c('x1','x2'),2,c(x1=.4,x2=.4))
    grid <- as.matrix(expand.grid(seq(-1,1,length.out=101),seq(-1,1,length.out=101)))
    mu <- rsmFlow:::.rf_benchmark_truth(2,geom)$mu(grid)
    expect_gte(v[['technical_value']]+1e-9,max(mu))
    expect_gte(v[['economic_profit']]+1e-9,max(2*mu-.4*rowSums(grid+1)))
  }
})
test_that('coverage smoke test preserves all targets and RNG', {
  p <- rsm_coverage_plan(1,123); set.seed(55); old <- .Random.seed
  a <- rsm_coverage_run(p[1,],B=20,schemes='fixed',methods='parametric')
  expect_identical(.Random.seed,old); expect_equal(nrow(a),2*p$k[1]+2)
  expect_true(all(a$status=='completed')); expect_true(all(a$available))
  expect_equal(a$valid,rep(20,nrow(a))); expect_true(all(a$lower<=a$upper))
  expect_identical(a,rsm_coverage_run(p[1,],B=20,schemes='fixed',methods='parametric'))
})
test_that('summary separates unavailable intervals from misses', {
  p <- rsm_coverage_plan(1,123); a <- rsm_coverage_run(p[1,],B=20,schemes='fixed',methods='parametric')
  x <- a[rep(1,3),]; x$task <- c('a','b','c'); x$available <- c(TRUE,TRUE,FALSE); x$covered <- c(TRUE,FALSE,NA)
  x$lower[3] <- x$upper[3] <- NA_real_; x$status[3] <- 'failed'
  s <- rsm_coverage_summary(x); expect_equal(s$conditional_coverage,.5); expect_equal(s$coverage_and_availability,1/3); expect_equal(s$availability,2/3); expect_equal(s$task_failures,1)
  x$covered[3] <- FALSE; expect_error(rsm_coverage_summary(x),'Invalid')
})
test_that('coverage input guards reject invalid and reused seeds', {
  p <- rsm_coverage_plan(1,123)[1,]; expect_error(rsm_coverage_run(p,B=19),'B')
  expect_error(rsm_coverage_run(p,schemes='unknown'),'Invalid')
  p$bootstrap_seed <- p$seed; expect_error(rsm_coverage_run(p),'disjoint')
})
