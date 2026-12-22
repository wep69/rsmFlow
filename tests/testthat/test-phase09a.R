test_that('benchmark plan is reproducible and preserves caller RNG', {
  set.seed(31); old <- .Random.seed; kind <- RNGkind()
  p <- rsm_benchmark_plan(2,11); expect_identical(.Random.seed,old); expect_identical(RNGkind(),kind)
  expect_identical(p,rsm_benchmark_plan(2,11))
  expect_equal(nrow(p),160); expect_equal(length(unique(p$scenario)),80)
  expect_equal(anyDuplicated(p$task),0L); expect_equal(anyDuplicated(p$seed),0L)
  expect_error(rsm_benchmark_plan(0),'repetitions')
})
test_that('benchmark tasks are replayable independently of execution order', {
  p <- rsm_benchmark_plan(1,42); set.seed(19); old <- .Random.seed
  d <- rsm_benchmark_data(p[5,],5); invisible(rsm_benchmark_data(p[1,],5))
  expect_identical(d,rsm_benchmark_data(p[5,],5)); expect_identical(.Random.seed,old)
  expect_equal(nrow(d$grid),5^p$k[5]); expect_true(all(d$train_sd>0))
  expect_error(rsm_benchmark_data(p[1:2,]),'one complete row')
})
test_that('analytic benchmark maxima dominate the entire evaluation grid', {
  p <- rsm_benchmark_plan(1,42)
  for(i in seq_len(nrow(p))) {
    d <- rsm_benchmark_data(p[i,],5)
    expect_gte(d$true_maximum_value+1e-10,max(d$grid_mean))
    m <- rsm_benchmark_metrics(d,d$grid_mean,d$true_maximum)
    expect_equal(unname(m[1:5]),rep(0,5),tolerance=1e-12)
  }
})
test_that('benchmark metrics use the mean truth and reject invalid coordinates', {
  d <- rsm_benchmark_data(rsm_benchmark_plan(1)[1,],5)
  m <- rsm_benchmark_metrics(d,d$grid_mean+2,d$true_maximum)
  expect_equal(unname(m[1:3]),rep(2,3),tolerance=1e-12)
  expect_error(rsm_benchmark_metrics(d,d$grid_mean[-1],d$true_maximum),'aligned')
  expect_error(rsm_benchmark_metrics(d,d$grid_mean,d$true_maximum+4),'within')
})
test_that('paired runner preserves every task and matches explicit OLS prediction', {
  p <- rsm_benchmark_plan(1,17)[1:2,]; a <- rsm_benchmark_run(p,c('fixed','BIC'),5)
  expect_equal(nrow(a),4); expect_equal(anyDuplicated(a[c('task','method')]),0L)
  d <- rsm_benchmark_data(p[1,],5); f <- d$factors
  form <- stats::as.formula(paste('y ~',paste0('(',paste(f,collapse='+'),')^2 + ',paste0('I(',f,'^2)',collapse='+'))))
  pred <- stats::predict(stats::lm(form,d$train),d$grid)
  v <- a[a$task==p$task[1] & a$method=='fixed',]
  expect_equal(v$status,'ok'); expect_equal(v$grid_rmse,sqrt(mean((pred-d$grid_mean)^2)),tolerance=1e-8)
})
test_that('Monte Carlo summary keeps failures in denominator', {
  p <- rsm_benchmark_plan(3)[1:3,]; a <- rsm_benchmark_run(p,'fixed',5)
  a$status <- c('ok','ok','failed'); a$grid_rmse <- c(1,3,NA_real_)
  s <- rsm_benchmark_summary(a); x <- s[s$metric=='grid_rmse',]; f <- s[s$metric=='failure_rate',]
  expect_equal(x$estimate,2); expect_equal(x$mcse,1); expect_equal(x$valid,2); expect_equal(x$requested,3)
  expect_equal(f$estimate,1/3); expect_equal(f$mcse,sqrt(2/27))
  expect_error(rsm_benchmark_summary(rbind(a,a)),'Invalid')
})
