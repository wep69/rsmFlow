test_that('stress plan is stable and has 80 new scenarios', {
  set.seed(12); old <- .Random.seed
  p <- rsm_benchmark_stress_plan(2,7)
  expect_identical(.Random.seed,old); expect_identical(p,rsm_benchmark_stress_plan(2,7))
  expect_equal(nrow(p),160); expect_equal(sort(unique(p$scenario)),81:160)
  expect_equal(anyDuplicated(p$task),0L); expect_equal(anyDuplicated(p$seed),0L)
})
test_that('all stress optima dominate external grids and replay', {
  p <- rsm_benchmark_stress_plan(1,7)
  for(i in seq_len(nrow(p))) {
    d <- rsm_benchmark_data(p[i,],5)
    expect_gte(d$true_maximum_value+1e-10,max(d$grid_mean))
    expect_equal(unname(rsm_benchmark_metrics(d,d$grid_mean,d$true_maximum)[1:5]),rep(0,5),tolerance=1e-12)
  }
  expect_identical(rsm_benchmark_data(p[1,],5),rsm_benchmark_data(p[1,],5))
  p$geometry[1] <- 'saddle'; expect_error(rsm_benchmark_data(p[1,]),'Geometry')
})
test_that('stress runner records both methods and true regret', {
  p <- rsm_benchmark_stress_plan(1,9); p <- p[match(unique(p$truth_type),p$truth_type),]
  a <- rsm_benchmark_run(p,c('fixed','BIC'),5)
  expect_equal(nrow(a),8); expect_true(all(a$status=='ok')); expect_true(all(a$regret>=0))
  expect_equal(nrow(rsm_benchmark_paired(a)),24)
})
test_that('paired contrasts retain failed and missing pairs', {
  p <- rsm_benchmark_stress_plan(4,9)[1:4,]; a <- rsm_benchmark_run(p,c('fixed','BIC'),5)
  ia <- which(a$method=='fixed'); ib <- which(a$method=='BIC')
  a$status <- 'ok'; a$grid_rmse[ia] <- c(3,5,4,6); a$grid_rmse[ib] <- c(2,2,4,7)
  a$status[ib[3]] <- 'failed'; a <- a[-ib[4],]
  s <- rsm_benchmark_paired(a); z <- s[s$metric=='grid_rmse',]
  expect_equal(z$requested,4); expect_equal(z$missing_pairs,1); expect_equal(z$method_failed,1)
  expect_equal(z$common_success,2); expect_equal(z$valid,2); expect_equal(z$mean_difference,-2); expect_equal(z$mcse,1); expect_equal(z$wins,2)
  expect_true(is.na(s$wins[s$metric=='grid_bias']))
  expect_error(rsm_benchmark_paired(rbind(a,a)),'Invalid')
  bad <- a; bad$seed[1L] <- -1L; expect_error(rsm_benchmark_paired(bad),'Inconsistent task metadata')
})
