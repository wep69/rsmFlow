.rf_06_fixture <- function() {
  d <- expand.grid(x=seq(-1,1,length.out=5),z=seq(-1,1,length.out=5)); d$y <- 5-(d$x-.2)^2-(d$z+.3)^2+.05*sin(seq_len(nrow(d)))
  rsm_fit_polynomial(d,"y",c("x","z"),select=FALSE,coding="auto")
}
test_that("continuous refinement retains feasible sampled results and improves compromise", {
  skip_if_not_installed("nloptr")
  d <- expand.grid(x=0:2,z=0:2); d$a <- d$x; d$b <- d$z
  m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE,coding="auto")
  L <- list(a=list(low=0,high=2),b=list(low=0,high=2)); g <- c(a="max",b="max")
  a <- rsm_multi_continuous(m,g,L,region="box",linear=list(A=matrix(c(1,1),1,dimnames=list(NULL,c("x","z"))),b=2),grid_n=3,starts=3)
  expect_true(length(a$best)>0); expect_true(all(vapply(a$best,function(x) sum(x$original)<=2,logical(1))))
  expect_gte(a$best$desirability$s["desirability"],.5-1e-7)
  expect_true(nrow(a$solver_log)>0)
})
test_that("scenario failures remain isolated", {
  d <- expand.grid(x=0:2,z=0:2); d$a <- d$x; d$b <- d$z
  m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE,coding="auto")
  args <- list(goals=c(a="max",b="min"),limits=list(a=list(low=0,high=2),b=list(low=0,high=2)),grid_n=3,region="box")
  s <- rsm_multi_sensitivity(m,list(good=args,bad=list(object=m)))
  expect_equal(nrow(s$status),2); expect_false(inherits(s$results$good,"error")); expect_true(inherits(s$results$bad,"error"))
})
test_that("bootstrap is reproducible and does not change caller RNG", {
  m <- .rf_06_fixture(); set.seed(44); before <- .Random.seed
  f <- function(m) c(intercept=unname(coef(m$model)[1]))
  a <- rsm_bootstrap_polynomial(m,B=30,seed=7,statistic=f)
  expect_identical(.Random.seed,before)
  b <- rsm_bootstrap_polynomial(m,B=30,seed=7,statistic=f)
  expect_identical(a$replicates,b$replicates); expect_true(all(is.finite(a$replicates)))
  p <- rsm_bootstrap_polynomial(m,B=30,seed=7,method="parametric",statistic=f)
  expect_false(identical(a$replicates,p$replicates))
})
test_that("bootstrap default tracks original optimum and eigenvalues", {
  m <- .rf_06_fixture(); a <- rsm_bootstrap_polynomial(m,B=25,method="parametric")
  expect_true(all(c("technical_max_x","stationary_z","eigen_standardized_1")%in%colnames(a$replicates)))
  expect_equal(nrow(a$replicates),25); expect_true(all(a$replicates[,"technical_max_x"]<=1,na.rm=TRUE))
})
test_that("BCa requires justified regular pairs and flags unstable tails", {
  m <- .rf_06_fixture(); expect_error(rsm_bootstrap_polynomial(m,B=20,bca=TRUE),"BCa requires")
  R <- matrix(seq(-2,2,length.out=201),ncol=1,dimnames=list(NULL,"a")); J <- matrix(seq(-.3,.3,length.out=11),ncol=1,dimnames=list(NULL,"a"))
  a <- rsm_bootstrap_intervals(c(a=0),R,jackknife=J)
  expect_identical(a$bca_status,"available"); expect_true(a$bca_lower<0&&a$bca_upper>0)
  expect_identical(rsm_bootstrap_intervals(c(a=3),R,jackknife=J)$bca_status,"infinite_bias_correction")
  R[1,1] <- NA_real_; b <- rsm_bootstrap_intervals(c(a=0),R,jackknife=J)
  expect_identical(b$bca_status,"incomplete_or_undefined"); expect_identical(b$percentile_status,"conditional_on_valid_replicates")
})
test_that("undefined statistic and excessive failure do not produce intervals", {
  R <- matrix(c(rep(NA_real_,15),1:25),ncol=1,dimnames=list(NULL,"a"))
  a <- rsm_bootstrap_intervals(c(a=1),R)
  expect_identical(a$percentile_status,"insufficient_valid_replicates"); expect_true(is.na(a$percentile_lower))
  a <- rsm_bootstrap_intervals(c(a=NA_real_),R)
  expect_identical(a$percentile_status,"undefined_estimate")
})
test_that("iid pairs bootstrap records jackknife and guards BCa", {
  m <- .rf_06_fixture()
  f <- function(m) c(intercept=unname(coef(m$model)[1]))
  expect_warning(a <- rsm_bootstrap_polynomial(m,B=200,method="pairs",statistic=f,bca=TRUE,regular=TRUE),"IID pairs")
  expect_equal(nrow(a$jackknife),nrow(m$data)); expect_equal(nrow(a$replicates),200)
  expect_true(a$intervals$bca_status %in% c("available","incomplete_or_undefined","unstable_adjusted_tails","infinite_bias_correction"))
})
