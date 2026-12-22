reg09c_data <- function() {
  d <- expand.grid(x1=c(-1,0,1),x2=c(-1,0,1),x3=c(-1,0,1)); d$y <- with(d,4+2*x1-x2^2+x1*x3); d
}
test_that('regularized OLS reproduces exact quadratic and one-row predictions', {
  d <- reg09c_data(); f <- rsm_regularized_fit(d,'y',names(d)[1:3],'ols')
  expect_equal(rsm_regularized_predict(f,d),d$y,tolerance=1e-9)
  expect_equal(rsm_regularized_predict(f,d[1,,drop=FALSE]),d$y[1],tolerance=1e-9)
  expect_error(rsm_regularized_fit(d[1:4,],'y',names(d)[1:3],'ols'),'not estimable')
})
test_that('ridge is scale invariant and strong LASSO shrinks to mean', {
  d <- reg09c_data(); a <- rsm_regularized_fit(d,'y',names(d)[1:3],'ridge',.01)
  e <- d; e$x1 <- 30+50*e$x1
  b <- rsm_regularized_fit(e,'y',names(e)[1:3],'ridge',.01)
  expect_equal(rsm_regularized_predict(a,d),rsm_regularized_predict(b,e),tolerance=1e-9)
  l <- rsm_regularized_fit(d,'y',names(d)[1:3],'lasso',10)
  expect_equal(rsm_regularized_predict(l,d),rep(mean(d$y),nrow(d)),tolerance=1e-9)
})
test_that('four-factor neural network counts biases and restores RNG', {
  d <- expand.grid(x1=c(-1,1),x2=c(-1,1),x3=c(-1,1),x4=c(-1,1)); d$y <- d$x1+d$x2
  set.seed(19); old <- .Random.seed
  a <- rsm_regularized_fit(d,'y',names(d)[1:4],'ann_l1',.01,maxit=40,starts=2)
  expect_identical(.Random.seed,old); expect_equal(a$n_parameters,19)
  expect_true(all(is.finite(rsm_regularized_predict(a,d))))
  expect_equal(sum(a$starts$selected),1)
  b <- rsm_regularized_fit(d,'y',names(d)[1:4],'ann_l1',.01,maxit=40,starts=2)
  expect_identical(a$parameters,b$parameters)
})
test_that('network analytic gradient agrees away from ReLU knots', {
  X <- matrix(c(-.8,.4,.2,.6,-.5,.7),3,2); w <- c(.2,.4,.5,-.7,2,1,.3,-.2,.1); y <- c(1,2,3)
  fn <- function(z) rsmFlow:::.rf_reg_nn(X,z,2,y)$value
  e <- diag(length(w))*1e-6
  numeric <- vapply(seq_along(w),function(i) (fn(w+e[,i])-fn(w-e[,i]))/2e-6,numeric(1))
  expect_equal(rsmFlow:::.rf_reg_nn(X,w,2,y)$gradient,numeric,tolerance=1e-7)
})
test_that('nested folds share groups and cover all requested observations', {
  d <- reg09c_data(); d <- rbind(d,d[1:3,]); z <- rsm_regularized_cv(d,'y',names(d)[1:3],methods=c('ols','ridge'),lambdas=c(.01,.1),outer=3,inner=2)
  expect_equal(nrow(z$predictions),2*nrow(d)); expect_equal(nrow(z$fold_status),6)
  expect_true(all(vapply(split(z$partitions$fold,z$partitions$group),function(x) length(unique(x))==1,logical(1))))
  expect_true(all(z$summary$requested==nrow(d))); expect_equal(nrow(z$tuning),6)
  expect_error(rsm_regularized_cv(d,'y',names(d)[1:3],group=seq_len(nrow(d))),'cannot be split')
})
test_that('invalid data and undersized nested folds are rejected', {
  d <- reg09c_data(); d$y[1] <- NA_real_
  expect_error(rsm_regularized_fit(d,'y',names(d)[1:3]),'finite')
  expect_error(rsm_regularized_cv(reg09c_data(),'y',c('x1','x2'),outer=3,inner=9),'Too few groups')
})
