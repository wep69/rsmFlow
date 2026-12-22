.rf_test_diagnostics_data <- function() {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),block=factor(1:3),rep=1:2)
  set.seed(52); d$y <- 5+d$x-2*d$z^2+.5*d$x*d$z+as.integer(d$block)+rnorm(nrow(d),sd=.4)
  d
}
test_that("VIF and GVIF agree with independent auxiliary regressions and determinants", {
  d <- .rf_test_diagnostics_data(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  a <- rsm_collinearity(f); X <- model.matrix(f$model)[,-1,drop=FALSE]
  v <- vapply(seq_len(ncol(X)),function(j) 1/(1-summary(lm(X[,j]~X[,-j,drop=FALSE]))$r.squared),numeric(1))
  expect_equal(unname(a$vif),v,tolerance=1e-9)
  expect_equal(unname(a$condition["raw"]),kappa(model.matrix(f$model),exact=TRUE),tolerance=1e-9)
  expect_equal(unname(rowSums(a$variance_proportions)),rep(1,ncol(X)+1),tolerance=1e-9)
  expect_equal(a$term_gvif$GVIF[a$term_gvif$group=="block"],1,tolerance=1e-9)
})
test_that("GVIF agrees with car for a multi-level block and polynomial terms", {
  skip_if_not_installed("car")
  d <- .rf_test_diagnostics_data(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  a <- rsm_collinearity(f)$term_gvif; b <- car::vif(f$model,type="terms")
  expect_equal(a$GVIF,unname(b[a$group,"GVIF"]),tolerance=1e-8)
  expect_equal(a$adjusted_GVIF,unname(b[a$group,3L]),tolerance=1e-8)
})
test_that("influence diagnostics match stats and explicit leave-one-out fits", {
  d <- .rf_test_diagnostics_data(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  a <- rsm_influence(f); m <- f$model
  expect_equal(a$rows$studentized,unname(rstudent(m)),tolerance=1e-8)
  expect_equal(a$rows$cooks,unname(cooks.distance(m)),tolerance=1e-8)
  expect_equal(a$rows$dffits,unname(dffits(m)),tolerance=1e-8)
  pr <- vapply(seq_len(nrow(d)),function(i) as.numeric(predict(lm(formula(m),d[-i,]),d[i,])),numeric(1))
  expect_equal(a$PRESS,sum((d$y-pr)^2),tolerance=1e-8)
  expect_equal(a$PRESS,sum(a$block_summary$PRESS),tolerance=1e-8)
})
test_that("unit leverage is reported, not silently deleted", {
  d <- .rf_test_diagnostics_data(); d$block <- factor(c(rep("A",nrow(d)-1),"B"))
  f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  a <- rsm_influence(f)
  expect_false(tail(a$rows$deletion_estimable,1)); expect_true(is.na(a$PRESS))
})
test_that("grouped CV holds conditions together and preserves RNG state", {
  d <- .rf_test_diagnostics_data(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  set.seed(501); old <- .Random.seed
  a <- rsm_cv_polynomial(f,folds=9,repeats=2,seed=17)
  expect_identical(.Random.seed,old); expect_equal(a,rsm_cv_polynomial(f,9,2,seed=17))
  expect_equal(a$coverage,1); expect_equal(nrow(a$predictions),2*nrow(d))
  expect_true(all(vapply(split(a$predictions$fold,interaction(a$predictions$repeat_id,a$predictions$group)),function(x) length(unique(x))==1L,logical(1))))
  expect_equal(unname(a$metrics["RMSE"]),sqrt(mean((a$predictions$observed-a$predictions$predicted)^2)))
  expect_error(rsm_cv_polynomial(f,folds=10),"exceed")
})
test_that("new fixed blocks fail explicitly with no primary score", {
  d <- .rf_test_diagnostics_data(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  a <- rsm_cv_polynomial(f,folds=3,group="block")
  expect_equal(a$coverage,0); expect_equal(a$failed_folds,3)
  expect_true(all(is.na(a$metrics))); expect_true(all(grepl("Unseen fixed block",a$fold_status$reason)))
})
test_that("reselection takes place in training and records formulas", {
  d <- .rf_test_diagnostics_data(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block",coding="auto",select=TRUE)
  a <- rsm_cv_polynomial(f,9,selection="reselect",seed=7)
  expect_equal(a$coverage,1); expect_true(all(nzchar(a$fold_status$formula)))
  ix <- a$predictions$row_id[a$predictions$fold==1]
  tr <- f$data[!rownames(f$data)%in%ix,]; attr(tr,"rsmFlow_coding") <- f$coding
  ff <- rsm_fit_polynomial(tr,"y",c("x","z"),block="block",select=TRUE,bounds=f$bounds)
  expect_equal(a$predictions$predicted[a$predictions$fold==1],unname(predict(ff,f$data[ix,])))
})
test_that("full quadratic predictions agree with rsm::rsm", {
  skip_if_not_installed("rsm")
  d <- .rf_test_diagnostics_data(); SO <- rsm::SO
  ref <- rsm::rsm(y~block+SO(x,z),data=d)
  f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  expect_equal(unname(fitted(ref)),unname(fitted(f$model)),tolerance=1e-8)
  expect_equal(deviance(ref),deviance(f$model),tolerance=1e-8)
})
test_that("prediction and deletion diagnostics are invariant under full affine recoding", {
  d <- .rf_test_diagnostics_data(); d$x <- 80+40*d$x; d$z <- 30+20*d$z
  a <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  b <- rsm_fit_polynomial(d,"y",c("x","z"),block="block",coding="auto")
  expect_equal(rsm_influence(a)$PRESS,rsm_influence(b)$PRESS,tolerance=1e-8)
  expect_equal(rsm_influence(a)$rows$cooks,rsm_influence(b)$rows$cooks,tolerance=1e-8)
  expect_equal(rsm_cv_polynomial(a,9)$metrics,rsm_cv_polynomial(b,9)$metrics,tolerance=1e-8)
})
