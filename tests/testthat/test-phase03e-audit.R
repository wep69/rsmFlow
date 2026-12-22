.rf_03e_fixture <- function() {
 d <- expand.grid(x=-2:2,z=-2:2,rep=1:3)
 d$a <- 3+d$x+0.2*d$z^2+sin(seq_len(nrow(d)))/5
 d$b <- 5-d$z+0.1*d$x*d$z+cos(seq_len(nrow(d)))/5
 d$a[1] <- NA_real_; d$b[2] <- NA_real_
 rsm_fit_many(d,c("a","b"),c("x","z"),type="quadratic",select=FALSE)
}
test_that("CV summaries reject tampered training baselines and invalid folds", {
 m <- .rf_03e_fixture(); cv <- rsm_cv_many(m,5,2,seed=42)
 expect_equal(nrow(rsm_multi_summary(m,cv)),2L)
 bad <- cv; bad$predictions$training_mean[1] <- 999
 expect_error(rsm_multi_summary(m,bad),"training mean")
 bad <- cv; bad$partitions$fold[1] <- NA_integer_
 expect_error(rsm_multi_summary(m,bad),"metadata")
})
test_that("CV summaries reject split experimental groups", {
 m <- .rf_03e_fixture(); cv <- rsm_cv_many(m,5,seed=42)
 bad <- cv; k <- which(duplicated(bad$partitions$group))[1]
 bad$partitions$fold[k] <- (bad$partitions$fold[k] %% 5)+1
 expect_error(rsm_response_dependence(m,cv=bad),"split a group")
})
test_that("common CV scores and residual covariance use aligned rows", {
 m <- .rf_03e_fixture(); cv <- rsm_cv_many(m,5,2,seed=42)
 s <- rsm_multi_summary(m,cv); expect_equal(s$CV_common_n_test,c(146,146))
 a <- rsm_response_dependence(m); expect_equal(unname(a$matrices$fitted$covariance),unname(cov(a$errors$fitted,use="complete.obs")))
 expect_true(a$matrices$fitted$covariance_psd)
})
