.rf_test_depend_data <- function() {
 d <- expand.grid(x=-2:2,z=-2:2,rep=1:3)
 d$a <- 2+d$x+sin(seq_len(nrow(d)))/10
 d$b <- 3-d$z+sin(seq_len(nrow(d)))/10+cos(seq_len(nrow(d)))/20
 d
}
test_that("residual dependence aligns incomplete responses by row ID", {
 d <- .rf_test_depend_data(); d$a[1] <- NA; d$b[2:4] <- NA
 m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE)
 a <- rsm_response_dependence(m,sample="pairwise"); E <- a$errors$fitted
 common <- intersect(rownames(m$fits$a$data),rownames(m$fits$b$data))
 e1 <- residuals(m$fits$a$model)[common]; e2 <- residuals(m$fits$b$model)[common]
 expect_equal(a$matrices$fitted$n[1,2],71L)
 expect_equal(a$matrices$fitted$correlation[1,2],cor(e1,e2),tolerance=1e-12)
 expect_equal(a$matrices$fitted$covariance[1,2],cov(e1,e2),tolerance=1e-12)
 b <- rsm_response_dependence(m,sample="common",method="spearman")$matrices$fitted
 expect_true(all(b$n==71)); expect_equal(b$correlation[1,2],cor(e1,e2,method="spearman")); expect_true(b$covariance_psd)
})
test_that("numerically exact residual dependence is not interpreted", {
 d <- .rf_test_depend_data(); d$a <- 2
 m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE)
 a <- rsm_response_dependence(m,sample="pairwise")$matrices$fitted
 expect_true(all(is.na(a$correlation[1,]))); expect_equal(a$n[1,2],0L)
})
test_that("held-out dependence stays separate by repeat", {
 d <- .rf_test_depend_data(); m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE)
 cv <- rsm_cv_many(m,folds=5,repeats=3); a <- rsm_response_dependence(m,cv=cv)
 expect_length(a$matrices,3); expect_true(all(vapply(a$matrices,function(x) x$n[1,2]==75,logical(1))))
 for(k in 1:3) expect_equal(a$matrices[[k]]$correlation,cor(a$errors[[k]]),tolerance=1e-12)
 cv$predictions$observed[1] <- cv$predictions$observed[1]+1; expect_error(rsm_response_dependence(m,cv=cv),"observations")
})
test_that("summary includes failed responses and unrounded CV values", {
 d <- .rf_test_depend_data(); d$c <- NA_real_; d$a[1] <- NA
 m <- rsm_fit_many(d,c("a","c","b"),c("x","z"),type="linear",select=FALSE)
 cv <- rsm_cv_many(m,allow_partial=TRUE); t <- rsm_multi_summary(m,cv)
 expect_identical(t$response,c("a","c","b")); expect_identical(t$adjustment_status,c("ok","failed","ok")); expect_true(is.na(t$R2[2])); expect_true(is.na(t$CV_RMSE[2])); expect_equal(t$CV_RMSE[c(1,3)],cv$metrics$RMSE)
 expect_equal(t$CV_common_n_test[c(1,3)],c(74,74))
})
test_that("pairwise matrices explicitly report non-PSD results", {
 E <- cbind(a=c(1,2,3,4,NA,NA),b=c(1,2,NA,NA,1,2),c=c(NA,NA,1,2,2,1))
 out <- rsmFlow:::.rf_dependence_matrix(E,"pearson","pairwise")
 expect_false(out$correlation_psd); expect_equal(out$n[1,2],2L); expect_equal(out$n_common,0L)
})
