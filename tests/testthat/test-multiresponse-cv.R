.rf_test_cv_many_data <- function() {
 d <- expand.grid(x=-2:2,z=-2:2,rep=1:3)
 d$a <- 2+d$x+sin(seq_len(nrow(d)))/10
 d$b <- 3-d$z+cos(seq_len(nrow(d)))/10
 d
}
test_that("shared folds align original rows and keep identical settings together", {
 d <- .rf_test_cv_many_data(); d$a[1] <- NA; d$b[2:3] <- NA
 m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE,coding="auto")
 set.seed(42); old <- .Random.seed
 cv <- rsm_cv_many(m,folds=5,repeats=2,seed=3)
 expect_identical(.Random.seed,old); expect_identical(cv$partitions,rsm_cv_many(m,5,2,seed=3)$partitions)
 expect_true(all(vapply(split(cv$partitions$fold,interaction(cv$partitions$repeat_id,cv$partitions$group)),function(x) length(unique(x))==1L,logical(1))))
 expect_equal(cv$metrics$n_test,c(148,146)); expect_equal(cv$common_metrics$n_test,c(144,144)); expect_true(all(cv$metrics$coverage==1))
 p <- cv$predictions; k <- merge(p[p$response=="a",],p[p$response=="b",],by=c("repeat_id","row_id")); expect_equal(k$fold.x,k$fold.y)
})
test_that("fixed shared CV agrees with explicit refits", {
 d <- .rf_test_cv_many_data(); m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE)
 cv <- rsm_cv_many(m,5,selection="fixed"); p <- cv$predictions
 for(r in c("a","b")) for(f in 1:5) {
   t <- p[p$response==r & p$fold==f,]; train <- d[!rownames(d) %in% t$row_id,]
   ref <- lm(reformulate(c("x","z"),r),data=train)
   expect_equal(t$predicted,unname(predict(ref,d[t$row_id,])),tolerance=1e-10)
 }
})
test_that("reselection respects select FALSE and custom groups cannot leak", {
 d <- .rf_test_cv_many_data(); m <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE)
 expect_equal(rsm_cv_many(m,5,selection="reselect")$predictions$predicted,rsm_cv_many(m,5,selection="fixed")$predictions$predicted,tolerance=1e-10)
 expect_error(rsm_cv_many(m,group=setNames(seq_len(nrow(d)),rownames(d))),"cannot split")
})
test_that("missing fits require opt-in and unseen blocks invalidate metrics", {
 d <- .rf_test_cv_many_data(); d$c <- NA_real_
 m <- rsm_fit_many(d,c("a","b","c"),c("x","z"),type="linear",select=FALSE)
 expect_error(rsm_cv_many(m),"allow_partial"); expect_equal(rsm_cv_many(m,allow_partial=TRUE)$failed,"c")
 d$block <- factor(ifelse(d$x<0,"A","B")); m <- rsm_fit_many(d,c("a","b"),c("x","z"),block="block",type="linear",select=FALSE)
 cv <- rsm_cv_many(m,2,group=setNames(d$block,rownames(d)))
 expect_true(all(cv$fold_status$status=="failed")); expect_true(all(is.na(cv$metrics$RMSE)))
})
