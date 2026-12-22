.rf_test_multi_data <- function() {
  d <- expand.grid(N=c(40,80,120),K=c(30,60,90),rep=1:3)
  d$a <- 4+.02*d$N+sin(seq_len(nrow(d)))/10
  d$b <- 10-.001*d$K^2+cos(seq_len(nrow(d)))/10
  d
}
test_that("response-specific options retain identity and preserve defaults", {
  d <- .rf_test_multi_data()
  m <- rsm_fit_many(d,c("b","a"),c("N","K"),select=FALSE,coding="auto",response_options=list(a=list(type="linear",alpha=.1)))
  expect_identical(names(m$fits),c("b","a")); expect_equal(m$fits$a$model$rank,3L); expect_equal(m$fits$b$model$rank,6L)
  expect_equal(m$response_options$a$alpha,.1); expect_true(all(m$row_membership))
  expect_error(rsm_fit_many(d,c("a","b"),c("N","K"),response_options=list(typo=list(type="linear"))),"keyed")
  expect_error(rsm_fit_many(d,c("a","b"),c("N","K"),response_options=list(a=list(alfa=.1))),"Invalid response options")
})
test_that("eligibility, fitted overlap, and different observed boxes are reported", {
  d <- .rf_test_multi_data(); d$a[1] <- NA; d$b[d$N==120] <- NA
  m <- rsm_fit_many(d,c("a","b"),c("N","K"),type="linear",select=FALSE,coding="auto")
  cc <- rsm_multi_contract(m); expect_true(cc$ready)
  expect_equal(unname(cc$row_overlap["a","b"]),17); expect_equal(length(cc$common_row_ids),17)
  expect_equal(unname(cc$model_common_original$upper),c(120,90)); expect_equal(unname(cc$observed_common_original$upper),c(80,90))
  pr <- rsm_predict_many(m,data.frame(N=120,K=60),outside="flag")$predictions
  expect_true(all(pr$inside_model_box)); expect_identical(pr$inside_observed_box,c(TRUE,FALSE))
  expect_error(rsm_predict_many(m,data.frame(N=120,K=60),outside="error"),"outside")
})
test_that("joint predictions are aligned in both coordinate systems", {
  d <- .rf_test_multi_data(); m <- rsm_fit_many(d,c("a","b"),c("N","K"),select=FALSE,coding="auto")
  nd <- data.frame(K=c(45,70),N=c(50,100)); a <- rsm_predict_many(m,nd,interval="confidence")
  b <- rsm_predict_many(m,a$analysis,units="analysis",interval="confidence")
  expect_equal(a$predictions,b$predictions,tolerance=1e-9)
  for(r in names(m$fits)) {
    ref <- predict(m$fits[[r]]$model,a$analysis,interval="confidence")
    p <- a$predictions[a$predictions$response==r,]
    expect_equal(unname(as.matrix(p[c("predicted","lower","upper")])),unname(ref),tolerance=1e-9)
  }
  expect_error(rsm_predict_many(m,a$analysis),"coding metadata")
})
test_that("failed responses cannot silently disappear from joint prediction", {
  d <- .rf_test_multi_data(); d$c <- NA_real_; d$c[1:2] <- 2:3
  m <- rsm_fit_many(d,c("a","b","c"),c("N","K"),select=FALSE)
  expect_identical(m$status$fit_status,c("ok","ok","failed")); expect_false(any(m$row_membership[,"c"])); expect_equal(sum(m$row_eligibility[,"c"]),2)
  expect_false(rsm_multi_contract(m)$ready); expect_true(rsm_multi_contract(m,TRUE)$ready)
  expect_error(rsm_predict_many(m,data.frame(N=80,K=60)),"requested_fit_failed")
  expect_equal(nrow(rsm_predict_many(m,data.frame(N=80,K=60),allow_partial=TRUE)$predictions),2)
})
test_that("fixed-block predictions require an explicit common level", {
  d <- .rf_test_multi_data(); d$block <- factor(d$rep)
  d$b[d$block=="3"] <- NA
  m <- rsm_fit_many(d,c("a","b"),c("N","K"),block="block",type="linear",select=FALSE,coding="auto")
  expect_setequal(rsm_multi_contract(m)$common_blocks,c("1","2"))
  expect_error(rsm_predict_many(m,data.frame(N=80,K=60)),"explicit fixed block")
  expect_error(rsm_predict_many(m,data.frame(N=80,K=60,block="3")),"explicit fixed block")
  expect_equal(nrow(rsm_predict_many(m,data.frame(N=80,K=60,block="2"))$predictions),2)
})
test_that("constant response does not provide unsupported intervals", {
  d <- .rf_test_multi_data(); d$a <- 2
  m <- rsm_fit_many(d,c("a","b"),c("N","K"),select=FALSE,coding="auto")
  p <- rsm_predict_many(m,data.frame(N=80,K=60),interval="prediction")$predictions
  expect_equal(p$predicted[1],2); expect_true(is.na(p$lower[1])); expect_identical(p$interval_status[1],"constant_response")
})
test_that("disjoint model regions are not silently joined", {
  d <- expand.grid(N=1:6,K=1:3,rep=1:2); d$a <- d$N+sin(seq_len(nrow(d))); d$b <- d$K+cos(seq_len(nrow(d)))
  d$a[d$N>3] <- NA; d$b[d$N<4] <- NA
  m <- rsm_fit_many(d,c("a","b"),c("N","K"),type="linear",select=FALSE)
  cc <- rsm_multi_contract(m); expect_false(cc$ready); expect_false(cc$model_common$nonempty)
  expect_error(rsm_predict_many(m,data.frame(N=3,K=2)),"no_positive_width")
})
