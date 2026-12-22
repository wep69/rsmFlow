test_that("coding aligns named vectors and rejects ambiguous conversions", {
  d <- expand.grid(N=c(40,80,120),K=c(20,40,60))
  z <- rsm_code(d,c("N","K"),center=c(K=40,N=80),scale=c(K=20,N=40))
  expect_equal(z$N,rep(c(-1,0,1),3))
  expect_equal(rsm_decode(z,attr(z,"rsmFlow_coding")),d)
  expect_error(rsm_code(z,c("N","K")),"already")
  expect_error(rsm_code(d,c("N","K"),scale=c(1,-1)),"positive")
  expect_error(rsm_code(d,c("N","K"),center=c(N=1,X=2)),"names")
})
test_that("automatic coding, natural coefficients and covariance agree with raw fit", {
  d <- expand.grid(N=c(40,80,120),K=c(20,40,60),P=c(10,20,30),block=factor(1:2))
  set.seed(21); d$y <- 5+.05*d$N-.0003*d$N^2+.02*d$K+.001*d$K*d$P+as.integer(d$block)+rnorm(nrow(d),sd=.15)
  fit <- rsm_fit_polynomial(d,"y",c("N","K","P"),block="block",coding="auto")
  raw <- rsm_fit_polynomial(d,"y",c("N","K","P"),block="block")
  expect_equal(rsm_predict_original(fit,d,interval="confidence"),predict(raw,d,interval="confidence"),tolerance=1e-7)
  a <- rsm_polynomial_coefficients(fit); b <- rsm_polynomial_coefficients(raw)
  expect_equal(a$coefficients,b$coefficients,tolerance=1e-7)
  expect_equal(a$covariance,b$covariance,tolerance=1e-7)
  expect_equal(unname(fit$bounds$lower),rep(-1,3))
  expect_equal(unname(fit$original_bounds$upper),c(120,60,30))
  expect_error(rsm_predict_original(fit,d[c("N","K","P")]),"block")
})
test_that("component ANOVA and pure error reconcile with corrected total", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),block=factor(1:3))
  set.seed(22); d$y <- 10+d$x-d$z^2+d$x*d$z+as.integer(d$block)+rnorm(nrow(d))
  f <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
  a <- rsm_polynomial_anova(f); s <- a$sequential; l <- a$lack_of_fit
  expect_equal(sum(s$SS[s$component!="corrected_total"]),s$SS[s$component=="corrected_total"],tolerance=1e-8)
  expect_equal(sum(s$df[s$component!="corrected_total"]),nrow(d)-1)
  expect_equal(unname(l$pure_error["df"]),16)
  expect_equal(unname(l$lack_of_fit["df"]),3)
  expect_equal(unname(l$pure_error["SS"]+l$lack_of_fit["SS"]),unname(l$residual["SS"]),tolerance=1e-8)
  expect_true(l$test_available)
})
test_that("exact settings and unavailable pure error are disclosed", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1)); d$y <- seq_len(nrow(d))^2
  f <- rsm_fit_polynomial(d,"y",c("x","z"))
  l <- rsm_lack_of_fit(f); expect_false(l$test_available); expect_equal(unname(l$pure_error["df"]),0)
  d <- rbind(d,d[1,]); d$x[10] <- d$x[10]+1e-13
  f <- rsm_fit_polynomial(d,"y",c("x","z"))
  expect_equal(rsm_lack_of_fit(f)$unique_settings,10)
})
test_that("multiple responses share a coding map despite missing responses", {
  d <- expand.grid(x=c(-2,0,2),z=c(-1,0,1),rep=1:3)
  set.seed(31); d$a <- d$x+rnorm(nrow(d)); d$b <- d$z+rnorm(nrow(d)); d$b[d$x==2] <- NA
  out <- rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE,coding="auto")
  expect_length(out$fits,2); expect_identical(out$fits$a$coding,out$fits$b$coding)
  other <- rsm_fit_polynomial(d,"a",c("x","z"),type="linear",coding=list(center=c(1,0),scale=c(2,1)))
  expect_error(rsmFlow:::.rf_common_bounds(list(out$fits$a,other)),"incompatible")
})
test_that("term parser distinguishes names with spaces from ordinary names", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),rep=1:2); names(d)[1:2] <- c("soil pH","soilpH")
  d$y <- 3+d[[1]]-d[[1]]^2-d[[2]]^2
  f <- rsm_fit_polynomial(d,"y",names(d)[1:2])
  expect_equal(unname(rsm_canonical(f)$stationary_point),c(.5,0),tolerance=1e-8)
})
