test_that("missing and infinite values are audited with original row positions", {
  d <- expand.grid(x=-1:1,z=-1:1,rep=1:3); d$y <- sin(seq_len(nrow(d)))+d$x
  d$y[2] <- NA_real_; d$x[4] <- Inf; d$z[6] <- NaN
  f <- rsm_fit_polynomial(d,"y",c("x","z"))
  expect_identical(f$omitted_rows,c(2L,4L,6L))
  expect_equal(f$row_audit$reason[c(2,4,6)],c("y","x","z"))
  expect_equal(rownames(f$data),f$row_audit$row_id[f$row_audit$included])
  expect_error(rsm_fit_polynomial(d,"y",c("x","z"),na_policy="fail"),"Incomplete")
})
test_that("common response samples preserve row identity and shared coding", {
  d <- expand.grid(x=-1:1,z=-1:1,rep=1:3); d$a <- sin(seq_len(nrow(d))); d$b <- cos(seq_len(nrow(d)))
  d$a[1] <- NA; d$b[2] <- NA
  a <- rsm_fit_many(d,c("a","b"),c("x","z"),select=FALSE,coding="auto",sample_policy="common")
  expect_length(a$fits,2); expect_equal(a$summary$n,c(25,25))
  expect_identical(rownames(a$fits$a$data),rownames(a$fits$b$data))
  expect_equal(a$row_audits$a$reason[2],"missing_in_other_response")
  expect_identical(a$fits$a$omitted_rows,c(1L,2L)); expect_identical(a$fits$a$coding,a$fits$b$coding)
  b <- rsm_fit_many(d,c("a","b"),c("x","z"),select=FALSE)
  expect_equal(b$summary$n,c(26,26))
  expect_error(rsm_fit_many(d,c("a","b"),c("x","z"),sample_policy="common",na_policy="fail"),"Common sample")
})
test_that("rank deficiency and saturated starts do not silently downgrade", {
  d <- data.frame(x=rep(-1:1,each=4),z=rep(-1:1,each=4),y=1:12)
  expect_error(rsm_fit_polynomial(d,"y",c("x","z"),select=TRUE),"full rank")
  d <- data.frame(x=c(0,1,0),z=c(0,0,1),y=1:3)
  expect_error(rsm_fit_polynomial(d,"y",c("x","z"),type="linear"),"residual degrees")
  expect_error(rsm_fit_polynomial(transform(d,x=1),"y",c("x","z")),"must vary")
})
test_that("constant response and exact fit disable unsupported inference", {
  d <- expand.grid(x=-1:1,z=-1:1,rep=1:2); d$y <- 5
  f <- rsm_fit_polynomial(d,"y",c("x","z"),select=TRUE)
  expect_identical(f$fit_status,"constant_response"); expect_identical(f$selection_status,"undefined_residual_variance")
  s <- rsm_fit_statistics(f)
  expect_true(all(is.na(s$statistics[c("R2","R2_adjusted","R2_predicted","AIC","BIC")])))
  expect_true(all(is.na(s$residuals$cooks))); expect_true(all(is.na(s$components$partial$p_value)))
  expect_true(rsm_canonical(f)$singular_or_flat); expect_true(all(is.na(rsm_canonical(f)$stationary_point)))
  d$y <- 5+d$x-d$z^2; f <- rsm_fit_polynomial(d,"y",c("x","z"),select=TRUE)
  expect_identical(f$fit_status,"numerically_exact"); expect_equal(unname(rsm_fit_statistics(f)$statistics["R2"]),1)
})
test_that("strong and weak hierarchy preserve required parents", {
  p <- list(x=character(),z=character(),`x:z`=c("x","z"),`I(x^2)`="x")
  s <- rsmFlow:::.rf_hierarchy_allowed(names(p),p,"strong")
  w <- rsmFlow:::.rf_hierarchy_allowed(names(p),p,"weak")
  expect_false(s[["x"]]); expect_false(s[["z"]]); expect_false(w[["x"]]); expect_true(w[["z"]])
  expect_false(rsmFlow:::.rf_hierarchy_allowed(c("x","x:z"),p,"weak")[["x"]])
  d <- expand.grid(x=-1:1,z=-1:1,rep=1:4); d$y <- 5+3*d$x*d$z+sin(seq_len(nrow(d)))/10
  f <- rsm_fit_polynomial(d,"y",c("x","z"),select=TRUE)
  expect_true(all(f$selection_tests$eligible[f$selection_tests$removed]))
  expect_equal(sum(f$selection_tests$removed),nrow(f$selection_history))
})
test_that("legacy generic and modern diagnostic keys reconcile", {
  d <- expand.grid(x=-1:1,z=-1:1,rep=1:3); d$y <- 5+d$x-d$x^2-d$z^2+sin(seq_len(nrow(d)))/10
  a <- rsm_fit(d,"y",c("x","z")); b <- rsm_fit_polynomial(d,"y",c("x","z"))
  expect_equal(unname(predict(a)),unname(predict(b)),tolerance=1e-9)
  expect_equal(rsm_canonical(a)$stationary_point,rsm_canonical(b)$stationary_point,tolerance=1e-9)
  da <- rsm_diagnostics(a); db <- rsm_diagnostics(b)
  expect_true(all(names(da) %in% names(db))); expect_equal(db$PRESS,rsm_influence(b)$PRESS)
  expect_equal(db$r_squared,da$r_squared,tolerance=1e-9)
  expect_equal(rsm_cv_polynomial(a,folds=9)$coverage,1)
})
test_that("fixed refits preserve block levels and report losses", {
  d <- expand.grid(x=-1:1,z=-1:1,b=factor(c("B","A"),levels=c("B","A")))
  d$y <- 5+d$x+as.numeric(d$b)+sin(seq_len(nrow(d)))
  f <- rsm_fit_polynomial(d,"y",c("x","z"),block="b")
  expect_error(rsmFlow:::.rf_fixed_poly_refit(f,d[d$b=="A",]),"fixed block level")
  g <- rsmFlow:::.rf_fixed_poly_refit(f,d[nrow(d):1,])
  expect_equal(g$model$xlevels,f$model$xlevels)
  expect_equal(coef(g$model),coef(f$model),tolerance=1e-9)
})
