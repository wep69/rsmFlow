test_that("four polynomial families and hierarchy are explicit", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),rep=1:4)
  set.seed(15); d$y <- 10+3*d$x*d$z+rnorm(nrow(d),sd=.1)
  for (type in c("linear","interaction","pure_quadratic","quadratic")) {
    f <- rsm_fit_polynomial(d,"y",c("x","z"),type=type)
    expect_equal(f$model$rank,switch(type,linear=3L,interaction=4L,pure_quadratic=5L,quadratic=6L))
  }
  f <- rsm_fit_polynomial(d,"y",c("x","z"),select=TRUE)
  terms <- gsub("[[:space:]`]","",attr(stats::terms(f$model),"term.labels"))
  expect_true(all(c("x","z","x:z") %in% terms))
  d$y2 <- d$y+1
  expect_equal(nrow(rsm_fit_many(d,c("y","y2"),c("x","z"))$summary),2L)
})

test_that("PRESS equals explicit leave-one-out prediction for fixed model", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),rep=1:3)
  set.seed(4); d$y <- 10+d$x-d$z^2+rnorm(nrow(d))
  f <- rsm_fit_polynomial(d,"y",c("x","z"))
  e <- vapply(seq_len(nrow(d)),function(i) d$y[i]-predict(lm(f$formula,data=d[-i,]),d[i,]),numeric(1))
  expect_equal(unname(rsm_fit_statistics(f)$statistics["PRESS"]),sum(e^2),tolerance=1e-8)
})

test_that("quadratic extrema match known analytic points and rsm", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),rep=1:2)
  d$y <- 10+2*d$x-d$z-2*d$x^2-d$z^2
  f <- rsm_fit_polynomial(d,"y",c("x","z"))
  expect_equal(unname(rsm_canonical(f)$stationary_point),c(.5,-.5),tolerance=1e-8)
  expect_equal(unname(rsm_box_extrema(f)$maximum$solution),c(.5,-.5),tolerance=1e-8)
  expect_equal(rsm_box_extrema(f)$minimum$predicted,4,tolerance=1e-8)
  expect_equal(unname(rsm_box_extrema(f,2,c(x=2,z=0))$maximum$solution),c(.25,-.5),tolerance=1e-8)
  skip_if_not_installed("rsm")
  SO <- rsm::SO
  ref <- rsm::rsm(y ~ SO(x,z),data=d)
  expect_equal(unname(rsm::canonical(ref)$xs),unname(rsm_canonical(f)$stationary_point),tolerance=1e-7)
})

test_that("three-factor box extrema and bootstrap status are reproducible", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1),w=c(-1,0,1),rep=1:2)
  set.seed(17); d$y <- 10+d$x-d$z^2-d$w^2-d$x^2+rnorm(nrow(d),sd=.1)
  f <- rsm_fit_polynomial(d,"y",c("x","z","w"))
  a <- rsm_bootstrap_extrema(f,B=8L,method="parametric",seed=10)
  b <- rsm_bootstrap_extrema(f,B=8L,method="parametric",seed=10)
  expect_equal(a$replicates,b$replicates); expect_equal(length(a$status),8L)
  expect_equal(a$B_valid,8L)
})

test_that("desirability and common-domain safeguards work", {
  expect_error(rsm_desirability(1,"max",0,2,weight=0),"positive")
  expect_equal(rsmFlow:::.rf_global_desirability(c(0,.5),c(0,1)),.5)
  f <- list(factors=c("x","z"),bounds=list(lower=c(x=-1,z=-1),upper=c(x=1,z=1)))
  g <- f; g$bounds$lower[1] <- 0
  expect_equal(unname(rsmFlow:::.rf_common_bounds(list(f,g))$lower),c(0,-1))
  g$bounds$lower[1] <- 2
  expect_error(rsmFlow:::.rf_common_bounds(list(f,g)),"no common")
})

test_that("common-region information correctly detects singular design", {
  d <- expand.grid(x=c(-1,0,1),z=c(-1,0,1))
  a <- rsm_design_efficiency(list(full=d,rank_deficient=d[d$x==d$z,]),c("x","z"),list(lower=c(-1,-1),upper=c(1,1)),grid_n=5)
  expect_equal(a$summary$rank[1],6)
  expect_true(is.finite(a$summary$I_uniform[1])); expect_true(is.na(a$summary$D_information[2]))
})
