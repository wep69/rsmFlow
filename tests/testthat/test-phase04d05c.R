test_that("geometry audit agrees with fitted response and box conditions", {
  d <- expand.grid(N=c(0,50,100),P=c(0,25,50))
  d$y <- 20-((d$N-40)/50)^2-((d$P-30)/25)^2
  m <- rsm_fit_polynomial(d,"y",c("N","P"),coding="auto")
  a <- rsm_geometry_audit(m)
  expect_true(a$passed); expect_true(all(a$checks$passed))
  expect_equal(unname(a$extrema$technical$maximum$solution_original),c(40,30),tolerance=1e-7)
})
test_that("geometry audit supports saddle and fixed blocks", {
  d <- expand.grid(x=-1:1,z=-1:1,b=factor(c("A","B")))
  d$y <- 5+d$x^2-d$z^2+2*(d$b=="B")
  m <- rsm_fit_polynomial(d,"y",c("x","z"),block="b")
  expect_true(rsm_geometry_audit(m,block_level="B")$passed)
  expect_error(rsm_geometry_audit(m),"block_level")
})
test_that("decision scores respect names, saturation and ignored responses", {
  Y <- cbind(a=c(5,10,12),b=c(5,0,12))
  L <- list(a=list(low=0,high=10),b=list(low=0,high=10))
  s <- rsm_multi_scores(Y,c(b="min",a="max"),L,c(b=1,a=3))
  expect_equal(s$scores$desirability,c(.5,1,0))
  expect_equal(s$scores$quadratic_loss,c(.25,0,.36))
  expect_equal(s$scores$distance,c(.5,0,.5))
  expect_equal(s$pareto_utility[,"a"],Y[,"a"])
  z <- rsm_multi_scores(Y,c(a="max",b="min"),L,c(a=1,b=0))
  expect_equal(z$scores$desirability,c(.5,1,1)); expect_equal(ncol(z$pareto_utility),1)
  expect_error(rsm_multi_scores(Y,c("max","min"),L),"named")
})
test_that("target and interval losses preserve direction and asymmetry", {
  Y <- cbind(a=c(2,4,7,10),b=c(1,4,6,9))
  L <- list(a=list(low=0,high=10,target=4,shape=c(2,1)),b=list(low=3,high=7))
  s <- rsm_multi_scores(Y,c(a="target",b="interval"),L)
  expect_equal(s$individual[,"a"],c(.25,1,.5,0))
  expect_equal(s$deviation[,"b"],c(.5,0,0,.5))
  expect_equal(s$scores$desirability[2],1)
  expect_error(rsm_multi_scores(Y,c(a="target",b="interval"),L,c(a=0,b=0)),"positive")
})
.rf_05_test <- function() {
  d <- expand.grid(x=0:2,z=0:2); d <- d[d$x+d$z<=2,]
  d <- rbind(d,d); d$a <- d$x; d$b <- d$z
  rsm_fit_many(d,c("a","b"),c("x","z"),type="linear",select=FALSE,coding="auto")
}
test_that("hull constraints exclude unsupported corners and preserve Pareto tradeoff", {
  m <- .rf_05_test(); L <- list(a=list(low=0,high=2),b=list(low=0,high=2)); g <- c(a="max",b="max")
  a <- rsm_multi_compare(m,g,L,grid_n=5,region="hull")
  expect_true(all(rowSums(a$original[a$candidates$feasible,,drop=FALSE])<=2+1e-7))
  expect_true(any(!a$candidates$inside_all_observed_hulls))
  i <- a$solutions$candidate[a$solutions$method=="desirability"]
  expect_equal(unname(a$original[i,]),c(1,1),tolerance=1e-7)
  expect_true(all(abs(rowSums(a$original[a$pareto,,drop=FALSE])-2)<1e-7))
  b <- rsm_multi_compare(m,g,L,grid_n=5,region="flag_hull")
  i <- b$solutions$candidate[b$solutions$method=="desirability"]
  expect_false(b$candidates$inside_all_observed_hulls[i])
})
test_that("linear and response constraints are exact and infeasibility is not certified", {
  m <- .rf_05_test(); L <- list(a=list(low=0,high=2),b=list(low=0,high=2)); g <- c(a="max",b="max")
  a <- rsm_multi_compare(m,g,L,grid_n=5,region="box",linear=list(A=matrix(c(1,1),1,dimnames=list(NULL,c("x","z"))),b=1),response_bounds=list(a=c(.4,Inf)))
  ix <- a$candidates$feasible
  expect_true(any(ix)); expect_true(all(rowSums(a$original[ix,,drop=FALSE])<=1)); expect_true(all(a$predictions[ix,"a"]>=.4))
  b <- rsm_multi_compare(m,g,L,grid_n=5,response_bounds=list(a=c(5,Inf)))
  expect_identical(b$status,"no_feasible_candidate_found"); expect_equal(nrow(b$solutions),0); expect_length(b$pareto,0)
})
test_that("3D observed hull halfspaces correctly identify tetrahedral support", {
  X <- rbind(c(0,0,0),diag(3)); H <- rsmFlow:::.rf_hull_halfspaces(X,1e-8)
  inside <- function(x) all(as.vector(H$A%*%x)<=H$b+1e-8)
  expect_true(inside(c(.2,.2,.2))); expect_false(inside(c(.8,.8,.8)))
  expect_null(rsmFlow:::.rf_hull_halfspaces(X[,c(1,2,2)],1e-8))
})
test_that("sphere constraints use half-range units and block is explicit", {
  d <- expand.grid(x=0:2,z=0:2,b=factor(c("A","B")))
  d$a <- d$x+as.numeric(d$b); d$c <- d$z
  m <- rsm_fit_many(d,c("a","c"),c("x","z"),block="b",type="linear",select=FALSE,coding="auto")
  L <- list(a=list(low=0,high=4),c=list(low=0,high=2)); g <- c(a="max",c="max")
  expect_error(rsm_multi_compare(m,g,L,grid_n=5),"block_level")
  a <- rsm_multi_compare(m,g,L,grid_n=5,block_level="B",radius=.5)
  expect_true(any(a$candidates$feasible))
  expect_true(all(rowSums((a$original[a$candidates$feasible,,drop=FALSE]-1)^2)<=.25+1e-7))
})
