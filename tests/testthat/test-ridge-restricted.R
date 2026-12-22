test_that("linear ridge has analytical solutions and respects box", {
 d <- expand.grid(x=-1:1,z=-1:1); d$y <- 3+2*d$x+d$z
 m <- rsm_fit_polynomial(d,"y",c("x","z"),type="linear")
 a <- rsm_ridge_restricted(m,c(0,.5,1,sqrt(2)))
 expect_equal(a$maximum$summary$predicted,c(3,3+sqrt(5)/2,3+sqrt(5),6),tolerance=1e-7)
 expect_equal(a$minimum$summary$predicted,6-a$maximum$summary$predicted,tolerance=1e-7)
 expect_true(all(a$maximum$summary$radius_error<1e-7))
 expect_true(all(a$maximum$summary$box_violation<1e-7))
 expect_error(rsm_ridge_restricted(m,2),"radii")
})
test_that("ridge hard cases and flat curvature retain feasible extrema", {
 d <- expand.grid(x=-2:2,z=-2:2); d$y <- 10+d$x^2-d$z^2
 m <- rsm_fit_polynomial(d,"y",c("x","z"))
 a <- rsm_ridge_restricted(m,c(.5,1,sqrt(1.25)))
 expect_equal(a$maximum$summary$predicted,c(11,14,13),tolerance=1e-7)
 expect_equal(a$minimum$summary$predicted,c(9,6,7),tolerance=1e-7)
 d$y <- 5; m <- rsm_fit_polynomial(d,"y",c("x","z"))
 expect_equal(rsm_ridge_restricted(m,1.2)$maximum$summary$predicted,5,tolerance=1e-7)
})
test_that("ridge coordinates are original units and blocks are explicit", {
 d <- expand.grid(N=c(20,60,100),P=c(10,30,50),K=c(5,15,25),b=factor(c("A","B")))
 d$y <- (d$N-60)/40+2*(d$P-30)/20+3*(d$K-15)/10+4*(d$b=="B")
 m <- rsm_fit_polynomial(d,"y",c("N","P","K"),block="b",type="linear",coding="auto")
 expect_error(rsm_ridge_restricted(m,.5),"block_level")
 a <- rsm_ridge_restricted(m,.5,block_level="A"); b <- rsm_ridge_restricted(m,.5,block_level="B")
 expect_equal(a$maximum$summary$predicted,sqrt(14)/2,tolerance=1e-7)
 expect_equal(b$maximum$summary$predicted-a$maximum$summary$predicted,4,tolerance=1e-7)
 expect_equal(unname(a$maximum$original[1,]),c(60,30,15)+c(40,20,10)*.5*c(1,2,3)/sqrt(14),tolerance=1e-7)
})
