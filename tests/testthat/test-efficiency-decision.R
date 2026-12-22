test_that("economic extrema use original-unit marginal costs", {
 d <- expand.grid(N=c(0,50,100),P=c(0,25,50)); d$y <- 10+4*d$N/100-2*(d$N/100)^2+2*d$P/50-(d$P/50)^2
 m <- rsm_fit_polynomial(d,"y",c("N","P"),coding="auto")
 a <- rsm_efficiency_extrema(m,10,c(N=.2,P=.2),fixed_cost=3)
 expect_equal(unname(a$technical$maximum$solution_original),c(100,50),tolerance=1e-7)
 expect_equal(unname(a$economic$maximum$solution_original),c(50,25),tolerance=1e-7)
 expect_equal(a$economic$maximum$profit,104.5,tolerance=1e-7)
 expect_equal(a$economic$minimum$profit,97,tolerance=1e-7)
 raw <- rsm_fit_polynomial(d,"y",c("N","P"))
 expect_equal(rsm_efficiency_extrema(raw,10,c(N=.2,P=.2))$economic$maximum$solution_original,a$economic$maximum$solution_original,tolerance=1e-7)
})
test_that("price scenarios have paired lengths and consistent profit", {
 d <- expand.grid(x=-1:1,z=-1:1); d$y <- 5-d$x^2-d$z^2
 m <- rsm_fit_polynomial(d,"y",c("x","z"))
 a <- rsm_economic_sensitivity(m,c(1,2,4),c(x=1,z=1))
 expect_equal(unname(a$maximum_original[,1]),c(-.5,-.25,-.125),tolerance=1e-7)
 expect_true(all(a$summary$gain_vs_technical>=-1e-8))
 expect_error(rsm_economic_sensitivity(m,c(1,2,3),rbind(c(x=1,z=1),c(x=2,z=2))),"scenario lengths")
 expect_error(rsm_efficiency_extrema(m,1,c(x=-1,z=1)),"nonnegative")
})
test_that("fixed cost and reference shift profit but not optima", {
 d <- expand.grid(x=-1:1,z=-1:1,b=factor(c("A","B"))); d$y <- 5-d$x^2-d$z^2+2*(d$b=="B")
 m <- rsm_fit_polynomial(d,"y",c("x","z"),block="b")
 expect_error(rsm_efficiency_extrema(m),"block_level")
 a <- rsm_efficiency_extrema(m,1,c(x=1,z=1),block_level="A")
 b <- rsm_efficiency_extrema(m,1,c(x=1,z=1),fixed_cost=3,block_level="B")
 expect_equal(a$economic$maximum$solution_original,b$economic$maximum$solution_original)
 expect_equal(b$economic$maximum$profit-a$economic$maximum$profit,-1,tolerance=1e-7)
 expect_null(rsm_efficiency_extrema(m,block_level="A")$economic)
})
test_that("indefinite and flat response extrema occur on faces", {
 d <- expand.grid(x=-1:1,z=-1:1); d$y <- 4+d$x^2-d$z^2
 m <- rsm_fit_polynomial(d,"y",c("x","z")); a <- rsm_efficiency_extrema(m)
 expect_equal(a$technical$maximum$predicted,5,tolerance=1e-7)
 expect_equal(a$technical$minimum$predicted,3,tolerance=1e-7)
 d$y <- 4; m <- rsm_fit_polynomial(d,"y",c("x","z")); a <- rsm_efficiency_extrema(m)
 expect_equal(a$technical$maximum$predicted,4,tolerance=1e-7)
 expect_equal(a$technical$minimum$predicted,4,tolerance=1e-7)
})
