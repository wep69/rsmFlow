test_that("canonical details reproduce a coded three-factor polynomial", {
 d <- expand.grid(N=seq(20,100,length.out=5),P=seq(10,50,length.out=5),K=seq(5,25,length.out=5))
 d$y <- 10 - ((d$N-60)/40-.2)^2 - 2*((d$P-30)/20+.1)^2 - 3*((d$K-15)/10)^2
 m <- rsm_fit_polynomial(d,"y",c("N","P","K"),coding="auto")
 ca <- rsm_canonical_details(m)
 expect_equal(ca$status,"unique"); expect_equal(ca$nature,"maximum")
 expect_equal(unname(ca$stationary_point_original),c(68,28,15),tolerance=1e-8)
 expect_equal(ca$stationary_response,10,tolerance=1e-8)
 expect_equal(unname(ca$hessian_eigenvalues),2*unname(ca$eigenvalues))
 z <- c(.1,-.2,.4); w <- as.vector(crossprod(ca$eigenvectors,z))
 yy <- ca$intercept+sum(ca$canonical_linear*w+ca$canonical_quadratic*w^2)
 expect_equal(yy,unname(predict(m$model,newdata=data.frame(N=z[1],P=z[2],K=z[3]))),tolerance=1e-8)
})
test_that("flat directions distinguish stationary sets from linear drift", {
 d <- expand.grid(x=-2:2,z=-2:2); d$y <- 5-(d$x-.5)^2
 m <- rsm_fit_polynomial(d,"y",c("x","z"))
 ca <- rsm_canonical_details(m)
 expect_equal(ca$status,"stationary_set_at_tolerance"); expect_equal(ca$nature,"nonunique_maximum")
 expect_equal(ncol(ca$null_directions_original),1L); expect_true(all(is.na(ca$stationary_point_original)))
 d$y <- d$y+d$z; m <- rsm_fit_polynomial(d,"y",c("x","z"))
 expect_equal(rsm_canonical_details(m)$status,"no_stationary_at_tolerance")
})
test_that("canonical geometry separates saddle and outside-box extrema", {
 d <- expand.grid(x=-2:2,z=-2:2); d$y <- (d$x-3)^2-d$z^2
 m <- rsm_fit_polynomial(d,"y",c("x","z")); ca <- rsm_canonical_details(m)
 expect_equal(ca$nature,"saddle"); expect_false(ca$representative_inside_box)
})
test_that("fixed blocks change intercept but not geometry", {
 d <- expand.grid(x=-2:2,z=-2:2,block=factor(c("A","B"))); d$y <- 5-d$x^2-d$z^2+3*(d$block=="B")
 m <- rsm_fit_polynomial(d,"y",c("x","z"),block="block")
 expect_error(rsm_canonical_details(m),"block_level")
 a <- rsm_canonical_details(m,block_level="A"); b <- rsm_canonical_details(m,block_level="B")
 expect_equal(b$stationary_response-a$stationary_response,3,tolerance=1e-8)
 expect_equal(a$stationary_point_original,b$stationary_point_original)
 expect_true(a$repeated_or_near_eigenvalues)
})
