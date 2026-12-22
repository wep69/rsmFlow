.rf_joint_fixture <- function() {
  d <- expand.grid(x=seq(-1,1,length.out=4),z=seq(-1,1,length.out=4)); i <- seq_len(nrow(d)); d$a <- 4-d$x^2-d$z^2+.1*sin(i); d$b <- 3+d$x-.3*d$z^2+.12*sin(i)+.05*cos(i)
  rsm_fit_many(d,c('a','b'),c('x','z'),select=FALSE,coding='auto',sample_policy='common')
}
test_that('joint bootstrap is reproducible, aligned and reports covariance', {
  m <- .rf_joint_fixture(); g <- c(a='max',b='max'); L <- list(a=list(low=1,high=5),b=list(low=1,high=5))
  set.seed(18); old <- .Random.seed
  a <- rsm_bootstrap_many(m,g,L,B=20,search_args=list(grid_n=3)); b <- rsm_bootstrap_many(m,g,L,B=20,search_args=list(grid_n=3))
  expect_identical(old,.Random.seed); expect_equal(a$replicates,b$replicates); expect_equal(nrow(a$replicates),20); expect_true(a$error_covariance[1,2]>0); expect_true(all(a$replicates[,'desirability']>=0,na.rm=TRUE))
  p <- rsm_bootstrap_many(m,g,L,B=20,method='parametric',search_args=list(grid_n=3)); expect_equal(diag(p$error_covariance),vapply(m$fits,function(z) sigma(z$model)^2,numeric(1)),ignore_attr=TRUE)
})
test_that('joint bootstrap rejects incompatible row alignment', {
  m <- .rf_joint_fixture(); m$fits$b$data <- m$fits$b$data[nrow(m$fits$b$data):1,]
  expect_error(rsm_bootstrap_many(m,c(a='max',b='max'),list(a=list(low=1,high=5),b=list(low=1,high=5)),B=20),'not aligned')
})
test_that('classical CCD variants and BBD have expected geometry', {
  f <- c('x','y','z'); a <- rsm_classical_design(f,'ccc'); b <- rsm_classical_design(f,'ccf'); c0 <- rsm_classical_design(f,'cci'); d <- rsm_classical_design(f,'bbd')
  expect_equal(nrow(a),19); expect_equal(max(abs(as.matrix(a[f]))),8^.25); expect_equal(max(abs(as.matrix(b[f]))),1); expect_equal(max(abs(as.matrix(c0[f]))),1); expect_equal(nrow(d),17); expect_true(all(rowSums(as.matrix(d[f])!=0)%in%c(0,2)))
})
test_that('Aftab theoretical recipes have expected runs and replication', {
  a <- rsm_aftab_designs(); expect_length(a,7); expect_true(all(vapply(a,nrow,integer(1))==32)); f <- paste0('x',1:4)
  expect_equal(vapply(a,function(d) nrow(d)-nrow(unique(d[f])),integer(1)),setNames(c(8L,8L,0L,7L,7L,7L,7L),names(a)))
  expect_true(all(abs(sqrt(rowSums(as.matrix(a$sphere_S4_S1_8S0[f])^2))[1:24]-2)<1e-12))
})
test_that('common-region criteria reproduce information and exact moments', {
  f <- c('x','y'); d <- rsm_classical_design(f,'ccf'); a <- rsm_design_criteria(list(a=d),f,samples=500)
  X <- model.matrix(~x+y+x:y+I(x^2)+I(y^2),d); V <- solve(crossprod(X)/nrow(X)); expect_equal(a$summary$A_loss,sum(diag(V))); expect_equal(a$summary$D_loss,det(V)^(1/6)); expect_equal(a$summary$df_pure_error,4); expect_equal(a$summary$df_lack_of_fit,3)
  expect_equal(rsmFlow:::.rf_design_moment(c(2,0),'sphere',2),1); expect_equal(rsmFlow:::.rf_design_moment(c(2,2),'sphere',2),2/3)
})
test_that('spherical equivalent designs share information criteria', {
  a <- rsm_aftab_designs(); f <- paste0('x',1:4); r <- rsm_design_criteria(a[c('sphere_S4_S1_8S0','sphere_S2_8S0')],f,'sphere',samples=500)$summary
  expect_equal(r[1,c('D_loss','A_loss','E_loss','I_loss','ID_loss')],r[2,c('D_loss','A_loss','E_loss','I_loss','ID_loss')],ignore_attr=TRUE)
})
test_that('rotatability distinguishes full factorial rotatable CCD from face-centered CCD', {
  f <- c('x','y'); a <- rsm_classical_design(f,'ccc'); b <- rsm_classical_design(f,'ccf')
  r <- rsm_design_criteria(list(ccc=a,ccf=b),f,'sphere',radius=sqrt(2),samples=500)$summary
  expect_true(r$rotatable_numeric[1]); expect_false(r$rotatable_numeric[2])
})
