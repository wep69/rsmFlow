# Run after installing this or a later cumulative development version, with Rscript.
library(rsmFlow)
stopifnot(packageVersion('rsmFlow') >= '0.8.0.9002')
d <- expand.grid(x=seq(-1,1,length.out=4),z=seq(-1,1,length.out=4)); i <- seq_len(nrow(d)); d$a <- 4-d$x^2-d$z^2+.1*sin(i); d$b <- 3+d$x-.3*d$z^2+.12*sin(i)+.05*cos(i)
m <- rsm_fit_many(d,c('a','b'),c('x','z'),select=FALSE,coding='auto',sample_policy='common')
g <- c(a='max',b='max'); L <- list(a=list(low=1,high=5),b=list(low=1,high=5))
for(method in c('residual','parametric','pairs')) {
  set.seed(24); old <- .Random.seed
  a <- rsm_bootstrap_many(m,g,L,B=40,method=method,workers=1,search_args=list(grid_n=3))
  stopifnot(identical(old,.Random.seed))
  b <- rsm_bootstrap_many(m,g,L,B=40,method=method,workers=2,search_args=list(grid_n=3))
  stopifnot(identical(old,.Random.seed),identical(a$status,b$status),isTRUE(all.equal(a$replicates,b$replicates,tolerance=1e-10)),a$B_complete>=36)
}
A <- rsm_aftab_designs(); f <- paste0('x',1:4)
for(region in c('cube','sphere')) print(rsm_design_criteria(A[startsWith(names(A),region)],f,region=region)$summary)
cat('06D–07C local validator completed.\n')
