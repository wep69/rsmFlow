# Run after installing the development snapshot: Rscript scripts/benchmarks/validate_phase03e.R
library(rsmFlow)
set.seed(824L)
for(k in 2:3) for(case in 1:4) {
 f <- paste0('x',seq_len(k)); d <- expand.grid(setNames(rep(list(-2:2),k),f))
 d <- d[rep(seq_len(nrow(d)),each=3),,drop=FALSE]; rownames(d) <- NULL
 d$block <- factor(rep(1:3,length.out=nrow(d)))
 err <- rnorm(nrow(d)); d$a <- 3+d$x1-0.4*d$x2^2+as.numeric(d$block)/4+err/5
 d$b <- 2-d$x2+0.2*d$x1*d$x2+as.numeric(d$block)/3+err/5+rnorm(nrow(d))/10
 if(case %% 2L==0L) {d$a[1:2] <- NA; d$b[4:5] <- NA}
 m <- rsm_fit_many(d,c('a','b'),f,block='block',coding='auto',select=FALSE)
 cv <- rsm_cv_many(m,5,2,selection='fixed',seed=case)
 stopifnot(all(cv$metrics$coverage==1))
 for(r in c('a','b')) for(rr in 1:2) for(j in 1:5) {
   p <- subset(cv$predictions,response==r & repeat_id==rr & fold==j)
   z <- m$fits[[r]]; tr <- z$data[!rownames(z$data) %in% p$row_id,,drop=FALSE]
   ref <- lm(z$formula,data=tr)
   pr <- predict(ref,newdata=z$data[p$row_id,,drop=FALSE])
   stopifnot(isTRUE(all.equal(unname(pr),p$predicted,tolerance=1e-8)))
 }
 a <- rsm_response_dependence(m); stopifnot(isTRUE(all.equal(unname(a$matrices$fitted$covariance),unname(cov(a$errors$fitted,use='complete.obs')),tolerance=1e-8)))
 stopifnot(nrow(rsm_multi_summary(m,cv))==2L)
}
cat('03E benchmark passed: 8 scenarios, 160 refits\n')
