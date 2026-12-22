.rf_selection_fixture <- function(k=2L) {
  d <- if(k==2L) expand.grid(x=-1:1,z=-1:1,rep=1:4) else expand.grid(x=-1:1,z=-1:1,w=-1:1,rep=1:3)
  d$b <- factor(d$rep)
  d$y <- 5+2*d$x-1.5*d$z^2+0.2*as.numeric(d$b)+sin(seq_len(nrow(d)))*.15
  d
}

test_that("exhaustive search preserves strong and weak heredity", {
  p <- list(x=character(),z=character(),w=character(),xz=c("x","z"),xw=c("x","w"),zw=c("z","w"),xx="x",zz="z",ww="w")
  for(h in c("strong","weak")) {
    ss <- rsmFlow:::.rf_hierarchical_subsets(p,h)
    for(s in ss) for(t in s) {
      pr <- p[[t]]
      expect_true(if(h=="strong" || length(pr)<=1) all(pr %in% s) else any(pr %in% s))
    }
  }
  expect_length(rsmFlow:::.rf_hierarchical_subsets(p,"strong"),95L)
  expect_length(rsmFlow:::.rf_hierarchical_subsets(p,"weak"),185L)
})

test_that("candidate AICc and BIC use likelihood degrees of freedom", {
  d <- .rf_selection_fixture(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="b",select=TRUE,selection_method="AICc")
  tab <- f$selection_candidates; m <- f$model; k <- attr(logLik(m),"df"); n <- nobs(m)
  s <- tab[tab$selected,]
  expect_equal(nrow(s),1L); expect_equal(s$AIC,AIC(m)); expect_equal(s$BIC,BIC(m))
  expect_equal(s$AICc,AIC(m)+2*k*(k+1)/(n-k-1)); expect_equal(unname(rsm_fit_statistics(f)$statistics["AICc"]),s$AICc)
  expect_equal(s$AICc,min(tab$AICc,na.rm=TRUE),tolerance=1e-8)
  expect_equal(sum(tab$akaike_weight,na.rm=TRUE),1)
  expect_true(all(tab$n==n)); expect_true(all(tab$rank>=nlevels(d$b)))
})

test_that("PRESS equals explicit row deletion and CV RMSE ranking", {
  d <- .rf_selection_fixture(); f <- rsm_fit_polynomial(d,"y",c("x","z"),block="b",select=TRUE,selection_method="PRESS")
  p <- vapply(seq_len(nrow(d)),function(i) as.numeric(predict(lm(f$formula,data=d[-i,]),newdata=d[i,,drop=FALSE])),numeric(1))
  tab <- f$selection_candidates; expect_equal(tab$PRESS[tab$selected],sum((d$y-p)^2),tolerance=1e-8)
  expect_equal(tab$PRESS[tab$selected],min(tab$PRESS,na.rm=TRUE),tolerance=1e-8)
  g <- rsm_fit_polynomial(d,"y",c("x","z"),block="b",select=TRUE,selection_method="CV_RMSE")
  expect_equal(g$polynomial_spec$terms,f$polynomial_spec$terms)
  expect_true(all(is.na(tab$akaike_weight)))
})

test_that("undefined likelihood and AICc do not masquerade as finite scores", {
  d <- data.frame(x=c(0,1,0,1),z=c(0,0,1,1),y=c(1,2,5,7))
  m <- lm(y~x+z,d); expect_true(is.na(rsmFlow:::.rf_selection_scores(m)["AICc"]))
  d <- .rf_selection_fixture(); d$y <- 5+d$x
  f <- rsm_fit_polynomial(d,"y",c("x","z"),select=TRUE,selection_method="BIC")
  expect_identical(f$selection_status,"undefined_residual_variance"); expect_null(f$selection_candidates)
})

test_that("unit leverage prevents invalid PRESS rankings", {
  d <- data.frame(x=c(0,0,0,0,1),z=c(0,1,2,3,2),y=c(2,1,3,1,8))
  m <- lm(y~x+z,d); expect_true(is.na(rsmFlow:::.rf_selection_scores(m)["PRESS"]))
})

test_that("multiresponse criterion overrides and missing rows stay aligned", {
  d <- .rf_selection_fixture(); d$a <- d$y; d$y[1] <- NA
  f <- rsm_fit_many(d,c("y","a"),c("x","z"),coding="auto",selection_method="AICc",response_options=list(a=list(selection_method="BIC")))
  expect_identical(f$summary$selection_method,c("AICc","BIC")); expect_equal(f$summary$n,c(nrow(d)-1,nrow(d)))
  expect_true(all(f$fits$y$selection_candidates$n==nrow(d)-1))
  expect_equal(f$fits$a$selection_candidates$BIC[f$fits$a$selection_candidates$selected],min(f$fits$a$selection_candidates$BIC,na.rm=TRUE),tolerance=1e-8)
})

test_that("grouped CV reselection retains criterion and fixed refits clear old scores", {
  d <- .rf_selection_fixture(3L)
  f <- rsm_fit_polynomial(d,"y",c("x","z","w"),type="linear",select=TRUE,selection_method="BIC")
  cv <- rsm_cv_polynomial(f,folds=3,selection="reselect",seed=8)
  expect_equal(cv$coverage,1)
  for(i in seq_len(nrow(cv$fold_status))) {
    te <- cv$predictions$row_id[cv$predictions$fold==i]
    g <- rsm_fit_polynomial(d[!rownames(d)%in%te,],"y",c("x","z","w"),type="linear",select=TRUE,selection_method="BIC",bounds=f$bounds)
    expect_identical(cv$fold_status$formula[i],paste(deparse(g$formula),collapse=" "))
  }
  expect_null(rsmFlow:::.rf_fixed_poly_refit(f,f$data)$selection_candidates)
})
