# Optional UI tests: require installed Shiny and installed package resources.
.rf_app_env <- function() {
  testthat::skip_if_not_installed('shiny',minimum_version='1.5.0')
  path <- system.file('shiny','app.R',package='rsmFlow')
  if(!nzchar(path)) stop('Installed Shiny resource missing.')
  e <- new.env(parent=globalenv()); source(path,local=e,encoding='UTF-8'); e
}
.rf_app_inputs <- function(session,responses=c('Yield','Quality'),engine='poly') {
  session$setInputs(source='demo',engine=engine,factors=c('N','P'),responses=responses,seed=123,
                    block='',type='quadratic',select=FALSE,criterion='partial_F',coding=TRUE,
                    na_policy='omit',reg_method='ridge',lambda=.01,lang='pt',fit=0,
                    active_response='Yield',economic=FALSE,folds=3,cv_go=0,opt_go=0,
                    multi_go=0,boot_go=0,design_go=0,region='box',multi_region='hull',
                    B=20,conf=.95,boot_method='residual')
  session$flushReact()
}
test_that('Shiny preserves a separately installed legacy entry point', {
  e <- .rf_app_env()
  expect_true(is.function(e$server)); expect_true(file.exists(system.file('shiny','www','rsm.css',package='rsmFlow')))
  expect_true(file.exists(system.file('shiny-legacy','app.R',package='rsmFlow')))
  expect_error(run_rsm_app(legacy=NA),'legacy')
})
test_that('Shiny demo and CSV import preserve column names and decimal conventions', {
  e <- .rf_app_env(); d <- e$rf_demo()
  expect_equal(nrow(d),50L); expect_identical(d,e$rf_demo())
  p <- tempfile(fileext='.csv'); on.exit(unlink(p),add=TRUE)
  writeLines(c('N;P;Yield','10,5;5;2,4','20;8;3,1'),p)
  x <- e$rf_read(p,';',','); expect_equal(x$N,c(10.5,20)); expect_equal(x$Yield,c(2.4,3.1))
  expect_error(e$rf_read(p,',',','),'distintos')
  writeLines(c('N;N;Yield','10;5;2'),p); expect_error(e$rf_read(p,';','.'),'únicos')
})
test_that('Shiny captures model settings at click time and rejects stale results', {
  e <- .rf_app_env()
  shiny::testServer(e$server, {
    .rf_app_inputs(session); session$setInputs(fit=1); session$flushReact()
    session$setInputs(type='linear') # change before first explicit read
    expect_error(current(),class='shiny.silent.error')
    session$setInputs(fit=2); session$flushReact()
    expect_identical(current()$config$type,'linear')
    expect_equal(length(poly()$fits),2L)
    session$setInputs(active_response='Yield',opt_go=1); session$flushReact()
    expect_true(is.finite(opt()$technical$maximum$predicted))
    session$setInputs(fit=3); session$flushReact()
    expect_error(opt(),class='shiny.silent.error')
  })
})
test_that('Shiny exposes paired response search and fixed-formula bootstrap', {
  e <- .rf_app_env()
  shiny::testServer(e$server, {
    .rf_app_inputs(session); session$setInputs(fit=1); session$flushReact()
    session$setInputs(active_response='Yield',goal_1='max',low_1=6,high_1=10,goal_2='max',low_2=4,high_2=8,multi_go=1,boot_go=1)
    session$flushReact()
    expect_true(nrow(multi()$solutions)>0L); expect_equal(length(boot()$status),20L)
    session$setInputs(high_1=11); expect_error(multi(),class='shiny.silent.error')
    session$setInputs(B=21); expect_error(boot(),class='shiny.silent.error')
  })
})
test_that('Shiny regularized engine accepts one response and exposes predictions', {
  e <- .rf_app_env()
  shiny::testServer(e$server, {
    .rf_app_inputs(session,responses='Yield',engine='reg'); session$setInputs(fit=1); session$flushReact()
    expect_s3_class(current()$result,'rsmFlow_regularized')
    expect_true(all(is.finite(rsm_regularized_predict(current()$result,head(dat())))))
    expect_error(poly(),class='shiny.silent.error')
    session$setInputs(lambda=.1); expect_error(current(),class='shiny.silent.error')
  })
})
test_that('Shiny evaluates circumscribed designs in the containing sphere', {
  e <- .rf_app_env()
  shiny::testServer(e$server, {
    .rf_app_inputs(session); session$setInputs(design_k='3',design_type='ccc',design_n0=5,design_go=1); session$flushReact()
    expect_equal(nrow(design()$data),19L); expect_equal(design()$criteria$summary$rank,10L)
    session$setInputs(design_n0=6); expect_error(design(),class='shiny.silent.error')
  })
})
test_that('Shiny download helpers handle extensionless temporary destinations', {
  e <- .rf_app_env(); tab <- rsm_scientific_table(data.frame(x=c(1.234567,2),p_value=c(.00001,NA_real_)))
  p <- tempfile(); q <- tempfile(); on.exit(unlink(c(p,q)),add=TRUE)
  e$rf_write_table(tab,p,'csv'); expect_equal(read.csv(p)$x,tab$raw$x)
  e$rf_write_table(tab,q,'tex'); expect_true(file.info(q)$size>0)
  expect_error(e$rf_write_table(tab,p,'unknown'),'inválido')
})
