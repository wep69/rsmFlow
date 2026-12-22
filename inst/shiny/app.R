library(shiny)
library(rsmFlow)

# Local UI: statistical computation remains in the package API.
rf_demo <- function() {
  d <- expand.grid(N=seq(0,100,25), P=seq(0,50,12.5), rep=1:2)
  d$Yield <- with(d, 10-((N-60)/50)^2-((P-20)/25)^2)+.08*sin(seq_len(nrow(d)))
  d$Quality <- with(d, 8-((N-30)/50)^2-((P-40)/25)^2)+.06*cos(seq_len(nrow(d)))
  d
}
rf_read <- function(path, sep, dec) {
  if (identical(sep,dec)) stop('Separador e decimal devem ser distintos.')
  if (file.info(path)$size > 10*1024^2) stop('Limite de 10 MiB por CSV.')
  d <- utils::read.table(path,header=TRUE,sep=sep,dec=dec,quote='"',comment.char='',
                         check.names=FALSE,stringsAsFactors=FALSE,na.strings=c('','NA'),row.names=NULL)
  if (!nrow(d) || nrow(d)>5000L || ncol(d)>100L || anyDuplicated(names(d)) ||
      any(!nzchar(names(d))) || any(grepl('`',names(d),fixed=TRUE))) stop('CSV inválido: use 1–5000 linhas, até 100 colunas com nomes únicos e sem crases.')
  d
}
rf_int <- function(x,lo,hi) {
  if(length(x)!=1L || !is.numeric(x) || !is.finite(x) || x!=floor(x) || x<lo || x>hi) stop('Valor inteiro fora dos limites.')
  as.integer(x)
}
rf_guard <- function(expr) tryCatch(expr,error=function(e) {
  if(inherits(e,'shiny.silent.error')) stop(e)
  validate(need(FALSE,conditionMessage(e)))
})
rf_plot_deps <- function() {
  validate(need(requireNamespace('ggplot2',quietly=TRUE) && utils::packageVersion('ggplot2') >= '3.4.0','Instale ggplot2 >= 3.4.0.'))
}
rf_write_table <- function(obj,file,ext) {
  if(length(ext)!=1L || !ext%in%c('csv','xlsx','docx','tex')) stop('Formato de tabela inválido.')
  # Shiny's target may have no extension. Dispatch on a controlled temporary suffix.
  tmp <- tempfile(fileext=paste0('.',ext)); on.exit(unlink(tmp),add=TRUE)
  if(ext=='csv') utils::write.csv(obj$raw,tmp,row.names=FALSE,na='NA') else rsm_export_table(obj,tmp)
  if(!file.copy(tmp,file,overwrite=TRUE)) stop('Falha ao copiar a exportação.')
}
rf_write_plot <- function(p,file,ext) {
  if(length(ext)!=1L || !ext%in%c('pdf','png','tiff')) stop('Formato de figura inválido.')
  tmp <- tempfile(fileext=paste0('.',ext)); on.exit(unlink(tmp),add=TRUE)
  rsm_save_figure(p,tmp,width=8,height=6,dpi=600)
  if(!file.copy(tmp,file,overwrite=TRUE)) stop('Falha ao copiar a figura.')
}

ui <- fluidPage(
  tags$head(tags$link(rel='stylesheet',type='text/css',href='rsm.css')),
  div(class='rf-hero',h1('rsmFlow'),p('Superfícies de resposta • experimentação • decisão'),
      span(class='rf-version',paste('Versão',utils::packageVersion('rsmFlow')))),
  div(class='rf-notice','Desenvolvimento: resultados exploratórios. Confirme pressupostos e valide o ótimo em ensaios independentes.'),
  sidebarLayout(sidebarPanel(width=3,
    h4('1. Dados e configuração'), radioButtons('source','Origem',c('Exemplo simulado'='demo','Arquivo CSV'='csv')),
    conditionalPanel("input.source == 'csv'",fileInput('file','CSV (até 10 MiB)',accept=c('.csv','.txt')),
      selectInput('sep','Separador',c('Vírgula'=',','Ponto e vírgula'=';','Tabulação'='\t')),
      selectInput('dec','Decimal',c('Ponto'='.', 'Vírgula'=','))),
    selectInput('engine','Motor',c('RSM polinomial'='poly','Metamodelo regularizado'='reg')),
    selectizeInput('factors','Fatores quantitativos',choices=NULL,multiple=TRUE,options=list(maxItems=4)),
    selectizeInput('responses','Respostas',choices=NULL,multiple=TRUE,options=list(maxItems=4)),
    conditionalPanel("input.engine == 'poly'",
      selectInput('block','Bloco fixo (opcional)',choices=c('Nenhum'='')),
      selectInput('type','Modelo',c('Quadrático completo'='quadratic','Linear'='linear','Interações'='interaction','Quadrático puro'='pure_quadratic')),
      checkboxInput('select','Selecionar termos (exploratório)',FALSE),
      conditionalPanel('input.select',selectInput('criterion','Critério',c('F parcial'='partial_F','AIC','AICc','BIC','PRESS','CV_RMSE'))),
      checkboxInput('coding','Codificar automaticamente',TRUE),
      selectInput('na_policy','Dados incompletos',c('Informar e omitir'='omit','Rejeitar'='fail'))),
    conditionalPanel("input.engine == 'reg'",selectInput('reg_method','Método',c('OLS quadrático'='ols','Ridge'='ridge','LASSO'='lasso','Rede ReLU L1'='ann_l1')),
      numericInput('lambda','Penalização',.01,min=.000001,max=100,step=.01)),
    numericInput('seed','Semente',123,min=1,max=2147483646,step=1),
    actionButton('fit','Ajustar modelo',class='btn-primary'),hr(),
    selectInput('lang','Idioma das figuras e tabelas',c('Português'='pt','English'='en')),
    p('A interface legada (GLM, não linear e Tier 3) permanece disponível via run_rsm_app(legacy = TRUE).')
  ),mainPanel(width=9,tabsetPanel(id='page',
    tabPanel('Dados',h3('Conferência dos dados'),verbatimTextOutput('data_info'),tableOutput('preview')),
    tabPanel('Delineamento',h3('Planejar em coordenadas codificadas'),
      selectInput('design_type','Tipo',c('CCD circunscrito'='ccc','CCD face centrada'='ccf','CCD inscrito'='cci','Box-Behnken'='bbd')),
      selectInput('design_k','Fatores',c(2,3,4)),numericInput('design_n0','Pontos centrais',5,min=1,max=30,step=1),
      actionButton('design_go','Gerar e avaliar'),verbatimTextOutput('design_info'),tableOutput('design_table'),downloadButton('design_csv','Baixar delineamento CSV')),
    tabPanel('Ajuste',h3('Ajuste e diagnóstico'),verbatimTextOutput('fit_info'),verbatimTextOutput('diagnostics'),
      h4('Validação cruzada agrupada'),numericInput('folds','Partições externas',3,min=2,max=5,step=1),actionButton('cv_go','Executar validação'),verbatimTextOutput('cv_info'),h4('Predições no conjunto ajustado (não é validação externa)'),tableOutput('reg_preview')),
    tabPanel('Otimização',h3('Resposta individual'),uiOutput('response_choice'),uiOutput('block_choice'),
      checkboxInput('economic','Incluir análise econômica',FALSE),conditionalPanel('input.economic',numericInput('price','Preço da unidade de resposta',1000,min=.00001),uiOutput('costs')),
      actionButton('opt_go','Calcular extremos'),verbatimTextOutput('opt_info'),h4('Geometria canônica'),verbatimTextOutput('canonical'),
      p('Extremos da caixa experimental; não são garantias no casco observado. Custos incrementais em relação ao limite inferior.')),
    tabPanel('Multirresposta',h3('Desejabilidade e Pareto'),uiOutput('goal_inputs'),
      selectInput('multi_region','Região',c('Casco convexo comum'='hull','Caixa (pode extrapolar)'='box')),
      actionButton('multi_go','Avaliar candidatos'),verbatimTextOutput('multi_info'),plotOutput('pareto',height='400px'),plotOutput('desirability',height='400px')),
    tabPanel('Incerteza',h3('Bootstrap marginal, exploratório'),
      selectInput('boot_method','Método',c('Residual'='residual','Paramétrico'='parametric','Pares IID (sensibilidade)'='pairs')),
      numericInput('B','Réplicas',99,min=20,max=499,step=1),numericInput('conf','Confiança',.95,min=.5,max=.99,step=.01),
      actionButton('boot_go','Executar bootstrap individual'),verbatimTextOutput('boot_info'),plotOutput('boot_plot',height='450px'),
      p('Fórmula fixa, sem correção pós-seleção. A cobertura pode ser inferior à nominal.')),
    tabPanel('Figuras',h3('Superfície de resposta'),p('Resposta e bloco são escolhidos na aba Otimização. A visualização interativa usa a caixa completa; pode extrapolar o casco observado.'),
      selectInput('region','Região dos cortes',c('Casco convexo'='hull','Caixa'='box')),
      uiOutput('slice_choice'),selectInput('view3d','Visualização interativa (caixa)',c('Superfície / volume'='volume','Isosuperfície (3 fatores)'='iso')),
      plotOutput('surface',height='480px'),uiOutput('widget_ui'),
      selectInput('figure_ext','Formato estático',c('PDF'='pdf','PNG'='png','TIFF'='tiff')),downloadButton('figure_download','Baixar figura estática')),
    tabPanel('Exportação',h3('Tabelas científicas'),
      selectInput('table_kind','Resultados',c('Ajuste individual'='fit','Modelos por resposta'='multi','Otimização multirresposta'='multiobjective','Bootstrap'='bootstrap','Delineamento'='design')),
      uiOutput('table_choice'),verbatimTextOutput('table_notes'),tableOutput('table_preview'),
      selectInput('table_ext','Formato',c('CSV numérico'='csv','Excel'='xlsx','Word'='docx','LaTeX'='tex')),
      downloadButton('table_download','Exportar tabela'),p('CSV preserva dados brutos; trate texto importado como texto ao abrir em planilhas. Word/Excel requerem dependências opcionais.'),
      downloadButton('analysis_log','Baixar registro de análise')),
    tabPanel('Ajuda',h3('Escopo e limites'),p('RSM: 2–3 fatores, até 4 respostas. Metamodelos: 2–4 fatores, uma resposta, sem bloco. Delineamentos: 2–4 fatores.'),
      p('O exemplo é sintético e não constitui recomendação de adubação. Use a API R para restrições avançadas, bootstrap conjunto, sensibilidade e métodos adicionais.'),
      p('Alterações nos dados e opções invalidam resultados dependentes. Ajustes demorados são síncronos. A renderização visual e os testes de navegador requerem validação local.'),
      h4('Avisos e falhas da sessão'),verbatimTextOutput('warning_log'),verbatimTextOutput('session_info'))
  )))
)

server <- function(input,output,session) {
  dat <- reactive(rf_guard({
    if(identical(input$source,'demo')) rf_demo() else {
      req(input$file,input$sep,input$dec)
      rf_read(input$file$datapath,input$sep,input$dec)
    }
  }))
  observeEvent(dat(),{
    d <- dat(); nm <- names(d); num <- nm[vapply(d,is.numeric,logical(1))]
    updateSelectizeInput(session,'factors',choices=num,selected=if(identical(input$source,'demo')) c('N','P') else character(),server=TRUE)
    updateSelectizeInput(session,'responses',choices=num,selected=if(identical(input$source,'demo')) c('Yield','Quality') else character(),server=TRUE)
    updateSelectInput(session,'block',choices=c('Nenhum'='',stats::setNames(nm,nm)),selected='')
  })
  output$data_info <- renderPrint({ d <- dat(); print(data.frame(column=names(d),type=vapply(d,function(x) class(x)[1],''),missing=vapply(d,function(x) sum(is.na(x)),0L))); cat(nrow(d),'linhas.\n') })
  output$preview <- renderTable(head(dat(),20),rownames=FALSE)
  seed <- reactive(rf_guard(rf_int(input$seed,1,2147483646)))
  fit_config <- reactive({
    req(input$engine,input$factors,input$responses)
    base <- list(data=dat(),engine=input$engine,factors=input$factors,responses=input$responses,seed=seed())
    if(input$engine=='poly') c(base,list(block=if(is.null(input$block)||!nzchar(input$block)) NULL else input$block,
      type=input$type,select=isTRUE(input$select),criterion=if(isTRUE(input$select)) input$criterion else 'partial_F',coding=if(isTRUE(input$coding)) 'auto' else NULL,na_policy=input$na_policy))
    else c(base,list(method=input$reg_method,lambda=if(input$reg_method=='ols') NULL else input$lambda))
  })
  # Eager capture: no lazy event evaluation after the user changes inputs.
  log_entries <- reactiveVal(character())
  capture_result <- function(label,expr) {
    w <- character()
    value <- tryCatch(withCallingHandlers(expr,warning=function(e) {
      w <<- c(w,conditionMessage(e)); invokeRestart('muffleWarning')
    }),error=function(e)e)
    msg <- c(w,if(inherits(value,'error')) conditionMessage(value))
    msg <- msg[nzchar(msg)]
    if(length(msg)) {
      log_entries(tail(c(isolate(log_entries()),paste0(label,': ',msg)),50L))
      showNotification(paste(head(msg,3),collapse=' | '),type=if(inherits(value,'error')) 'error' else 'warning',duration=10)
    }
    list(value=value,warnings=w)
  }
  unwrap <- function(a) { req(!is.null(a)); if(inherits(a$value,'error')) stop(a$value); a$value }
  fitted_record <- reactiveVal(NULL)
  observeEvent(input$fit, fitted_record(capture_result('Ajuste',rf_guard({
    q <- fit_config(); d <- q$data; f <- q$factors; r <- q$responses
    validate(need(!anyDuplicated(c(f,r,q$block)) && all(c(f,r,q$block)%in%names(d)), 'Fatores, respostas e bloco devem ser distintos.'))
    validate(need(length(r)%in%1:4 && all(vapply(d[c(f,r)],is.numeric,logical(1))), 'Selecione respostas e fatores numéricos.'))
    if(q$engine=='poly') {
      validate(need(length(f)%in%2:3,'RSM polinomial aceita 2–3 fatores.'))
      z <- rsm_fit_many(d,r,f,block=q$block,type=q$type,select=q$select,coding=q$coding,na_policy=q$na_policy,sample_policy='common',selection_method=q$criterion)
    } else {
      validate(need(length(f)%in%2:4 && length(r)==1L,'Metamodelo: 2–4 fatores e uma resposta.'))
      z <- rsm_regularized_fit(d,r,f,method=q$method,lambda=q$lambda,seed=q$seed)
    }
    list(config=q,result=z,revision=input$fit)
  }))),ignoreInit=TRUE)
  current <- reactive({ v <- unwrap(fitted_record()); validate(need(identical(v$config,fit_config()),'Configuração alterada. Ajuste novamente.')); v })
  poly <- reactive({ v <- current(); validate(need(v$config$engine=='poly','Recurso disponível para RSM polinomial.')); v$result })
  output$response_choice <- renderUI({ m <- poly(); validate(need(length(m$fits)>0,'Nenhum ajuste válido.')); selectInput('active_response','Resposta',choices=names(m$fits)) })
  selected <- reactive({ m <- poly(); req(input$active_response); validate(need(input$active_response%in%names(m$fits),'Escolha uma resposta ajustada.')); m$fits[[input$active_response]] })
  output$block_choice <- renderUI({ m <- poly(); if(!is.null(m$block)) { f <- selected(); selectInput('active_block','Nível de bloco para predição',choices=c('Escolher'='',levels(f$data[[m$block]]))) } })
  block <- reactive({ f <- selected(); if(is.null(f$block)) return(NULL); req(input$active_block); validate(need(input$active_block%in%levels(f$data[[f$block]]),'Escolha explicitamente um nível de bloco.')); input$active_block })
  output$fit_info <- renderPrint({ v <- current(); if(v$config$engine=='poly') { print(v$result$status); print(v$result$summary); cat(v$result$inference_note,'\n') } else { print(v$result$diagnostics); cat(v$result$note,'\n') } })
  output$diagnostics <- renderPrint({ m <- poly(); for(n in names(m$fits)) { cat('\n',n,'\n'); print(rsm_polynomial_anova(m$fits[[n]])); print(rsm_fit_statistics(m$fits[[n]])); cat('Linhas omitidas:',length(m$fits[[n]]$omitted_rows),'\n') } })
  # Each task caches an exact request and rejects stale results on any dependent change.
  task <- function(button,config,compute) {
    record <- reactiveVal(NULL)
    observeEvent(button(),record(capture_result('Análise',rf_guard({ q <- config(); list(request=q,value=compute(q)) }))),ignoreInit=TRUE)
    reactive({ a <- unwrap(record()); validate(need(identical(a$request,config()),'Parâmetros alterados. Execute novamente.')); a$value })
  }
  cv <- task(reactive(input$cv_go),reactive(list(fit=current(),folds=rf_int(input$folds,2,5))),function(q) {
    v <- q$fit; s <- v$config
    if(s$engine=='poly') rsm_cv_many(v$result,folds=q$folds,selection='reselect',seed=s$seed) else
      rsm_regularized_cv(s$data,s$responses,s$factors,methods=unique(c('ols','ridge','lasso',s$method)),outer=q$folds,inner=2L,seed=s$seed,maxit=300L)
  })
  output$cv_info <- renderPrint({ z <- cv(); print(if(!is.null(z$summary)) z$summary else z$metrics); print(z$fold_status); if(!is.null(z$note)) cat(z$note,'\n') })
  output$reg_preview <- renderTable({ v <- current(); validate(need(v$config$engine=='reg','Predições de metamodelos.')); d <- head(v$config$data,20); data.frame(d[c(v$config$factors,v$config$responses)],predicted=rsm_regularized_predict(v$result,d),check.names=FALSE) })
  output$costs <- renderUI({ f <- selected(); lapply(seq_along(f$factors),function(i) numericInput(paste0('cost_',i),paste('Custo por unidade:',f$factors[i]),1,min=0)) })
  cost_config <- reactive({ f <- selected(); if(!isTRUE(input$economic)) return(list(price=NULL,cost=NULL));
    cost <- vapply(seq_along(f$factors),function(i) { x <- input[[paste0('cost_',i)]]; req(length(x)==1L); x },0.0)
    list(price=input$price,cost=stats::setNames(cost,f$factors)) })
  opt <- task(reactive(input$opt_go),reactive(list(revision=current()$revision,fit=selected(),block=block(),cost=cost_config())),function(q) {
    rsm_efficiency_extrema(q$fit,response_price=q$cost$price,factor_cost=q$cost$cost,block_level=q$block)
  })
  output$opt_info <- renderPrint({ z <- opt(); print(z$technical[c('minimum','maximum')]); if(!is.null(z$economic)) print(z$economic$maximum); cat(z$note,'\n') })
  output$canonical <- renderPrint(rf_guard({ z <- rsm_canonical_details(selected(),block_level=block()); print(z[c('status','nature','curvature','eigenvalues','stationary_point_original','stationary_response','representative_inside_box')]) }))
  output$goal_inputs <- renderUI({ m <- poly(); validate(need(length(m$fits)>=2L && all(m$status$fit_status=='ok'),'Ajuste pelo menos duas respostas válidas.'))
    lapply(seq_along(m$requested_responses),function(i) { n <- m$requested_responses[i]; y <- m$fits[[n]]$data[[n]]; tagList(h4(n),
      selectInput(paste0('goal_',i),'Objetivo',c('Maximizar'='max','Minimizar'='min')),
      fluidRow(column(6,numericInput(paste0('low_',i),'Limite inferior',min(y))),column(6,numericInput(paste0('high_',i),'Limite superior',max(y))))) })
  })
  multi_config <- reactive({ m <- poly(); rn <- m$requested_responses; validate(need(length(rn)>=2L && all(m$status$fit_status=='ok'),'Todas as respostas devem estar ajustadas.'))
    read <- function(prefix,i) { z <- input[[paste0(prefix,i)]]; req(length(z)==1L); z }
    goals <- stats::setNames(vapply(seq_along(rn),function(i) read('goal_',i),''),rn)
    limits <- stats::setNames(lapply(seq_along(rn),function(i) list(low=read('low_',i),high=read('high_',i))),rn)
    list(revision=current()$revision,m=m,goals=goals,limits=limits,region=input$multi_region,block=if(is.null(m$block)) NULL else block())
  })
  multi <- task(reactive(input$multi_go),multi_config,function(q) rsm_multi_compare(q$m,q$goals,q$limits,grid_n=11L,block_level=q$block,region=q$region))
  output$multi_info <- renderPrint({ z <- multi(); print(z$solutions); cat(z$note,'\n') })
  output$pareto <- renderPlot({ rf_plot_deps(); print(rsm_plot_multiobjective(multi(),'pareto',language=input$lang)) })
  output$desirability <- renderPlot({ rf_plot_deps(); print(rsm_plot_multiobjective(multi(),'desirability',language=input$lang)) })
  boot <- task(reactive(input$boot_go),reactive(list(revision=current()$revision,fit=selected(),block=block(),cost=cost_config(),B=rf_int(input$B,20,499),method=input$boot_method,conf=input$conf,seed=seed())),function(q) {
    rsm_bootstrap_polynomial(q$fit,B=q$B,method=q$method,conf=q$conf,seed=q$seed,block_level=q$block,response_price=q$cost$price,factor_cost=q$cost$cost)
  })
  output$boot_info <- renderPrint({ z <- boot(); print(z$intervals); print(table(z$status)); cat(z$note,'\n') })
  output$boot_plot <- renderPlot({ rf_plot_deps(); print(rsm_plot_bootstrap(boot(),kind='interval',language=input$lang)) })
  output$slice_choice <- renderUI({ f <- selected(); if(length(f$factors)==3L) selectInput('slice_factor','Fator de corte',choices=f$factors,selected=f$factors[3L]) })
  surface_data <- reactive(rf_guard({ f <- selected(); b <- block();
    if(length(f$factors)==2L) rsm_surface2d_data(f,n=41L,block_level=b,region=input$region) else {
      req(input$slice_factor); rsm_surface3d_data(f,n=21L,slice_factor=input$slice_factor,block_level=b,region=input$region)
    }
  }))
  static_plot <- reactive(rf_guard({ rf_plot_deps(); z <- surface_data(); if(inherits(z,'rsmFlow_surface2d')) rsm_plot_surface2d(z,'contour',language=input$lang) else rsm_plot_surface3d(z,'slices',language=input$lang) }))
  output$surface <- renderPlot(print(static_plot()))
  output$widget_ui <- renderUI({ if(requireNamespace('plotly',quietly=TRUE)) plotly::plotlyOutput('widget',height='480px') else p('Instale plotly para visualização interativa.') })
  if(requireNamespace('plotly',quietly=TRUE)) output$widget <- plotly::renderPlotly(rf_guard({
    f <- selected(); b <- block(); rf_plot_deps()
    if(length(f$factors)==2L) rsm_plot_surface2d(rsm_surface2d_data(f,n=41L,block_level=b,region='box'),'surface',language=input$lang,interactive=TRUE) else {
      req(input$slice_factor); z <- rsm_surface3d_data(f,n=21L,slice_factor=input$slice_factor,block_level=b,region='box')
      rsm_plot_surface3d(z,if(input$view3d=='iso') 'isosurface' else 'volume',language=input$lang,interactive=TRUE)
    }
  }))
  output$figure_download <- downloadHandler(filename=function() paste0('rsm-surface.',input$figure_ext),content=function(file) rf_write_plot(static_plot(),file,input$figure_ext))
  design <- task(reactive(input$design_go),reactive(list(k=rf_int(suppressWarnings(as.numeric(input$design_k)),2,4),type=input$design_type,n0=rf_int(input$design_n0,1,30),seed=seed())),function(q) {
    f <- paste0('x',seq_len(q$k)); d <- rsm_classical_design(f,q$type,n0=q$n0,randomize=TRUE,seed=q$seed)
    list(data=d,criteria=rsm_design_criteria(list(design=d),f,region=if(q$type=='ccc') 'sphere' else 'cube',radius=sqrt(q$k),samples=1000L,seed=q$seed))
  })
  output$design_info <- renderPrint({ z <- design(); print(z$criteria$summary); cat('Região:',z$criteria$region,'\n'); cat(z$criteria$note,'\n') })
  output$design_table <- renderTable(design()$data)
  output$design_csv <- downloadHandler(filename='rsm-design.csv',content=function(file) utils::write.csv(design()$data,file,row.names=FALSE))
  tables <- reactive(rf_guard({ kind <- input$table_kind; obj <- switch(kind,fit=selected(),multi=poly(),multiobjective=multi(),bootstrap=boot(),design=design()$criteria); rsm_report_tables(obj,kind,language=input$lang) }))
  output$table_choice <- renderUI(selectInput('table_name','Tabela',choices=names(tables())))
  table_obj <- reactive({ z <- tables(); req(input$table_name); validate(need(input$table_name%in%names(z),'Selecione a tabela.')); z[[input$table_name]] })
  output$table_preview <- renderTable({ z <- table_obj(); d <- head(z$display,100); names(d) <- unname(z$labels); d },rownames=FALSE)
  output$table_notes <- renderPrint({ z <- table_obj(); cat(z$title,'\n',paste(z$notes,collapse='\n'),'\nPrévia: até 100 linhas. Exportação integral.\n') })
  output$table_download <- downloadHandler(filename=function() paste0('rsm-table.',input$table_ext),content=function(file) rf_write_table(table_obj(),file,input$table_ext))
  output$analysis_log <- downloadHandler(filename='rsm-analysis.txt',content=function(file) {
    v <- current(); q <- v$config; q$data <- NULL
    writeLines(c(paste('rsmFlow',utils::packageVersion('rsmFlow')),capture.output(str(q)),capture.output(utils::sessionInfo()),'Registro do ajuste; não inclui dados nem configurações de tarefas posteriores.'),file,useBytes=TRUE)
  })
  output$warning_log <- renderPrint(cat(paste(log_entries(),collapse='\n')))
  for(id in c('response_choice','block_choice','costs','goal_inputs','slice_choice','table_choice')) outputOptions(output,id,suspendWhenHidden=FALSE)
  output$session_info <- renderPrint(utils::sessionInfo())
}
shinyApp(ui,server)
