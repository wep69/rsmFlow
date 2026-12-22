.rf_table_scalar <- function(x, label, allow_empty=TRUE) {
  if(!is.character(x)||length(x)!=1L||is.na(x)||(!allow_empty&&!nzchar(x))) .rf_stop('Invalid ',label,'.')
  if(grepl('[[:cntrl:]]',x)) .rf_stop('Control characters are not supported in ',label,'.')
  x
}
.rf_table_labels <- function(nm,language) {
  pt <- c(response='Resposta',term='Termo',component='Componente',df='GL',SS='SQ',MS='QM',F='F',p_value='Valor de p',p.value='Valor de p',pvalue='Valor de p',`Pr(>F)`='Valor de p',`Pr(>|t|)`='Valor de p',`Pr(>|z|)`='Valor de p',estimate='Estimativa',std_error='Erro-padr\u00e3o',statistic='Estat\u00edstica',value='Valor',design='Delineamento',model='Modelo',rank='Posto',runs='Ensaios',valid='V\u00e1lidas',total='Total',method='M\u00e9todo',candidate='Candidato',feasible='Vi\u00e1vel',R2='R\u00b2',R2_adjusted='R\u00b2 ajustado',R2_predicted='R\u00b2 predito',df_residual='GL residual',fit_status='Situa\u00e7\u00e3o do ajuste',percentile_lower='Percentil inferior',percentile_upper='Percentil superior',bca_lower='BCa inferior',bca_upper='BCa superior')
  en <- c(response='Response',term='Term',component='Component',df='DF',SS='SS',MS='MS',F='F',p_value='p-value',p.value='p-value',pvalue='p-value',`Pr(>F)`='p-value',`Pr(>|t|)`='p-value',`Pr(>|z|)`='p-value',estimate='Estimate',std_error='Standard error',statistic='Statistic',value='Value',design='Design',model='Model',rank='Rank',runs='Runs',valid='Valid',total='Total',method='Method',candidate='Candidate',feasible='Feasible',R2='R\u00b2',R2_adjusted='Adjusted R\u00b2',R2_predicted='Predicted R\u00b2',df_residual='Residual DF',fit_status='Fit status',percentile_lower='Lower percentile',percentile_upper='Upper percentile',bca_lower='Lower BCa',bca_upper='Upper BCa')
  dict <- if(language=='pt') pt else en
  z <- unname(dict[nm]); z[is.na(z)] <- nm[is.na(z)]; setNames(z,nm)
}
.rf_table_columns <- function(x,nm,label) {
  if(!is.character(x)||anyNA(x)||anyDuplicated(x)||!all(x%in%nm)) .rf_stop('Invalid ',label,' columns.')
  x
}

#' Prepare a bilingual scientific table without altering the numeric data
#' @param data Nonempty-column data frame with unique names and plain numeric, logical, factor or character columns. Row names are not exported.
#' @param title,notes Caption and methodological notes (plain text).
#' @param language Portuguese or English editorial labels.
#' @param digits Decimal places for general numeric columns.
#' @param p_digits Decimal places for p-values; the threshold defaults to 10^(-p_digits).
#' @param p_threshold Positive p-value display threshold representable at the requested precision.
#' @param p_columns,count_columns Names of probability and exact integer-count columns. NULL chooses recognized names; character(0) disables inference.
#' @param labels Optional named character vector overriding display headers.
#' @param columns Optional ordered subset of columns.
#' @return List of raw data, presentation data, labels, caption, notes and formatting metadata.
#' @export
rsm_scientific_table <- function(data,title='',notes=character(),language=c('pt','en'),digits=3L,p_digits=3L,p_threshold=10^(-p_digits),p_columns=NULL,count_columns=NULL,labels=NULL,columns=NULL) {
  language <- match.arg(language); title <- .rf_table_scalar(title,'title')
  if(!is.character(notes)||anyNA(notes)) .rf_stop('notes must be character without missing entries.')
  invisible(lapply(notes,.rf_table_scalar,label='note'))
  valid_digits <- function(x) is.numeric(x)&&length(x)==1L&&is.finite(x)&&x==floor(x)&&x>=0&&x<=10
  if(!valid_digits(digits)||!valid_digits(p_digits)||p_digits<1) .rf_stop('digits must be 0 to 10 and p_digits 1 to 10.')
  if(!is.numeric(p_threshold)||length(p_threshold)!=1L||!is.finite(p_threshold)||p_threshold<10^(-p_digits)||p_threshold>1||abs(p_threshold-round(p_threshold,p_digits))>1e-12) .rf_stop('p_threshold must be representable with p_digits and between 10^(-p_digits) and 1.')
  if(!is.data.frame(data)||!ncol(data)||anyNA(names(data))||any(!nzchar(names(data)))||anyDuplicated(names(data))) .rf_stop('data must be a data frame with distinct nonempty column names.')
  nm <- names(data); invisible(lapply(nm,.rf_table_scalar,label='column name',allow_empty=FALSE))
  if(is.null(p_columns)) p_columns <- intersect(nm,c('p_value','p.value','pvalue','Pr(>F)','Pr(>|t|)','Pr(>|z|)')) else p_columns <- .rf_table_columns(p_columns,nm,'p-value')
  if(is.null(count_columns)) count_columns <- intersect(nm,c('n','df','rank','runs','unique_settings','parameters','df_residual','df_pure_error','df_lack_of_fit','n_omitted','n_eligible','valid','total','candidate','fold','repeat_id')) else count_columns <- .rf_table_columns(count_columns,nm,'count')
  if(length(intersect(p_columns,count_columns))) .rf_stop('p-value and count columns must be distinct.')
  labs <- .rf_table_labels(nm,language)
  if(!is.null(labels)) {
    if(!is.character(labels)||is.null(names(labels))||anyNA(labels)||anyNA(names(labels))||anyDuplicated(names(labels))||!all(names(labels)%in%nm)||any(!nzchar(labels))) .rf_stop('Invalid named labels.')
    labs[names(labels)] <- labels
  }
  if(!is.null(columns)) {columns <- .rf_table_columns(columns,nm,'selected'); if(!length(columns)) .rf_stop('Select at least one column.'); nm <- columns}
  labs <- labs[nm]; invisible(lapply(labs,.rf_table_scalar,label='header',allow_empty=FALSE))
  raw <- as.data.frame(data[nm],stringsAsFactors=FALSE,check.names=FALSE); rownames(raw) <- NULL
  p_columns <- intersect(p_columns,nm); count_columns <- intersect(count_columns,nm)
  decimal <- if(language=='pt') ',' else '.'
  fixed <- function(x,d) if(length(x)) trimws(formatC(x,format='f',digits=d,decimal.mark=decimal)) else character()
  render <- function(x,n) {
    if(is.factor(x)) x <- as.character(x)
    if(!is.null(dim(x))||(!is.numeric(x)&&!is.character(x)&&!is.logical(x))||is.object(x)) .rf_stop('Unsupported column type: ',n,'. Use plain atomic columns.')
    if(n%in%c(p_columns,count_columns)&&!is.numeric(x)) .rf_stop('Numeric column required: ',n)
    if(is.numeric(x)) {
      if(n%in%p_columns&&any(is.infinite(x)|(!is.na(x)&(x<0|x>1)))) .rf_stop('Invalid p-value in ',n)
      if(n%in%count_columns&&any(is.infinite(x)|(!is.na(x)&(x<0|x!=floor(x))))) .rf_stop('Non-integer or negative count in ',n)
      z <- rep('NA',length(x)); z[is.nan(x)] <- 'NaN'; z[is.infinite(x)&x>0] <- 'Inf'; z[is.infinite(x)&x<0] <- '-Inf'
      i <- which(is.finite(x)); v <- x[i]
      if(n%in%p_columns) {
        z[i] <- fixed(v,p_digits); z[i[v<p_threshold]] <- paste0('< ',fixed(p_threshold,p_digits))
      } else if(n%in%count_columns) z[i] <- fixed(v,0) else {
        z[i] <- fixed(v,digits)
        # Preserve magnitude and avoid a rounded negative zero for small nonzero results.
        small <- v!=0 & abs(v)<.5*10^(-digits); large <- abs(v)>=1e9
        if(any(small|large)) z[i[small|large]] <- formatC(v[small|large],format='e',digits=digits,decimal.mark=decimal)
      }
      return(z)
    }
    z <- if(is.logical(x)) ifelse(x,if(language=='pt') 'Sim' else 'Yes',if(language=='pt') 'N\u00e3o' else 'No') else x
    z[is.na(x)] <- 'NA'; z <- gsub('[\r\n\t]+',' ',z); if(any(grepl('[[:cntrl:]]',z))) .rf_stop('Unsupported control character in ',n); z
  }
  display <- as.data.frame(setNames(lapply(nm,function(n) render(raw[[n]],n)),nm),check.names=FALSE,stringsAsFactors=FALSE)
  # Excel uses explicit text, never formula or date classes provided by a caller.
  raw[] <- lapply(raw,function(x) if(is.factor(x)) as.character(x) else x)
  structure(list(raw=raw,display=display,labels=labs,title=title,notes=notes,language=language,digits=digits,p_digits=p_digits,p_threshold=p_threshold,p_columns=p_columns,count_columns=count_columns),class='rsmFlow_table')
}

#' Build scientific tables from core rsmFlow outputs
#' @param object Fitted polynomial, multiresponse fit, design criteria, bootstrap or sampled multiobjective result.
#' @param kind Type of result to report.
#' @param cv Optional aligned cross-validation result for kind='multi'.
#' @param units Coefficient units for kind='fit'.
#' @param language Editorial language; original diagnostic status strings are preserved.
#' @param digits,p_digits Numeric and p-value decimal places.
#' @return Named list of rsmFlow_table objects. Inference and diagnostics are not recalculated beyond the original summary APIs.
#' @export
rsm_report_tables <- function(object,kind=c('fit','multi','design','bootstrap','multiobjective'),cv=NULL,units=c('original','analysis'),language=c('pt','en'),digits=3L,p_digits=3L) {
  kind <- match.arg(kind); units <- match.arg(units); language <- match.arg(language)
  tr <- function(pt,en) if(language=='pt') pt else en
  make <- function(d,pt,en,notes=character(),...) rsm_scientific_table(d,tr(pt,en),notes=gsub('[[:cntrl:]]',' ',as.character(notes)),language=language,digits=digits,p_digits=p_digits,...)
  df <- function(x,label) {if(!is.data.frame(x)||!ncol(x)) .rf_stop('Expected table: ',label); x}
  if(kind=='fit') {
    s <- rsm_fit_statistics(object); a <- s$components; b <- rsm_polynomial_coefficients(object,units)
    lof <- a$lack_of_fit; pick <- function(x,n) if(n%in%names(x)) unname(x[n]) else NA_real_
    rows <- lapply(c('pure_error','lack_of_fit','residual'),function(n) {v <- lof[[n]]; data.frame(component=n,df=pick(v,'df'),SS=pick(v,'SS'),MS=pick(v,'MS'),F=pick(v,'F'),p_value=pick(v,'p.value'))})
    out <- list(coefficients=make(b$coefficients,'Coeficientes do modelo','Model coefficients',c(paste('Units:',units),b$note)),
                sequential_anova=make(a$sequential,'ANOVA sequencial','Sequential ANOVA',a$note),
                lack_of_fit=make(do.call(rbind,rows),'Erro puro e falta de ajuste','Pure error and lack of fit',c(paste('Test available:',isTRUE(lof$test_available)),lof$reason,lof$note)),
                fit_statistics=make(data.frame(statistic=names(s$statistics),value=as.numeric(s$statistics)),'Estat\u00edsticas de ajuste','Fit statistics',c(paste('Fit status:',s$fit_status),paste('Selection status:',s$selection_status))))
    if(nrow(a$partial)) out$partial_anova <- make(a$partial,'Testes parciais por componente','Partial component tests',a$note)
    return(out)
  }
  if(kind=='multi') return(list(models=make(rsm_multi_summary(object,cv),'Compara\u00e7\u00e3o dos modelos por resposta','Response model comparison',tr('Amostras podem diferir entre respostas. Infer\u00eancia condicional ao modelo.','Samples may differ across responses. Inference conditional on the model.'))))
  if(kind=='design') return(list(designs=make(df(object$summary,'design summary'),'Crit\u00e9rios dos delineamentos','Design criteria',object$note)))
  if(kind=='bootstrap') return(list(intervals=make(df(object$intervals,'bootstrap intervals'),'Intervalos bootstrap marginais','Marginal bootstrap intervals',c(if(!is.null(object$conf)) paste('Confidence level:',object$conf),object$note))))
  if(!is.data.frame(object$candidates)||!is.data.frame(object$solutions)||!is.matrix(object$original)||!is.matrix(object$predictions)||!is.matrix(object$individual)||!all(c('candidate','method')%in%names(object$solutions))) .rf_stop('Use the sampled result of rsm_multi_compare().')
  i <- match(object$solutions$candidate,object$candidates$candidate)
  if(anyNA(i)||any(!object$candidates$feasible[i])||any(c(nrow(object$original),nrow(object$predictions),nrow(object$individual))!=nrow(object$candidates))) .rf_stop('Invalid solution alignment.')
  prefix <- function(x,p) {z <- as.data.frame(x[i,,drop=FALSE]); names(z) <- paste0(p,names(z)); z}
  z <- cbind(object$solutions,object$candidates[i,setdiff(names(object$candidates),'candidate'),drop=FALSE],prefix(object$original,'factor_'),prefix(object$predictions,'response_'),prefix(object$individual,'desirability_'))
  list(solutions=make(z,'Solu\u00e7\u00f5es multiobjetivo amostradas','Sampled multiobjective solutions',c(paste('Status:',object$status),object$note)))
}

.rf_latex_text <- function(x) {
  special <- setNames(c('\\textbackslash{}','\\{','\\}','\\%','\\&','\\#','\\$','\\_','\\textasciicircum{}','\\textasciitilde{}','\\textless{}','\\textgreater{}'),c('\\','{','}','%','&','#','$','_','^','~','<','>'))
  vapply(enc2utf8(x),function(s) {ch <- strsplit(s,'',fixed=TRUE)[[1L]]; i <- ch%in%names(special); ch[i] <- unname(special[ch[i]]); paste0(ch,collapse='')},character(1),USE.NAMES=FALSE)
}

#' Export a scientific table in editable Word, Excel or LaTeX format
#' @param object Result of rsm_scientific_table().
#' @param filename Output .docx, .xlsx or .tex path.
#' @param overwrite Allow replacement of an existing file.
#' @return Invisibly, the normalized output path.
#' @details Word uses optional officer and flextable; Excel uses optional openxlsx and includes presentation, raw and metadata sheets. Nonfinite raw numeric cells are blank with a separate special-values sheet identifying them. Excel numeric precision is limited by the file/application. LaTeX is a UTF-8 fragment, not a standalone document. Wide tables may require selection of columns or landscape layout. No values are recomputed.
#' @export
rsm_export_table <- function(object,filename,overwrite=FALSE) {
  if(!inherits(object,'rsmFlow_table')||!is.data.frame(object$raw)||!is.data.frame(object$display)||!identical(dim(object$raw),dim(object$display))||!identical(names(object$raw),names(object$display))||!identical(names(object$labels),names(object$raw))) .rf_stop('Use rsm_scientific_table().')
  filename <- .rf_table_scalar(filename,'filename',FALSE)
  if(!is.logical(overwrite)||length(overwrite)!=1L||is.na(overwrite)) .rf_stop('overwrite must be logical.')
  ext <- tolower(tools::file_ext(filename)); if(!ext%in%c('docx','xlsx','tex')) .rf_stop('Use DOCX, XLSX or TEX.')
  if(!dir.exists(dirname(filename))) .rf_stop('Output directory does not exist.')
  if(file.exists(filename)&&!overwrite) .rf_stop('File exists; set overwrite=TRUE to replace.')
  d <- object$display; raw <- object$raw; labs <- object$labels; nm <- names(d)
  note <- c(object$notes,if(object$language=='pt') 'NA: indispon\u00edvel; NaN: indefinido; Inf/-Inf: infinito.' else 'NA: unavailable; NaN: undefined; Inf/-Inf: infinity.')
  # Write to a temporary sibling, then copy only after a nonempty result exists.
  tmp <- tempfile('.rsm-table-',tmpdir=dirname(filename),fileext=paste0('.',ext)); on.exit(unlink(tmp),add=TRUE)
  if(ext=='docx') {
    .rf_graphics_required('officer'); .rf_graphics_required('flextable')
    if(ncol(d)>9L) warning('Wide Word table: consider selecting columns or landscape orientation.',call.=FALSE)
    if(!nrow(d)) {d[1L,] <- rep('',ncol(d)); d[1L,1L] <- if(object$language=='pt') 'Sem linhas' else 'No rows'}
    ft <- flextable::flextable(d); ft <- flextable::set_header_labels(ft,values=as.list(labs)); ft <- flextable::theme_booktabs(ft)
    ft <- flextable::fontsize(ft,size=10,part='all'); ft <- flextable::align(ft,align='left',part='all')
    numeric <- nm[vapply(raw,is.numeric,logical(1))]; if(length(numeric)) ft <- flextable::align(ft,j=numeric,align='right',part='body')
    # Do not call set_table_properties(layout='autofit') here: flextable 0.10.5
    # omits the required w:tblGrid element on that path, which leaves DOCX tables
    # unreadable for strict OOXML consumers. The default layout already auto-fits.
    if(nzchar(object$title)) ft <- flextable::set_caption(ft,caption=object$title)
    doc <- officer::read_docx(); doc <- flextable::body_add_flextable(doc,value=ft)
    for(s in note) doc <- officer::body_add_par(doc,value=s)
    print(doc,target=tmp)
  } else if(ext=='xlsx') {
    .rf_graphics_required('openxlsx'); wb <- openxlsx::createWorkbook()
    if(nrow(d)>1048575L||ncol(d)>16384L) .rf_stop('Table exceeds Excel worksheet limits.')
    if(any(nchar(c(unlist(d,use.names=FALSE),labs,nm,object$title,note),type='chars')>32767L)) .rf_stop('Excel cell text exceeds 32767 characters.')
    for(s in c('Table','Raw','Metadata','Special_values')) openxlsx::addWorksheet(wb,s)
    # Write displayed headers separately so duplicate editorial labels do not alter stable raw IDs.
    openxlsx::writeData(wb,'Table',matrix(unname(labs),nrow=1),colNames=FALSE)
    if(nrow(d)) openxlsx::writeData(wb,'Table',d,startRow=2,colNames=FALSE,keepNA=FALSE)
    special <- list()
    for(j in seq_along(raw)) if(is.numeric(raw[[j]])) {
      k <- which(!is.finite(raw[[j]])); if(length(k)) {
        special[[length(special)+1L]] <- data.frame(row=k,column=nm[j],value=as.character(raw[[j]][k])); raw[[j]][k] <- NA_real_
      }
    }
    openxlsx::writeData(wb,'Raw',raw,keepNA=FALSE)
    meta <- data.frame(key=c('title','language','digits','p_digits','p_threshold',paste0('header:',nm),rep('note',length(note))),value=c(object$title,object$language,as.character(object$digits),as.character(object$p_digits),as.character(object$p_threshold),unname(labs),note))
    openxlsx::writeData(wb,'Metadata',meta); sp <- if(length(special)) do.call(rbind,special) else data.frame(row=integer(),column=character(),value=character())
    if(nrow(sp)>1048575L) .rf_stop('Special-values audit exceeds Excel worksheet limits.')
    openxlsx::writeData(wb,'Special_values',sp)
    style <- openxlsx::createStyle(textDecoration='bold',fgFill='#E8EEF3',border='bottom')
    for(s in c('Table','Raw','Metadata','Special_values')) {
      n <- switch(s,Table=ncol(d),Raw=ncol(raw),Metadata=2L,Special_values=3L)
      openxlsx::addStyle(wb,s,style,rows=1,cols=seq_len(n),gridExpand=TRUE); openxlsx::freezePane(wb,s,firstRow=TRUE)
      openxlsx::setColWidths(wb,s,cols=seq_len(n),widths=if(s=='Metadata') c(28,72) else 18)
    }
    openxlsx::saveWorkbook(wb,tmp,overwrite=TRUE)
  } else {
    if(ncol(d)>9L) warning('Wide LaTeX table: consider selecting columns or landscape orientation.',call.=FALSE)
    row <- function(x) paste0(paste(.rf_latex_text(as.character(x)),collapse=' & '),' \\\\')
    lines <- c('% UTF-8 fragment; insert in the document body. No extra packages required with modern LaTeX.', '\\begin{table}[htbp]','\\centering',if(nzchar(object$title)) paste0('\\caption{',.rf_latex_text(object$title),'}'),paste0('\\begin{tabular}{',paste(ifelse(vapply(raw,is.numeric,logical(1)),'r','l'),collapse=''),'}'),'\\hline',row(labs),'\\hline')
    if(nrow(d)) lines <- c(lines,vapply(seq_len(nrow(d)),function(i) row(unlist(d[i,,drop=FALSE],use.names=FALSE)),character(1)))
    lines <- c(lines,'\\hline','\\end{tabular}','\\par\\smallskip',paste0('\\par\\noindent\\footnotesize ',.rf_latex_text(note)),'\\end{table}')
    writeLines(enc2utf8(lines),tmp,useBytes=TRUE)
  }
  if(!file.exists(tmp)||is.na(file.info(tmp)$size)||file.info(tmp)$size<=0) .rf_stop('Export produced no nonempty file.')
  if(!file.copy(tmp,filename,overwrite=overwrite)) .rf_stop('Could not write target file.')
  invisible(normalizePath(filename,mustWork=TRUE))
}
