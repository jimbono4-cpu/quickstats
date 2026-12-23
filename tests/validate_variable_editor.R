# Search/edit every column and verify real Shiny handlers end to end.
suppressPackageStartupMessages(library(shiny))
env <- new.env(parent = globalenv())
for (e in parse('shinylive-app/app.R')) {
  if (is.call(e) && identical(e[[1]], quote(`<-`)) && is.symbol(e[[2]]) &&
      is.call(e[[3]]) && identical(e[[3]][[1]], quote(`function`))) eval(e, env)
}
set.seed(19)
n <- 120L
x <- data.frame(arm = rep(c('Control','Treatment'), each=n/2), outcome=rnorm(n))
for(i in 3:15) x[[sprintf('v%02d', i)]] <- rnorm(n)
x$category_code <- rep(1:12, length.out=n)
x$numeric_text <- as.character(rep(c('1.2','3.4',NA,'5.6'), length.out=n))
x$not_numeric <- rep(c('1','Unknown'), length.out=n)
x[['unusual name']] <- rep(c(1,2),length.out=n)
x$last_variable <- seq_len(n)
vt <- env$classify_variables(x)
stopifnot(vt$type[16]=='numeric',vt$type[17]=='categorical')
# Pure edit contract: preserve values, labels, names and missingness; reject lossy changes.
e <- env$qs_edit_variable(x,vt,'category_code','Category code','categorical')
stopifnot(identical(as.numeric(e$data$category_code), as.numeric(x$category_code)), e$var_types$type[16]=='categorical',
          env$qs_variable_label(e$data$category_code)=='Category code',identical(e$data[-16], x[-16]))
e2 <- env$qs_edit_variable(e$data,e$var_types,'numeric_text','Continuous measure','numeric')
stopifnot(identical(as.numeric(e2$data$numeric_text),as.numeric(x$numeric_text)), identical(is.na(e2$data$numeric_text),is.na(x$numeric_text)))
stopifnot(inherits(try(env$qs_edit_variable(x,vt,'not_numeric','Do not set','numeric'),silent=TRUE),'try-error'))
stopifnot(!env$qs_edit_variable(e$data,e$var_types,'category_code','Category code','categorical')$changed)
stopifnot(env$qs_variable_label(env$qs_edit_variable(e$data,e$var_types,'category_code','','categorical')$data$category_code)=='')
stopifnot(env$var_summary(x$category_code,'category_code','categorical')$n_levels==12L)
stopifnot(env$var_summary(x[['unusual name']],'unusual name','numeric')$type=='numeric')
empty <- env$var_summary(rep(NA_real_,10),'empty','numeric')
stopifnot(is.na(empty$min), is.na(empty$max), empty$n_missing==10L)
cat('PASS: lossless edits, missingness, clearing labels and summary type override\n')
# Real module: edit far beyond 15 columns, switch variables, inspect state and reselect.
shared <- reactiveValues(data=x,var_types=vt,data_epoch=0L,restore_spec=list(),model_result=list(stale=TRUE),
                         table1=data.frame(stale=TRUE),table1_html='stale',plots=list('stale'),plot_base64_list=list('stale'),
                         diagnostics_plot=list('stale'),last_export='stale',data_name='synthetic.csv',file_ext='csv',pkgs_used=character())
shiny::testServer(env$explore_server,args=list(shared=shared),{
  session$flushReact()
  stopifnot(grepl('last_variable',output$label_editor$html, fixed=TRUE))
  session$setInputs(edit_var='category_code')
  stopifnot(grepl('type_0_16',output$variable_editor_fields$html,fixed=TRUE))
  session$setInputs(label_0_16='Category code',type_0_16='categorical',apply_labels=1)
  stopifnot(shared$var_types$type[16]=='categorical',shared$data_epoch==1L,
            is.null(shared$table1),is.null(shared$model_result),is.null(shared$restore_spec),is.null(shared$diagnostics_plot),
            env$qs_variable_label(shared$data$category_code)=='Category code')
  session$setInputs(edit_var='last_variable')
  stopifnot(grepl('label_1_20',output$variable_editor_fields$html,fixed=TRUE))
  session$setInputs(label_1_20='Last column',type_1_20='numeric',apply_labels=2)
  stopifnot(env$qs_variable_label(shared$data$last_variable)=='Last column')
  session$setInputs(edit_var='category_code')
  stopifnot(grepl('Category code',output$variable_editor_fields$html,fixed=TRUE),shared$var_types$type[16]=='categorical')
  session$setInputs(edit_var='not_numeric',label_2_18='Reject',type_2_18='numeric',apply_labels=3)
  stopifnot(shared$data_epoch==2L,identical(shared$data$not_numeric,x$not_numeric))
})
cat('PASS: actual editor exposes all variables, keeps prior edits, rejects lossy edit and invalidates stale outputs\n')
# Real Table 1 module: numeric-coded categories must render n (%), not means.
shiny::testServer(env$table1_server,args=list(shared=shared),{
  session$setInputs(vars='category_code',by_var='arm',preset='trial',add_overall=TRUE,median_vars=character(),generate=1)
  tbl <- shared$table1
  stopifnot(is.data.frame(tbl),tbl$Statistic[1]=='n (%)',nrow(tbl)==14L,
            grepl('Category code',shared$table1_footnote,fixed=TRUE),
            grepl('Category code',output$table1_output$html,fixed=TRUE))
  print(tbl)
})
cat('PASS: actual Table 1 module produces category frequencies and label footnote\n')
# Actual model module: compare coefficients to independent base-R fit with a 12-level factor.
shiny::testServer(env$model_server,args=list(shared=shared),{
  session$setInputs(model_type='lm',outcome='outcome',predictors='category_code',robust_se=FALSE,show_vif=FALSE,offset_var='',offset_unit='',eligible_var='',population_group='',fit_model=1)
  r <- shared$model_result
  stopifnot(!is.null(r),nrow(r$tidy)==12L,all.equal(unname(coef(r$fit)),unname(coef(lm(outcome~factor(category_code),data=x))),tolerance=1e-10),
            grepl('Category code',r$variable_labels,fixed=TRUE),grepl('Category code',env$qs_regression_table_html(r),fixed=TRUE))
})
cat('PASS: actual model module fits 11 factor contrasts matching independent lm\n')
# Actual export module: intercept PDF/Word/text/CSV messages generated from current fit.
mock <- shiny::MockShinySession$new(); messages <- list()
mock$sendCustomMessage <- function(type, message) messages[[type]] <<- message
shiny::testServer(env$results_server,args=list(shared=shared),session=mock,{
  session$setInputs(download_word=1,download_pdf=1,download_txt=1)
  stopifnot(grepl('Category code',messages$downloadWordFile$content,fixed=TRUE),
            grepl('Category code',messages$downloadPDF$content,fixed=TRUE),
            grepl('Category code',messages$downloadTextFile$content,fixed=TRUE),
            grepl('category_code12',messages$downloadWordFile$content,fixed=TRUE))
})
cat('PASS: actual export handlers contain corrected categorical estimates and label notes\n')
