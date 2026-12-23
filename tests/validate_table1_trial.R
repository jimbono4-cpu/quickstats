# Exercise the real Table 1 module's generators and renderer with synthetic data.
# A minimal Shiny adapter exercises server callbacks without needing WebR or
# Shiny in the R validation job; it does not replace browser smoke testing.
e <- new.env()
functions <- c("table1_ui", "table1_server", "table1_identifier_columns", "prepare_model_data", "df_to_html_table", "qs_variable_label", "qs_label_note")
for (expr in parse("shinylive-app/app.R")) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      is.symbol(expr[[2]]) && as.character(expr[[2]]) %in% functions) eval(expr, e)
}
e$isTruthy <- function(x) !is.null(x) && length(x) > 0L && any(nzchar(x))
e$req <- function(...) invisible(TRUE)
e$observe <- function(expr) invisible(NULL)
e$renderUI <- function(expr) {
  body <- substitute(expr)
  env <- parent.frame()
  function() eval(body, env)
}
e$observeEvent <- function(event, handler, ...) {
  if (identical(substitute(event), quote(input$generate))) {
    fun <- eval(call("function", as.pairlist(alist()), substitute(handler)), parent.frame())
    fun()
  }
}
e$reactiveVal <- function(value) function(x) {
  if (missing(x)) return(value)
  value <<- x
}
e$HTML <- identity
if (!requireNamespace("htmltools", quietly = TRUE)) {
  e$df_to_html_table <- function(df, title, id, footnote) paste(title, footnote)
}
e$p <- function(...) paste(...)
e$showNotification <- function(message, ...) messages <<- c(messages, message)
e$moduleServer <- function(id, f) {
  out <- new.env()
  f(inputs, out, list(ns = identity))
  html <<- out$table1_output()
}
d <- data.frame(arm = c("A","A","A","B","B","B", NA),
                age = c(10,20,30,40,50,60,200),
                score = c(0,2,4,6,NA,NA,200),
                status = factor(c("Yes","No",NA,NA,NA,NA,"Yes")),
                none = rep(NA_real_, 7))
run <- function(preset = "trial", by = "arm", p = TRUE, overall = TRUE,
                vars = names(d), data = d, allow_identifiers = FALSE) {
  inputs <<- list(preset=preset, vars=vars, by_var=by, add_p=p,
                  add_overall=overall, test_normality=TRUE, median_vars="score",
                  allow_identifiers=allow_identifiers)
  shared <- new.env()
  shared$data <- data
  messages <<- character()
  e$table1_server("table1", shared)
  list(table=shared$table1, note=shared$table1_footnote, html=html, messages=messages)
}
trial <- run()
t <- trial$table
a <- "arm: A (N=3)"
b <- "arm: B (N=3)"
stopifnot(identical(names(t), c("Variable","Statistic",a,b,"Overall (N=6)")))
value <- function(v, col) t[t$Variable == v, col]
stopifnot(value("**age**", a) == "20 (10); n=3",
          value("**score**", a) == "2 (1, 3); n=3",
          value("**score**", b) == "6 (6, 6); n=1",
          value("**none**", b) == "Not estimable; n=0",
          value("    Yes", a) == "1/2 (50%)",
          value("    Yes", b) == "0/0 (not estimable)",
          "1/3 (33.3%)" %in% value("    Missing", a),
          "3/3 (100%)" %in% value("    Missing", b),
          "0/3 (0%)" %in% value("    Missing", b))
stopifnot(grepl("1 row(s) with missing trial arm excluded", trial$note, fixed=TRUE),
          grepl("N = 6", trial$html, fixed=TRUE),
          grepl("No baseline significance tests", trial$html, fixed=TRUE),
          !any(grepl("^Overall", names(run(overall=FALSE)$table))))
standard <- run(preset="standard")
stopifnot("p-value" %in% names(standard$table),
          "Overall (N=7)" %in% names(standard$table),
          grepl("Rows with missing group", standard$note, fixed=TRUE),
          standard$table[standard$table$Variable == "    Yes", a] == "1 (50%)",
          !"p-value" %in% names(run(preset="standard", p=FALSE)$table),
          any(grepl("Choose the randomised arm", run(by="")$messages)),
          any(grepl("other than the stratifying", run(vars="arm")$messages)),
          any(grepl("at least two observed arms", run(data=d[1:3,])$messages)))
cat("Table 1 trial preset: all validation assertions passed\n")

# Match the browser's built-in trial ID and realistic alternative names/codes.
ident <- data.frame(patient_id = sprintf("PT%03d", 1:300),
                    ParticipantID = 1:300,
                    NHS_number = 5000000000 + seq_len(300),
                    archive_key = sprintf("Q-%05d", 1:300),
                    site = factor(rep(c("N","S"), each=150)),
                    bmi = seq(20, 30, length.out=300))
stopifnot(identical(e$table1_identifier_columns(ident), names(ident)[1:4]))
for (file in c("test_binary_outcome.csv", "test_csv.csv", "test_clustered.csv", "test_survival.csv")) {
  fixture <- read.csv(file.path("tests/data", file))
  stopifnot(names(fixture)[1] %in% e$table1_identifier_columns(fixture))
}
checked <- transform(d, patient_id = sprintf("PT%03d", 1:7))
blocked <- run(data=checked, vars=c(names(d), "patient_id"))
stopifnot(is.null(blocked$table),
          any(grepl("Possible identifier fields: patient_id", blocked$messages, fixed=TRUE)))
by_id <- run(preset="standard", data=checked, by="patient_id", p=FALSE)
stopifnot(is.null(by_id$table), any(grepl("possible identifier", by_id$messages, ignore.case=TRUE)))
default <- run(data=checked, vars=setdiff(names(checked), e$table1_identifier_columns(checked)))
stopifnot(identical(default$table, trial$table))
opted_in <- run(data=checked, vars=c(names(d), "patient_id"), allow_identifiers=TRUE)
stopifnot("    PT001" %in% opted_in$table$Variable,
          grepl("included by explicit choice", opted_in$note, fixed=TRUE))
cat("Table 1 identifier checks passed\n")
