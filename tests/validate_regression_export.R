src <- "shinylive-app/app.R"
required <- c("qs_regression_title", "qs_regression_table_html", "estimate_description",
              "n_obs_used", "is_exp_model", "exp_label", "df_to_html_table")
for (e in parse(src)) if (is.call(e) && identical(e[[1]], quote(`<-`)) &&
                          as.character(e[[2]]) %in% required) eval(e)
mock <- function(n, rr, bmi = FALSE) list(type="riskratio", population=list(n_used=n),
  tidy=data.frame(term=c("armIntervention", if (bmi) "BMI"),
                  estimate=log(c(rr, if (bmi) 1.04)),
                  OR_HR=c(rr, if (bmi) 1.04), ci_lower=1, ci_upper=2,
                  std.error=.2, statistic=2, p.value=.01, conf.low=0, conf.high=.7))
old <- mock(135L,1.69)
new <- mock(129L,1.87,TRUE)
html1 <- qs_regression_table_html(old)
html2 <- qs_regression_table_html(new)
report <- paste0("<h2>", qs_regression_title(new), "</h2>",
                 qs_regression_table_html(new,include_title=FALSE))
stopifnot(grepl("1.69",html1,fixed=TRUE), grepl("N = 135",html1,fixed=TRUE),
          all(vapply(c("1.87","BMI","N = 129",">RR<"),grepl,logical(1), x=report,fixed=TRUE)),
          !any(vapply(c("1.69","N = 135"),grepl,logical(1),x=report,fixed=TRUE)),
          lengths(regmatches(report, gregexpr("Table 2.", report, fixed=TRUE))) == 1L,
          grepl("id=\"clipboard\"",qs_regression_table_html(new, id="clipboard"),fixed=TRUE),
          identical(qs_regression_table_html(NULL),""),
          !any(grepl("shared$model_result_html",readLines(src),fixed=TRUE)))
cat("PASS: current fitted model is rendered on-demand with one report title and RR headers\n")
