# Validate the production helpers rather than copies of their implementation.
src <- parse("shinylive-app/app.R")
names_to_load <- c("km_parse_times", "km_at_times", "km_strata_choices",
                   "km_risk_times", "km_add_risk_table", "build_km_figure",
                   "km_report_title", "okabe_ito")
ctx <- new.env()
for (expr in src) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      is.symbol(expr[[2]]) && as.character(expr[[2]]) %in% names_to_load)
    eval(expr, ctx)
}
stopifnot(all(vapply(names_to_load, exists, logical(1), envir = ctx, inherits = FALSE)))
with(ctx, {
  stopifnot(identical(km_parse_times(" 4, 0 ,1.5, 4"), c(0, 1.5, 4)),
            identical(km_parse_times(" "), numeric()),
            identical(km_parse_times(NULL), numeric()))
  bad <- c("1,", "1,,2", "-1", "Inf", "NA", "1;2", paste(0:12, collapse = ","))
  stopifnot(all(vapply(bad, function(x)
    inherits(try(km_parse_times(x), silent = TRUE), "try-error"), logical(1))))
  d <- data.frame(time = c(1, 2, 4, 1, 2), event = c(1, 0, 1, 0, 0),
                  group = factor(c("A.1", "A.1", "A.1", "B", "B")))
  d$continuous <- 1:5
  d$high_cardinality <- "x"
  d_hi <- data.frame(group = rep(c("A", "B"), 12), age = 1:24, constant = 1)
  stopifnot(identical(km_strata_choices(d_hi, c("age", "constant", "group")), "group"))
  fit <- survival::survfit(survival::Surv(time, event) ~ group, data = d)
  s <- km_at_times(fit, c(0, 1, 2, 4, 5), "group")
  a <- s[s$group == "A.1", ]
  b <- s[s$group == "B", ]
  stopifnot(identical(a$n_risk, c(3, 3, 2, 1, 0)),
            identical(b$n_risk, c(2, 2, 1, 0, 0)),
            isTRUE(all.equal(a$survival, c(1, 2/3, 2/3, 0, NA))),
            identical(b$survival, c(1, 1, 1, NA, NA)),
            a$lower[2] <= a$survival[2], a$upper[2] >= a$survival[2],
            is.na(a$lower[5]), is.na(b$upper[4]),
            identical(km_risk_times(0), 0),
            identical(km_report_title(fit, "group"),
                      "Kaplan-Meier Survival Curve by group (N = 5)"))
  overall <- survival::survfit(survival::Surv(time, event) ~ 1, data = d)
  stopifnot(all(km_at_times(overall, c(0, 4, 5), "")$group == "Overall"))
  for (spec in list(list(fit, "group"), list(overall, ""))) {
    figure <- build_km_figure(spec[[1]], spec[[2]])
    stopifnot(inherits(figure, "gtable"))
    extract_labels <- function(g) {
      own <- if (is.null(g$label)) character() else as.character(g$label)
      c(own, unlist(lapply(g$grobs, extract_labels)),
        unlist(lapply(g$children, extract_labels)))
    }
    labels <- extract_labels(figure)
    stopifnot("Number at risk" %in% labels, any(grepl("Unadjusted", labels)))
    if (nzchar(spec[[2]])) stopifnot("A.1" %in% labels, "B" %in% labels)
    png <- tempfile(fileext = ".png")
    grDevices::png(png, width = 800, height = 750, res = 120)
    grid::grid.newpage()
    grid::grid.draw(figure)
    grDevices::dev.off()
    stopifnot(file.size(png) > 2000)
    unlink(png)
  }
})
cat("PASS: survival estimates, risk sets, validation, unsupported tails, and rendered combined figures\n")
