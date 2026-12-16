# Validate the production helpers rather than copies of their implementation.
src <- parse("shinylive-app/app.R")
names_to_load <- c("km_parse_times", "km_at_times", "km_strata_choices",
                   "km_risk_times", "km_add_risk_table", "build_km_figure",
                   "km_report_title", "okabe_ito", "qs_plot_caption", "qs_plot_label")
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
    labels <- extract_labels(qs_plot_caption(figure))
    stopifnot("Number at risk" %in% labels, any(grepl("Unadjusted", labels)))
    if (nzchar(spec[[2]])) stopifnot("A.1" %in% labels, "B" %in% labels)
    png <- tempfile(fileext = ".png")
    grDevices::png(png, width = 800, height = 750, res = 120)
    grid::grid.newpage()
    grid::grid.draw(qs_plot_caption(figure))
    grDevices::dev.off()
    stopifnot(file.size(png) > 2000)
    unlink(png)
  }
})
cat("PASS: survival estimates, risk sets, validation, unsupported tails, and rendered combined figures\n")

# Test the rendered artifacts, not just that the graphics tree has labels:
# the old implementation defined all the correct labels but only drew the header.
audit_tools <- Sys.which(c("pdftotext", "tesseract"))
strict <- identical(Sys.getenv("QUICKSTATS_RENDER_AUDIT"), "true")
if (strict && any(!nzchar(audit_tools))) {
  stop("The render audit requires pdftotext and tesseract.")
}
if (any(nzchar(audit_tools))) local({
  d <- data.frame(time = c(1, 2, 4, 1, 2), event = c(1, 0, 1, 0, 0),
    group = c(rep("Control", 3), rep("Treatment", 2)))
  f <- survival::survfit(survival::Surv(time, event) ~ group, d)
  figure <- ctx$build_km_figure(f, "group")
  pdf <- tempfile(fileext = ".pdf")
  png <- tempfile(fileext = ".png")
  on.exit(unlink(c(pdf, png)), add = TRUE)
  expected <- c("Control 3 3 2 1 1", "Treatment 2 2 1 0 0")
  check_rendered_rows <- function(text, device) {
    text <- trimws(gsub("[[:space:]]+", " ", text))
    if (!all(expected %in% text))
      stop(device, " is missing an exact rendered risk row: ",
           paste(setdiff(expected, text), collapse = "; "))
  }
  if (nzchar(audit_tools[["pdftotext"]])) {
    # Use the shipped vector-export path and dimensions.
    export <- Filter(function(expr)
      is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      as.character(expr[[2]]) %in% c("publication_plot_height", "publication_vector_pdf"), as.list(src))
    stopifnot(length(export) == 2L)
    for (expr in export) eval(expr, ctx)
    writeBin(ctx$publication_vector_pdf(figure), pdf)
    rendered <- system2(audit_tools[["pdftotext"]],
      c("-layout", shQuote(pdf), "-"), stdout = TRUE, stderr = TRUE)
    check_rendered_rows(rendered, "Vector PDF")
    stopifnot(which(grepl("Kaplan.Meier Survival Curve", rendered))[1] >
      which(grepl("Number at risk", rendered))[1])
  }
  if (nzchar(audit_tools[["tesseract"]])) {
    # Use the shipped 600 dpi PNG renderer.
    render <- Filter(function(expr)
      is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      as.character(expr[[2]]) %in% c("publication_plot_height", "publication_png"), as.list(src))
    for (expr in render) eval(expr, ctx)
    writeBin(ctx$publication_png(figure), png)
    rendered <- suppressWarnings(system2(audit_tools[["tesseract"]],
      c(shQuote(png), "stdout", "--psm", "6"), stdout = TRUE, stderr = TRUE))
    # Tesseract sometimes reads the right edge of a zero at 600 dpi as
    # a closing parenthesis. The vector test above still checks exact digits.
    rendered <- gsub("\\b0\\)(?=\\s|$)", "0", rendered, perl = TRUE)
    check_rendered_rows(rendered, "PNG")
    stopifnot(which(grepl("Kaplan.Meier Survival Curve", rendered))[1] >
      which(grepl("Number at risk", rendered))[1])
  }
  cat("PASS: exact rendered Kaplan-Meier risk counts and row labels\n")
}) else message("SKIP: rendered text audit needs pdftotext and/or tesseract")
