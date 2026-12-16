# Run from the repository root. Optional args: PDF and browser JS output paths.
args <- commandArgs(TRUE)
expressions <- parse("shinylive-app/app.R")
for (expr in expressions) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      as.character(expr[[2]]) %in% c("publication_csv", "publication_vector_pdf")) eval(expr)
}
dataset <- data.frame(term = c('Control "standard"', "=1+1", "ü", NA),
                      estimate = c(-0.23456789, 0.1, 0.2, NA))
csv <- publication_csv(dataset)
back <- read.csv(text = csv, na.strings = "", check.names = FALSE)
stopifnot(identical(back$term, c('Control "standard"', "'=1+1", "ü", NA_character_)),
          identical(back$estimate, dataset$estimate))
pdf <- publication_vector_pdf(grid::textGrob("QuickStats vector text"))
stopifnot(identical(rawToChar(pdf[1:5]), "%PDF-"))
if (length(args) >= 1) writeBin(pdf, args[[1]])
if (length(args) >= 2) {
  find_js <- function(x) {
    if (is.character(x) && any(grepl("function qsBuildDocx", x, fixed = TRUE))) return(x)
    if (is.call(x) || is.expression(x)) for (i in seq_along(x)) {
      if (identical(x[[i]], quote(expr = ))) next
      got <- find_js(x[[i]])
      if (!is.null(got)) return(got)
    }
    NULL
  }
  js <- find_js(expressions)
  stopifnot(length(js) == 1)
  writeLines(js, args[[2]])
}
cat("CSV round-trip and vector PDF passed\n")
