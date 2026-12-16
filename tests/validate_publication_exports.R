# Run from the repository root. Optional args: PDF and browser JS output paths.
args <- commandArgs(TRUE)
expressions <- parse("shinylive-app/app.R")
for (expr in expressions) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      as.character(expr[[2]]) %in% c("publication_csv", "publication_plot_height", "publication_vector_pdf", "publication_png", "build_forest_plot", "qs_plot_number", "qs_plot_caption", "qs_plot_label")) eval(expr)
}
dataset <- data.frame(term = c('Control "standard"', "=1+1", "ü", NA),
                      estimate = c(-0.23456789, 0.1, 0.2, NA))
csv <- publication_csv(dataset)
back <- read.csv(text = csv, na.strings = "", check.names = FALSE)
stopifnot(identical(back$term, c('Control "standard"', "'=1+1", "ü", NA_character_)),
          identical(back$estimate, dataset$estimate))
pdf <- publication_vector_pdf(grid::textGrob("QuickStats vector text"))
stopifnot(identical(rawToChar(pdf[1:5]), "%PDF-"))
# Actual PNG IHDR and pHYs (not a resampled image or metadata-only rewrite).
png <- publication_png(grid::textGrob("QuickStats raster text"))
int32 <- function(pos) sum(as.integer(png[pos + 0:3]) * 256^(3:0))
phys <- grepRaw("pHYs", png, fixed = TRUE)[1]
stopifnot(int32(17) == 3600, int32(21) == 2250, !is.na(phys),
  abs(int32(phys + 4) * 0.0254 - 600) < 0.01,
  int32(phys + 4) == int32(phys + 8), as.integer(png[phys + 12]) == 1L)
ratio <- build_forest_plot(data.frame(term = c("Initial biological severity score", "Risk factor", "Aliased"),
  est = c(0.002, 1.45, NA), lo = c(0.001, 0.90, NA), hi = c(0.004, 2.40, NA)),
  "Risk ratios", "Risk ratio (log scale)")
linear <- build_forest_plot(data.frame(term = c("Large improvement", "No change"),
  est = c(-2, 0), lo = c(-3.4, -0.2), hi = c(-1.1, 0.2)),
  "Regression coefficients", "Coefficient", ref_line = 0, log_scale = FALSE)
stopifnot(nrow(ratio$data) == 2, any(grepl("2.00e-03", ratio$data$label, fixed = TRUE)),
          identical(linear$data$est, c(-2, 0)))
if (length(args) >= 3) {
  dir.create(args[[3]], showWarnings = FALSE, recursive = TRUE)
  writeBin(publication_png(ratio), file.path(args[[3]], "forest-ratio.png"))
  writeBin(publication_png(linear), file.path(args[[3]], "forest-linear.png"))
  writeBin(publication_vector_pdf(ratio), file.path(args[[3]], "forest-ratio.pdf"))
  writeBin(publication_vector_pdf(linear), file.path(args[[3]], "forest-linear.pdf"))
}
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
