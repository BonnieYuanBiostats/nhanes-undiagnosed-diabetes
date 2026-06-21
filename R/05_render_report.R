if (!requireNamespace("rmarkdown", quietly = TRUE)) {
  stop("Install the rmarkdown package before rendering the report.")
}
dir.create("docs", showWarnings = FALSE)
rmarkdown::render(
  input = "report.Rmd",
  output_file = "index.html",
  output_dir = "docs",
  clean = TRUE,
  envir = new.env(parent = globalenv())
)
message("Report rendered to docs/index.html")
