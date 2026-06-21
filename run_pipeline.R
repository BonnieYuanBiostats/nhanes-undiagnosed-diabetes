steps <- c(
  "R/00_packages.R",
  "R/01_obtain_data.R",
  "R/02_clean_data.R",
  "R/03_model_data.R",
  "R/04_prepare_app_data.R",
  "R/05_render_report.R"
)

for (step in steps) {
  message("\n===== Running ", step, " =====")
  status <- system2(file.path(R.home("bin"), "Rscript"), step)
  if (!identical(status, 0L)) stop("Pipeline failed at ", step, call. = FALSE)
}
message("\nPipeline complete.")
