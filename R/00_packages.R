# Install the packages used by the reproducible NHANES workflow.

cran_packages <- c(
  "haven", "dplyr", "tidyr", "ggplot2", "survey", "broom",
  "rsample", "yardstick", "scales", "knitr", "rmarkdown", "shiny",
  "DT", "xgboost"
)

missing_cran <- cran_packages[
  !vapply(cran_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_cran) > 0L) {
  message("Installing CRAN packages: ", paste(missing_cran, collapse = ", "))
  install.packages(missing_cran, repos = "https://cloud.r-project.org")
}

# LightGBM may require CMake and platform build tools. The modeling script
# records an explicit skip if this optional engine cannot be installed.
if (!requireNamespace("lightgbm", quietly = TRUE)) {
  message("Installing optional package: lightgbm")
  tryCatch(
    install.packages("lightgbm", repos = "https://cloud.r-project.org"),
    error = function(e) warning(
      "LightGBM was not installed: ", conditionMessage(e),
      ". The other models will still run."
    )
  )
}

message("Package check complete.")
