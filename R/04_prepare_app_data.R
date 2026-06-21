library(dplyr)

required <- c(
  "data/processed/nhanes_diabetes.rds",
  "results/logistic_model.rds",
  "results/selected_threshold.csv",
  "results/model_comparison.csv"
)
missing <- required[!file.exists(required)]
if (length(missing) > 0L) {
  stop(
    "Missing pipeline outputs: ", paste(missing, collapse = ", "),
    ". Run R/03_model_data.R first.", call. = FALSE
  )
}

dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
app_data <- readRDS(required[1]) %>%
  filter(!is.na(undiagnosed_diabetes)) %>%
  select(
    age, sex, race_ethnicity, education, bmi, waist_cm,
    mean_systolic_bp, smoking_status, sedentary_minutes,
    health_insurance, usual_source_of_care, hba1c, fasting_glucose,
    elevated_hba1c, elevated_fpg, undiagnosed_diabetes,
    fasting_subsample_weight
  )

saveRDS(app_data, "app/data/nhanes_app_data.rds", compress = "xz")
invisible(file.copy(required[2], "app/data/logistic_model.rds", overwrite = TRUE))
invisible(file.copy(required[3], "app/data/selected_threshold.csv", overwrite = TRUE))
invisible(file.copy(required[4], "app/data/model_comparison.csv", overwrite = TRUE))
message("Shiny deployment files prepared in app/data/.")
