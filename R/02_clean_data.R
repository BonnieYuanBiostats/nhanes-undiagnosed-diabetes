library(haven)
library(dplyr)

raw_dir <- "data/raw"
required_components <- c(
  "DEMO_L", "GHB_L", "GLU_L", "DIQ_L", "BMX_L",
  "BPXO_L", "SMQ_L", "PAQ_L", "HIQ_L", "HUQ_L"
)
required_files <- file.path(raw_dir, paste0(required_components, ".xpt"))
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0L) {
  stop(
    "Missing raw files: ", paste(missing_files, collapse = ", "),
    ". Run R/01_obtain_data.R first.", call. = FALSE
  )
}

read_component <- function(name) read_xpt(file.path(raw_dir, paste0(name, ".xpt")))
demo <- read_component("DEMO_L")
ghb <- read_component("GHB_L")
glu <- read_component("GLU_L")
diq <- read_component("DIQ_L")
bmx <- read_component("BMX_L")
bpxo <- read_component("BPXO_L")
smq <- read_component("SMQ_L")
paq <- read_component("PAQ_L")
hiq <- read_component("HIQ_L")
huq <- read_component("HUQ_L")

analysis_data <- demo %>%
  select(SEQN, RIDAGEYR, RIAGENDR, RIDRETH3, DMDEDUC2, SDMVSTRA, SDMVPSU) %>%
  inner_join(ghb %>% select(SEQN, LBXGH), by = "SEQN") %>%
  inner_join(glu %>% select(SEQN, LBXGLU, WTSAF2YR), by = "SEQN") %>%
  left_join(diq %>% select(SEQN, DIQ010), by = "SEQN") %>%
  left_join(bmx %>% select(SEQN, BMXBMI, BMXWAIST), by = "SEQN") %>%
  left_join(bpxo %>% select(SEQN, BPXOSY1, BPXOSY2, BPXOSY3), by = "SEQN") %>%
  left_join(smq %>% select(SEQN, SMQ020, SMQ040), by = "SEQN") %>%
  left_join(paq %>% select(SEQN, PAD680), by = "SEQN") %>%
  left_join(hiq %>% select(SEQN, HIQ011), by = "SEQN") %>%
  left_join(huq %>% select(SEQN, HUQ030), by = "SEQN") %>%
  filter(RIDAGEYR >= 20, is.finite(WTSAF2YR), WTSAF2YR > 0) %>%
  mutate(
    age = as.numeric(RIDAGEYR),
    sex = factor(RIAGENDR, c(1, 2), c("Male", "Female")),
    race_ethnicity = factor(
      RIDRETH3, c(1, 2, 3, 4, 6, 7),
      c(
        "Mexican American", "Other Hispanic", "Non-Hispanic White",
        "Non-Hispanic Black", "Non-Hispanic Asian", "Other or multiracial"
      )
    ),
    education = factor(
      if_else(DMDEDUC2 %in% 1:5, DMDEDUC2, NA_real_), 1:5,
      c(
        "Less than 9th grade", "9th-11th grade", "High school or GED",
        "Some college or AA", "College graduate or above"
      )
    ),
    bmi = as.numeric(BMXBMI),
    waist_cm = as.numeric(BMXWAIST),
    mean_systolic_bp = rowMeans(cbind(BPXOSY1, BPXOSY2, BPXOSY3), na.rm = TRUE),
    mean_systolic_bp = if_else(is.nan(mean_systolic_bp), NA_real_, mean_systolic_bp),
    smoking_status = factor(
      case_when(
        SMQ020 == 2 ~ "Never",
        SMQ020 == 1 & SMQ040 == 3 ~ "Former",
        SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ "Current",
        TRUE ~ NA_character_
      ), c("Never", "Former", "Current")
    ),
    sedentary_minutes = if_else(PAD680 >= 0 & PAD680 < 7777, as.numeric(PAD680), NA_real_),
    health_insurance = factor(
      case_when(HIQ011 == 1 ~ "Yes", HIQ011 == 2 ~ "No", TRUE ~ NA_character_),
      c("No", "Yes")
    ),
    usual_source_of_care = factor(
      case_when(
        HUQ030 == 1 ~ "One usual place",
        HUQ030 == 2 ~ "No usual place",
        HUQ030 == 3 ~ "More than one place",
        TRUE ~ NA_character_
      ), c("No usual place", "One usual place", "More than one place")
    ),
    hba1c = as.numeric(LBXGH),
    fasting_glucose = as.numeric(LBXGLU),
    self_reported_diabetes = case_when(
      DIQ010 == 1 ~ 1L, DIQ010 == 2 ~ 0L, TRUE ~ NA_integer_
    ),
    elevated_hba1c = case_when(
      is.na(hba1c) ~ NA_integer_, hba1c >= 6.5 ~ 1L, TRUE ~ 0L
    ),
    elevated_fpg = case_when(
      is.na(fasting_glucose) ~ NA_integer_, fasting_glucose >= 126 ~ 1L,
      TRUE ~ 0L
    ),
    undiagnosed_diabetes = case_when(
      self_reported_diabetes == 0 &
        (elevated_hba1c == 1L | elevated_fpg == 1L) ~ 1L,
      self_reported_diabetes == 0 &
        elevated_hba1c == 0L & elevated_fpg == 0L ~ 0L,
      TRUE ~ NA_integer_
    ),
    fasting_subsample_weight = as.numeric(WTSAF2YR),
    strata = SDMVSTRA,
    psu = SDMVPSU
  ) %>%
  select(
    SEQN, age, sex, race_ethnicity, education, bmi, waist_cm,
    mean_systolic_bp, smoking_status, sedentary_minutes,
    health_insurance, usual_source_of_care, hba1c, fasting_glucose,
    elevated_hba1c, elevated_fpg, self_reported_diabetes,
    undiagnosed_diabetes, fasting_subsample_weight, strata, psu
  )

stopifnot(!anyDuplicated(analysis_data$SEQN))
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(analysis_data, "data/processed/nhanes_diabetes.rds", compress = "xz")
quality <- data.frame(
  variable = names(analysis_data),
  missing_n = vapply(analysis_data, function(x) sum(is.na(x)), integer(1)),
  missing_percent = vapply(analysis_data, function(x) mean(is.na(x)) * 100, numeric(1))
)
write.csv(quality, "data/processed/data_quality.csv", row.names = FALSE)
message("Cleaned data written to data/processed/.")
