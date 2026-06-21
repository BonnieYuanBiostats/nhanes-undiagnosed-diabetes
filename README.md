# NHANES Diabetes Analysis

This reproducible R project estimates the survey-weighted prevalence of laboratory evidence of undiagnosed diabetes among U.S. adults and compares weighted and unweighted logistic regression, XGBoost, and LightGBM models. It also includes a Shiny app for exploring the cleaned NHANES data and a full HTML analysis report.

Data source: [CDC NHANES August 2021-August 2023](https://wwwn.cdc.gov/nchs/nhanes/continuousnhanes/default.aspx?Cycle=2021-2023).

## Outcome

Among adults aged 20 years or older without a reported diabetes diagnosis, the study outcome is:

- HbA1c at least 6.5%; or
- fasting plasma glucose at least 126 mg/dL.

This is a research classification based on one survey visit. It is not a confirmed clinical diagnosis.

## Workflow

```text
00 packages
   ↓
01 obtain NHANES files
   ↓
02 clean and join data
   ↓
03 estimate prevalence + fit weighted/unweighted models
   ↓
04 prepare Shiny data
   ↓
05 render the full report
```

Run the entire workflow from the project root:

```bash
Rscript run_pipeline.R
```

Or run one stage at a time:

```bash
Rscript R/00_packages.R
Rscript R/01_obtain_data.R
Rscript R/02_clean_data.R
Rscript R/03_model_data.R
Rscript R/04_prepare_app_data.R
Rscript R/05_render_report.R
```

The data acquisition step skips valid files already present, so rerunning the pipeline does not download them again.

## Project structure

```text
R/
  00_packages.R          package check and installation
  01_obtain_data.R       CDC downloads and manifest
  02_clean_data.R        joins, recoding, outcome, quality checks
  03_model_data.R        survey estimates and all model fits
  04_prepare_app_data.R  deployment data for Shiny
  05_render_report.R     HTML report rendering
app/
  app.R                  interactive cleaned-data explorer
  data/                  generated app artifacts (not committed)
  www/styles.css         app styling
data/raw/                downloaded XPT files (not committed)
data/processed/          generated cleaned data (not committed)
docs/index.html          published, self-contained GitHub Pages report
figures/                 generated report figures (not committed)
results/                 generated estimates and model outputs (not committed)
report.Rmd               full report source
run_pipeline.R           one-command workflow
```

## Models and evaluation

The predictor set includes age, sex, race/ethnicity, waist circumference, education, mean systolic blood pressure, smoking, sedentary minutes, health insurance, and usual source of care.

All six fits—weighted and unweighted versions of logistic regression, XGBoost, and LightGBM—use:

- one complete-case cohort;
- the same stratified 80/20 train/test split;
- the same predictor representation;
- five-fold out-of-fold training probabilities for threshold selection; and
- one untouched test set for the reported metrics.

Weighted training uses normalized fasting-subsample weights. Evaluation includes unweighted and survey-weighted ROC AUC plus weighted Brier score, accuracy, sensitivity, specificity, and predicted-positive rate. The threshold maximizes weighted Youden's J and is not a clinically selected operating point.

If XGBoost or LightGBM is unavailable, the workflow records a transparent skip in `results/model_status.csv` while completing the remaining models.

## Run the Shiny app

After the pipeline finishes:

```bash
Rscript -e 'shiny::runApp("app")'
```

The app provides:

- age, sex, race/ethnicity, and outcome filters;
- weighted prevalence and laboratory summaries;
- subgroup comparisons;
- an interactive cleaned-data scatterplot and searchable table;
- filtered CSV download;
- model-performance comparison; and
- an educational weighted-logistic risk demonstration.

## Main outputs

- `data/processed/nhanes_diabetes.rds`: cleaned participant data
- `data/processed/data_quality.csv`: variable-level missingness
- `results/weighted_prevalence.csv`: design-based prevalence estimate
- `results/subgroup_prevalence.csv`: design-based descriptive subgroup estimates
- `results/model_comparison.csv`: all requested model metrics
- `docs/index.html`: full reader-facing report and GitHub Pages entrypoint

## Publish with GitHub Pages

After pushing the repository to GitHub, open **Settings → Pages**. Under
**Build and deployment**, choose **Deploy from a branch**, then select the
`main` branch and `/docs` folder. The report will be published at:

```text
https://YOUR-USERNAME.github.io/YOUR-REPOSITORY/
```

## Important limitations

- Cross-sectional associations are not causal.
- Single laboratory measurements are not a confirmed diagnosis.
- Complete-case modeling may introduce selection bias.
- One train/test split cannot establish a stable ranking between algorithms.
- Survey case weights in predictive training are not a substitute for full design-based inferential variance estimation.
- The models are educational and must not be used for patient care.

## License

Code is provided under the MIT License. NHANES data are public-use data distributed by the U.S. National Center for Health Statistics.
