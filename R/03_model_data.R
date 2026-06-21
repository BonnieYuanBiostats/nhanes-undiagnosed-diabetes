library(dplyr)
library(ggplot2)
library(survey)
library(broom)
library(rsample)
library(yardstick)

set.seed(20260620)
options(survey.lonely.psu = "adjust")
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

processed_path <- "data/processed/nhanes_diabetes.rds"
if (!file.exists(processed_path)) stop("Run R/02_clean_data.R first.")
dat <- readRDS(processed_path)

predictors <- c(
  "age", "sex", "race_ethnicity", "waist_cm", "education",
  "mean_systolic_bp", "smoking_status", "sedentary_minutes",
  "health_insurance", "usual_source_of_care"
)
categorical <- c(
  "sex", "race_ethnicity", "education", "smoking_status",
  "health_insurance", "usual_source_of_care"
)
model_formula <- reformulate(predictors, response = "undiagnosed_diabetes")

# Population prevalence uses the full eligible fasting examination sample.
survey_sample <- dat %>% filter(!is.na(undiagnosed_diabetes))
design <- svydesign(
  ids = ~psu, strata = ~strata, weights = ~fasting_subsample_weight,
  nest = TRUE, data = survey_sample
)
prevalence <- svymean(~undiagnosed_diabetes, design, na.rm = TRUE)
write.csv(data.frame(
  estimate = unname(coef(prevalence)[1]),
  standard_error = unname(SE(prevalence)[1]),
  ci_low = unname(confint(prevalence)[1, 1]),
  ci_high = unname(confint(prevalence)[1, 2])
), "results/weighted_prevalence.csv", row.names = FALSE)

sample_flow <- data.frame(
  stage = c(
    "Adults with positive fasting-subsample weight",
    "Outcome classifiable among adults without reported diabetes",
    "Complete cases used for predictive modeling"
  ),
  n = c(
    nrow(dat),
    nrow(survey_sample),
    sum(complete.cases(survey_sample[, c(predictors, "fasting_subsample_weight")]))
  )
)
write.csv(sample_flow, "results/sample_flow.csv", row.names = FALSE)

subgroup_results <- list()
for (variable in c("sex", "race_ethnicity")) {
  estimate <- svyby(
    ~undiagnosed_diabetes, as.formula(paste0("~", variable)), design,
    svymean, na.rm = TRUE, vartype = c("se", "ci"), keep.names = FALSE
  )
  names(estimate)[1] <- "group"
  subgroup_results[[variable]] <- data.frame(
    variable = variable,
    group = as.character(estimate$group),
    estimate = estimate$undiagnosed_diabetes,
    standard_error = estimate$se,
    ci_low = estimate$ci_l,
    ci_high = estimate$ci_u
  )
}
subgroup_prevalence <- bind_rows(subgroup_results)
write.csv(subgroup_prevalence, "results/subgroup_prevalence.csv", row.names = FALSE)

# All predictive models use one complete-case cohort and the same split.
model_data <- survey_sample %>%
  filter(if_all(all_of(c(predictors, "fasting_subsample_weight")), ~ !is.na(.x))) %>%
  mutate(outcome = factor(undiagnosed_diabetes, levels = c(0, 1)))
if (sum(model_data$undiagnosed_diabetes == 1) < 50L) {
  warning("Few outcome events are available; performance estimates may be unstable.")
}

split <- initial_split(model_data, prop = 0.80, strata = outcome)
train <- training(split)
test <- testing(split)
train$model_weight <- train$fasting_subsample_weight / mean(train$fasting_subsample_weight)
test$model_weight <- test$fasting_subsample_weight / mean(test$fasting_subsample_weight)

combined <- bind_rows(
  train %>% mutate(.split = "train"),
  test %>% mutate(.split = "test")
)
for (variable in categorical) combined[[variable]] <- factor(combined[[variable]])
all_x <- model.matrix(~ . - 1, data = combined[, predictors, drop = FALSE])
train_x <- all_x[combined$.split == "train", , drop = FALSE]
test_x <- all_x[combined$.split == "test", , drop = FALSE]
train_y <- train$undiagnosed_diabetes
test_y <- test$undiagnosed_diabetes
train_w <- train$model_weight
test_w <- test$fasting_subsample_weight

# Fixed, outcome-stratified folds provide out-of-fold training probabilities.
fold_id <- integer(nrow(train))
for (value in c(0L, 1L)) {
  index <- which(train_y == value)
  fold_id[index] <- sample(rep(seq_len(5L), length.out = length(index)))
}

weighted_auc <- function(truth, probability, weight) {
  ordered <- order(probability)
  truth <- truth[ordered]
  probability <- probability[ordered]
  weight <- weight[ordered]
  groups <- split(seq_along(probability), probability)
  negative_before <- 0
  concordant <- 0
  for (index in groups) {
    positive_weight <- sum(weight[index] * (truth[index] == 1))
    negative_weight <- sum(weight[index] * (truth[index] == 0))
    concordant <- concordant + positive_weight *
      (negative_before + 0.5 * negative_weight)
    negative_before <- negative_before + negative_weight
  }
  concordant / (sum(weight[truth == 1]) * sum(weight[truth == 0]))
}

select_threshold <- function(truth, probability, weight) {
  candidates <- unique(as.numeric(quantile(
    probability, probs = seq(0, 1, length.out = 501), na.rm = TRUE
  )))
  scores <- vapply(candidates, function(cutoff) {
    predicted <- probability >= cutoff
    sensitivity <- sum(weight * predicted * (truth == 1)) / sum(weight * (truth == 1))
    specificity <- sum(weight * (!predicted) * (truth == 0)) / sum(weight * (truth == 0))
    sensitivity + specificity - 1
  }, numeric(1))
  candidates[which.max(scores)]
}

evaluate <- function(engine, weighting, threshold, probability) {
  predicted <- as.integer(probability >= threshold)
  data.frame(
    model = engine,
    training_weighting = weighting,
    threshold_source = "5-fold out-of-fold Youden J",
    threshold = threshold,
    auc_unweighted = roc_auc_vec(
      factor(test_y, levels = c(0, 1)), probability, event_level = "second"
    ),
    auc_weighted = weighted_auc(test_y, probability, test_w),
    brier_weighted = weighted.mean((probability - test_y)^2, test_w),
    accuracy_weighted = weighted.mean(predicted == test_y, test_w),
    sensitivity_weighted = sum(test_w * predicted * (test_y == 1)) /
      sum(test_w * (test_y == 1)),
    specificity_weighted = sum(test_w * (predicted == 0) * (test_y == 0)) /
      sum(test_w * (test_y == 0)),
    predicted_positive_rate_weighted = weighted.mean(predicted, test_w)
  )
}

fit_predict <- function(engine, weighting, fit_rows, predict_rows, final = FALSE) {
  use_weight <- identical(weighting, "Weighted")
  weights <- if (use_weight) train_w[fit_rows] else NULL
  if (engine == "Logistic regression") {
    fit_data <- train[fit_rows, ]
    if (use_weight) {
      fit_data$.case_weight <- weights
      fit <- glm(
        model_formula, data = fit_data, family = quasibinomial(),
        weights = .case_weight
      )
    } else {
      fit <- glm(model_formula, data = fit_data, family = binomial())
    }
    probability <- predict(fit, newdata = train[predict_rows, ], type = "response")
  } else if (engine == "XGBoost") {
    dtrain <- xgboost::xgb.DMatrix(
      train_x[fit_rows, , drop = FALSE], label = train_y[fit_rows], weight = weights
    )
    fit <- xgboost::xgb.train(
      params = list(
        objective = "binary:logistic", eval_metric = "auc", max_depth = 3,
        min_child_weight = 10, eta = 0.03, subsample = 0.80,
        colsample_bytree = 0.80, nthread = 2, seed = 20260620
      ), data = dtrain, nrounds = 250, verbose = 0
    )
    probability <- predict(fit, train_x[predict_rows, , drop = FALSE])
  } else {
    lgb_data <- lightgbm::lgb.Dataset(
      train_x[fit_rows, , drop = FALSE], label = train_y[fit_rows], weight = weights
    )
    fit <- lightgbm::lgb.train(
      params = list(
        objective = "binary", metric = "auc", num_leaves = 7,
        min_data_in_leaf = 30, learning_rate = 0.03,
        feature_fraction = 0.80, bagging_fraction = 0.80,
        bagging_freq = 1, num_threads = 2, verbosity = -1,
        feature_pre_filter = FALSE, seed = 20260620
      ), data = lgb_data, nrounds = 250, verbose = -1
    )
    probability <- predict(fit, train_x[predict_rows, , drop = FALSE])
  }
  list(fit = fit, probability = as.numeric(probability))
}

engines <- c("Logistic regression", "XGBoost", "LightGBM")
available <- c(
  "Logistic regression" = TRUE,
  "XGBoost" = requireNamespace("xgboost", quietly = TRUE),
  "LightGBM" = requireNamespace("lightgbm", quietly = TRUE)
)
metrics <- list()
status <- list()

for (engine in engines) {
  if (!available[[engine]]) {
    status[[engine]] <- data.frame(
      model = engine, status = "skipped",
      note = paste("Install the", tolower(engine), "R package to run this engine")
    )
    next
  }

  for (weighting in c("Weighted", "Unweighted")) {
    oof <- rep(NA_real_, nrow(train))
    for (fold in seq_len(5L)) {
      fit_rows <- which(fold_id != fold)
      validation_rows <- which(fold_id == fold)
      oof[validation_rows] <- fit_predict(
        engine, weighting, fit_rows, validation_rows
      )$probability
    }
    threshold <- select_threshold(train_y, oof, train_w)

    final_fit <- fit_predict(
      engine, weighting, seq_len(nrow(train)), seq_len(nrow(train)), final = TRUE
    )$fit
    if (engine == "Logistic regression") {
      test_probability <- predict(final_fit, newdata = test, type = "response")
      if (weighting == "Weighted") {
        saveRDS(final_fit, "results/logistic_model.rds")
        coefficient_table <- tidy(final_fit) %>%
          mutate(
            model = weighting,
            odds_ratio = exp(estimate),
            ci_low = exp(estimate - 1.96 * std.error),
            ci_high = exp(estimate + 1.96 * std.error)
          )
        write.csv(
          coefficient_table, "results/logistic_coefficients.csv",
          row.names = FALSE
        )
      }
    } else if (engine == "XGBoost") {
      test_probability <- predict(final_fit, test_x)
    } else {
      test_probability <- predict(final_fit, test_x)
    }

    key <- paste(engine, weighting, sep = "__")
    metrics[[key]] <- evaluate(engine, weighting, threshold, test_probability)
  }
  status[[engine]] <- data.frame(
    model = engine, status = "completed",
    note = "Weighted and unweighted fits completed"
  )
}

model_comparison <- bind_rows(metrics)
model_status <- bind_rows(status)
write.csv(model_comparison, "results/model_comparison.csv", row.names = FALSE)
write.csv(model_status, "results/model_status.csv", row.names = FALSE)

# The Shiny demonstration uses the weighted logistic model and its OOF cutoff.
app_threshold <- model_comparison %>%
  filter(model == "Logistic regression", training_weighting == "Weighted") %>%
  select(model, training_weighting, threshold_source, threshold)
write.csv(app_threshold, "results/selected_threshold.csv", row.names = FALSE)

performance_plot <- model_comparison %>%
  mutate(label = paste(model, training_weighting, sep = " - ")) %>%
  ggplot(aes(x = auc_weighted, y = reorder(label, auc_weighted), color = training_weighting)) +
  geom_point(size = 3) +
  geom_vline(xintercept = 0.5, linetype = 2, color = "grey60") +
  scale_color_manual(values = c(Weighted = "#0B6E75", Unweighted = "#D95F02")) +
  labs(
    title = "Weighted test-set discrimination",
    subtitle = "Same complete-case cohort and train/test split for every model",
    x = "Survey-weighted ROC AUC", y = NULL, color = "Training"
  ) +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave("figures/model_auc.png", performance_plot, width = 8, height = 4.8, dpi = 300)

subgroup_plot <- subgroup_prevalence %>%
  ggplot(aes(x = estimate, y = reorder(group, estimate))) +
  geom_errorbar(
    aes(xmin = pmax(0, ci_low), xmax = pmin(1, ci_high)),
    width = 0.18, orientation = "y"
  ) +
  geom_point(size = 2.5, color = "#0B6E75") +
  facet_wrap(
    ~variable, scales = "free_y", ncol = 1,
    labeller = as_labeller(c(race_ethnicity = "Race/ethnicity", sex = "Sex"))
  ) +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(
    title = "Survey-weighted prevalence by demographic group",
    subtitle = "Points are estimates; bars are design-based 95% confidence intervals",
    x = "Estimated prevalence", y = NULL
  ) +
  theme_minimal(base_size = 12)
ggsave("figures/subgroup_prevalence.png", subgroup_plot, width = 8, height = 7, dpi = 300)

message("Modeling complete. See results/ and figures/.")
