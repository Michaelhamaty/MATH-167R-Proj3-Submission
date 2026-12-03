# 05_logistic.R
# Fits five logistic regressions (D14), compares them with repeated cross-validation
# on the training set, picks the simplest one that is as good as the best, and checks
# it once on the held-out test set (D11). Also makes an out-of-fold lapse probability
# for every household, and sets the probability cutoff by cost (D13).
#
# The model predicts returning (D12), but every table treats LAPSED as the positive
# class, because that is the outcome the marketing team cares about.
#
# Reads:  output/customers.rds, output/scaled_features.rds, output/pca_results.rds,
#         output/clusters.rds, R/settings.R
# Saves:  output/logistic_results.rds, output/predictions.rds,
#         output/validation_setup.rds
# Run from the Project3 folder:  Rscript R/05_logistic.R

library(dplyr)
library(tidyr)
library(rsample)
library(yardstick)
library(car)

source("R/settings.R")

# Settings ---------------------------------------------------------------------

split_seed <- 167              # seed for the split, the folds, and the bootstrap
train_share <- 0.75            # share of households that go into training
cv_folds_per_repeat <- 10      # 10-fold cross-validation
cv_repeats <- 5                # repeated 5 times, so 50 AUC values per model
bootstrap_resamples <- 2000    # resamples for every test-set interval
oof_folds <- 10                # folds for the out-of-fold predictions
interval_level <- 0.95         # width of every interval
months_in_year <- 12           # for turning nine months of spend into a year
months_in_feature_period <- 9
cutoff_grid <- seq(0.005, 0.60, by = 0.005)   # cutoffs scanned for the cutoff chart
table_cutoffs <- c(0.02, 0.10, 0.20, 0.50)   # fixed cutoffs shown next to the cost cutoff
naive_cutoff <- 0.50           # only shown to explain why it is wrong here

# Read the inputs --------------------------------------------------------------

customers <- readRDS("output/customers.rds")
scaled_features <- readRDS("output/scaled_features.rds")
pca_results <- readRDS("output/pca_results.rds")
clusters <- readRDS("output/clusters.rds")
pca_features <- readRDS("output/pca_features.rds")

# Functions used more than once ------------------------------------------------

# Fit one logistic regression. Takes a table and a formula, gives back a glm.
# glm models the second level of the outcome, which is "returned".
fit_logistic <- function(table, formula) {
  glm(formula, data = table, family = binomial)
}

# Predict the chance of lapsing. Takes a fitted model and a table of households,
# gives back one probability per household. p_lapse is 1 - p_return (D12).
predict_p_lapse <- function(model, table) {
  1 - predict(model, newdata = table, type = "response")
}

# AUC with lapsed as the event. Takes a table with outcome and p_lapse columns.
lapse_auc <- function(table) {
  roc_auc(table, truth = outcome, p_lapse, event_level = "first")$.estimate
}

# Brier score: the average squared gap between the probability and what happened.
lapse_brier <- function(table) {
  brier_class(table, truth = outcome, p_lapse, event_level = "first")$.estimate
}

# Metrics when everyone at or above a cutoff is flagged as likely to lapse.
# Takes lapse probabilities, the outcome factor, and one cutoff. Gives back one row.
metrics_at_cutoff <- function(p_lapse, outcome, cutoff) {
  is_flagged <- p_lapse >= cutoff
  is_lapsed <- outcome == "lapsed"
  tibble(
    cutoff = cutoff,
    flagged = sum(is_flagged),
    lapses_caught = sum(is_flagged & is_lapsed),
    recall = sum(is_flagged & is_lapsed) / sum(is_lapsed),
    specificity = sum(!is_flagged & !is_lapsed) / sum(!is_lapsed),
    precision = ifelse(sum(is_flagged) == 0, NA,
                       sum(is_flagged & is_lapsed) / sum(is_flagged))
  )
}

# The middle 95% of a set of bootstrap values. Gives back a named pair.
interval_of <- function(values) {
  tail_share <- (1 - interval_level) / 2
  quantile(values, c(tail_share, 1 - tail_share), na.rm = TRUE) |>
    setNames(c("low", "high"))
}

# Build the modeling table -----------------------------------------------------

# The features are the logged and standardized ones from D7. The outcome is a factor
# with lapsed first, so yardstick treats lapsed as the event (D12).
model_data <- customers |>
  select(household_id, outcome, retained) |>
  bind_cols(as_tibble(scaled_features)) |>
  left_join(select(pca_results$scores, household_id, starts_with("PC")),
            by = "household_id") |>
  left_join(clusters, by = "household_id") |>
  mutate(cluster = factor(cluster))

kept_components <- paste0("PC", seq_len(pca_results$n_components))

# The five models (D14) --------------------------------------------------------

model_formulas <- list(
  M0 = reformulate("recency", response = "outcome"),
  M1 = reformulate(c("recency", "frequency", "monetary"), response = "outcome"),
  M2 = reformulate(pca_features, response = "outcome"),
  M3 = reformulate(kept_components, response = "outcome"),
  M4 = reformulate(c(pca_features, "cluster"), response = "outcome")
)

model_labels <- c(
  M0 = "M0 recency only",
  M1 = "M1 recency, frequency, monetary",
  M2 = "M2 all 12 features",
  M3 = "M3 the 5 PCA scores",
  M4 = "M4 all 12 plus cluster"
)

# D11: one stratified train and test split -------------------------------------

# rsample pools a rare class (under 10% of the rows) into other groups, which would
# switch the stratification off here, so pool = 0 turns the pooling off. rsample warns
# that this is risky for tiny groups. Lapsed is 140 households, which is enough, and
# the checks below confirm the test set holds its share of lapses.
set.seed(split_seed)
split <- suppressWarnings(
  initial_split(model_data, prop = train_share, strata = outcome, pool = 0)
)
train <- training(split)
test <- testing(split)

# Checkpoint (D11).
stopifnot(between(sum(test$outcome == "lapsed"), 34, 36))
stopifnot(nrow(test) + nrow(train) == 2443)

cat("Training households:", nrow(train), " lapsed:", sum(train$outcome == "lapsed"), "\n")
cat("Test households:", nrow(test), " lapsed:", sum(test$outcome == "lapsed"), "\n")

# Repeated cross-validation on the training set --------------------------------

set.seed(split_seed)
cv_folds <- suppressWarnings(
  vfold_cv(train, v = cv_folds_per_repeat, repeats = cv_repeats,
           strata = outcome, pool = 0)
)

# For every model and every one of the 50 folds: fit on nine tenths of the training
# set and score the other tenth. This is the comparison the pick is based on.
cv_auc_rows <- list()
for (model_name in names(model_formulas)) {
  for (fold_number in seq_len(nrow(cv_folds))) {
    fold_split <- cv_folds$splits[[fold_number]]
    fold_fit <- fit_logistic(analysis(fold_split), model_formulas[[model_name]])
    fold_scores <- assessment(fold_split) |>
      mutate(p_lapse = predict_p_lapse(fold_fit, assessment(fold_split)))
    cv_auc_rows[[length(cv_auc_rows) + 1]] <- tibble(
      model = model_name,
      fold = fold_number,
      auc = lapse_auc(fold_scores)
    )
  }
}
cv_auc <- bind_rows(cv_auc_rows)

cv_summary <- cv_auc |>
  group_by(model) |>
  summarise(
    cv_auc = mean(auc),
    cv_sd = sd(auc),
    cv_se = sd(auc) / sqrt(n())
  )

# The one-standard-error pick (D14) --------------------------------------------

# Fit every model once on the whole training set. This gives the coefficient counts,
# the AIC, and the test predictions.
train_fits <- lapply(model_formulas, fit_logistic, table = train)
coefficient_counts <- sapply(train_fits, \(fit) length(coef(fit)))
aic_values <- sapply(train_fits, AIC)

# Take the best mean CV AUC, subtract its standard error, and choose the model with
# the fewest coefficients at or above that line.
best_model <- cv_summary$model[which.max(cv_summary$cv_auc)]
one_se_line <- max(cv_summary$cv_auc) - cv_summary$cv_se[cv_summary$model == best_model]
models_above_line <- cv_summary$model[cv_summary$cv_auc >= one_se_line]
chosen_model <- models_above_line[which.min(coefficient_counts[models_above_line])]

cat("\nMean CV AUC by model:\n")
print(cv_summary)
cat("Best model by CV AUC:", best_model, " one-SE line:", round(one_se_line, 4), "\n")
cat("Models at or above the line:", models_above_line, "\n")
cat("Chosen model:", chosen_model, "with", coefficient_counts[[chosen_model]],
    "coefficients\n")

# Checkpoint (D14).
stopifnot(chosen_model %in% names(model_formulas))

# The multicollinearity check (D14, spec 6.3) ----------------------------------

# VIF says how much a coefficient's uncertainty grows because its predictor overlaps
# with the other predictors. Above 10 is a lot. The PCA scores should sit at 1.
vif_m1 <- vif(train_fits$M1)
vif_m2 <- vif(train_fits$M2)
vif_m3 <- vif(train_fits$M3)
vif_m4 <- vif(train_fits$M4)

vif_table <- bind_rows(
  tibble(model = "M2", term = names(vif_m2), vif = as.numeric(vif_m2)),
  tibble(model = "M1", term = names(vif_m1), vif = as.numeric(vif_m1)),
  tibble(model = "M3", term = names(vif_m3), vif = as.numeric(vif_m3))
)

# Checkpoint (D14).
stopifnot(max(vif_m2) > 10)

cat("\nVIF in M2, largest first:\n")
print(sort(round(vif_m2, 1), decreasing = TRUE))
cat("VIF in M3 (PCA scores):", round(vif_m3, 2), "\n")
cat("Coefficient on frequency in M2:",
    round(coef(train_fits$M2)[["frequency"]], 3), "(a negative sign means more trips")
cat(" predicts a lower chance of returning, which is the symptom to look for)\n")

# Test-set results, looked at once (D11) ---------------------------------------

test_predictions <- list()
for (model_name in names(model_formulas)) {
  test_predictions[[model_name]] <- tibble(
    household_id = test$household_id,
    model = model_name,
    outcome = test$outcome,
    p_lapse = predict_p_lapse(train_fits[[model_name]], test)
  )
}
test_predictions <- bind_rows(test_predictions)

# Bootstrap intervals: the same 2,000 resamples of the test households for every
# model, so differences between models are compared on equal terms.
set.seed(split_seed)
bootstrap_rows <- replicate(
  bootstrap_resamples,
  sample(nrow(test), replace = TRUE),
  simplify = FALSE
)

test_rows <- list()
bootstrap_auc <- list()
for (model_name in names(model_formulas)) {
  model_test <- filter(test_predictions, model == model_name)
  resampled_auc <- numeric(bootstrap_resamples)
  resampled_brier <- numeric(bootstrap_resamples)
  for (b in seq_len(bootstrap_resamples)) {
    resampled_test <- model_test[bootstrap_rows[[b]], ]
    resampled_auc[b] <- lapse_auc(resampled_test)
    resampled_brier[b] <- lapse_brier(resampled_test)
  }
  bootstrap_auc[[model_name]] <- resampled_auc
  test_rows[[model_name]] <- tibble(
    model = model_name,
    test_auc = lapse_auc(model_test),
    test_auc_low = interval_of(resampled_auc)[["low"]],
    test_auc_high = interval_of(resampled_auc)[["high"]],
    test_brier = lapse_brier(model_test),
    test_brier_low = interval_of(resampled_brier)[["low"]],
    test_brier_high = interval_of(resampled_brier)[["high"]]
  )
}
test_summary <- bind_rows(test_rows)

# The ROC curves on the test set, for the chart.
roc_curves <- test_predictions |>
  group_by(model) |>
  roc_curve(truth = outcome, p_lapse, event_level = "first") |>
  ungroup()

# Out-of-fold predictions for every household (D11) ----------------------------

# Each household is scored by a model that never saw it. These predictions, and only
# these, feed the segments, the cutoff, and the budget.
set.seed(split_seed)
oof_split <- suppressWarnings(
  vfold_cv(model_data, v = oof_folds, strata = outcome, pool = 0)
)

oof_rows <- list()
for (model_name in names(model_formulas)) {
  for (fold_number in seq_len(nrow(oof_split))) {
    fold_split <- oof_split$splits[[fold_number]]
    fold_fit <- fit_logistic(analysis(fold_split), model_formulas[[model_name]])
    held_out <- assessment(fold_split)
    oof_rows[[length(oof_rows) + 1]] <- tibble(
      household_id = held_out$household_id,
      model = model_name,
      outcome = held_out$outcome,
      p_lapse = predict_p_lapse(fold_fit, held_out)
    )
  }
}
oof_predictions <- bind_rows(oof_rows)

oof_auc <- oof_predictions |>
  group_by(model) |>
  summarise(oof_auc = lapse_auc(pick(outcome, p_lapse)))

# The chosen model's predictions, one row per household, in customer order.
predictions <- oof_predictions |>
  filter(model == chosen_model) |>
  select(household_id, p_lapse) |>
  mutate(p_return = 1 - p_lapse)

predictions <- customers |>
  select(household_id, outcome) |>
  left_join(predictions, by = "household_id")

# Checkpoints (D11, D12).
stopifnot(!anyNA(predictions$p_lapse))
stopifnot(nrow(predictions) == 2443)
stopifnot(levels(customers$outcome)[1] == "lapsed")
stopifnot(all(abs(predictions$p_lapse + predictions$p_return - 1) < 1e-12))

cat("\nOut-of-fold AUC by model:\n")
print(oof_auc)

# The model comparison table (D14) ---------------------------------------------

model_comparison <- cv_summary |>
  left_join(test_summary, by = "model") |>
  left_join(oof_auc, by = "model") |>
  mutate(
    label = model_labels[model],
    coefficients = coefficient_counts[model],
    aic = aic_values[model],
    chosen = model == chosen_model
  ) |>
  select(model, label, coefficients, cv_auc, cv_se, test_auc, test_auc_low,
         test_auc_high, test_brier, aic, oof_auc, chosen)

cat("\nThe model comparison table:\n")
print(model_comparison, width = 200)

# D13: the cost-based cutoff ---------------------------------------------------

# A contact pays for itself when the chance of a lapse times what a saved household
# is worth is at least the cost of the contact.
median_annual_value <- median(customers$monetary * months_in_year /
                                months_in_feature_period)
missed_lapse_cost <- save_rate * margin * median_annual_value
cost_cutoff <- contact_cost / (contact_cost + missed_lapse_cost)

# Checkpoint (D13).
stopifnot(between(cost_cutoff, 0.03, 0.08))

cat("\nMedian annual value:", round(median_annual_value, 2), "\n")
cat("Missed lapse cost:", round(missed_lapse_cost, 2), "\n")
cat("Cost-based cutoff:", round(cost_cutoff, 4), "\n")

# Youden's J: the cutoff that maximizes recall + specificity - 1, on the
# out-of-fold predictions.
chosen_oof <- filter(oof_predictions, model == chosen_model)

youden_scan <- list()
for (cutoff in cutoff_grid) {
  youden_scan[[length(youden_scan) + 1]] <- metrics_at_cutoff(
    chosen_oof$p_lapse, chosen_oof$outcome, cutoff
  )
}
cutoff_curve <- bind_rows(youden_scan) |>
  mutate(youden_j = recall + specificity - 1)

youden_cutoff <- cutoff_curve$cutoff[which.max(cutoff_curve$youden_j)]

cat("Youden cutoff:", youden_cutoff, "\n")

# The cutoff table: the cost cutoff, Youden, and the cutoffs from D13 ----------

cutoffs_to_show <- tibble(
  cutoff = c(table_cutoffs, cost_cutoff, youden_cutoff),
  kind = c(rep("fixed", length(table_cutoffs)), "cost", "youden")
) |>
  distinct(cutoff, .keep_all = TRUE) |>
  arrange(cutoff)

cutoff_table_rows <- list()
for (model_name in c(chosen_model, "M2")) {
  model_oof <- filter(oof_predictions, model == model_name)
  for (row in seq_len(nrow(cutoffs_to_show))) {
    cutoff_table_rows[[length(cutoff_table_rows) + 1]] <- metrics_at_cutoff(
      model_oof$p_lapse, model_oof$outcome, cutoffs_to_show$cutoff[row]
    ) |>
      mutate(model = model_name, kind = cutoffs_to_show$kind[row])
  }
}
cutoff_table <- bind_rows(cutoff_table_rows)

cat("\nOut-of-fold results at each cutoff, chosen model:\n")
print(filter(cutoff_table, model == chosen_model), width = 200)
cat("\nOut-of-fold results at each cutoff, M2:\n")
print(filter(cutoff_table, model == "M2"), width = 200)

# Cross-check my own recall against yardstick at the cost cutoff.
chosen_flags <- chosen_oof |>
  mutate(flag = factor(if_else(p_lapse >= cost_cutoff, "lapsed", "returned"),
                       levels = c("lapsed", "returned")))
stopifnot(abs(sens(chosen_flags, outcome, flag, event_level = "first")$.estimate -
                metrics_at_cutoff(chosen_oof$p_lapse, chosen_oof$outcome,
                                  cost_cutoff)$recall) < 1e-12)

# The confusion matrix at the cost cutoff, out-of-fold and on the test set ------

confusion_matrix <- function(p_lapse, outcome, cutoff) {
  is_flagged <- p_lapse >= cutoff
  is_lapsed <- outcome == "lapsed"
  tibble(
    truth = c("Lapsed", "Lapsed", "Returned", "Returned"),
    prediction = c("Flagged", "Not flagged", "Flagged", "Not flagged"),
    households = c(sum(is_flagged & is_lapsed), sum(!is_flagged & is_lapsed),
                   sum(is_flagged & !is_lapsed), sum(!is_flagged & !is_lapsed))
  )
}

confusion_oof <- confusion_matrix(chosen_oof$p_lapse, chosen_oof$outcome, cost_cutoff)

chosen_test <- filter(test_predictions, model == chosen_model)
confusion_test <- confusion_matrix(chosen_test$p_lapse, chosen_test$outcome, cost_cutoff)

# Bootstrap intervals on the test metrics at the cost cutoff.
test_metric_rows <- list()
for (b in seq_len(bootstrap_resamples)) {
  resampled_test <- chosen_test[bootstrap_rows[[b]], ]
  test_metric_rows[[b]] <- metrics_at_cutoff(
    resampled_test$p_lapse, resampled_test$outcome, cost_cutoff
  )
}
test_metric_draws <- bind_rows(test_metric_rows)
test_metrics_now <- metrics_at_cutoff(chosen_test$p_lapse, chosen_test$outcome, cost_cutoff)

test_metrics_at_cutoff <- tibble(
  metric = c("Recall (lapses caught)", "Specificity (returners left alone)",
             "Precision (flagged who lapsed)", "Households flagged"),
  value = c(test_metrics_now$recall, test_metrics_now$specificity,
            test_metrics_now$precision, test_metrics_now$flagged),
  low = c(interval_of(test_metric_draws$recall)[["low"]],
          interval_of(test_metric_draws$specificity)[["low"]],
          interval_of(test_metric_draws$precision)[["low"]],
          interval_of(test_metric_draws$flagged)[["low"]]),
  high = c(interval_of(test_metric_draws$recall)[["high"]],
           interval_of(test_metric_draws$specificity)[["high"]],
           interval_of(test_metric_draws$precision)[["high"]],
           interval_of(test_metric_draws$flagged)[["high"]])
)

cat("\nTest-set metrics at the cost cutoff:\n")
print(test_metrics_at_cutoff)
cat("Confusion matrix, out-of-fold:\n")
print(confusion_oof)

# Calibration of the out-of-fold predictions, by decile ------------------------

calibration <- chosen_oof |>
  mutate(decile = ntile(p_lapse, 10)) |>
  group_by(decile) |>
  summarise(
    households = n(),
    mean_predicted = mean(p_lapse),
    observed_lapse_rate = mean(outcome == "lapsed")
  )

cat("\nCalibration by decile (out-of-fold):\n")
print(calibration)

# Odds ratios for the chosen model ----------------------------------------------

# The model predicts returning, so an odds ratio above 1 means a higher chance of
# returning for one standard deviation more of that feature.
chosen_fit <- train_fits[[chosen_model]]
odds_ratios <- tibble(
  term = names(coef(chosen_fit)),
  odds_ratio = exp(coef(chosen_fit)),
  low = exp(confint.default(chosen_fit)[, 1]),
  high = exp(confint.default(chosen_fit)[, 2]),
  p_value = summary(chosen_fit)$coefficients[, "Pr(>|z|)"]
) |>
  filter(term != "(Intercept)")

cat("\nOdds ratios for", chosen_model, "\n")
print(odds_ratios)

# Save -------------------------------------------------------------------------

logistic_results <- list(
  chosen_model = chosen_model,
  best_model = best_model,
  one_se_line = one_se_line,
  model_comparison = model_comparison,
  model_formulas = lapply(model_formulas, deparse),
  cv_auc = cv_auc,
  vif_table = vif_table,
  m2_frequency_coefficient = coef(train_fits$M2)[["frequency"]],
  roc_curves = roc_curves,
  test_predictions = test_predictions,
  bootstrap_auc = bootstrap_auc,
  oof_predictions = oof_predictions,
  cost_cutoff = cost_cutoff,
  youden_cutoff = youden_cutoff,
  naive_cutoff = naive_cutoff,
  median_annual_value = median_annual_value,
  missed_lapse_cost = missed_lapse_cost,
  cutoff_curve = cutoff_curve,
  cutoff_table = cutoff_table,
  confusion_oof = confusion_oof,
  confusion_test = confusion_test,
  test_metrics_at_cutoff = test_metrics_at_cutoff,
  calibration = calibration,
  odds_ratios = odds_ratios,
  train_lapses = sum(train$outcome == "lapsed"),
  test_lapses = sum(test$outcome == "lapsed"),
  test_households = nrow(test),
  train_households = nrow(train)
)

# The splits are saved as household ids, so the Curiosity section can reuse exactly
# the same train set, test set, and folds without carrying the data around.
cv_assessment_ids <- lapply(cv_folds$splits, \(fold) assessment(fold)$household_id)
oof_assessment_ids <- lapply(oof_split$splits, \(fold) assessment(fold)$household_id)

validation_setup <- list(
  train_ids = train$household_id,
  test_ids = test$household_id,
  cv_assessment_ids = cv_assessment_ids,
  oof_assessment_ids = oof_assessment_ids
)

dir.create("output", showWarnings = FALSE)
saveRDS(logistic_results, "output/logistic_results.rds")
saveRDS(predictions, "output/predictions.rds")
saveRDS(validation_setup, "output/validation_setup.rds")
