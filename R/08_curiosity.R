# 08_curiosity.R
# The five Curiosity questions, one clearly marked block each, in report order:
#   C8  the silhouette trap (does k-means find groups in data that has none?)
#   C7  simple against complex (logistic regression against a forest and boosting)
#   C2  targeting is not proof (do campaigns work, or were they sent to loyal people?)
#   C13 the wasted dollar (how much of a naive plan goes to people who return anyway)
#   C16 the optimizer trap (what happens if an optimizer picks the budget)
#
# Reads:  output/customers_scored.rds, output/scaled_features.rds,
#         output/pca_results.rds, output/pca_features.rds, output/validation_setup.rds,
#         output/logistic_results.rds, output/budget_results.rds, output/segments.rds,
#         data/clean/campaigns.rds, data/clean/campaign_descriptions.rds, R/settings.R
# Saves:  output/curiosity_silhouette.rds, curiosity_models.rds, curiosity_campaigns.rds,
#         curiosity_wasted.rds, curiosity_optimizer.rds
# Run from the Project3 folder:  Rscript R/08_curiosity.R

library(dplyr)
library(tidyr)
library(cluster)
library(yardstick)
library(ranger)
library(xgboost)

source("R/settings.R")

# Settings ---------------------------------------------------------------------

seed <- 167                      # the one seed used for every random step
k_values <- 2:7                  # every k scored in C8, the same as section 5
number_of_starts <- 25           # random starts for each k-means fit
max_iterations <- 50             # most steps one k-means fit may take
null_shuffle_seeds <- 1001:1020  # 20 shuffles of the PC scores, for the C8 band
chosen_k <- 4                    # the k the report chose, checked in C8
months_in_year <- 12             # for turning nine months of spend into a year
months_in_feature_period <- 9

forest_trees <- 500              # C7: trees in the random forest
boost_rounds <- 200              # C7: boosting rounds
boost_depth <- 3                 # C7: depth of each boosted tree
boost_learning_rate <- 0.05      # C7: learning rate
bootstrap_resamples <- 2000      # C7: resamples for the test AUC interval
interval_level <- 0.95           # width of every interval
top_share <- 0.10                # C7: the riskiest share of households to look at

feature_cutoff_date <- as.Date("2017-10-01")  # C2: campaigns must start before this
decile_count <- 10                            # C2: spend groups

sure_returner_cutoff <- 0.02     # C13: p_lapse under this means 98% likely to return
full_program_cost <- 8           # C13 and C16: dollars per customer for a full program
chunk_size <- 10000              # C16: dollars handed out in each step
flat_growth <- 0.03              # C16: flat run, a full program lifts margin by 3%
gap_closed <- 0.05               # C16: room-to-grow run, share of the spend gap closed

# Read the inputs --------------------------------------------------------------

customers_scored <- readRDS("output/customers_scored.rds")
scaled_features <- readRDS("output/scaled_features.rds")
pca_results <- readRDS("output/pca_results.rds")
pca_features <- readRDS("output/pca_features.rds")
validation_setup <- readRDS("output/validation_setup.rds")
logistic_results <- readRDS("output/logistic_results.rds")
budget_results <- readRDS("output/budget_results.rds")
segments <- readRDS("output/segments.rds")

kept_components <- paste0("PC", seq_len(pca_results$n_components))
segment_order <- segments$segment_order

# Functions used more than once ------------------------------------------------

# AUC from scores, with lapsed as the event. Takes a score (higher means more likely
# to lapse) and a logical vector that is TRUE for lapsed households.
auc_of <- function(score, is_lapsed) {
  lapse_count <- sum(is_lapsed)
  return_count <- sum(!is_lapsed)
  (sum(rank(score)[is_lapsed]) - lapse_count * (lapse_count + 1) / 2) /
    (lapse_count * return_count)
}

# Fit k-means on a matrix of scores. Takes the scores, k, and a seed. The default
# algorithm sometimes warns that its quick-transfer stage ran long. The fit is fine,
# so that one warning is muted and every other warning still shows.
fit_kmeans <- function(scores, k, fit_seed) {
  set.seed(fit_seed)
  withCallingHandlers(
    kmeans(scores, centers = k, nstart = number_of_starts, iter.max = max_iterations),
    warning = function(warning_message) {
      if (grepl("Quick-TRANSfer", conditionMessage(warning_message))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# Average silhouette and within-cluster spread for every k on one set of scores.
# Takes a matrix of scores. Gives one row per k.
score_every_k <- function(scores, fit_seed) {
  score_distances <- dist(scores)
  rows <- lapply(k_values, function(k) {
    fit <- fit_kmeans(scores, k, fit_seed)
    tibble(
      k = k,
      silhouette = mean(silhouette(fit$cluster, score_distances)[, "sil_width"]),
      within_ss = fit$tot.withinss
    )
  })
  bind_rows(rows)
}

# ==============================================================================
# C8. The silhouette trap
# ==============================================================================

pc_scores <- as.matrix(select(pca_results$scores, all_of(kept_components)))

# A null version of the scores: every column is shuffled on its own. Each component
# keeps its exact spread, but any real grouping between components is gone.
shuffle_columns <- function(scores, shuffle_seed) {
  set.seed(shuffle_seed)
  apply(scores, 2, sample)
}

real_scores <- score_every_k(pc_scores, seed) |> mutate(data = "Real")
null_scores <- score_every_k(shuffle_columns(pc_scores, seed), seed) |>
  mutate(data = "Shuffled")

# Twenty more shuffles, so the null can be drawn as a band.
band_rows <- lapply(null_shuffle_seeds, function(shuffle_seed) {
  score_every_k(shuffle_columns(pc_scores, shuffle_seed), seed) |>
    mutate(shuffle_seed = shuffle_seed)
})
null_band <- bind_rows(band_rows) |>
  group_by(k) |>
  summarise(
    silhouette_low = min(silhouette), silhouette_high = max(silhouette),
    within_ss_low = min(within_ss), within_ss_high = max(within_ss)
  )

silhouette_check <- bind_rows(real_scores, null_scores)

cat("C8. Real and shuffled scores:\n")
print(silhouette_check |> arrange(k, data), n = 20)
cat("Band over", length(null_shuffle_seeds), "shuffles:\n")
print(null_band)

# Checkpoint (C8): the real data beats the shuffled data at the chosen k.
stopifnot(
  real_scores$silhouette[real_scores$k == chosen_k] >
    null_scores$silhouette[null_scores$k == chosen_k]
)

curiosity_silhouette <- list(scores = silhouette_check, null_band = null_band)
saveRDS(curiosity_silhouette, "output/curiosity_silhouette.rds")

# ==============================================================================
# C7. Simple against complex
# ==============================================================================

# The same modeling table, split, and folds as the main logistic regression (D11).
model_data <- customers_scored |>
  select(household_id, outcome, recency_days = recency) |>
  bind_cols(as_tibble(scaled_features))

train <- filter(model_data, household_id %in% validation_setup$train_ids)
test <- filter(model_data, household_id %in% validation_setup$test_ids)
cv_assessment_ids <- validation_setup$cv_assessment_ids
oof_assessment_ids <- validation_setup$oof_assessment_ids

# Checkpoints (C7): the split matches the main one, and every fold is inside train.
stopifnot(nrow(train) == logistic_results$train_households)
stopifnot(nrow(test) == logistic_results$test_households)
stopifnot(all(unlist(cv_assessment_ids) %in% train$household_id))
stopifnot(sort(unlist(oof_assessment_ids)) == sort(model_data$household_id))

m1_formula <- reformulate(c("recency", "frequency", "monetary"), response = "outcome")
m2_formula <- reformulate(pca_features, response = "outcome")

# Fit one contender on one table and score another. Takes the contender name, a
# training table, and a table to score. Gives each household's chance of lapsing.
# The recency rule has no model: its score is days since the last trip.
score_contender <- function(contender, training, scoring) {
  if (contender == "Recency rule") {
    return(scoring$recency_days)
  }
  if (contender %in% c("Logistic RFM", "Logistic, all 12")) {
    formula <- if (contender == "Logistic RFM") m1_formula else m2_formula
    fit <- glm(formula, data = training, family = binomial)
    return(1 - predict(fit, newdata = scoring, type = "response"))
  }
  if (contender == "Random forest") {
    fit <- ranger(
      outcome ~ ., data = training[c("outcome", pca_features)],
      num.trees = forest_trees, probability = TRUE, seed = seed
    )
    return(predict(fit, data = scoring[pca_features])$predictions[, "lapsed"])
  }
  fit <- xgb.train(
    params = list(objective = "binary:logistic", max_depth = boost_depth,
                  eta = boost_learning_rate, nthread = 1, seed = seed),
    data = xgb.DMatrix(as.matrix(training[pca_features]),
                       label = as.numeric(training$outcome == "lapsed")),
    nrounds = boost_rounds, verbose = 0
  )
  predict(fit, as.matrix(scoring[pca_features]))
}

contenders <- c("Recency rule", "Logistic RFM", "Logistic, all 12", "Random forest",
                "Gradient boosting")

# Cross-validated AUC: the same 50 folds inside the training set for every contender.
set.seed(seed)
cv_rows <- list()
for (contender in contenders) {
  for (fold_number in seq_along(cv_assessment_ids)) {
    held_out <- train$household_id %in% cv_assessment_ids[[fold_number]]
    score <- score_contender(contender, train[!held_out, ], train[held_out, ])
    cv_rows[[length(cv_rows) + 1]] <- tibble(
      contender = contender,
      fold = fold_number,
      auc = auc_of(score, train$outcome[held_out] == "lapsed")
    )
  }
}
cv_auc <- bind_rows(cv_rows)

# Test AUC and Brier score, fit once on the whole training set.
test_scores <- lapply(contenders, \(contender) score_contender(contender, train, test))
names(test_scores) <- contenders
test_is_lapsed <- test$outcome == "lapsed"

# A bootstrap interval on the test AUC from 2,000 resamples of the test households.
set.seed(seed)
resample_rows <- replicate(bootstrap_resamples, sample(nrow(test), replace = TRUE),
                           simplify = FALSE)
tail_share <- (1 - interval_level) / 2

test_rows <- lapply(contenders, function(contender) {
  score <- test_scores[[contender]]
  resampled <- vapply(resample_rows, \(rows) {
    auc_of(score[rows], test_is_lapsed[rows])
  }, numeric(1))
  tibble(
    contender = contender,
    test_auc = auc_of(score, test_is_lapsed),
    test_low = unname(quantile(resampled, tail_share)),
    test_high = unname(quantile(resampled, 1 - tail_share)),
    brier = if (contender == "Recency rule") NA_real_ else mean((score - test_is_lapsed)^2)
  )
})
test_summary <- bind_rows(test_rows)

# Checkpoint (C7): the logistic RFM test AUC matches the main analysis exactly.
main_m1_auc <- logistic_results$model_comparison$test_auc[
  logistic_results$model_comparison$model == "M1"]
stopifnot(abs(test_summary$test_auc[test_summary$contender == "Logistic RFM"] -
                main_m1_auc) < 1e-6)

# Out-of-fold scores for every household, with the same 10 folds as the budget. These
# give the "lapses caught in the riskiest 10%" number and the calibration.
oof_rows <- list()
for (contender in contenders) {
  oof_score <- rep(NA_real_, nrow(model_data))
  for (fold_ids in oof_assessment_ids) {
    held_out <- model_data$household_id %in% fold_ids
    oof_score[held_out] <- score_contender(contender, model_data[!held_out, ],
                                           model_data[held_out, ])
  }
  oof_rows[[contender]] <- tibble(
    contender = contender, household_id = model_data$household_id,
    outcome = model_data$outcome, score = oof_score
  )
}
oof_scores <- bind_rows(oof_rows)

top_count <- floor(top_share * nrow(model_data))
top_capture <- oof_scores |>
  group_by(contender) |>
  arrange(desc(score), .by_group = TRUE) |>
  summarise(
    households_checked = top_count,
    lapses_caught = sum(outcome[seq_len(top_count)] == "lapsed"),
    oof_auc = auc_of(score, outcome == "lapsed")
  )

# Calibration by decile for the models that give probabilities.
calibration <- oof_scores |>
  filter(contender != "Recency rule") |>
  group_by(contender) |>
  mutate(decile = ntile(score, 10)) |>
  group_by(contender, decile) |>
  summarise(
    households = n(), mean_predicted = mean(score),
    observed_lapse_rate = mean(outcome == "lapsed"), .groups = "drop"
  )

cv_summary <- cv_auc |>
  group_by(contender) |>
  summarise(cv_auc = mean(auc), cv_se = sd(auc) / sqrt(n()))

models_table <- cv_summary |>
  left_join(test_summary, by = "contender") |>
  left_join(top_capture, by = "contender") |>
  mutate(contender = factor(contender, levels = contenders)) |>
  arrange(contender)

cat("\nC7. Contenders:\n")
print(models_table, width = 200)
print(calibration |> filter(decile %in% c(1, 10)), n = 20)

curiosity_models <- list(
  table = models_table, cv_auc = cv_auc, calibration = calibration,
  top_count = top_count, total_lapses = sum(model_data$outcome == "lapsed")
)
saveRDS(curiosity_models, "output/curiosity_models.rds")

# ==============================================================================
# C2. Targeting is not proof
# ==============================================================================

campaigns <- readRDS("data/clean/campaigns.rds")
campaign_descriptions <- readRDS("data/clean/campaign_descriptions.rds")

# Households that got at least one campaign that started before the holdout.
early_campaigns <- campaign_descriptions |>
  filter(start_date < feature_cutoff_date) |>
  select(campaign_id)
targeted_households <- campaigns |>
  semi_join(early_campaigns, by = "campaign_id") |>
  distinct(household_id) |>
  mutate(household_id = as.character(household_id))

campaign_data <- customers_scored |>
  transmute(
    household_id, monetary, retained,
    got_campaign = household_id %in% targeted_households$household_id
  ) |>
  mutate(spend_decile = ntile(monetary, decile_count))

overall_comparison <- campaign_data |>
  group_by(got_campaign) |>
  summarise(households = n(), return_rate = mean(retained),
            median_spend = median(monetary))

# The comparison inside each spend decile, so heavy shoppers meet other heavy shoppers.
decile_comparison <- campaign_data |>
  group_by(spend_decile, got_campaign) |>
  summarise(households = n(), return_rate = mean(retained), .groups = "drop") |>
  pivot_wider(names_from = got_campaign, values_from = c(households, return_rate)) |>
  rename(
    households_none = households_FALSE, households_campaign = households_TRUE,
    rate_none = return_rate_FALSE, rate_campaign = return_rate_TRUE
  ) |>
  mutate(gap = rate_campaign - rate_none)

overall_gap <- overall_comparison$return_rate[overall_comparison$got_campaign] -
  overall_comparison$return_rate[!overall_comparison$got_campaign]
within_decile_gap <- mean(decile_comparison$gap, na.rm = TRUE)

cat("\nC2. Overall comparison:\n")
print(overall_comparison)
cat("Overall gap:", round(overall_gap, 4), " mean gap within deciles:",
    round(within_decile_gap, 4), "\n")
print(decile_comparison)

# Checkpoint (C2): the gap shrinks a lot once spending is held about equal.
stopifnot(abs(within_decile_gap) < abs(overall_gap))

curiosity_campaigns <- list(
  overall = overall_comparison, deciles = decile_comparison,
  overall_gap = overall_gap, within_decile_gap = within_decile_gap
)
saveRDS(curiosity_campaigns, "output/curiosity_campaigns.rds")

# ==============================================================================
# C13. The wasted dollar
# ==============================================================================

# Both plans were built in the budget script, one dollar figure per customer in each
# household's group. Here each plan's dollars are turned into expected margin saved.
# A household's chance of lapsing times its yearly margin times the save rate is the
# most a program could recover from it. Spending part of the full program cost
# recovers that share of it.
wasted_households <- budget_results$household_money |>
  mutate(
    ceiling = save_rate * p_lapse * annual_margin,
    my_recovered = pmin(my_per_customer / full_program_cost, 1) * ceiling,
    naive_recovered = pmin(naive_per_customer / full_program_cost, 1) * ceiling
  )

wasted_summary <- tibble(
  plan = c("Naive plan", "My plan"),
  recovered_margin = scale_factor * c(sum(wasted_households$naive_recovered),
                                      sum(wasted_households$my_recovered)),
  sure_returner_dollars = c(
    sum(budget_results$plan_split$dollars[
      startsWith(budget_results$plan_split$plan, "Naive") &
        budget_results$plan_split$group == "Sure returners"]),
    sum(budget_results$plan_split$dollars[
      startsWith(budget_results$plan_split$plan, "My") &
        budget_results$plan_split$group == "Sure returners"])
  ),
  flagged_dollars = c(
    sum(budget_results$plan_split$dollars[
      startsWith(budget_results$plan_split$plan, "Naive") &
        budget_results$plan_split$group == "Flagged at risk"]),
    sum(budget_results$plan_split$dollars[
      startsWith(budget_results$plan_split$plan, "My") &
        budget_results$plan_split$group == "Flagged at risk"])
  )
) |>
  mutate(recovered_per_dollar = recovered_margin / (total_budget - test_reserve))

# Checkpoint (C13): both plans total the money that is split.
plan_totals <- budget_results$plan_split |>
  group_by(plan) |>
  summarise(dollars = sum(dollars))
stopifnot(all(abs(plan_totals$dollars - (total_budget - test_reserve)) < 1))

cat("\nC13. The two plans:\n")
print(wasted_summary)

curiosity_wasted <- list(summary = wasted_summary, plan_split = budget_results$plan_split,
                         sure_returner_cutoff = sure_returner_cutoff)
saveRDS(curiosity_wasted, "output/curiosity_wasted.rds")

# ==============================================================================
# C16. The optimizer trap
# ==============================================================================

# Hand out the money in $10,000 chunks. Each chunk goes to the segment whose expected
# gain rises the most from it. A segment's gain has diminishing returns: it reaches
# about 63% of its ceiling at the full program cost per customer.
segment_inputs <- customers_scored |>
  left_join(select(budget_results$household_money, household_id, annual_margin),
            by = "household_id") |>
  mutate(annual_value = monetary * months_in_year / months_in_feature_period)

heavy_loyal_target <- median(
  segment_inputs$annual_value[segment_inputs$segment == "Heavy loyal"]
)

segment_table <- segment_inputs |>
  group_by(segment) |>
  summarise(
    customers = n() * scale_factor,
    value_at_risk = sum(p_lapse * annual_margin) * scale_factor,
    segment_margin = sum(annual_margin) * scale_factor,
    gap_margin = sum(pmax(0, heavy_loyal_target - annual_value) * margin * (1 - p_lapse)) *
      scale_factor
  ) |>
  arrange(factor(segment, levels = segment_order)) |>
  mutate(
    ceiling_flat = save_rate * value_at_risk + flat_growth * segment_margin,
    ceiling_room = save_rate * value_at_risk + gap_closed * gap_margin
  )

# Give the budget out one chunk at a time. Takes the ceilings, one per segment.
hand_out_budget <- function(ceilings) {
  spendable <- total_budget - test_reserve
  given <- rep(0, nrow(segment_table))
  scale_of_return <- segment_table$customers * full_program_cost
  for (chunk in seq_len(spendable / chunk_size)) {
    # How much would each segment gain from one more chunk?
    gain <- ceilings * (exp(-given / scale_of_return) -
                          exp(-(given + chunk_size) / scale_of_return))
    best_segment <- which.max(gain)
    given[best_segment] <- given[best_segment] + chunk_size
  }
  given
}

flat_run <- hand_out_budget(segment_table$ceiling_flat)
room_run <- hand_out_budget(segment_table$ceiling_room)
my_plan <- budget_results$segment_value_at_risk$allocation[
  match(segment_table$segment, budget_results$segment_value_at_risk$segment)]

optimizer_runs <- bind_rows(
  tibble(plan = "My value-at-risk plan", segment = segment_table$segment,
         dollars = my_plan),
  tibble(plan = "Optimizer, flat growth", segment = segment_table$segment,
         dollars = flat_run),
  tibble(plan = "Optimizer, room to grow", segment = segment_table$segment,
         dollars = room_run)
) |>
  group_by(plan) |>
  mutate(share = dollars / sum(dollars)) |>
  ungroup()

# Checkpoint (C16): each run totals the money that is split.
run_totals <- optimizer_runs |> group_by(plan) |> summarise(dollars = sum(dollars))
stopifnot(all(abs(run_totals$dollars - (total_budget - test_reserve)) < 1))

cat("\nC16. Shares of the money, by plan and segment:\n")
print(optimizer_runs |> select(plan, segment, share) |>
        pivot_wider(names_from = plan, values_from = share))

curiosity_optimizer <- list(runs = optimizer_runs, segment_table = segment_table,
                            heavy_loyal_target = heavy_loyal_target)
saveRDS(curiosity_optimizer, "output/curiosity_optimizer.rds")
