# 06_segments.R
# Turns the k-means clusters into business segments (D10). Each household's
# out-of-fold lapse risk is laid on top of its cluster, and a cluster is split into
# a "steady" part and an "at risk" part only when both parts are big enough to
# get their own budget line. Then the segments get names, colors, and a profile.
#
# Reads:  output/customers.rds, output/clusters.rds, output/predictions.rds,
#         output/pca_results.rds, output/scaled_features.rds,
#         output/logistic_results.rds
# Saves:  output/segments.rds, output/customers_scored.rds
# Run from the Project3 folder:  Rscript R/06_segments.R

library(dplyr)
library(tidyr)
library(yardstick)

source("R/theme.R")

# Settings ---------------------------------------------------------------------

min_part_share <- 0.05         # both parts of a split need this share of all households
bootstrap_resamples <- 2000    # resamples for the AUC interval in each segment
bootstrap_seed <- 167
interval_level <- 0.95
strong_component_score <- 0.5  # a mean PC score this far from 0 is worth describing
months_in_year <- 12           # for turning nine months of spend into a year
months_in_feature_period <- 9

# Read the inputs --------------------------------------------------------------

customers <- readRDS("output/customers.rds")
clusters <- readRDS("output/clusters.rds")
predictions <- readRDS("output/predictions.rds")
pca_results <- readRDS("output/pca_results.rds")
scaled_features <- readRDS("output/scaled_features.rds")
logistic_results <- readRDS("output/logistic_results.rds")
pca_features <- readRDS("output/pca_features.rds")

cutoff <- logistic_results$cost_cutoff
household_count <- nrow(customers)
kept_components <- paste0("PC", seq_len(pca_results$n_components))

# One table with everything about each household -------------------------------

customers_scored <- customers |>
  left_join(clusters, by = "household_id") |>
  left_join(select(predictions, household_id, p_lapse, p_return), by = "household_id") |>
  left_join(select(pca_results$scores, household_id, all_of(kept_components)),
            by = "household_id") |>
  mutate(at_risk = p_lapse >= cutoff)

# Checkpoint (D11).
stopifnot(!anyNA(customers_scored$p_lapse))

# D10: the overlay of risk on top of the clusters ------------------------------

# How many steady and at-risk households does each cluster have?
overlay <- customers_scored |>
  group_by(cluster) |>
  summarise(
    households = n(),
    n_steady = sum(!at_risk),
    n_at_risk = sum(at_risk),
    lapse_rate_among_at_risk = mean(retained[at_risk] == 0),
    lapse_rate_among_steady = mean(retained[!at_risk] == 0)
  ) |>
  mutate(
    # A cluster splits only if both parts are at least 5% of all households.
    split = n_steady >= min_part_share * household_count &
      n_at_risk >= min_part_share * household_count
  )

cat("The overlay of risk on the clusters (cutoff", round(cutoff, 4), "):\n")
print(overlay, width = 200)

# Mark each household's part. Households in a cluster that does not split stay whole.
customers_scored <- customers_scored |>
  left_join(select(overlay, cluster, split), by = "cluster") |>
  mutate(part = case_when(
    !split ~ "whole",
    at_risk ~ "at risk",
    TRUE ~ "steady"
  ))

# Names come from the profiles, so they are written after the profiles above ----

# I read the cluster profiles from the k-means section and the overlay above, and
# then named each group. Cluster 1 is a light shopper who is slipping away. Cluster 2
# has mid-sized spending that is falling, and it is the one cluster that splits.
# Cluster 3 is mid-sized spending that is rising. Cluster 4 is the heavy shopper.
segment_names <- tribble(
  ~cluster, ~part,     ~segment,
  1,        "whole",   "Occasional shoppers",
  2,        "steady",  "Fading, still steady",
  2,        "at risk", "Fading, at risk",
  2,        "whole",   "Fading mid value",
  3,        "whole",   "Growing mid value",
  4,        "whole",   "Heavy loyal"
)

# Order the segments from the lightest shoppers to the heaviest, and give every
# segment its own color from the series colors, kept the same in every chart (STYLE.md
# rule 3). The fading at-risk group is the story, so it gets terracotta.
segment_order <- c("Occasional shoppers", "Fading, still steady", "Fading, at risk",
                   "Growing mid value", "Heavy loyal")

segment_colors <- c(
  "Occasional shoppers"  = series_colors[["plum"]],
  "Fading, still steady" = series_colors[["ochre"]],
  "Fading, at risk"      = series_colors[["terracotta"]],
  "Growing mid value"    = series_colors[["olive"]],
  "Heavy loyal"          = series_colors[["slate"]]
)

customers_scored <- customers_scored |>
  left_join(segment_names, by = c("cluster", "part")) |>
  mutate(segment = factor(segment, levels = segment_order))

# Checkpoints (D10).
stopifnot(!anyNA(customers_scored$segment))
stopifnot(n_distinct(customers_scored$segment) %in% 4:6)
stopifnot(all(table(customers_scored$segment) >= 0.05 * household_count))

cat("\nSegments:", n_distinct(customers_scored$segment), "\n")
print(table(customers_scored$segment))

# The profile of each segment, on the original features ------------------------

segment_profile <- customers_scored |>
  group_by(segment) |>
  summarise(
    cluster = first(cluster),
    households = n(),
    share_of_households = n() / household_count,
    median_recency = median(recency),
    median_trips = median(frequency),
    median_spend = median(monetary),
    median_spend_trend = median(spend_trend),
    median_private_share = median(private_share),
    median_discount_share = median(discount_share),
    median_fresh_share = median(fresh_share),
    return_rate = mean(retained),
    lapses = sum(retained == 0),
    predicted_return_rate = mean(p_return),
    share_at_risk = mean(at_risk),
    median_annual_spend = median(monetary * months_in_year / months_in_feature_period)
  )

cat("\nSegment profiles:\n")
print(segment_profile, width = 200)

# A heatmap of each segment's median z-score on every feature.
segment_profile_z <- as_tibble(scaled_features) |>
  mutate(segment = customers_scored$segment) |>
  group_by(segment) |>
  summarise(across(all_of(pca_features), median)) |>
  pivot_longer(-segment, names_to = "feature", values_to = "median_z")

# The mean PCA scores of each segment, in plain words ---------------------------

mean_component_scores <- customers_scored |>
  group_by(segment) |>
  summarise(across(all_of(kept_components), mean)) |>
  pivot_longer(-segment, names_to = "component", values_to = "mean_score")

# One short phrase per segment for the components it scores strongly on.
component_phrases <- mean_component_scores |>
  filter(abs(mean_score) >= strong_component_score) |>
  mutate(
    component_name = tolower(pca_results$component_names[component]),
    direction = if_else(mean_score > 0, "high", "low"),
    phrase = paste0(direction, " ", component_name, " (", component, " ",
                    sprintf("%+.1f", mean_score), ")")
  ) |>
  group_by(segment) |>
  summarise(pca_description = paste(phrase, collapse = ", "))

cat("\nMean PCA scores by segment:\n")
print(pivot_wider(mean_component_scores, names_from = component,
                  values_from = mean_score))
print(component_phrases, width = 200)

# How the clusters and the segments line up (spec question 3) -------------------

cluster_vs_segment <- customers_scored |>
  group_by(cluster, segment) |>
  summarise(households = n(), .groups = "drop")

# Where is the risk? The "high-value at risk" group from the spec (D10) -----------

# Rank households by spending, then count the flagged and the actual lapses in the
# top half, the top quarter, and the top tenth.
value_cutoffs <- tibble(
  top_share = c(0.5, 0.25, 0.10),
  label = c("Top half by spending", "Top quarter", "Top tenth")
) |>
  mutate(spend_floor = quantile(customers$monetary, 1 - top_share))

high_value_risk <- list()
for (row in seq_len(nrow(value_cutoffs))) {
  in_top <- customers_scored$monetary >= value_cutoffs$spend_floor[row]
  high_value_risk[[row]] <- tibble(
    group = value_cutoffs$label[row],
    households = sum(in_top),
    flagged = sum(in_top & customers_scored$at_risk),
    actual_lapses = sum(in_top & customers_scored$retained == 0)
  )
}
high_value_risk <- bind_rows(high_value_risk)

heavy_loyal_cluster <- segment_profile$cluster[segment_profile$segment == "Heavy loyal"]
heavy_loyal_facts <- customers_scored |>
  filter(segment == "Heavy loyal") |>
  summarise(
    households = n(),
    flagged = sum(at_risk),
    actual_lapses = sum(retained == 0)
  )

cat("\nHigh-value households and their risk:\n")
print(high_value_risk)
cat("Heavy loyal segment:\n")
print(heavy_loyal_facts)

# AUC inside every segment, with a bootstrap interval (spec 6.2) -----------------

# A resample with only one kind of household cannot give an AUC, so it is skipped.
segment_auc_rows <- list()
for (segment_name in segment_order) {
  segment_households <- filter(customers_scored, segment == segment_name)
  segment_lapses <- sum(segment_households$retained == 0)
  scored <- tibble(outcome = segment_households$outcome,
                   p_lapse = segment_households$p_lapse)

  # Skip the bootstrap in a segment with too few lapses to say anything.
  resampled_auc <- rep(NA_real_, bootstrap_resamples)
  set.seed(bootstrap_seed)
  for (b in seq_len(bootstrap_resamples)) {
    resample <- scored[sample(nrow(scored), replace = TRUE), ]
    if (n_distinct(resample$outcome) == 2) {
      resampled_auc[b] <- roc_auc(resample, truth = outcome, p_lapse,
                                  event_level = "first")$.estimate
    }
  }

  tail_share <- (1 - interval_level) / 2
  segment_auc_rows[[segment_name]] <- tibble(
    segment = segment_name,
    households = nrow(scored),
    lapses = segment_lapses,
    auc = roc_auc(scored, truth = outcome, p_lapse, event_level = "first")$.estimate,
    auc_low = quantile(resampled_auc, tail_share, na.rm = TRUE),
    auc_high = quantile(resampled_auc, 1 - tail_share, na.rm = TRUE)
  )
}
segment_auc <- bind_rows(segment_auc_rows) |>
  mutate(segment = factor(segment, levels = segment_order))

overall_oof_auc <- roc_auc(
  tibble(outcome = customers_scored$outcome, p_lapse = customers_scored$p_lapse),
  truth = outcome, p_lapse, event_level = "first"
)$.estimate

cat("\nOverall out-of-fold AUC:", round(overall_oof_auc, 3), "\n")
cat("AUC inside each segment:\n")
print(segment_auc)

# Save -------------------------------------------------------------------------

segments <- list(
  segment_order = segment_order,
  segment_colors = segment_colors,
  overlay = overlay,
  cutoff = cutoff,
  min_part_share = min_part_share,
  profile = segment_profile,
  profile_z = segment_profile_z,
  mean_component_scores = mean_component_scores,
  component_phrases = component_phrases,
  cluster_vs_segment = cluster_vs_segment,
  high_value_risk = high_value_risk,
  heavy_loyal_facts = heavy_loyal_facts,
  segment_auc = segment_auc,
  overall_oof_auc = overall_oof_auc,
  overall_return_rate = mean(customers_scored$retained)
)

saveRDS(segments, "output/segments.rds")
saveRDS(customers_scored, "output/customers_scored.rds")
