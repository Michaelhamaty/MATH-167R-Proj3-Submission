# 04_kmeans.R
# Scores k = 2 to 7 with the five gates from D9, runs the business test, and saves the
# chosen clusters. Also runs the same k-means on the 12 standardized features and
# compares the two with the adjusted Rand index (D8).
#
# Reads:  output/customers.rds, output/scaled_features.rds, output/pca_results.rds
# Saves:  output/kmeans_results.rds, output/clusters.rds
# Run from the Project3 folder:  Rscript R/04_kmeans.R

library(dplyr)
library(tidyr)
library(cluster)
library(mclust)


# Settings ---------------------------------------------------------------------

k_values <- 2:7                        # every k that gets scored
number_of_starts <- 25                 # random starts for every serious fit
max_iterations <- 50                   # most steps one fit may take
reference_seed <- 167                  # seed for the reference fit and the raw check
seed_fit_seeds <- 2001:2030            # 30 more reference-style fits
resample_fit_seeds <- 3001:3030        # 30 fits on random 80% subsets
single_start_seeds <- 1001:1050        # 50 fits with one start each
resample_share <- 0.80                 # share of households in each resample

silhouette_tolerance <- 0.03           # gate: within this of the best silhouette (k >= 3)
min_cluster_share <- 0.05              # gate: smallest cluster, share of households
min_seed_ari <- 0.95                   # gate: worst ARI across the 30 seed fits
min_resample_ari <- 0.85               # gate: median ARI across the 30 resamples
same_groups_ari <- 0.80                # an ARI above this counts as "the same groups"

# Read the inputs --------------------------------------------------------------

customers <- readRDS("output/customers.rds")
scaled_features <- readRDS("output/scaled_features.rds")
pca_results <- readRDS("output/pca_results.rds")

kept_components <- paste0("PC", seq_len(pca_results$n_components))
pc_scores <- as.matrix(select(pca_results$scores, all_of(kept_components)))
household_count <- nrow(pc_scores)
score_distances <- dist(pc_scores)

# Functions used more than once ------------------------------------------------

# Fit k-means on a matrix of scores. Takes the scores, k, a seed, and a number of
# starts. Gives back the fitted k-means object. The default Hartigan-Wong algorithm
# sometimes warns that its quick-transfer stage ran long. The fit is still fine,
# so that one warning is muted and every other warning still shows.
fit_kmeans <- function(scores, k, seed, starts = number_of_starts) {
  set.seed(seed)
  withCallingHandlers(
    kmeans(scores, centers = k, nstart = starts, iter.max = max_iterations),
    warning = function(warning_message) {
      if (grepl("Quick-TRANSfer", conditionMessage(warning_message))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# Number the clusters from the lowest median spending to the highest, so cluster 1
# is always the lightest shopper group. Takes cluster labels, gives back new labels.
renumber_by_spending <- function(cluster_labels) {
  spending_order <- tapply(customers$monetary, cluster_labels, median) |>
    sort() |>
    names()
  match(as.character(cluster_labels), spending_order)
}

# Fit every k and score it ------------------------------------------------------

reference_fits <- list()
scoring_rows <- list()

for (k in k_values) {
  cat("Scoring k =", k, "\n")

  # The reference fit: the one the gates compare everything else against.
  reference_fit <- fit_kmeans(pc_scores, k, reference_seed)
  reference_labels <- reference_fit$cluster
  reference_fits[[as.character(k)]] <- reference_fit

  silhouette_widths <- silhouette(reference_labels, score_distances)[, "sil_width"]
  smallest_cluster <- min(table(reference_labels))

  # Seed stability: the same kind of fit with 30 different seeds.
  seed_ari <- numeric(length(seed_fit_seeds))
  for (i in seq_along(seed_fit_seeds)) {
    seed_fit <- fit_kmeans(pc_scores, k, seed_fit_seeds[i])
    seed_ari[i] <- adjustedRandIndex(seed_fit$cluster, reference_labels)
  }

  # Resample stability: fits on random 80% of households, compared with the
  # reference labels for the same households.
  resample_ari <- numeric(length(resample_fit_seeds))
  for (i in seq_along(resample_fit_seeds)) {
    set.seed(resample_fit_seeds[i])
    kept_rows <- sample(household_count, size = round(resample_share * household_count))
    resample_fit <- fit_kmeans(pc_scores[kept_rows, ], k, resample_fit_seeds[i])
    resample_ari[i] <- adjustedRandIndex(resample_fit$cluster, reference_labels[kept_rows])
  }

  # Single-start ARI: not a gate, only here to show why nstart matters.
  single_start_ari <- numeric(length(single_start_seeds))
  for (i in seq_along(single_start_seeds)) {
    single_fit <- fit_kmeans(pc_scores, k, single_start_seeds[i], starts = 1)
    single_start_ari[i] <- adjustedRandIndex(single_fit$cluster, reference_labels)
  }

  scoring_rows[[as.character(k)]] <- tibble(
    k = k,
    total_within_ss = reference_fit$tot.withinss,
    avg_silhouette = mean(silhouette_widths),
    smallest_share = smallest_cluster / household_count,
    seed_min_ari = min(seed_ari),
    resample_median_ari = median(resample_ari),
    single_start_median_ari = median(single_start_ari),
    single_start_ari = list(single_start_ari)
  )
}

scoring <- bind_rows(scoring_rows)

# Apply the five gates (D9) ----------------------------------------------------

# k = 2 is scored and shown but is not eligible, so the silhouette gate looks only at
# k of 3 or more.
best_silhouette <- max(scoring$avg_silhouette[scoring$k >= 3])

scoring <- scoring |>
  mutate(
    eligible = k >= 3,
    passes_silhouette = avg_silhouette >= best_silhouette - silhouette_tolerance,
    passes_size = smallest_share >= min_cluster_share,
    passes_seed_stability = seed_min_ari >= min_seed_ari,
    passes_resample_stability = resample_median_ari >= min_resample_ari,
    passes_all_gates = eligible & passes_silhouette & passes_size &
      passes_seed_stability & passes_resample_stability
  )

cat("\nThe scoring table:\n")
print(select(scoring, -single_start_ari), width = 200)

# The raw-feature check (D8) ---------------------------------------------------

# The same k-means on the 12 standardized features. The adjusted Rand index says how
# much the two sets of groups agree. 1 means identical and 0 means no better than chance.
raw_check_ari <- numeric(length(k_values))
for (i in seq_along(k_values)) {
  raw_fit <- fit_kmeans(scaled_features, k_values[i], reference_seed)
  raw_check_ari[i] <- adjustedRandIndex(
    raw_fit$cluster, reference_fits[[as.character(k_values[i])]]$cluster
  )
}
scoring$raw_check_ari <- raw_check_ari

# Cluster sizes for every k, numbered from the lightest shoppers to the heaviest ----

cluster_sizes <- list()
for (k in k_values) {
  numbered_labels <- renumber_by_spending(reference_fits[[as.character(k)]]$cluster)
  cluster_sizes[[as.character(k)]] <- tibble(cluster = numbered_labels) |>
    group_by(cluster) |>
    summarise(households = n()) |>
    mutate(k = k, share = households / household_count)
}
cluster_sizes <- bind_rows(cluster_sizes)

# The business test (D9) -------------------------------------------------------

# Among the k values that pass every gate, profile each cluster on the original
# features, using the same cluster numbering.
profile_clusters <- function(cluster_labels) {
  customers |>
    mutate(cluster = cluster_labels) |>
    group_by(cluster) |>
    summarise(
      households = n(),
      median_trips = median(frequency),
      median_spend = median(monetary),
      median_recency = median(recency),
      median_spend_trend = median(spend_trend),
      median_private_share = median(private_share),
      return_rate = mean(retained)
    )
}

passing_k <- scoring$k[scoring$passes_all_gates]
cat("\nk values that pass every gate:", passing_k, "\n")

cluster_profiles <- list()
for (k in passing_k) {
  numbered_labels <- renumber_by_spending(reference_fits[[as.character(k)]]$cluster)
  cluster_profiles[[as.character(k)]] <- profile_clusters(numbered_labels) |>
    mutate(k = k)
  cat("\nProfiles for k =", k, "\n")
  print(cluster_profiles[[as.character(k)]], width = 200)
}
cluster_profiles <- bind_rows(cluster_profiles)

# Evidence for the k = 3 verdict: where do its clusters go when k becomes 4?
labels_k3 <- renumber_by_spending(reference_fits[["3"]]$cluster)
labels_k4 <- renumber_by_spending(reference_fits[["4"]]$cluster)

k3_cluster_split_at_k4 <- customers |>
  mutate(cluster_k3 = labels_k3, cluster_k4 = labels_k4) |>
  group_by(cluster_k3, cluster_k4) |>
  summarise(
    households = n(),
    median_spend = median(monetary),
    median_spend_trend = median(spend_trend),
    .groups = "drop"
  )

cat("\nHow the k = 3 clusters split when k becomes 4:\n")
print(k3_cluster_split_at_k4)

# I read the profiles above and wrote one marketing action for every cluster. The
# k = 3 middle cluster mixes households whose spending is growing with households whose
# spending is fading, and those two groups need opposite actions. That is why it does
# not get its own single action. This table is my judgment, written after the profiles.
business_test <- tribble(
  ~k, ~cluster, ~action,                                          ~own_action,
  3,  1, "Low-cost reminders",                                    TRUE,
  3,  2, "Needs two actions, a growth nudge and a retention offer", FALSE,
  3,  3, "Protect with recognition, avoid discounts",             TRUE,
  4,  1, "Low-cost reminders",                                    TRUE,
  4,  2, "Retention offers before they drift further",            TRUE,
  4,  3, "Cross-sell and a growth nudge",                         TRUE,
  4,  4, "Protect with recognition, avoid discounts",             TRUE
)

business_verdict <- business_test |>
  group_by(k) |>
  summarise(every_cluster_has_its_own_action = all(own_action))

cat("\nBusiness test verdict:\n")
print(business_verdict)

# The chosen k is the smallest one that passes every gate and the business test.
qualifying_k <- business_verdict$k[business_verdict$every_cluster_has_its_own_action]
qualifying_k <- intersect(qualifying_k, passing_k)
chosen_k <- min(qualifying_k)

# The chosen clusters ----------------------------------------------------------

chosen_fit <- reference_fits[[as.character(chosen_k)]]
clusters <- tibble(
  household_id = customers$household_id,
  cluster = renumber_by_spending(chosen_fit$cluster)
)

# Checkpoint (D9).
stopifnot(chosen_k == 4)
stopifnot(min(table(clusters$cluster)) / household_count >= min_cluster_share)

# The silhouette width of every household at the chosen k, for the misfit chart.
household_silhouettes <- clusters |>
  mutate(silhouette_width = silhouette(chosen_fit$cluster, score_distances)[, "sil_width"])

# Two claims the report makes about k = 2 and about the raw check ----------------

# Does the k = 2 split match the sign of PC1? Either label can be the engaged group.
k2_labels <- reference_fits[["2"]]$cluster
k2_matches_pc1 <- max(
  mean((k2_labels == 1) == (pc_scores[, "PC1"] > 0)),
  mean((k2_labels == 2) == (pc_scores[, "PC1"] > 0))
)

chosen_raw_ari <- scoring$raw_check_ari[scoring$k == chosen_k]
stopifnot(chosen_raw_ari > same_groups_ari)

cat("\nChosen k:", chosen_k, "\n")
cat("Cluster sizes:", table(clusters$cluster), "\n")
cat("Smallest cluster share:",
    round(min(table(clusters$cluster)) / household_count, 3), "\n")
cat("k = 2 split matches the sign of PC1 for", round(100 * k2_matches_pc1, 1),
    "% of households\n")
cat("PCA against raw features ARI at k =", chosen_k, ":", round(chosen_raw_ari, 3), "\n")
cat("Households with a negative silhouette at k =", chosen_k, ":",
    sum(household_silhouettes$silhouette_width < 0), "\n")

# Save -------------------------------------------------------------------------

kmeans_results <- list(
  scoring = scoring,
  best_silhouette = best_silhouette,
  chosen_k = chosen_k,
  cluster_sizes = cluster_sizes,
  cluster_profiles = cluster_profiles,
  k3_cluster_split_at_k4 = k3_cluster_split_at_k4,
  business_test = business_test,
  business_verdict = business_verdict,
  household_silhouettes = household_silhouettes,
  k2_matches_pc1 = k2_matches_pc1,
  gates = list(
    silhouette_tolerance = silhouette_tolerance,
    min_cluster_share = min_cluster_share,
    min_seed_ari = min_seed_ari,
    min_resample_ari = min_resample_ari,
    same_groups_ari = same_groups_ari
  )
)

saveRDS(kmeans_results, "output/kmeans_results.rds")
saveRDS(clusters, "output/clusters.rds")
