# 03_pca.R
# Transforms and standardizes the 12 features (D7), runs PCA, keeps enough components
# for 80% of the variance (D8), and turns each kept component so that a higher score
# means more of the thing it is named after (STYLE.md rule 10).
#
# Reads:  output/customers.rds, output/pca_features.rds
# Saves:  output/scaled_features.rds, output/pca_results.rds
# Run from the Project3 folder:  Rscript R/03_pca.R

library(dplyr)
library(tidyr)

# Settings ---------------------------------------------------------------------

variance_target <- 0.80   # keep the fewest components that reach this much (D8)
top_share <- 0.01         # "the heaviest households" means the top 1% in the PC1 check

# These get log(1 + x) because they are long-tailed counts and dollars (D7).
log_features <- c(
  "recency", "frequency", "monetary", "avg_basket", "product_diversity",
  "category_count", "store_count"
)

# Each kept component is turned so that this feature has a positive loading.
# I picked each one after reading the loadings, so a higher score means more of
# the named thing. The names come from the same reading.
component_anchors <- c(PC1 = "frequency", PC2 = "private_share", PC3 = "frequency",
                       PC4 = "spend_trend", PC5 = "fresh_share")
component_names <- c(
  PC1 = "Engagement",
  PC2 = "Store brand and discounts",
  PC3 = "Small frequent trips",
  PC4 = "Spend trend",
  PC5 = "Fresh food and many stores"
)

# Read the customers -----------------------------------------------------------

customers <- readRDS("output/customers.rds")
pca_features <- readRDS("output/pca_features.rds")

# D7: log the long-tailed features, then standardize all 12 -------------------

# The shares are already between 0 and 1 and spend_trend is already a log ratio,
# so only the count and money features get logged. Standardizing uses the spread of
# the features and never looks at the outcome, so it does not leak the answer.
feature_table <- customers |>
  select(all_of(pca_features))

logged_features <- feature_table |>
  mutate(across(all_of(log_features), log1p))   # log(1 + x), so a 0 stays 0

scaled_features <- scale(logged_features)
rownames(scaled_features) <- customers$household_id

# The same thing without the logs, only to show why the logs matter.
scaled_unlogged <- scale(feature_table)

# Checkpoint (D7).
stopifnot(ncol(scaled_features) == 12, nrow(scaled_features) == 2443)
stopifnot(all(abs(colMeans(scaled_features)) < 1e-8))
stopifnot(all(abs(apply(scaled_features, 2, sd) - 1) < 1e-8))
stopifnot("recency" %in% pca_features)   # D6

# How skewed each long-tailed feature was before and after the log.
skewness <- function(values) {
  centered <- values - mean(values)
  mean(centered^3) / mean(centered^2)^1.5
}

skewness_table <- tibble(
  feature = log_features,
  raw_skewness = unname(apply(feature_table[log_features], 2, skewness)),
  logged_skewness = unname(apply(logged_features[log_features], 2, skewness))
)

cat("Skewness before and after the log:\n")
print(skewness_table)

# Round every number column of a table, so the printed output stays easy to read.
# It takes a table and gives the same table back.
round_table <- function(table, digits = 2) {
  mutate(table, across(where(is.numeric), \(column) round(column, digits)))
}

# The correlations between the features the model sees, for the data section.
feature_correlations <- cor(scaled_features)
cat("\nFrequency and spending correlation after logging:",
    round(feature_correlations["frequency", "monetary"], 3), "\n")

# D8: PCA on the standardized features ------------------------------------------

pca <- prcomp(scaled_features)
unlogged_pca <- prcomp(scaled_unlogged)

variance_share <- pca$sdev^2 / sum(pca$sdev^2)
cumulative_variance <- cumsum(variance_share)
n_components <- which(cumulative_variance >= variance_target)[1]

# Checkpoint (D8).
stopifnot(n_components == 5)
stopifnot(abs(cumulative_variance[5] - 0.806) < 0.01)

cat("\nCumulative variance, PC1 to PC6:", round(cumulative_variance[1:6], 3), "\n")
cat("Components kept:", n_components,
    "with", round(100 * cumulative_variance[n_components], 1), "% of the variance\n")

# Turn each kept component so the named direction is positive -------------------

# The sign of a component is arbitrary. The loadings and the scores flip together.
for (component in names(component_anchors)) {
  anchor_loading <- pca$rotation[component_anchors[[component]], component]
  if (anchor_loading < 0) {
    pca$rotation[, component] <- -pca$rotation[, component]
    pca$x[, component] <- -pca$x[, component]
    cat("Flipped", component, "\n")
  }
}

# Checkpoint: after the flips, every anchor loading is positive.
anchor_loadings <- pca$rotation[cbind(component_anchors, names(component_anchors))]
stopifnot(all(anchor_loadings > 0))

# Tidy results for the report --------------------------------------------------

kept_components <- paste0("PC", seq_len(n_components))

pca_variance <- tibble(
  component = paste0("PC", seq_along(variance_share)),
  variance_share = variance_share,
  cumulative_variance = cumulative_variance,
  kept = seq_along(variance_share) <= n_components
)

pca_loadings <- as_tibble(pca$rotation[, kept_components], rownames = "feature")

pca_scores <- as_tibble(pca$x[, kept_components]) |>
  mutate(household_id = customers$household_id, .before = 1)

cat("\nLoadings of the kept components:\n")
print(round_table(pca_loadings), n = 12)

# The logged against unlogged check on PC1 (D7) --------------------------------

# Line the unlogged PC1 up with the logged one, so the two signs can be compared.
unlogged_pc1_loadings <- unlogged_pca$rotation[, "PC1"]
if (unlogged_pc1_loadings[["frequency"]] < 0) {
  unlogged_pc1_loadings <- -unlogged_pc1_loadings
  unlogged_pca$x[, "PC1"] <- -unlogged_pca$x[, "PC1"]
}

# How much of the spread in PC1 comes from the heaviest 1% of households?
# This is the share of the squared PC1 scores that sit with the top 1% by spending.
share_from_top_households <- function(pc1_scores) {
  squared_scores <- pc1_scores^2
  heaviest <- customers$monetary >= quantile(customers$monetary, 1 - top_share)
  sum(squared_scores[heaviest]) / sum(squared_scores)
}

logged_vs_unlogged <- tibble(
  feature = pca_features,
  logged = pca$rotation[pca_features, "PC1"],
  unlogged = unlogged_pc1_loadings[pca_features]
)

top_household_share <- tibble(
  version = c("With logs", "Without logs"),
  pc1_variance_share = c(variance_share[1], unlogged_pca$sdev[1]^2 /
                           sum(unlogged_pca$sdev^2)),
  share_from_top_1_percent = c(
    share_from_top_households(pca$x[, "PC1"]),
    share_from_top_households(unlogged_pca$x[, "PC1"])
  )
)

cat("\nPC1 loadings with and without the logs:\n")
print(round_table(logged_vs_unlogged), n = 12)
cat("\nHow much of PC1 comes from the top 1% of households by spending:\n")
print(top_household_share)

# Save -------------------------------------------------------------------------

pca_results <- list(
  n_components = n_components,
  component_names = component_names,
  variance = pca_variance,
  loadings = pca_loadings,
  scores = pca_scores,
  logged_vs_unlogged = logged_vs_unlogged,
  top_household_share = top_household_share,
  skewness = skewness_table,
  feature_correlations = feature_correlations,
  log_features = log_features
)

saveRDS(scaled_features, "output/scaled_features.rds")
saveRDS(pca_results, "output/pca_results.rds")
