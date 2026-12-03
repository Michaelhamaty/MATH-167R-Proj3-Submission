# 02_features.R
# Builds the customer table: one row per household, with the 12 behavior features,
# the return outcome, and demographics. Covers decisions D1 to D5.
#
# Reads:  data/clean/*.rds (from R/01_load.R)
# Saves:  output/customers.rds, output/data_facts.rds, output/aisle_spend.rds
# Run from the Project3 folder:  Rscript R/02_features.R

library(dplyr)
library(tidyr)
library(lubridate)

# Settings ---------------------------------------------------------------------

feature_start <- as_date("2017-01-01")     # first day of the feature period
feature_end <- as_date("2017-09-30")       # last day of the feature period
holdout_end <- as_date("2017-12-31")       # last day of the holdout period
midyear_start <- as_date("2017-07-01")     # splits Jan to Jun from Jul to Sep
trend_padding <- 10                        # dollars added to each side of spend_trend
months_before_midyear <- 6                 # Jan to Jun
months_after_midyear <- 3                  # Jul to Sep
months_in_feature_period <- 9
months_in_year <- 12

# The 12 features that go into PCA and k-means, in the order the report shows them.
pca_features <- c(
  "recency", "frequency", "monetary", "avg_basket", "product_diversity",
  "category_count", "private_share", "discount_share", "fresh_share",
  "home_health_share", "store_count", "spend_trend"
)

# Read the clean tables --------------------------------------------------------

transactions <- readRDS("data/clean/transactions.rds")
products <- readRDS("data/clean/products.rds")
demographics <- readRDS("data/clean/demographics.rds")

# D4: the aisle map, a plain lookup table from department to aisle -------------

aisle_map <- bind_rows(
  tibble(aisle = "fresh", department = c(
    "PRODUCE", "MEAT", "DELI", "PASTRY", "SEAFOOD", "SALAD BAR", "CHEF SHOPPE",
    "RESTAURANT"
  )),
  tibble(aisle = "pantry", department = c(
    "GROCERY", "FROZEN GROCERY", "NUTRITION", "MEAT-PCKGD", "SEAFOOD-PCKGD",
    "SPIRITS"
  )),
  tibble(aisle = "home_health", department = c(
    "DRUG GM", "COSMETICS", "FLORAL", "GARDEN CENTER", "TRAVEL & LEISURE",
    "AUTOMOTIVE", "GM MERCH EXP", "PHOTO & VIDEO", "POSTAL CENTER", "TOYS",
    "ELECT &PLUMBING", "HOUSEWARES"
  )),
  tibble(aisle = "fuel", department = "FUEL"),
  tibble(aisle = "non_merch", department = c(
    "MISCELLANEOUS", "COUPON", "CNTRL/STORE SUP", "PROD-WHS SALES"
  ))
)

merchandise_aisles <- c("fresh", "pantry", "home_health")

# Give every transaction line a department, a brand, a category, and an aisle.
# A department that is not in the map, or a line with no product match, becomes
# non_merch, and the departments that fall through are printed so none is lost.
lines <- transactions |>
  left_join(products, by = "product_id") |>
  left_join(aisle_map, by = "department") |>
  mutate(aisle = coalesce(aisle, "non_merch"))

departments_not_in_map <- lines |>
  filter(!is.na(department)) |>
  anti_join(aisle_map, by = "department") |>
  distinct(department) |>
  pull(department)
cat("Departments not in the aisle map (sent to non_merch):",
    departments_not_in_map, "\n")

# Checkpoint (D4): every line has an aisle.
stopifnot(!anyNA(lines$aisle))

# Split the lines into the feature period and the holdout period ---------------

feature_lines <- lines |>
  filter(transaction_date >= feature_start, transaction_date <= feature_end)

holdout_lines <- lines |>
  filter(transaction_date > feature_end, transaction_date <= holdout_end)

# Merchandise lines are the ones that describe grocery shopping (D3).
merchandise_lines <- feature_lines |>
  filter(aisle %in% merchandise_aisles)

# Who is in the study (D1) -----------------------------------------------------

# Every household with any trip in the feature period. Fuel counts as a trip here.
households_with_a_trip <- feature_lines |>
  distinct(household_id) |>
  pull(household_id)

# Households that bought no merchandise at all have nothing to describe, so they
# leave the study. This should be the three fuel-only households.
households_with_merchandise <- merchandise_lines |>
  distinct(household_id) |>
  pull(household_id)

households_dropped <- setdiff(households_with_a_trip, households_with_merchandise)
cat("Households with a feature-period trip:", length(households_with_a_trip), "\n")
cat("Dropped, no merchandise at all:", sort(households_dropped), "\n")

# Households that first show up in Oct to Dec have no history to learn from.
households_holdout_only <- setdiff(holdout_lines$household_id, households_with_a_trip)
cat("Households seen only in the holdout:", length(households_holdout_only), "\n")

# Features that use every trip (D3): recency, store count, and total trips ------

# Recency is the number of days from the last trip of any kind to Sep 30.
trip_features <- feature_lines |>
  group_by(household_id) |>
  summarise(
    last_trip_date = max(transaction_date),
    store_count = n_distinct(store_id),
    all_trips = n_distinct(basket_id)
  ) |>
  mutate(recency = as.numeric(feature_end - last_trip_date))

# Features that use merchandise lines only (D3, D4, D5) ------------------------

# One summary row per household over its merchandise lines.
# Discounts are stored as positive dollars, so the list price is sales plus discounts.
merchandise_totals <- merchandise_lines |>
  mutate(
    discount_dollars = retail_disc + coupon_disc + coupon_match_disc,
    private_dollars = if_else(brand == "Private", sales_value, 0, missing = 0),
    fresh_dollars = if_else(aisle == "fresh", sales_value, 0),
    home_health_dollars = if_else(aisle == "home_health", sales_value, 0)
  ) |>
  group_by(household_id) |>
  summarise(
    frequency = n_distinct(basket_id),
    monetary = sum(sales_value),
    product_diversity = n_distinct(product_id),
    category_count = n_distinct(product_category, na.rm = TRUE),
    private_dollars = sum(private_dollars),
    fresh_dollars = sum(fresh_dollars),
    home_health_dollars = sum(home_health_dollars),
    discount_dollars = sum(discount_dollars)
  ) |>
  mutate(
    avg_basket = monetary / frequency,
    private_share = private_dollars / monetary,
    fresh_share = fresh_dollars / monetary,
    home_health_share = home_health_dollars / monetary,
    discount_share = discount_dollars / (monetary + discount_dollars)
  )

# Spend trend compares monthly spend in Jul to Sep with monthly spend in Jan to Jun.
# The padding keeps a household with a zero month from blowing up the ratio.
monthly_spend <- merchandise_lines |>
  mutate(period = if_else(transaction_date < midyear_start, "h1", "q3")) |>
  group_by(household_id, period) |>
  summarise(spend = sum(sales_value), .groups = "drop") |>
  pivot_wider(names_from = period, values_from = spend, values_fill = 0) |>
  mutate(
    h1_monthly = h1 / months_before_midyear,
    q3_monthly = q3 / months_after_midyear,
    spend_trend = log((q3_monthly + trend_padding) / (h1_monthly + trend_padding))
  ) |>
  select(household_id, spend_trend)

# Trips that were fuel or miscellaneous only, kept to describe segments (D3).
fuel_trip_features <- trip_features |>
  select(household_id, all_trips) |>
  left_join(select(merchandise_totals, household_id, frequency), by = "household_id") |>
  mutate(fuel_trip_share = 1 - coalesce(frequency, 0) / all_trips) |>
  select(household_id, fuel_trip_share)

# D2: who came back in Oct to Dec? Any transaction at all counts, fuel included.
households_that_returned <- holdout_lines |>
  distinct(household_id) |>
  pull(household_id)

# Put the customer table together (D1) -----------------------------------------

# Left joins keep missing demographics as NA. They are never filled in.
customers <- merchandise_totals |>
  left_join(trip_features, by = "household_id") |>
  left_join(monthly_spend, by = "household_id") |>
  left_join(fuel_trip_features, by = "household_id") |>
  left_join(demographics, by = "household_id") |>
  mutate(
    retained = as.integer(household_id %in% households_that_returned),
    outcome = factor(
      if_else(retained == 1, "returned", "lapsed"),
      levels = c("lapsed", "returned")
    )
  ) |>
  select(
    household_id, all_of(pca_features), fuel_trip_share, all_trips,
    retained, outcome, age, income, home_ownership, marital_status,
    household_size, household_comp, kids_count
  ) |>
  arrange(as.numeric(household_id))

# Checkpoints (D1, D2, D3, D4, D5) ---------------------------------------------

stopifnot(nrow(customers) == 2443)
stopifnot(n_distinct(customers$household_id) == 2443)
stopifnot(sum(!is.na(customers$household_size)) == 801)

stopifnot(sum(customers$retained == 1) == 2303)
stopifnot(sum(customers$retained == 0) == 140)

stopifnot(all(customers$frequency >= 1))
stopifnot(all(customers$monetary > 0))
stopifnot(all(between(customers$fuel_trip_share, 0, 1)))

stopifnot(all(between(customers$fresh_share, 0, 1)))
stopifnot(!anyNA(select(customers, all_of(pca_features))))

cat("\nHouseholds in the study:", nrow(customers), "\n")
cat("With demographics:", sum(!is.na(customers$household_size)), "\n")
cat("Returned:", sum(customers$retained == 1),
    " Lapsed:", sum(customers$retained == 0),
    " Return rate:", round(mean(customers$retained), 4), "\n")

# The medians should match the prototype within rounding (D5).
feature_medians <- customers |>
  summarise(across(all_of(pca_features), median)) |>
  pivot_longer(everything(), names_to = "feature", values_to = "median")

prototype_medians <- c(
  recency = 6, frequency = 30, monetary = 854.73, avg_basket = 26.30,
  product_diversity = 216, category_count = 80, private_share = 0.212,
  discount_share = 0.157, fresh_share = 0.200, home_health_share = 0.121,
  store_count = 3, spend_trend = -0.020
)

feature_medians <- feature_medians |>
  mutate(prototype = prototype_medians[feature])

cat("\nFeature medians next to the prototype medians:\n")
print(feature_medians, n = 12)
cat("Largest relative gap:",
    round(max(abs(feature_medians$median - feature_medians$prototype) /
              pmax(abs(feature_medians$prototype), 0.01)), 4), "\n")

# Facts the report quotes in the data section ----------------------------------

# Where the feature-period money went, by aisle. Fuel is part of the story here.
aisle_spend <- feature_lines |>
  group_by(aisle) |>
  summarise(spend = sum(sales_value)) |>
  mutate(share_of_spend = spend / sum(spend)) |>
  arrange(desc(spend))

cat("\nFeature-period spend by aisle:\n")
print(aisle_spend)

# Trips that were only fuel or miscellaneous, as a share of all trips (D3).
trips_by_type <- feature_lines |>
  group_by(basket_id) |>
  summarise(has_merchandise = any(aisle %in% merchandise_aisles))

# Households with demographics against everyone else (D1).
demographics_comparison <- customers |>
  mutate(has_demographics = !is.na(household_size)) |>
  group_by(has_demographics) |>
  summarise(
    households = n(),
    return_rate = mean(retained),
    lapsed = sum(retained == 0),
    median_spend = median(monetary),
    mean_spend = mean(monetary)
  )

cat("\nHouseholds with demographics against everyone else:\n")
print(demographics_comparison)

data_facts <- list(
  raw_lines = nrow(transactions),
  feature_period_lines = nrow(feature_lines),
  households_with_a_trip = length(households_with_a_trip),
  households_dropped = sort(households_dropped),
  households_holdout_only = length(households_holdout_only),
  lines_without_product = sum(is.na(feature_lines$department)),
  fuel_or_misc_only_trip_share = mean(!trips_by_type$has_merchandise),
  manufacturers_in_products = n_distinct(products$manufacturer_id),
  manufacturers_bought = n_distinct(merchandise_lines$manufacturer_id),
  departments_not_in_map = departments_not_in_map,
  demographics_comparison = demographics_comparison,
  feature_medians = feature_medians,
  aisle_map = aisle_map
)

cat("\nLines with no product match in the feature period:",
    data_facts$lines_without_product, "\n")
cat("Trips that were fuel or misc only:",
    round(data_facts$fuel_or_misc_only_trip_share, 4), "\n")
cat("Manufacturers in products:", data_facts$manufacturers_in_products,
    " bought in the feature period:", data_facts$manufacturers_bought, "\n")

# Save -------------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
saveRDS(customers, "output/customers.rds")
saveRDS(data_facts, "output/data_facts.rds")
saveRDS(aisle_spend, "output/aisle_spend.rds")
saveRDS(pca_features, "output/pca_features.rds")
