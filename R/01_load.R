# 01_load.R
# Loads the raw Complete Journey tables and saves a clean copy of each one.
# The transactions come from the full file because the package's transactions_sample
# keeps only about one item per basket. The other tables come from the package.
#
# Reads:  data/transactions_full.rds, the tables in the completejourney package
# Saves:  data/clean/transactions.rds, products.rds, demographics.rds, campaigns.rds,
#         campaign_descriptions.rds, coupon_redemptions.rds
# Run from the Project3 folder:  Rscript R/01_load.R

library(completejourney)
library(dplyr)
library(lubridate)

# Settings ---------------------------------------------------------------------

transactions_file <- "data/transactions_full.rds"
transactions_url <- paste0(
  "https://github.com/bradleyboehmke/completejourney/raw/master/data/",
  "transactions.rds"
)
clean_folder <- "data/clean"
expected_transaction_rows <- 1469307   # the size of the full file

# Load the full transactions ---------------------------------------------------

# Download the file only if it went missing, since the rest of the project needs it.
if (!file.exists(transactions_file)) {
  dir.create(dirname(transactions_file), showWarnings = FALSE)
  download.file(transactions_url, transactions_file, mode = "wb")
}

# Add a plain calendar date to every line, because the time of day never matters here.
transactions <- readRDS(transactions_file) |>
  mutate(transaction_date = as_date(transaction_timestamp))

# Load the other tables from the package ---------------------------------------

data("products", package = "completejourney")
data("demographics", package = "completejourney")
data("campaigns", package = "completejourney")
data("campaign_descriptions", package = "completejourney")
data("coupon_redemptions", package = "completejourney")

# Save a clean copy of every table ---------------------------------------------

dir.create(clean_folder, showWarnings = FALSE, recursive = TRUE)

saveRDS(transactions, file.path(clean_folder, "transactions.rds"))
saveRDS(products, file.path(clean_folder, "products.rds"))
saveRDS(demographics, file.path(clean_folder, "demographics.rds"))
saveRDS(campaigns, file.path(clean_folder, "campaigns.rds"))
saveRDS(campaign_descriptions, file.path(clean_folder, "campaign_descriptions.rds"))
saveRDS(coupon_redemptions, file.path(clean_folder, "coupon_redemptions.rds"))

# Checkpoint: the full file has every row, and the dates run through the holdout.
stopifnot(nrow(transactions) == expected_transaction_rows)
stopifnot(min(transactions$transaction_date) == as_date("2017-01-01"))

cat("Transaction lines:", format(nrow(transactions), big.mark = ","), "\n")
cat("Products:", format(nrow(products), big.mark = ","), "\n")
cat("Households with demographics:", nrow(demographics), "\n")
cat("Campaign rows:", nrow(campaigns), "\n")
cat("Dates run from", format(min(transactions$transaction_date)),
    "to", format(max(transactions$transaction_date)), "\n")
