# settings.R
# The money assumptions for the whole project (D16). The data has no margins, no
# costs, and no record of anyone responding to marketing, so every dollar figure in
# the report rests on one of these numbers. Change them here and nowhere else.
#
# Sourced by R/05_logistic.R, R/06_segments.R, R/07_budget.R, and R/08_curiosity.R.
# This script does not run on its own and does not save anything.

# The panel and the margin ----------------------------------------------------

scale_factor <- 100          # the 2,443 panel households stand for 1% of the real base
margin <- 0.25               # gross margin on grocery spend
save_rate <- 0.10            # share of would-be lapsers that outreach brings back
contact_cost <- 1.50         # cost of one contact, used for the D13 cutoff
value_horizon_years <- 1     # how many years a saved customer's margin counts

# The budget ------------------------------------------------------------------

total_budget <- 1000000      # the full budget in dollars
test_reserve <- 100000       # held back to test whether the marketing works (D15)
holdout_share <- 0.10        # share of each segment held back as a control group
spend_floor_share <- 0.05    # no segment gets less than 5% of the money that is split
allocation_rounding <- 1000  # allocations are rounded to the nearest $1,000

# What each marketing action costs (D16) --------------------------------------

action_costs <- c(
  email_or_app_message = 0.25,   # per contact
  direct_mail_piece    = 1.50,   # per contact
  digital_coupon       = 1.00,   # $5 face value, 20% redeemed, paid only when redeemed
  vip_recognition      = 20.00   # per household reached
)

# Ranges for the sensitivity table (D16). Each setting moves alone to each end -----

sensitivity_ranges <- data.frame(
  setting = c("scale_factor", "margin", "save_rate", "contact_cost",
              "value_horizon_years"),
  low     = c(50, 0.15, 0.05, 0.25, 1),
  high    = c(200, 0.35, 0.20, 3.00, 3)
)

# The D16 checkpoint ----------------------------------------------------------

stopifnot(scale_factor == 100, margin == 0.25, save_rate == 0.10, contact_cost == 1.50)
stopifnot(test_reserve + 900000 == total_budget)
