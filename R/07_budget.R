# 07_budget.R
# Splits the $1,000,000 (D15). $100,000 is held back to test whether the marketing
# works. The other $900,000 is split across the segments in proportion to each
# segment's value at risk, which is the margin we expect to lose to lapses.
# Also writes the action mix for each segment, checks it fits (D16), compares the plan
# with a naive "most likely to return" plan, and runs the sensitivity table.
#
# Reads:  output/customers_scored.rds, output/segments.rds,
#         output/logistic_results.rds, R/settings.R
# Saves:  output/budget_results.rds
# Run from the Project3 folder:  Rscript R/07_budget.R

library(dplyr)
library(tidyr)

source("R/settings.R")

# Settings ---------------------------------------------------------------------

months_in_year <- 12                 # for turning nine months of spend into a year
months_in_feature_period <- 9
sure_returner_cutoff <- 0.02         # p_lapse under this means 98% likely to return
full_program_cost <- 8               # dollars per customer for a full program (D16, C13)
detectable_difference_z <- 2.8       # 80% power with a 5% two-sided test

# The quarterly action mix for each segment (D16). Each number is a count of that
# action per customer in one quarter. For VIP recognition it is the share of customers
# reached, so 0.09 means about one customer in eleven gets it. "Flagged" households are
# the ones the model says are at risk. Everyone else is "others".
action_mix <- tribble(
  ~segment,               ~group,    ~emails, ~mailers, ~coupons, ~vip,
  "Occasional shoppers",  "flagged", 4,       0,        2,        0,
  "Occasional shoppers",  "others",  4,       0,        0,        0,
  "Fading, still steady", "flagged", 0,       0,        0,        0,
  "Fading, still steady", "others",  2,       1,        1,        0,
  "Fading, at risk",      "flagged", 2,       2,        4,        0,
  "Fading, at risk",      "others",  0,       0,        0,        0,
  "Growing mid value",    "flagged", 2,       1,        1,        0,
  "Growing mid value",    "others",  3,       0,        2,        0,
  "Heavy loyal",          "flagged", 2,       0,        0,        1,
  "Heavy loyal",          "others",  4,       0,        0,        0.09
)

# Read the inputs --------------------------------------------------------------

customers_scored <- readRDS("output/customers_scored.rds")
segments <- readRDS("output/segments.rds")
logistic_results <- readRDS("output/logistic_results.rds")

segment_order <- segments$segment_order
household_count <- nrow(customers_scored)
cutoff <- segments$cutoff
spendable_budget <- total_budget - test_reserve

# Functions used more than once ------------------------------------------------

# What one customer costs for a mix. Takes the four action counts, gives dollars.
mix_cost <- function(emails, mailers, coupons, vip) {
  emails * action_costs[["email_or_app_message"]] +
    mailers * action_costs[["direct_mail_piece"]] +
    coupons * action_costs[["digital_coupon"]] +
    vip * action_costs[["vip_recognition"]]
}

# Split a total in proportion to some weights. Takes weights and a total, gives dollars.
split_in_proportion <- function(weights, total) {
  total * weights / sum(weights)
}

# The D13 cutoff for a set of money assumptions. Takes the contact cost, the save
# rate, and the margin. Gives the risk level where a contact pays for itself.
cost_cutoff_for <- function(contact_cost, save_rate, margin) {
  missed_lapse_cost <- save_rate * margin * logistic_results$median_annual_value
  contact_cost / (contact_cost + missed_lapse_cost)
}

# Value at risk for every household (D15) --------------------------------------

# A household's value at risk is its chance of lapsing times what it is worth in
# margin over a year.
households <- customers_scored |>
  mutate(
    annual_value = monetary * months_in_year / months_in_feature_period,
    annual_margin = annual_value * margin,
    value_at_risk = p_lapse * annual_margin
  )

# One row per segment: how many, how likely to return, and how much is at risk.
segment_value_at_risk <- households |>
  group_by(segment) |>
  summarise(
    households = n(),
    flagged = sum(at_risk),
    median_annual_spend = median(annual_value),
    predicted_return_rate = mean(p_return),
    value_at_risk_per_customer = mean(value_at_risk),
    segment_value_at_risk = sum(value_at_risk) * scale_factor
  ) |>
  mutate(
    customers = households * scale_factor,
    value_at_risk_share = segment_value_at_risk / sum(segment_value_at_risk)
  ) |>
  arrange(factor(segment, levels = segment_order))

cat("Value at risk by segment:\n")
print(segment_value_at_risk, width = 200)
cat("Total value at risk (scaled):",
    round(sum(segment_value_at_risk$segment_value_at_risk)), "\n")

# The allocation (D15) ---------------------------------------------------------

# Floor: no segment gets less than 5% of the money that is split. If the floor
# binds, the segments under it are lifted to it and everyone else shrinks in
# proportion, and the report says so.
floor_share <- spend_floor_share
shares <- segment_value_at_risk$value_at_risk_share
floor_applied <- any(shares < floor_share)
if (floor_applied) {
  under_floor <- shares < floor_share
  shares[under_floor] <- floor_share
  shares[!under_floor] <- (1 - sum(under_floor) * floor_share) *
    shares[!under_floor] / sum(shares[!under_floor])
}

# Round to the nearest $1,000. Any rounding leftover goes to the segment with the
# largest share, so the table totals exactly.
raw_allocation <- spendable_budget * shares
rounded_allocation <- round(raw_allocation / allocation_rounding) * allocation_rounding
rounding_leftover <- spendable_budget - sum(rounded_allocation)
largest_segment <- which.max(shares)
rounded_allocation[largest_segment] <- rounded_allocation[largest_segment] +
  rounding_leftover

segment_value_at_risk <- segment_value_at_risk |>
  mutate(
    allocation = rounded_allocation,
    allocation_per_customer = allocation / customers,
    share_of_spendable = allocation / spendable_budget
  )

# Checkpoint (D15).
stopifnot(sum(segment_value_at_risk$allocation) == spendable_budget)
stopifnot(all(segment_value_at_risk$allocation >= floor_share * spendable_budget))

cat("\nFloor applied:", floor_applied, " Rounding leftover:", rounding_leftover,
    "went to", segment_value_at_risk$segment[largest_segment], "\n")
print(select(segment_value_at_risk, segment, households, value_at_risk_per_customer,
             allocation, share_of_spendable, allocation_per_customer), width = 200)

# The action mix, and a check that it fits (D16) --------------------------------

# Count the flagged and other households in each segment, then price each mix.
group_counts <- households |>
  group_by(segment) |>
  summarise(flagged = sum(at_risk), others = sum(!at_risk)) |>
  pivot_longer(c(flagged, others), names_to = "group", values_to = "households")

action_plan <- action_mix |>
  mutate(cost_per_customer = mix_cost(emails, mailers, coupons, vip)) |>
  left_join(group_counts, by = c("segment", "group")) |>
  mutate(plan_cost = cost_per_customer * households * scale_factor)

segment_plan <- action_plan |>
  group_by(segment) |>
  summarise(plan_cost = sum(plan_cost)) |>
  left_join(select(segment_value_at_risk, segment, allocation), by = "segment") |>
  mutate(share_of_allocation_used = plan_cost / allocation) |>
  arrange(factor(segment, levels = segment_order))

cat("\nAction mix cost against each allocation:\n")
print(segment_plan)

# Checkpoint (D16): the mix shrinks if it does not fit, the allocation never does.
stopifnot(all(segment_plan$plan_cost <= segment_plan$allocation))

# Who gets what, household by household ---------------------------------------

# In my plan, flagged households are covered first at their segment's flagged mix
# cost. The rest of the segment's money is spread over everyone else. A segment with
# nobody else spreads the rest over its flagged households.
flagged_cost_per_customer <- action_plan |>
  filter(group == "flagged") |>
  select(segment, flagged_cost = cost_per_customer)

segment_money <- segment_value_at_risk |>
  select(segment, customers, flagged, households, allocation) |>
  left_join(flagged_cost_per_customer, by = "segment") |>
  mutate(
    other_households = households - flagged,
    flagged_covered = pmin(flagged * scale_factor * flagged_cost, allocation),
    rest = allocation - flagged_covered,
    # Per customer dollars for flagged and for everyone else in the segment.
    flagged_per_customer = if_else(
      other_households == 0,
      allocation / (flagged * scale_factor),
      flagged_covered / (flagged * scale_factor)
    ),
    others_per_customer = if_else(
      other_households == 0, 0, rest / (other_households * scale_factor)
    )
  )

# The naive plan: split by each segment's total predicted return, then evenly inside
# the segment. This is the "most likely to return" plan the spec warns about.
naive_money <- households |>
  group_by(segment) |>
  summarise(total_predicted_return = sum(p_return), households = n()) |>
  mutate(
    naive_allocation = split_in_proportion(total_predicted_return, spendable_budget),
    naive_per_customer = naive_allocation / (households * scale_factor)
  )

household_money <- households |>
  select(household_id, segment, at_risk, p_lapse, annual_margin, retained) |>
  left_join(select(segment_money, segment, flagged_per_customer, others_per_customer),
            by = "segment") |>
  left_join(select(naive_money, segment, naive_per_customer), by = "segment") |>
  mutate(
    my_per_customer = if_else(at_risk, flagged_per_customer, others_per_customer),
    group = case_when(
      p_lapse < sure_returner_cutoff ~ "Sure returners",
      at_risk ~ "Flagged at risk",
      TRUE ~ "Everyone else"
    )
  )

# Where each plan's $900,000 goes: sure returners, flagged, or everyone else.
plan_split <- bind_rows(
  household_money |>
    group_by(group) |>
    summarise(dollars = sum(my_per_customer) * scale_factor) |>
    mutate(plan = "My value-at-risk plan"),
  household_money |>
    group_by(group) |>
    summarise(dollars = sum(naive_per_customer) * scale_factor) |>
    mutate(plan = "Naive plan, money follows who is most likely to return")
)

cat("\nWhere each plan's money goes:\n")
print(plan_split)

# Checkpoint: both plans total the same $900,000.
plan_totals <- plan_split |>
  group_by(plan) |>
  summarise(total = sum(dollars))
stopifnot(all(abs(plan_totals$total - spendable_budget) < 1))

# What the plan recovers and how I would test it -------------------------------

# If outreach brings back save_rate of the margin we expect to lose, this is the margin
# recovered. It is only what retention can win. The plan could also pay off through
# households spending more, which this data cannot measure.
total_value_at_risk <- sum(segment_value_at_risk$segment_value_at_risk)
recovered_margin_one_year <- save_rate * total_value_at_risk
recovered_margin_three_years <- save_rate * total_value_at_risk * 3

cat("\nRecovered margin, 1 year:", round(recovered_margin_one_year),
    " 3 years:", round(recovered_margin_three_years), "\n")
cat("Money split across segments:", spendable_budget, "\n")

# The control group in each segment, and the smallest gap the test could detect.
test_design <- households |>
  group_by(segment) |>
  summarise(households = n(), return_rate = mean(retained)) |>
  mutate(
    customers = households * scale_factor,
    control_customers = round(customers * holdout_share),
    treated_customers = customers - control_customers,
    standard_error = sqrt(return_rate * (1 - return_rate) *
                            (1 / treated_customers + 1 / control_customers)),
    detectable_difference = detectable_difference_z * standard_error
  ) |>
  arrange(factor(segment, levels = segment_order))

cat("\nThe test cell, by segment:\n")
print(test_design, width = 200)

# The sensitivity table (D16) --------------------------------------------------

# Move one setting at a time to the low and high end of its range. The cutoff
# changes with the contact cost, the save rate, and the margin, so the at-risk part
# of the fading cluster changes with it. Every other segment is a whole cluster.
fading_cluster <- unique(households$cluster[households$segment == "Fading, at risk"])

scenario_for <- function(setting, level) {
  scenario_scale <- if (setting == "scale_factor") level else scale_factor
  scenario_margin <- if (setting == "margin") level else margin
  scenario_save <- if (setting == "save_rate") level else save_rate
  scenario_contact <- if (setting == "contact_cost") level else contact_cost
  scenario_years <- if (setting == "value_horizon_years") level else value_horizon_years

  scenario_cutoff <- cost_cutoff_for(scenario_contact, scenario_save, scenario_margin)

  # Re-split the fading cluster at this scenario's cutoff.
  scenario_households <- households |>
    mutate(
      scenario_segment = case_when(
        cluster != fading_cluster ~ as.character(segment),
        p_lapse >= scenario_cutoff ~ "Fading, at risk",
        TRUE ~ "Fading, still steady"
      ),
      scenario_value_at_risk = p_lapse * annual_value * scenario_margin * scenario_scale
    )

  scenario_shares <- scenario_households |>
    group_by(scenario_segment) |>
    summarise(share = sum(scenario_value_at_risk)) |>
    mutate(share = share / sum(share)) |>
    pivot_wider(names_from = scenario_segment, values_from = share)

  bind_cols(
    tibble(
      setting = setting,
      level = level,
      cutoff = scenario_cutoff,
      flagged_in_fading = sum(scenario_households$scenario_segment == "Fading, at risk"),
      recovered_margin = scenario_save * sum(scenario_households$scenario_value_at_risk) *
        scenario_years
    ),
    scenario_shares[segment_order]
  )
}

scenario_rows <- list()
for (row in seq_len(nrow(sensitivity_ranges))) {
  for (end in c("low", "high")) {
    scenario_rows[[length(scenario_rows) + 1]] <- scenario_for(
      sensitivity_ranges$setting[row], sensitivity_ranges[[end]][row]
    ) |>
      mutate(end = end, .after = level)
  }
}

baseline_row <- scenario_for("scale_factor", scale_factor) |>
  mutate(setting = "baseline", end = "baseline", .after = level)

sensitivity <- bind_rows(baseline_row, bind_rows(scenario_rows))

cat("\nSensitivity table:\n")
print(sensitivity, width = 250)

# The capacity cutoff (D13) ----------------------------------------------------

# If the $900,000 pays for the full program at $8 a customer, it reaches this many
# panel households. Flag that many of the riskiest and the cutoff is the lowest risk
# among them.
households_reached <- floor(spendable_budget / scale_factor / full_program_cost)
capacity_cutoff <- sort(households$p_lapse, decreasing = TRUE)[households_reached]

cat("\nHouseholds the full program reaches:", households_reached,
    " Capacity cutoff:", round(capacity_cutoff, 4), "\n")

# The budget table (spec 7.3) --------------------------------------------------

# The words that go with each segment. The numbers inside them come from the tables
# above, so nothing here is typed in by hand.
segment_actions <- c(
  "Occasional shoppers" = "Low-cost emails and a coupon. No mailers or recognition",
  "Fading, still steady" = "A mailer and a store-brand coupon to turn the slide around",
  "Fading, at risk" = "Win-back: mailers, coupons, and emails before they are gone",
  "Growing mid value" = "Cross-sell coupons and a nudge toward more trips",
  "Heavy loyal" = "Recognition for a few, quiet emails for everyone else, no discounts"
)

# How much more is at risk per customer in the fading at-risk segment than elsewhere.
ratio_to_other_segments <- with(
  segment_value_at_risk,
  value_at_risk_per_customer[segment == "Fading, at risk"] /
    mean(value_at_risk_per_customer[segment != "Fading, at risk"])
)

# The justification sentence for one segment. Takes the segment name and its value at
# risk per customer. Gives back one sentence.
justification_for <- function(segment_name, at_risk_per_customer) {
  switch(
    segment_name,
    "Occasional shoppers" = sprintf(
      paste("Very likely to leave but worth little, so $%.2f at risk per customer.",
            "Cheap contact only."),
      at_risk_per_customer),
    "Fading, still steady" = sprintf(
      paste("Spending is falling but they are not flagged, so $%.2f at risk per",
            "customer. Treated like the rest."),
      at_risk_per_customer),
    "Fading, at risk" = sprintf(
      paste("Risk and value are both high here, $%.2f at risk per customer,",
            "about %.1f times the other segments."),
      at_risk_per_customer, ratio_to_other_segments),
    "Growing mid value" = sprintf(
      paste("Room to grow and almost all of them stay, $%.2f at risk per customer.",
            "Money here buys growth I can only test."),
      at_risk_per_customer),
    "Heavy loyal" = sprintf(
      paste("Biggest group and worth the most, but they almost never leave, so",
            "$%.2f at risk per customer."),
      at_risk_per_customer)
  )
}

justifications <- character(nrow(segment_value_at_risk))
for (row in seq_len(nrow(segment_value_at_risk))) {
  justifications[row] <- justification_for(
    as.character(segment_value_at_risk$segment[row]),
    segment_value_at_risk$value_at_risk_per_customer[row]
  )
}

segment_text <- segment_value_at_risk |>
  mutate(
    action = segment_actions[as.character(segment)],
    justification = justifications
  )

budget_rows <- segment_text |>
  transmute(
    segment = as.character(segment),
    customers = customers,
    predicted_return_rate = predicted_return_rate,
    median_annual_spend = median_annual_spend,
    value_at_risk_per_customer = value_at_risk_per_customer,
    action = action,
    allocation = allocation,
    justification = justification
  )

test_row <- tibble(
  segment = "Test and measurement",
  customers = NA_real_,
  predicted_return_rate = NA_real_,
  median_annual_spend = NA_real_,
  value_at_risk_per_customer = NA_real_,
  action = paste0("A random ", round(100 * holdout_share), "% of every segment is held ",
                  "back with no campaign, and the results are measured"),
  allocation = test_reserve,
  justification = "The only way to learn whether the spending causes extra purchases."
)

budget <- bind_rows(budget_rows, test_row) |>
  mutate(percent_of_budget = allocation / total_budget)

# Checkpoints (D15).
stopifnot(sum(budget$allocation) == 1000000)
stopifnot(all(budget$allocation[budget$segment != "Test and measurement"] >= 45000))

cat("\nThe budget table:\n")
print(select(budget, segment, customers, allocation, percent_of_budget), width = 200)
cat("Total:", sum(budget$allocation), "\n")

# Save -------------------------------------------------------------------------

budget_results <- list(
  budget = budget,
  segment_value_at_risk = segment_value_at_risk,
  action_plan = action_plan,
  segment_plan = segment_plan,
  segment_money = segment_money,
  household_money = household_money,
  plan_split = plan_split,
  naive_money = naive_money,
  test_design = test_design,
  sensitivity = sensitivity,
  total_value_at_risk = total_value_at_risk,
  recovered_margin_one_year = recovered_margin_one_year,
  recovered_margin_three_years = recovered_margin_three_years,
  capacity_cutoff = capacity_cutoff,
  households_reached = households_reached,
  floor_applied = floor_applied,
  rounding_leftover = rounding_leftover,
  rounding_segment = as.character(segment_value_at_risk$segment[largest_segment]),
  full_program_cost = full_program_cost,
  sure_returner_cutoff = sure_returner_cutoff,
  total_customers = household_count * scale_factor
)

saveRDS(budget_results, "output/budget_results.rds")
