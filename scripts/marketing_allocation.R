source("scripts/config.R")

# Data =========================================================================
## Created at the end of logistic_regression_analysis.R:
##   data/final_glm.rds  (chosen model)   data/model_df.csv  (features + November outcome)
final_model      <- readRDS("data/final_glm.rds")
model_df         <- read.csv("data/model_df.csv") |> mutate(cluster = factor(cluster))
customer_segment <- read.csv("data/customer_segment.csv") |>
  mutate(cluster = factor(cluster)) |>
  select(cluster, segment_name)

budget_total <- 1e6


# Score every customer =========================================================
## Model was evaluated on the test set in Part 6; here it is only used to rank/score
model_df$pred_prob <- predict(final_model, newdata = model_df, type = "response")


# Segment evidence =============================================================
segment_evidence <- model_df |>
  group_by(cluster) |>
  summarise(
    n_customers       = n(),
    pred_return       = mean(pred_prob),                          # model-predicted return rate
    obs_return        = mean(retained),                           # actual November return rate
    med_spend         = median(total_spending),                   # value measure (Jan-Sep)
    total_spend       = sum(total_spending),
    spend_at_risk     = sum(total_spending * (1 - pred_prob)),    # value expected to be lost
    med_discount_rate = median(avg_discount_rate),                # proxy for promo responsiveness
    .groups = "drop"
  ) |>
  mutate(
    pct_customers = n_customers   / sum(n_customers),
    pct_spend     = total_spend   / sum(total_spend),
    pct_at_risk   = spend_at_risk / sum(spend_at_risk)
  ) |>
  left_join(customer_segment, by = "cluster")


# Allocation (judgment, informed by segment_evidence) ===========================
## Tiers: Grow = 2, 3 (65%) | Protect = 4 (15%) | Low-touch = 1 (15%) | Diagnose = 5 (5%)
allocation <- tribble(
  ~cluster, ~tier,       ~marketing_action,                                                   ~pct_budget, ~justification,
  "2",      "Grow",      "Personalized discounts + cross-category offers",                     0.40,        "Biggest growth lever: 29% of households and 36% of spend, discount-responsive, room to widen baskets",
  "3",      "Grow",      "Visit incentives (e.g. spend-across-visits rewards)",                0.25,        "Largest baskets but average trip frequency; each extra visit adds high value",
  "4",      "Protect",   "Personalized messages from purchase history; loyalty perks",         0.15,        "9% of households but 24% of spend; likely to return anyway, so protect with non-price perks, not blanket discounts",
  "1",      "Low-touch", "Automated low-cost contact: email/app coupons, seasonal reminders",  0.15,        "Largest group (36%) but only 16% of spend; cheap automated reach, no costly outreach",
  "5",      "Diagnose",  "Market survey to understand lapse + targeted win-back test",         0.05,        "5% of households, 2% of spend; fund learning and a measured test, not a big campaign"
) |>
  mutate(cluster = factor(cluster))

stopifnot(isTRUE(all.equal(sum(allocation$pct_budget), 1)))


# Budget table =================================================================
budget_table <- segment_evidence |>
  left_join(allocation, by = "cluster") |>
  mutate(
    allocation           = budget_total * pct_budget,
    allocation_per_cust  = allocation / n_customers,
    budget_vs_cust_share = pct_budget / pct_customers              # >1 = over-invested per head
  ) |>
  transmute(
    cluster, segment_name, tier, n_customers,
    pct_customers        = round(100 * pct_customers, 1),
    pred_return          = round(pred_return, 3),
    obs_return           = round(obs_return, 3),
    med_spend            = round(med_spend, 2),
    pct_spend            = round(100 * pct_spend, 1),
    pct_at_risk          = round(100 * pct_at_risk, 1),
    marketing_action,
    justification,
    allocation,
    pct_budget           = round(100 * pct_budget, 1),
    allocation_per_cust  = round(allocation_per_cust, 0),
    budget_vs_cust_share = round(budget_vs_cust_share, 2)
  ) |>
  arrange(desc(allocation), desc(med_spend))

budget_table


# Export Results ===============================================================
write.csv(budget_table, "data/budget_table.csv", row.names = FALSE)
