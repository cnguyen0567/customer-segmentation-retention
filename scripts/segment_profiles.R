source("scripts/config.R")

# Data =========================================================================
customer_clusters <- read.csv("data/customer_clusters.csv")


# Segment names + PC descriptions ==============================================
segment <- tribble(
  ~cluster, ~segment_name, ~segment_description, ~strategy,
  
  "4", "Highly Engaged Shoppers",
  "High engagement, diverse basket sizes",
  "Protect: Loyalty and personalized offer and early access; avoid blanket discounts",
  
  "2", "Occasional Bargain Shoppers",
  "Moderate engagement, small baskets with discounts",
  "Grow: Personalized discounts and cross-selling to increase value",
  
  "1", "Infrequent Bargain Shoppers",
  "Low engagement, small baskets with discounts",
  "Low-touch grow: Low-cost or automated communication",
  
  "3", "Large-Basket Shoppers",
  "Average engagement, large baskets",
  "Increase visit frequency: frequent incentives to promote visits",
  
  "5", "Lapsed Shoppers",
  "Low recent engagement, low discount usage",
  "Diagnose: Use market survey and a carefully targeted win-back campaign"
)


# Summarise each segment =======================================================
summarise_segments <- function(data) {
  data |>
    summarise(
      
      # PC scores
      mean_PC1 = mean(PC1),
      mean_PC2 = mean(PC2),
      mean_PC3 = mean(PC3),
      mean_PC4 = mean(PC4),
      
      # Number of data
      n_customers = n(),
      
      # Behaviors
      med_num_transaction = median(num_transactions),          #number of baskets
      med_num_week = median(num_weeks),                        #number of weeks
      med_total_spending = median(total_spending),             #M: total spend
      
      med_avg_transaction_spending = median(avg_transaction_spending),           #spend per trip
      med_recency_days = median(recency_days),                 #days since last purchase
      
      med_num_departments = median(num_departments),           #breadth
      med_num_products = median(num_product_types),            #breadth
      med_discount_rate = median(avg_discount_rate),           #avg discount rate

      .groups = "drop"
    )
}

customer_segment <- customer_clusters |>
  group_by(cluster) |>
  summarise_segments() |>
  mutate(
    cluster = as.character(cluster),                           #match the tribble's character key
    pct_customers = round(100 * n_customers / sum(n_customers), 2)
  ) |>
  left_join(segment, by = "cluster") |>                  #add the description
  relocate(segment_name, segment_description, strategy, .after = mean_PC4)                         #place it right after mean_PC4



# Export Results ===============================================================
if (!exists("skip_export")) {
  write.csv(customer_segment, "data/customer_segment.csv", row.names = FALSE)
}

