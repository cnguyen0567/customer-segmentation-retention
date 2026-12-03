source("scripts/config.R")

# Data =========================================================================
customer_clusters <- read.csv("data/customer_clusters.csv")


# Segment names + PC descriptions ==============================================
segment_names <- tribble(                                  #description of each cluster
  ~cluster, ~segment,
  "4", "High engagement, diverse in frequent small cart or large cart purchases",
  "2", "Moderate engagement, small cart w discount purchases",
  "1", "Low engagement, small cart w discount purchases",
  "3", "Avg engagement, large cart purchases",
  "5", "Lapsed customers, unmotivated by discount"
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
  left_join(segment_names, by = "cluster") |>                  #add the description
  relocate(segment, .after = mean_PC4)                         #place it right after mean_PC4



# Export Results ===============================================================
if (!exists("skip_export")) {
  write.csv(customer_segment, "data/customer_segment.csv", row.names = FALSE)
}

