source("scripts/config.R")

# Viewing the data =============================================================
data(demographics)
data(transactions_sample)
transactions <- transactions_sample                             #renamed transactions
products <- read.csv("data/products_revised_categories.csv",
                     colClasses = c(product_id = "character")
                    )                                           #read revised products data with cleaner categorization


# for (col in names(demographics)) {
#   cat("\nColumn:", col, "\n")
#   print(unique(demographics[[col]]))
# }
# 
# for (col in names(products)) {
#   cat("\nColumn:", col, "\n")
#   print(unique(products[[col]]))
# }
# 
# transactions |>
#   summarise(
#     earliest_date = min(ymd_hms(transaction_timestamp), na.rm = TRUE),
#     latest_date   = max(ymd_hms(transaction_timestamp), na.rm = TRUE)
#   )
# 
# write.csv(transactions, "data/transaction.csv", row.names = FALSE)
write.csv(demographics, "data/demographics.csv", row.names = FALSE)

# Cleaning dataset =============================================================
## 1. Demographic - clean up homeownership data
median_category <- function(x) {                           #Fxn to find median age + income of homeowner
  x <- sort(x[!is.na(x)])
  if (length(x) == 0) return(x[NA_integer_])
  x[floor(length(x) / 2) + 1]
}
median_age <- median_category(demographics$age)            #Find med age + income of homeowner
median_income <- median_category(demographics$income)


demographics <- demographics |>                            #Calculate final homeownership label
  mutate(                                                  #--> probable [value] -> value
    home_ownership_final = case_when(                      #--> predict N/A by whether person is above median age + income of homeowners
      home_ownership == "Probable Renter" ~ "Renter",      #--> else values as is
      home_ownership == "Probable Homeowner" ~ "Homeowner",
      is.na(home_ownership) &
        age > median_age &
        income > median_income ~ "Homeowner",
      
      is.na(home_ownership) ~ "Renter",
      
      TRUE ~ as.character(home_ownership)
    )
  )


## 2. Products data was cleaned up in the department/categorization external to R.
##     Revised dataset was saved to data folder

## 3. Combining dataset
transactions_products <- transactions |>
  left_join(
    products |>
      select(product_id, manufacturer_id, product_type, package_size, department_clean),
    by = "product_id"
  )

demographics_transactions_full <- demographics |>
  select(-household_comp, -home_ownership) |>
  left_join(transactions_products, by = "household_id")

# Get the customer table summary ===============================================
## Graph of recency - distribution of last time shopper visited the store
recency_histogram <- ggplot(customer_table_obs, aes(x = recency_days)) +
  geom_histogram(binwidth = 7, boundary = 0, fill = "steelblue", color = "white") +
  scale_x_continuous(breaks = seq(0, max(customer_table_obs$recency_days) + 7, by = 7)) +
  labs(
    title = "Days since last purchase (as of Oct 1, 2017 cutoff)",
    x = "Recency (days)",
    y = "Number of households"
  ) +
  theme_minimal()

## Graph of the typical time between shops for each customer
household_gaps <- demographics_transactions_observe |>
  mutate(shop_date = lubridate::date(transaction_timestamp)) |>
  distinct(household_id, shop_date) |>
  arrange(household_id, shop_date) |>
  group_by(household_id) |>
  mutate(gap_days = as.numeric(shop_date - lag(shop_date))) |>
  summarise(
    n_shop_days = n(),
    median_gap  = median(gap_days, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(n_shop_days >= 2)          # need 2+ shopping days to have a gap

summary(household_gaps$median_gap)
quantile(household_gaps$median_gap, c(0.5, 0.75, 0.9))

time_bw_shop_histogram <- ggplot(household_gaps, aes(x = median_gap)) +
  geom_histogram(binwidth = 7, boundary = 0, closed = "left",
                 fill = "steelblue", color = "white") +
  scale_x_continuous(breaks = seq(0, max(household_gaps$median_gap) + 7, by = 7)) +
  labs(
    title = "Typical days between shopping trips per household (Jan-Sep 2017)",
    x = "Median gap between shopping days",
    y = "Number of households"
  ) +
  theme_minimal()


## Define feature versus holdout period
tz_tx <- lubridate::tz(demographics_transactions_full$transaction_timestamp)  #timezone conversion
date_cutoff <- ymd("2017-10-01") 
date_cutoff_dt <- as.POSIXct("2017-10-01 00:00:00", tz = tz_tx)


## Separate 
demographics_transactions_observe <- demographics_transactions_full |>   
  filter(transaction_timestamp < date_cutoff_dt)

demographics_transactions_holdout <- demographics_transactions_full |>
  filter(transaction_timestamp >= date_cutoff_dt)


# Part 2: Build a customer-level data set ======================================
## Function to summarize customer data:
create_household_table <- function(data) {
  
  ### Basket/Transaction Discount table
  household_discount <- data |>
    filter(!is.na(basket_id)) |>
    group_by(household_id, basket_id) |>
    summarise(
      basket_discount   = sum(retail_disc, coupon_disc, coupon_match_disc, na.rm = TRUE),
      basket_full_price = sum(sales_value, basket_discount, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      basket_discount_rate = if_else(basket_full_price > 0,
                                     basket_discount / basket_full_price,
                                     NA_real_)
    ) |>
    group_by(household_id) |>
    summarise(
      avg_discount_rate      = mean(basket_discount_rate, na.rm = TRUE),  # avg % saved per transaction
      pct_baskets_discounted = mean(basket_discount > 0),                 # share of trips with any discount
      .groups = "drop"
    )
  
  
  ### Househouse summary table
  household_table <- data |>
    group_by(household_id) |>
    summarise(
      # Demographic features
      age = first(age),
      income = first(income),
      home_ownership = first(home_ownership_final),
      marital_status = first(marital_status),
      household_size = first(household_size),
      kids_count = first(kids_count),
      
      # Transaction frequency features
      num_transactions = n_distinct(basket_id),                      #Frequency of visiting by purchases
      num_weeks = n_distinct(week),                                  #Frequency of visiting by time
      last_purchase_date = max(transaction_timestamp, na.rm = TRUE), 
      recency_days = as.numeric(date_cutoff - lubridate::date(last_purchase_date)) - 1,  #lubridate to deal with timezone conversion
      
      # Spending features
      total_spending = sum(sales_value, na.rm = TRUE),
      
      total_discount = sum(retail_disc, na.rm = TRUE) +
        sum(coupon_disc, na.rm = TRUE) +
        sum(coupon_match_disc, na.rm = TRUE),
      
      avg_transaction_spending = total_spending / num_transactions,
      
      # Product diversity
      num_product_types = n_distinct(product_type),
      num_departments = n_distinct(department_clean),
      
      .groups = "drop"
    )  |>
    left_join(household_discount, by = "household_id")               #Add discount info
  
  return(household_table)
}

# Observed Customer Data
customer_table_obs = create_household_table(demographics_transactions_observe)
customer_table_obs |> slice_sample(n=10)

write.csv(customer_table_obs, "data/customer_table_obs.csv", row.names = FALSE)
write.csv(demographics_transactions_holdout, "data/demographics_transactions_holdout.csv", row.names = FALSE)

