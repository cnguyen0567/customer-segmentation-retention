source("scripts/config.R")

# Data =========================================================================
customer_table_obs  <- read.csv("data/customer_table_obs.csv")
customer_pca_scores <- read.csv("data/customer_pca_scores.csv")   #exported at end of pca_analysis.R

selected_pc <- c("PC1", "PC2", "PC3")             #same PCs kept in pca_analysis.R

kmeans_data <- customer_pca_scores |>             #k-means input = PC scores only (no ID column)
  select(all_of(selected_pc))                     #--> do NOT re-scale: PC1 should carry more weight than PC3
                                                  #--> because it explains more variance

# Choose k =====================================================================
set.seed(167)                                     #k-means starts from random centers -> fix the seed

## Elbow method: total within-cluster sum of squares for k = 1..10
fviz_nbclust(
  kmeans_data,
  kmeans,
  method = "wss",
  k.max = 10,
  nstart = 25
) +
  labs(title = "Elbow Method: Within-Cluster Sum of Squares")

## Silhouette method: how well each customer fits its own cluster vs the next closest
fviz_nbclust(
  kmeans_data,
  kmeans,
  method = "silhouette",
  k.max = 10,
  nstart = 25
) +
  labs(title = "Silhouette Method: Average Silhouette Width")

k_final <- 4                                      #<-- set this from the elbow + silhouette plots above

# Run k-means ==================================================================
set.seed(167)
kmeans_fit <- kmeans(
  kmeans_data,
  centers = k_final,
  nstart = 25,                                    #try 25 random starts, keep the best one
  iter.max = 100
)

kmeans_fit$size                                   #customers per cluster
kmeans_fit$betweenss / kmeans_fit$totss           #share of variance explained by the clustering

## Attach cluster labels to customers
customer_clusters <- customer_pca_scores |>
  mutate(cluster = factor(kmeans_fit$cluster))    #same row order as kmeans_data

# Visualize clusters in PC space ===============================================
customer_clusters |>
  ggplot(aes(PC1, PC2, color = cluster)) +
  geom_point(alpha = 0.6) +
  stat_ellipse(linewidth = 0.8) +
  theme_minimal() +
  labs(
    title = "Customer Clusters on the First Two Principal Components",
    color = "Cluster"
  )

customer_clusters |>                              #PC3 view, since PC3 was kept too
  ggplot(aes(PC1, PC3, color = cluster)) +
  geom_point(alpha = 0.6) +
  stat_ellipse(linewidth = 0.8) +
  theme_minimal() +
  labs(
    title = "Customer Clusters: PC1 vs PC3",
    color = "Cluster"
  )

# Profile clusters with ORIGINAL variables =====================================
rate_variables <- c(                              #same behavioral variables used in PCA
  "num_transactions",
  "num_weeks",
  "total_spending",
  "total_discount",
  "avg_transaction_spending",
  "num_product_types",
  "num_departments",
  "recency_days"
)

customer_profile <- customer_table_obs |>         #join by ID (safer than relying on row order)
  inner_join(
    customer_clusters |> select(household_id, cluster),
    by = "household_id"
  )

## 1. Behavioral profile: mean of each original variable by cluster
cluster_behavior <- customer_profile |>
  group_by(cluster) |>
  summarise(
    n_customers = n(),
    pct_customers = round(100 * n() / nrow(customer_profile), 1),
    across(all_of(rate_variables), ~ round(mean(.x, na.rm = TRUE), 1)),
    .groups = "drop"
  )

cluster_behavior

## 2. Heatmap: cluster means in standardized units (z-scores)
##    --> shows which variables are above / below the overall average for each cluster
customer_profile |>
  mutate(across(all_of(rate_variables), ~ as.numeric(scale(.x)))) |>
  group_by(cluster) |>
  summarise(across(all_of(rate_variables), mean), .groups = "drop") |>
  pivot_longer(-cluster, names_to = "variable", values_to = "z_mean") |>
  ggplot(aes(cluster, fct_rev(factor(variable, levels = rate_variables)), fill = z_mean)) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = sprintf("%.2f", z_mean)), size = 4) +
  scale_fill_gradient2(
    low = "#E57373",
    mid = "white",
    high = "#6488DF",
    midpoint = 0
  ) +
  scale_x_discrete(position = "top") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black"),
    legend.position = "bottom"
  ) +
  labs(
    title = "Cluster Profiles (standardized means of original variables)",
    x = "Cluster",
    y = NULL,
    fill = "Mean z-score"
  )

## 3. Demographic profile: share of each category within each cluster
##    (demographics were NOT used to build the clusters -> this describes who is in them)
demo_variables <- c("age", "income", "home_ownership", "marital_status",
                    "household_size", "kids_count")

cluster_demographics <- customer_profile |>
  select(cluster, all_of(demo_variables)) |>
  mutate(across(all_of(demo_variables), as.character)) |>
  pivot_longer(-cluster, names_to = "variable", values_to = "category") |>
  count(cluster, variable, category) |>
  group_by(cluster, variable) |>
  mutate(pct = round(100 * n / sum(n), 1)) |>
  ungroup()

cluster_demographics |>
  ggplot(aes(cluster, pct, fill = category)) +
  geom_col(position = "fill") +
  facet_wrap(~ variable) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  labs(
    title = "Demographic Mix by Cluster",
    x = "Cluster",
    y = "Share of customers",
    fill = NULL
  )

# Export =======================================================================
write.csv(
  customer_clusters |> select(household_id, cluster),
  "data/customer_clusters.csv",
  row.names = FALSE
)
