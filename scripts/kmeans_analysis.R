source("scripts/config.R")

# Data =========================================================================
customer_pca_scores <- read.csv("data/customer_pca_scores.csv")
cj_demo <- completejourney::demographics


## Prepare the data for k-means analysis ======================================
kmeans_data <- customer_pca_scores |>             #k-means input = PC scores only (no ID column)
  select(all_of(selected_pc))                           


# Choose k =====================================================================
## Elbow method: total within-cluster sum of squares for k = 1..10
set.seed(seed)
fviz_nbclust(
  kmeans_data,
  kmeans,
  method = "wss",
  k.max = 10,
  nstart = 25
) +
  geom_text(
    aes(x = clusters, y = y, label = round(y, 0)),  #data label = WSS at each k
    vjust = -1,                                     
    size = 3.5
  ) +
  theme(
    panel.grid.major = element_line(color = "grey93")
  ) +
  labs(title = "Elbow Method: Within-Cluster Sum of Squares")

## Silhouette method: how well each customer fits its own cluster vs the next closest
set.seed(seed)
fviz_nbclust(
  kmeans_data,
  kmeans,
  method = "silhouette",
  k.max = 10,
  nstart = 25
) +
  geom_text(
    aes(x = clusters, y = y, label = round(y, 2)),  #data label = silhouette at each k
    vjust = -1,                                     
    size = 3.5
  ) +
  theme(
    panel.grid.major = element_line(color = "grey93")
  ) +
  labs(title = "Silhouette Method: Average Silhouette Width")

## Diagnostics table
customer_dist <- dist(kmeans_data)                  #distances between customers in PC space

set.seed(seed)
customer_k_diagnostics <- map_dfr(1:10, function(k) {
  model <- kmeans(kmeans_data, centers = k, nstart = 25)
  tibble(
    k = k,
    
    cluster_sizes = paste(sort(model$size, decreasing = TRUE), collapse = " / "),  #e.g. "412 / 389"
    smallest_pct = round(100 * min(model$size) / sum(model$size), 1),              #flag tiny clusters
    
    total_withinss = model$tot.withinss,
    variation_explained = round(model$betweenss / model$totss, 3),
    avg_silhouette = if (k == 1) NA_real_                                          #silhouette undefined for 1 cluster
    else mean(silhouette(model$cluster, customer_dist)[, "sil_width"])
  )
}) |>
  mutate(
    wss_drop = lag(total_withinss) - total_withinss,                              #total_withinss drop versus previous
    variation_gain = round(variation_explained - lag(variation_explained), 3)               #var gain vs previous k
  )


## Stability analysis across random starts =====================================
adjusted_rand <- function(a, b) {                 #ARI: agreement between two clusterings
  tab      <- table(a, b)                         #--> 1 = same groups, ~0 = chance
  pairs    <- function(x) sum(choose(x, 2))
  index    <- pairs(tab)
  expected <- pairs(rowSums(tab)) * pairs(colSums(tab)) / choose(sum(tab), 2)
  max_idx  <- (pairs(rowSums(tab)) + pairs(colSums(tab))) / 2
  (index - expected) / (max_idx - expected)
}

n_reruns <- 50                                                            #rerun the kmeans cluster 50x to test convergence

customer_k_stability <- map_dfr(2:10, function(k) {
  set.seed(seed)
  reference <- kmeans(kmeans_data, centers = k, nstart = 25)              #best solution for this k: reference
  
  reruns <- map(1:n_reruns, function(s) {                                 #rerun with random start
    set.seed(seed + s)
    kmeans(kmeans_data, centers = k, nstart = 1)                          #single random start
  })
  
  ari <- map_dbl(reruns, ~ adjusted_rand(.x$cluster, reference$cluster)) #score each reruns against reference
  wss <- map_dbl(reruns, ~ .x$tot.withinss)
  
  tibble(
    k = k,
    mean_ari = round(mean(ari), 3),                             #avg agreement with best solution
    min_ari  = round(min(ari), 3),                              #worst run
    pct_runs_best = round(100 * mean(abs(wss - reference$tot.withinss) < 1e-6))  #% runs finding the best solution
  )
})


## Add to diagnostics table
customer_k_diagnostics <- customer_k_diagnostics |>
  left_join(customer_k_stability, by = "k")


# k-means model ================================================================
set.seed(seed)
kmeans_fit <- kmeans(
  kmeans_data,
  centers = k_final,
  nstart = 25,                                    #try 25 random starts, keep the best one
  iter.max = 100
)

set.seed(seed)
kmeans_k3 <- kmeans(kmeans_data, centers = 3, nstart = 25, iter.max = 100)

set.seed(seed)
kmeans_k4 <- kmeans(kmeans_data, centers = 4, nstart = 25, iter.max = 100)

# Attach cluster labels to customers ===========================================
customer_clusters <- customer_pca_scores |>
  mutate(
    age            = factor(age,            levels = levels(cj_demo$age),            ordered = TRUE),
    income         = factor(income,         levels = levels(cj_demo$income),         ordered = TRUE),
    household_size = factor(household_size, levels = levels(cj_demo$household_size), ordered = TRUE),
    kids_count     = factor(kids_count,     levels = levels(cj_demo$kids_count),     ordered = TRUE)
  ) |>
  mutate(cluster = factor(kmeans_fit$cluster))    #same row order as kmeans_data


# Visuals ======================================================================
customer_clusters |>
  ggplot(aes(PC1, PC2, color = cluster)) +
  geom_point(alpha = 0.6) +
  stat_ellipse(level = 0.75,linewidth = 0.8) +
  theme_minimal() +
  labs(
    title = "Customer Clusters on PC1 vs PC2",
    color = "Cluster"
  )

customer_clusters |>                              
  ggplot(aes(PC1, PC3, color = cluster)) +
  geom_point(alpha = 0.6) +
  stat_ellipse(level = 0.75, linewidth = 0.8) +
  theme_minimal() +
  labs(
    title = "Customer Clusters on PC1 vs PC3",
    color = "Cluster"
  )

customer_clusters |>                              
  ggplot(aes(PC1, PC4, color = cluster)) +
  geom_point(alpha = 0.6) +
  stat_ellipse(level = 0.75, linewidth = 0.8) +
  theme_minimal() +
  labs(
    title = "Customer Clusters on PC1 vs PC4",
    color = "Cluster"
  )


plot_cluster_demo <- function(data, demo) {
  d <- data |> filter(!is.na(.data[[demo]]))
  
  by_cluster <- d |>
    count(cluster, group = .data[[demo]]) |>
    group_by(cluster) |>
    mutate(prop = n / sum(n)) |>
    ungroup() |>
    mutate(cluster = as.character(cluster))
  
  overall <- d |>
    count(group = .data[[demo]]) |>
    mutate(prop = n / sum(n), cluster = "All")
  
  bind_rows(by_cluster, overall) |>
    mutate(cluster = factor(cluster, levels = c(levels(data$cluster), "All"))) |>
    ggplot(aes(x = cluster, y = prop, fill = group)) +
    geom_col(width = 0.75, color = "white") +
    scale_y_continuous(labels = scales::percent) +
    theme_minimal() +
    labs(title = paste("Cluster makeup by", str_replace_all(demo, "_", " ")),
         x = "Cluster", y = "Share of customers",
         fill = str_replace_all(demo, "_", " "))
}

plot_cluster_demo(customer_clusters, "marital_status")



# Export Data ==================================================================
if (!exists("skip_export")) {
  write.csv(customer_clusters, "data/customer_clusters.csv", row.names = FALSE)
}

