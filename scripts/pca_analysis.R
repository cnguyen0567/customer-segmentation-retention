source("scripts/config.R")

# Data =========================================================================
customer_table_obs <- read.csv("data/customer_table_obs.csv")
cj_demo <- completejourney::demographics

# Prepare the data =============================================================
rate_variables <- c(                                    #Variables for PCA. Note, pick
  "num_transactions",                                   #--> variables on customers behavior
  "num_weeks",                                          #--> not variables on customers identifier (use this for segment customer behavior later)
  "total_spending",
  "avg_discount_rate",
  "avg_transaction_spending",
  "num_product_types",
  "num_departments",
  "recency_days"
)

customer_pca_data <- customer_table_obs |>              #Create the pca table
  select(all_of(rate_variables)) |>
  select(where(~ sd(.x, na.rm = TRUE) > 0))

# Correlation matrix ===========================================================
cor_table <- cor(customer_pca_data) |> round(2)         #calculate correlation (round to 2)

cor_table |>                                            #visualize matrix
  as.data.frame() |>
  rownames_to_column("variable1") |>
  pivot_longer(
    -variable1,
    names_to = "variable2",
    values_to = "correlation"
  ) |>
  ggplot(aes(variable1, variable2, fill = correlation)) +
  geom_tile() +
  geom_text(aes(label = round(correlation, 2))) +
  scale_fill_gradient2(
    low = "red",
    mid = "white",
    high = "steelblue",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  coord_fixed() +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  labs(
    title = "Customer Behavior Correlation Matrix",
    x = NULL,
    y = NULL
  )

# Running PCA ==================================================================
pca_data <- prcomp(
  customer_pca_data,
  center = TRUE,
  scale. = TRUE
)

# PCA Analysis =================================================================
## Get scree plot to identify the PCs to keep
pca_summary <- summary(pca_data)

fviz_eig(
  pca_data,
  addlabels = TRUE,
  ylim = c(0, 100)
)

#choose these PCs based on scree plot (elbow at pc2 + pc2-4 are quite slimiar) + co-linearity plots. Results written to config.R


## Visualize the PCs
pca_data$rotation |>                            #Rotation is the PC matrix results. pc_data = variance table + rotation
  round(3) |>
  as.data.frame() |>
  rownames_to_column("variable") |>
  select(variable, all_of(selected_pc)) |>
  pivot_longer(
    cols = -variable,
    names_to = "PC",
    values_to = "loading"
  ) |>
  ggplot(aes(
      x = factor(PC, levels = selected_pc),
      y = fct_rev(fct_inorder(variable)),
      fill = loading
      )) +
  geom_tile(color = "white", linewidth = 1.5) +
  geom_text(aes(label = sprintf("%.2f", loading)), size = 4) +
  scale_fill_gradient2(
    low = "#E57373",
    mid = "white",
    high = "#6488DF",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  scale_x_discrete(position = "top") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black"),
    legend.position = "bottom"
  ) +
  labs(
    title = "PCA Loading Matrix",
    x = NULL,
    y = NULL,
    fill = "Loading"
  )

# Assign PCs to customers =====================================================
## Table
customer_pca_scores <- pca_data$x |>             #pca_data$x = PC scores for each customer
  as.data.frame() |>
  select(all_of(selected_pc)) |>                 #--> keep just the selected PCs
  bind_cols(                                     #--> bind_cols() combines two tables horizontally, by row position.
    customer_table_obs |>
      mutate(
        age            = factor(age,            levels = levels(cj_demo$age),            ordered = TRUE),
        income         = factor(income,         levels = levels(cj_demo$income),         ordered = TRUE),
        household_size = factor(household_size, levels = levels(cj_demo$household_size), ordered = TRUE),
        kids_count     = factor(kids_count,     levels = levels(cj_demo$kids_count),     ordered = TRUE)
      )
  ) |>
  relocate(all_of(selected_pc), .after = last_col())

## Visualization
plot_pc1_vs_others <- function(data, demo) {
  other_pcs <- setdiff(selected_pc, "PC1")
  
  long <- data |>
    filter(!is.na(.data[[demo]])) |>
    pivot_longer(all_of(other_pcs), names_to = "PC", values_to = "score") |>
    mutate(PC = factor(PC, levels = other_pcs))
  
  centroids <- long |>                                        # group means per panel
    group_by(PC, group = .data[[demo]]) |>
    summarise(PC1 = mean(PC1), score = mean(score), .groups = "drop")
  
  ggplot(long, aes(x = PC1, y = score, color = .data[[demo]])) +
    geom_hline(yintercept = 0, color = "grey80") +
    geom_vline(xintercept = 0, color = "grey80") +
    geom_point(alpha = 0.35, size = 1.2) +
    geom_point(data = centroids,
               aes(x = PC1, y = score, fill = group),
               shape = 21, size = 4, color = "black", inherit.aes = FALSE) +
    facet_wrap(~ PC, scales = "free_y",
               labeller = as_labeller(\(x) paste("PC1 vs", x))) +
    scale_fill_viridis_d() +
    theme_minimal() +
    labs(title = paste("PC1 vs other PCs by", str_replace_all(demo, "_", " ")),
         x = "PC1", y = "PC score",
         color = str_replace_all(demo, "_", " "),
         fill  = str_replace_all(demo, "_", " "))
}

#plot_pc1_vs_others(customer_pca_scores, "age")

# Export Results ===============================================================
if (!exists("skip_export")) {
  write.csv(customer_pca_scores, "data/customer_pca_scores.csv", row.names = FALSE)

}
