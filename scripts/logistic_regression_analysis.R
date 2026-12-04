source("scripts/config.R")

# Data =========================================================================
customer_clusters <- read.csv("data/customer_clusters.csv")
demographics_transactions_holdout <- read.csv("data/demographics_transactions_holdout.csv")

# Build retained data ==========================================================
# % of customer return is quite high + most return in less than 2 weeks. P(return in 3 months) is nearly 1
# So modified question to predict if customer return in November (smaller window). November marketing campaign
# Skip Oct as "break/research period"

if (!exists("tz_tx")) tz_tx <- "UTC"   # tz_tx is set in customer_dataset.R; fallback when run standalone

nov_start <- as.POSIXct("2017-11-01 00:00:00", tz = tz_tx)
nov_end   <- as.POSIXct("2017-12-01 00:00:00", tz = tz_tx)

holdout_households <- demographics_transactions_holdout |>
  filter(transaction_timestamp >= nov_start,
         transaction_timestamp <  nov_end) |>
  distinct(household_id) |>
  mutate(retained = 1L)

model_df <- customer_clusters |>
  left_join(holdout_households, by = "household_id") |>
  mutate(
    retained = coalesce(retained, 0L),
    cluster  = factor(cluster)
  )

# Prep train versus test data ==================================================
set.seed(seed)

split <- initial_split(model_df, prop = 0.7, strata = retained)  # makes the split, stratified by retained so we have mixed of both in 2 sets (since retained = 1 is 80%)
train_data <- training(split)   # pulls out the 70%
test_data  <- testing(split)    # pulls out the 30%

# Function: fit a glm + all evaluation results  ================================
run_glm <- function(formula,
                    train,
                    test,
                    name = deparse(formula),
                    cutoff = 0.5,
                    thresholds = c(0.5, 0.80, 0.85, 0.88, 0.90, 0.92),
                    show_plots = TRUE) {

  ## glm
  model <- glm(formula, data = train, family = binomial)

  coef_table <- round(cbind(coef(summary(model)),
                            odds_ratio = exp(coef(model))), 3)

  ## Multicollinearity
  # Aliased = perfect collinearity: glm drops the term and returns NA for it
  aliased   <- names(coef(model))[is.na(coef(model))]
  vif_table <- NULL                               # default: no VIF table
  n_terms   <- length(attr(terms(model), "term.labels"))

  if (length(aliased) > 0) {
    warning(name, ": aliased (perfectly collinear) terms dropped: ",
            paste(aliased, collapse = ", "))
  } else if (n_terms >= 2) {                      # VIF needs >= 2 predictors
    vif_table <- tryCatch(
      round(car::vif(model), 2),                  # factor terms (cluster) get GVIF
      error = function(e) {
        warning(name, ": VIF not computed - ", conditionMessage(e))
        NULL
      }
    )
  }

  ## Prediction
  test$pred_prob <- predict(model, newdata = test, type = "response")

  ## ROC-AUC
  roc_obj <- roc(response = test$retained, predictor = test$pred_prob,
                 levels = c(0, 1), direction = "<", quiet = TRUE)
  auc_val <- as.numeric(auc(roc_obj))

  ## Confusion matrix at the chosen cutoff
  test$pred_class <- ifelse(test$pred_prob >= cutoff, 1, 0)
  cm <- table(Predicted = factor(test$pred_class, levels = c(0, 1)),
              Actual    = factor(test$retained,   levels = c(0, 1))
              )

  TP <- sum(test$pred_class == 1 & test$retained == 1)
  TN <- sum(test$pred_class == 0 & test$retained == 0)
  FP <- sum(test$pred_class == 1 & test$retained == 0)
  FN <- sum(test$pred_class == 0 & test$retained == 1)

  metrics <- c(accuracy    = (TP + TN) / nrow(test),
               sensitivity = TP / (TP + FN),     # % of returners correctly flagged
               specificity = TN / (TN + FP),     # % of NON-returners correctly flagged
               precision   = TP / (TP + FP))     # of those predicted to return, % who did

  ## Find cuttoff rate - Gain table
  gain_df <- test |>
    arrange(desc(pred_prob)) |>                  # most likely to return first
    mutate(pct_contacted       = row_number() / n(),
           pct_retained_caught = cumsum(retained) / sum(retained))

  gain_table <- gain_df |>
    filter(row_number() %in% round(c(0.1, 0.2, 0.3, 0.5) * n())) |>
    transmute(pct_contacted, pct_retained_caught,
              lift = pct_retained_caught / pct_contacted)

  ## Find cuttoff rate - Metrics at a range of cutoffs
  cutoff_table <- coords(roc_obj, x = thresholds, input = "threshold",
                         ret = c("threshold", "sensitivity", "specificity", "ppv", "npv"))

  ## Find cuttoff rate - Statistically "best" cutoff (Youden)
  best_cutoff  <- coords(roc_obj, x = "best", best.method = "youden",
                         ret = c("threshold", "sensitivity", "specificity", "ppv", "npv"))

  ## Calibration
  calib_df <- test |>
    mutate(bin = ntile(pred_prob, 5)) |>         # 5 equal-size groups
    group_by(bin) |>
    summarise(n         = n(),
              mean_pred = mean(pred_prob),
              obs_rate  = mean(retained),
              se        = sqrt(obs_rate * (1 - obs_rate) / n),
              .groups   = "drop")

  ## Brier score: average squared error of the probabilities (lower = better)
  brier <- mean((test$pred_prob - test$retained)^2)


  ## Plots (stored in the result; printed if show_plots = TRUE)
  plots <- list(
    roc = ggroc(roc_obj, legacy.axes = TRUE, color = "steelblue", linewidth = 1) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      annotate("text", x = 0.7, y = 0.2, label = sprintf("AUC = %.3f", auc_val)) +
      labs(title = paste0(name, ": ROC curve (test set)"),
           x = "1 - Specificity", y = "Sensitivity") +
      theme_minimal(),

    gain = ggplot(gain_df, aes(x = pct_contacted, y = pct_retained_caught)) +
      geom_line(color = "steelblue", linewidth = 1) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      scale_x_continuous(labels = scales::percent, breaks = seq(0, 1, 0.1)) +
      scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.1)) +
      labs(title = paste0(name, ": Gain chart, November returners (test set)"),
           x = "% of customers contacted (least at-risk first)",
           y = "% of returners captured") +
      theme_minimal(),

    calibration = ggplot(calib_df, aes(x = mean_pred, y = obs_rate)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      geom_errorbar(aes(ymin = pmax(obs_rate - 1.96 * se, 0),
                        ymax = pmin(obs_rate + 1.96 * se, 1)),
                    width = 0.01, color = "grey40") +
      geom_point(size = 3, color = "steelblue") +
      geom_line(color = "steelblue") +
      coord_equal(xlim = c(0.5, 1), ylim = c(0.5, 1)) +
      labs(title = paste0(name, ": Calibration plot (test set)"),
           x = "Mean predicted probability of returning",
           y = "Observed return rate") +
      theme_minimal()
  )
  if (show_plots) walk(plots, print)

  list(name = name, model = model, coef_table = coef_table, vif = vif_table,
       aliased = aliased, roc = roc_obj, auc = auc_val, confusion = cm,
       metrics = metrics, gain_table = gain_table, cutoff_table = cutoff_table,
       best_cutoff = best_cutoff, calibration = calib_df, brier = brier,
       predictions = test, plots = plots)
}

# Models =======================================================================

rfm_terms <- "recency_days + num_transactions + total_spending + avg_transaction_spending + avg_discount_rate"
pc_terms  <- paste(selected_pc, collapse = " + ")                             # PC1 + PC2 + PC3 + PC4 (from config.R)

formulas <- list(
  A_rfm          = as.formula(paste("retained ~", rfm_terms)),                # baseline: purchase behaviors
  B_pca          = as.formula(paste("retained ~", pc_terms)),                 # PCA scores instead of raw variables
  C_cluster      = retained ~ cluster,                                        # segment only
  D_rfm_cluster  = as.formula(paste("retained ~", rfm_terms, "+ cluster")),   # does segment add info beyond RFM?
  E_pca_cluster  = as.formula(paste("retained ~", pc_terms,  "+ cluster"))    # does segment add info beyond PCs?
)


# Run all models ===============================================================
results <- imap(formulas, ~ run_glm(.x, train_data, test_data, name = .y, show_plots = FALSE))


# Individual model results ====================================================
# Each element of `results` holds everything computed for that model:
#   $model        fitted glm object (use summary(), anova(), etc.)
#   $coef_table   coefficients, SE, z, p-value, odds ratio
#   $vif          VIF / GVIF table (NULL if < 2 predictors or aliased terms)
#   $aliased      names of terms dropped for perfect collinearity
#   $roc, $auc    pROC object and AUC on the test set
#   $confusion    confusion matrix at `cutoff`
#   $metrics      accuracy, sensitivity, specificity, precision at `cutoff`
#   $gain_table   % returners captured + lift at 10/20/30/50% contacted
#   $cutoff_table sensitivity, specificity, ppv, npv at several thresholds
#   $best_cutoff  Youden-optimal threshold and its metrics
#   $calibration  calibration bins (mean predicted vs observed)
#   $brier        Brier score
#   $predictions  test set with pred_prob and pred_class
#   $plots        $roc, $gain, $calibration (ggplot objects)


# Compare models ===============================================================
## Build one row per model from the stored results
model_comparison <- map_dfr(results, function(r) {
  tibble(
    model       = r$name,
    n_params    = sum(!is.na(coef(r$model))),
    AUC         = r$auc,
    brier       = r$brier,
    accuracy    = r$metrics[["accuracy"]],
    sensitivity = r$metrics[["sensitivity"]],
    specificity = r$metrics[["specificity"]],
    precision   = r$metrics[["precision"]],
    best_cutoff = r$best_cutoff$threshold[1],
    max_vif     = if (is.null(r$vif)) NA_real_ else max(as.matrix(r$vif)[, 1]),  # GVIF column for factor terms
    aliased     = paste(r$aliased, collapse = ", ")
  )
}) |>
  mutate(across(where(is.numeric), ~ round(.x, 3))) |>
  arrange(desc(AUC))
model_comparison

## Is the AUC difference vs. baseline real? (DeLong test, same test set)
delong_tests <- map_dfr(results[-1], ~ {
  t <- roc.test(results$A_rfm$roc, .x$roc, method = "delong")
  tibble(comparison = paste0("A_rfm vs ", .x$name), test = "DeLong (test AUC)",
         difference = .x$auc - results$A_rfm$auc, p_value = t$p.value)
})
delong_tests

## Does adding cluster improve fit? (likelihood-ratio test, nested models, train set)
lrt_AD <- anova(results$A_rfm$model, results$D_rfm_cluster$model, test = "Chisq")
lrt_BE <- anova(results$B_pca$model, results$E_pca_cluster$model, test = "Chisq")
lrt_AD
lrt_BE

lrt_tests <- tibble(
  comparison = c("A_rfm vs D_rfm_cluster", "B_pca vs E_pca_cluster"),
  test       = "Likelihood ratio (train deviance)",
  difference = c(lrt_AD$Deviance[2], lrt_BE$Deviance[2]),
  p_value    = c(lrt_AD[["Pr(>Chi)"]][2], lrt_BE[["Pr(>Chi)"]][2])
)

## Overlay ROC curves
roc_overlay <- ggroc(map(results, "roc"), legacy.axes = TRUE) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
  labs(title = "ROC curves by model (test set)",
       x = "1 - Specificity", y = "Sensitivity", color = "Model") +
  theme_minimal()
roc_overlay


# Final model ==================================================================
## PCA model (B_pca) chosen as the return predictor; used by index.qmd to score
## every household for the $1M allocation table.
final_model_name <- "B_pca"
final            <- results[[final_model_name]]
final_cutoff     <- final$best_cutoff$threshold[1]          # Youden cutoff

final_info <- tibble(
  model          = final_model_name,
  auc            = final$auc,
  brier          = final$brier,
  cutoff_youden  = final_cutoff,
  n_train        = nrow(train_data),
  n_test         = nrow(test_data),
  retention_rate = mean(model_df$retained)
)

## Confusion counts at the Youden cutoff (test set)
final_confusion <- final$predictions |>
  mutate(Predicted = as.integer(pred_prob >= final_cutoff)) |>
  count(Predicted, Actual = retained)

## Does the model work equally well in every segment? (test set)
final_segment_performance <- final$predictions |>
  mutate(pred_youden = as.integer(pred_prob >= final_cutoff)) |>
  group_by(cluster) |>
  summarise(
    n_test          = n(),
    observed_return = mean(retained),
    avg_predicted   = mean(pred_prob),
    brier           = mean((pred_prob - retained)^2),
    sensitivity     = if (any(retained == 1)) mean(pred_youden[retained == 1] == 1) else NA_real_,
    specificity     = if (any(retained == 0)) mean(pred_youden[retained == 0] == 0) else NA_real_,
    .groups = "drop"
  )
final_segment_performance


# Export Results ===============================================================
dir.create("figures", showWarnings = FALSE)

saveRDS(final$model, "data/final_glm.rds")                                     # used by index.qmd (allocation table)
write.csv(model_df,                  "data/model_df.csv",                  row.names = FALSE)
write.csv(model_comparison,          "data/model_comparison.csv",          row.names = FALSE)
write.csv(bind_rows(delong_tests, lrt_tests), "data/model_tests.csv",      row.names = FALSE)
write.csv(final_info,                "data/final_model.csv",               row.names = FALSE)
write.csv(final_confusion,           "data/final_confusion.csv",           row.names = FALSE)
write.csv(as.data.frame(final$cutoff_table), "data/final_cutoff_table.csv", row.names = FALSE)
write.csv(final_segment_performance, "data/final_segment_performance.csv", row.names = FALSE)

ggsave("figures/roc_overlay.png",       roc_overlay,              width = 7, height = 5, dpi = 150)
ggsave("figures/final_calibration.png", final$plots$calibration,  width = 6, height = 5, dpi = 150)
