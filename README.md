# Customer Segmentation, Retention Modeling & Marketing Allocation

Recommendation for spending a $1M marketing budget:

1. **Who are our customers?** Household features → PCA → k-means (k = 5) → five named business segments.
2. **Who will return?** Logistic regression predicting any purchase in November 2017.
3. **How should we spend $1M?** Segment evidence and business judgment → allocation table.

The final deliverable is `index.qmd`, rendered to `index.html`.

| Tier | Segment | Budget |
|:--|:--|--:|
| Grow | 2 · Occasional Bargain | $400K (40%) |
| Grow | 3 · Large-Basket | $250K (25%) |
| Protect | 4 · Highly Engaged | $150K (15%) |
| Low-touch grow | 1 · Infrequent Bargain | $150K (15%) |
| Diagnose | 5 · Lapsed | $50K (5%) |

## Repository structure

```text
project3/
├── README.md
├── index.qmd                 # Report + 7 $1M allocation (reads saved files in data/ and figures/)
├── styles.css
├── scripts/                  
│   ├── setup.R               # One-time package install
│   ├── config.R              # Libraries, seed, selected PCs, k
│   ├── customer_dataset.R    # Part 2: prepping and creating analysis data: household features, Jan-Sep / holdout split
│   ├── pca_analysis.R        # Part 3: PCA
│   ├── kmeans_analysis.R     # Part 4: choose k, fit clusters
│   ├── segment_profiles.R    # Part 5: segment names + profiles
│   └── logistic_regression_analysis.R  # Part 6: return models + exports
├── data/                     # Outputs of the scripts (inputs to the report)
└── figures/                  # SVG/PNG charts used in the report
```

The analysis code lives in `scripts/`, and the narrative lives only in `index.qmd`.

## Data files

Everything in `data/` is created by the scripts, except the revised product categories.

| File | Created by | Description |
|:--|:--|:--|
| `products_revised_categories.csv` | Prepared outside R (from: `products_revised_categories.xlsx`) | Products with standardized department labels, used for purchase-breadth features |
| `customer_table_obs.csv` | `customer_dataset.R` | One row per household: Jan–Sep behavior features and demographics |
| `demographics_transactions_holdout.csv` | `customer_dataset.R` | Oct–Dec transactions, used to build the November return outcome |
| `customer_pca_scores.csv` | `pca_analysis.R` | Household features plus PC1–PC4 scores |
| `customer_clusters.csv` | `kmeans_analysis.R` | PCA scores plus each household's cluster (k = 5) |
| `customer_segment.csv` | `segment_profiles.R` | One row per segment: name, description, strategy, median behaviors, average PC scores |
| `model_df.csv` | `logistic_regression_analysis.R` | Cluster data plus `retained` (bought in November, 1/0) |
| `final_glm.rds` | `logistic_regression_analysis.R` | The fitted PCA logistic model, used to score households in the report |
| `model_comparison.csv` | `logistic_regression_analysis.R` | Test AUC and max VIF for the five candidate models |
| `auc_with_segment.csv` | `logistic_regression_analysis.R` | Test AUC with and without segment added |
| `final_model.csv` | `logistic_regression_analysis.R` | Chosen model's AUC, cutoff, and train/test sizes |
| `final_confusion.csv`, `final_cutoff_table.csv`, `final_segment_performance.csv` | `logistic_regression_analysis.R` | Test-set diagnostics for the chosen model |

## How to reproduce

**Requirements:** R ≥ 4.2, Quarto ≥ 1.4.

```r
source("scripts/setup.R")   # first time only
```

`setup.R` installs everything, including `car`, `knitr`, and `scales`.

Run from the project root, in this order:

```r
source("scripts/customer_dataset.R")              # -> data/customer_table_obs.csv, data/demographics_transactions_holdout.csv
source("scripts/pca_analysis.R")                  # -> data/customer_pca_scores.csv
source("scripts/kmeans_analysis.R")               # -> data/customer_clusters.csv
source("scripts/segment_profiles.R")              # -> data/customer_segment.csv
source("scripts/logistic_regression_analysis.R")  # -> data/final_glm.rds, model_df.csv, model_comparison.csv,
                                                  #    model_tests.csv, final_*.csv, figures/roc_overlay.png, figures/final_calibration.png
```

Then render the report:

```bash
quarto render index.qmd --to html
```

**To change decisions:**

- Number of PCs or k: edit `selected_pc` / `k_final` in `config.R`.
- Final return model: edit `final_model_name` in `logistic_regression_analysis.R` (currently `B_pca`).

Rerun the downstream scripts after any change.

## Key design decisions

| Element | Choice |
|:--|:--|
| Unit of analysis | One household |
| Feature period | Jan 1 – Sep 30, 2017 |
| Outcome | `retained = 1` if any purchase **Nov 1–30, 2017** |
| Gap | October is a campaign-preparation buffer |
| Why not Oct–Dec | About 98% of households returned. Period between visits < 2 weeks. 3 months prediction period leaving too few non-returners to model |
| PCA inputs | 8 standardized behavior features (no demographics) |
| Clustering | k-means, k = 5, on PC1–PC4 |
| Model split | Stratified 70/30 by `retained`, seed 348 |
| Return model | PCA scores (PC1–PC4) |
| Cutoff | Youden index on the test ROC, plus a table of alternative cutoffs |

## Assumptions

- Segment behavior seen in Jan–Sep continues into the campaign period
- **k = 5 is not the silhouette optimum:** k = 2 scores higher (about 0.35 vs. 0.26). k = 5 was chosen because it produces actionable segments

## Limitations

- **Sample:** All household have high discount rate. high return rate (>80%). small window between visits.
- **No margin or contact-cost data:** the allocation is a judgment-based starting point, not an ROI optimization.
- **Imputed demographics:** missing home ownership was filled with an age/income rule. Also quite a number of missing marital status. Both are used for demographic description only
- **Single split:** test metrics come from one 70/30 split. Cross-validation would give more stable estimates.


## Future improvement

- Identify better diversity of purchase products, distinguishing whole-sale/bulk buyers versus large basket spender.
