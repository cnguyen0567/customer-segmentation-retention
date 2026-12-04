# Install package ==============================================================
required_packages <- c(
  "tidyverse",             #include: dplyr, stringr, ggplot2, tibble, tidyr
  "completejourney",
  "tidymodels",
  "factoextra",
  "cluster",
  "pROC",
  "car",                   #VIF in logistic_regression_analysis.R
  "scales",
  "knitr"                  #report tables
)

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(
      pkg,
      repos = "https://cloud.r-project.org"
    )
  }
}
