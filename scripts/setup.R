# Install package ==============================================================
required_packages <- c(
  "tidyverse",             #include: dplyr, stringr, ggplot2, tibble, tidyr
  "completejourney",
  "tidymodels",
  "factoextra",
  "cluster",
  "pROC"
)

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(
      pkg,
      repos = "https://cloud.r-project.org"
    )
  }
}
