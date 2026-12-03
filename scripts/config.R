## Library =====================================================================
library(tidyverse)
library(completejourney)
library(tidymodels)
library(factoextra)
library(cluster)

# Seed =========================================================================
seed <- 0348

# Data file names ==============================================================
customer_dataset_obs <- "data/customer_table_obs.csv"
pca_results <- ""


# Analysis Results ==============================================================
selected_pc <- c("PC1", "PC2", "PC3", "PC4")  #<- set from pca_analysis
k_final <- 3                           #<- set from kmeans analysis
