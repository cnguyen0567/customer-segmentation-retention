## Library =====================================================================
library(tidyverse)
library(completejourney)
library(tidymodels)
library(factoextra)
library(cluster)
library(ggplot2)
library(rsample)
library(pROC)
library(car)

# Seed =========================================================================
seed <- 0348


# Analysis Results ==============================================================
selected_pc <- c("PC1", "PC2", "PC3", "PC4")  #<- set from pca_analysis
k_final <- 5                          #<- set from kmeans analysis
