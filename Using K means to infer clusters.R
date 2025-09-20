rm(list = ls())
library(data.table)
library(ggplot2)
library(writexl)
library(cluster)
library(factoextra)
library(dplyr)

set.seed(123) 

library(readxl)
customer_data <- as.data.table(read_xlsx("customer_dataset.xlsx"))

str(customer_data)

# exclusion of customer_id and true_cluster
feature_cols <- setdiff(names(customer_data), c("customer_id", "true_cluster"))

# keep only numeric columns
numeric_features <- feature_cols[sapply(customer_data[, ..feature_cols], is.numeric)]

features_scaled <- scale(customer_data[, ..numeric_features])

#Kmeans
set.seed(123)
k <- 5
kmeans_result <- kmeans(features_scaled, centers = k, nstart = 25)


customer_data$predicted_cluster <- kmeans_result$cluster
library(writexl)
write_xlsx(customer_data, "customer_data_with_predicted_clusters.xlsx")

