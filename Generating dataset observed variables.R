rm(list = ls())
library(dplyr)
library(writexl)


n_customers_per_cluster <- 300

clusters <- c("Tech-Savvy Millennials", "Loyal High-Spenders", "Deal Hunters", "Price-Conscious Families", "Rural Shoppers")

generate_dummy <- function(prob) {
  ifelse(runif(1) < prob, 1, 0)
}

generate_integer_range <- function(min_val, max_val) {
  sample(seq(min_val, max_val), 1)
}

generate_float_range <- function(min_val, max_val) {
  runif(1, min_val, max_val)
}


cluster_data_list <- list()

for (cluster in clusters) {
  cluster_data <- data.frame(
    Customer_ID = seq(1, n_customers_per_cluster),
    Cluster = rep(cluster, n_customers_per_cluster)
  )
  
  # Generate Age Range
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Age <- sample(25:34, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Age <- sample(35:55, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Age <- sample(22:60, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Age <- sample(32:50, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Age <- sample(45:75, n_customers_per_cluster, replace = TRUE)
  }
  
  # Generate Apple_dum_prob
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Apple_dum <- sapply(rep(0.80, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Apple_dum <- sapply(rep(0.65, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Apple_dum <- sapply(rep(0.10, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Apple_dum <- sapply(rep(0.45, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Apple_dum <- sapply(rep(0.12, n_customers_per_cluster), generate_dummy)
  }
  
  # Generate Female_dum_prob
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Female_dum <- sapply(rep(0.50, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Female_dum <- sapply(rep(0.55, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Female_dum <- sapply(rep(0.60, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Female_dum <- sapply(rep(0.75, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Female_dum <- sapply(rep(0.30, n_customers_per_cluster), generate_dummy)
  }
  
  # Generate City_dum, Suburban_dum, Countryside_dum (mutually exclusive)
  if (cluster == "Tech-Savvy Millennials") {
    probs <- c(City = 1.00, Suburban = 0.00, Countryside = 0.00)
  } else if (cluster == "Loyal High-Spenders") {
    probs <- c(City = 0.80, Suburban = 0.20, Countryside = 0.00)
  } else if (cluster == "Deal Hunters") {
    probs <- c(City = 0.50, Suburban = 0.30, Countryside = 0.20)
  } else if (cluster == "Price-Conscious Families") {
    probs <- c(City = 0.10, Suburban = 0.60, Countryside = 0.30)
  } else if (cluster == "Rural Shoppers") {
    probs <- c(City = 0.00, Suburban = 0.15, Countryside = 0.85)
  }
  
  # Generate mutually exclusive categories
  cluster_data[c("City_dum", "Suburban_dum", "Countryside_dum")] <- t(sapply(1:n_customers_per_cluster, function(i) {
    # Randomly select one category based on probabilities
    category <- sample(c("City", "Suburban", "Countryside"), size = 1, prob = probs)
    
    # Return a vector with exactly one category set to 1
    if (category == "City") {
      return(c(City_dum = 1, Suburban_dum = 0, Countryside_dum = 0))
    } else if (category == "Suburban") {
      return(c(City_dum = 0, Suburban_dum = 1, Countryside_dum = 0))
    } else {
      return(c(City_dum = 0, Suburban_dum = 0, Countryside_dum = 1))
    }
  }))
  
  # Generate Tracking Page Access weekly
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Tracking_Page_Access_weekly <- rep(8, n_customers_per_cluster)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Tracking_Page_Access_weekly <- rep(4, n_customers_per_cluster)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Tracking_Page_Access_weekly <- rep(1, n_customers_per_cluster)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Tracking_Page_Access_weekly <- rep(5, n_customers_per_cluster)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Tracking_Page_Access_weekly <- rep(0, n_customers_per_cluster)
  }
  
  # Generate AVG Tenure (months before T0 starts)
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$AVG_Tenure <- sample(10:18, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$AVG_Tenure <- sample(30:48, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$AVG_Tenure <- sample(0:9, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$AVG_Tenure <- sample(15:30, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$AVG_Tenure <- sample(1:12, n_customers_per_cluster, replace = TRUE)
  }
  
  # Generate AVG Pageviews per week
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$AVG_Pageviews_per_week <- sample(10:14, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$AVG_Pageviews_per_week <- sample(5:7, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$AVG_Pageviews_per_week <- sample(4:7, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$AVG_Pageviews_per_week <- sample(2:5, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$AVG_Pageviews_per_week <- sample(0:2, n_customers_per_cluster, replace = TRUE)
  }
  
  # Generate Digital payment method dum prob
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Digital_payment_method_dum <- sapply(rep(0.80, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Digital_payment_method_dum <- sapply(rep(0.40, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Digital_payment_method_dum <- sapply(rep(0.35, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Digital_payment_method_dum <- sapply(rep(0.60, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Digital_payment_method_dum <- rep(0, n_customers_per_cluster)
  }
  
  # Generate Phone_use_dum_prob
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Phone_use_dum <- sapply(rep(0.65, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Phone_use_dum <- sapply(rep(0.20, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Phone_use_dum <- sapply(rep(0.30, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Phone_use_dum <- sapply(rep(0.20, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Phone_use_dum <- rep(0, n_customers_per_cluster)
  }
  
  # Generate PerishableGoods_dum_prob
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$PerishableGoods_dum <- sapply(rep(0.40, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$PerishableGoods_dum <- rep(0, n_customers_per_cluster)
  } else if (cluster == "Deal Hunters") {
    cluster_data$PerishableGoods_dum <- sapply(rep(0.05, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$PerishableGoods_dum <- rep(0, n_customers_per_cluster)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$PerishableGoods_dum <- rep(0, n_customers_per_cluster)
  }
  
  # Generate Net Promoter Score AVG before T0
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Net_Promoter_Score_AVG <- sample(7:8, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Net_Promoter_Score_AVG <- sample(9:10, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Net_Promoter_Score_AVG <- sample(7:9, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Net_Promoter_Score_AVG <- sample(6:8, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Net_Promoter_Score_AVG <- sample(5:9, n_customers_per_cluster, replace = TRUE)
  }
  
  # Generate Yearly AVG Return rate before T0
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Yearly_AVG_Return_rate <- runif(n_customers_per_cluster, 0.3, 0.4)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Yearly_AVG_Return_rate <- runif(n_customers_per_cluster, 0.15, 0.29)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Yearly_AVG_Return_rate <- runif(n_customers_per_cluster, 0.23, 0.27)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Yearly_AVG_Return_rate <- runif(n_customers_per_cluster, 0.08, 0.20)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Yearly_AVG_Return_rate <- runif(n_customers_per_cluster, 0, 0.6)
  }
  
  # Generate Yearly customer service contact
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Yearly_customer_service_contact <- sample(0:1, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Yearly_customer_service_contact <- sample(0:2, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Yearly_customer_service_contact <- sample(2:3, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Yearly_customer_service_contact <- sample(3:4, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Yearly_customer_service_contact <- sample(0:1, n_customers_per_cluster, replace = TRUE)
  }
  
  # Generate Avg email CTR yearly before T0 (now using ranges)
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Avg_email_CTR_yearly <- runif(n_customers_per_cluster, 0.05, 0.15)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Avg_email_CTR_yearly <- runif(n_customers_per_cluster, 0.4, 0.65)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Avg_email_CTR_yearly <- runif(n_customers_per_cluster, 0.1, 0.45)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Avg_email_CTR_yearly <- runif(n_customers_per_cluster, 0, 0.11)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Avg_email_CTR_yearly <- runif(n_customers_per_cluster, 0, 0.02)
  }
  
  # Generate Yearly posted reviews
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Yearly_posted_reviews <- sample(5:6, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Yearly_posted_reviews <- sample(11:13, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Yearly_posted_reviews <- sample(2:4, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Yearly_posted_reviews <- sample(12:16, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Yearly_posted_reviews <- sample(0:2, n_customers_per_cluster, replace = TRUE)
  }
  
  # Generate Loyalty program_dum prob
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Loyalty_program_dum <- sapply(rep(0.50, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Loyalty_program_dum <- rep(1, n_customers_per_cluster)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Loyalty_program_dum <- sapply(rep(0.75, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Loyalty_program_dum <- sapply(rep(0.60, n_customers_per_cluster), generate_dummy)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Loyalty_program_dum <- sapply(rep(0.10, n_customers_per_cluster), generate_dummy)
  }
  
  # Generate Annual used coupons
  if (cluster == "Tech-Savvy Millennials") {
    cluster_data$Annual_used_coupons <- sample(2:5, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Loyal High-Spenders") {
    cluster_data$Annual_used_coupons <- sample(0:1, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Deal Hunters") {
    cluster_data$Annual_used_coupons <- sample(9:11, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Price-Conscious Families") {
    cluster_data$Annual_used_coupons <- sample(6:8, n_customers_per_cluster, replace = TRUE)
  } else if (cluster == "Rural Shoppers") {
    cluster_data$Annual_used_coupons <- sample(0:4, n_customers_per_cluster, replace = TRUE)
  }
  
  # Add the generated cluster data to the list
  cluster_data_list[[cluster]] <- cluster_data
}

final_dataset <- do.call(rbind, cluster_data_list)


write_xlsx(final_dataset, "customer_dataset.xlsx")

