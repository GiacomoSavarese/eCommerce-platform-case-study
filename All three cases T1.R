# T0
rm(list = ls())
library(data.table)
library(ggplot2)
library(writexl)
set.seed(123)  

###############################
# 1. Define Basic Parameters, Clusters, and X (Digital Engagement)
###############################

# We remove both b0 and b1. Final model:
# LI = X + gamma * ship_time + error

# Define clusters with gamma (sensitivity to ship_time)
segment_params <- data.table(
  segment = c("Tech-Savvy Millennials", 
              "Loyal High-Spenders", 
              "Price-Conscious Families", 
              "Occasional Deal Hunters", 
              "Rural Traditional Shoppers"),
  gamma = c(-0.2, -0.11, -0.13, -0.10, -0.12) 
)

# Digital Engagement (X) ranges per cluster
cluster_X_ranges <- list(
  "Tech-Savvy Millennials" = c(0.9, 1),
  "Loyal High-Spenders" = c(0.5, 0.8),
  "Price-Conscious Families" = c(0.3, 0.6),
  "Occasional Deal Hunters" = c(0, 1),
  "Rural Traditional Shoppers" = c(0.1, 0.5)
)


N.per.cluster <- 16000

customers_list <- lapply(segment_params$segment, function(seg) {
  range <- cluster_X_ranges[[seg]]
  data.table(
    segment = seg,
    X = runif(N.per.cluster, min = range[1], max = range[2])
  )
})
customers <- rbindlist(customers_list)
customers[, customer_id := .I]
customers <- merge(customers, segment_params, by = "segment", all.x = TRUE)

###############################
# 2. Create Base T0 Weekly Data
###############################

weeks <- 1:52

# LI = X + gamma * ship_time + error
base_data <- customers[, .(customer_id, segment, X, gamma)]
base_data <- base_data[rep(seq_len(.N), each = length(weeks))]
base_data[, week := rep(weeks, times = nrow(customers))]
base_data[, ship_time := sample(3:5, .N, replace = TRUE)]

base_data[, error := rnorm(.N, mean = 0, sd = 0.05)]

base_data[, linear_index := X + (gamma * ship_time) + error]
base_data[, prob_purchase := 1 / (1 + exp(-linear_index))]

# Plot KDE by cluster
#p1 <- ggplot(base_data, aes(x = prob_purchase, color = segment, fill = segment)) +
 ##### geom_density(alpha = 0.3) +
 #### xlim(0.15, 0.75)+
 ### labs(title = "T0: Purchase Probabilities by Cluster (No b0, No b1)",
  ##     x = "Probability of Purchase", y = "Density") +
 # theme_minimal()
#print(p1)

###############################
# 3. Add Product Type Effect
###########################################

# Introduce product type: "Expensive" vs "Inexpensive" (50/50 chance)
# We'll modify gamma (disutility for ship_time) by a product-specific delta.
product_effects <- data.table(
  segment = c("Tech-Savvy Millennials", "Loyal High-Spenders", "Price-Conscious Families", 
              "Occasional Deal Hunters", "Rural Traditional Shoppers"),
  delta_expensive = c(-0.05, -0.8, 0.03, 0, 0.04)
)

base_data <- merge(base_data, product_effects, by = "segment", all.x = TRUE)

base_data[, product_type := sample(c("Expensive", "Inexpensive"), .N, replace = TRUE)]
base_data[, gamma_adj := ifelse(product_type == "Expensive", gamma + delta_expensive, gamma)]

base_data[, linear_index := X+ (gamma_adj * ship_time) + error]
base_data[, prob_purchase := 1 / (1 + exp(-linear_index))]


# Plot KDE of overall purchase probabilities
####p2_agg <- ggplot(base_data, aes(x = prob_purchase, color = segment, fill = segment)) +
 ### geom_density(alpha = 0.3) +
 ## xlim(0.15, 0.75)+
 #### labs(title = "After Product Type Effect: Aggregate Purchase Probabilities by Cluster",
 #      subtitle = "Expensive & Inexpensive Products Combined",
  ###     x = "Probability of Purchase", y = "Density") +
## ## theme_minimal()
#print(p2_agg)
#
###############################
# 4. Add Delivery Cost (WITH SEGMENT-SPECIFIC DELTA_COST)
###############################

# At T0, delivery cost is drawn uniformly between 6 and 12 euros.
base_data[, delivery_cost := runif(.N, min = 6, max = 12)]

delivery_cost_params <- data.table(
  segment = c("Tech-Savvy Millennials", 
              "Loyal High-Spenders", 
              "Price-Conscious Families", 
              "Occasional Deal Hunters", 
              "Rural Traditional Shoppers"),
  delta_cost = c(-0.048, -0.006, -0.08, -0.9, -0.025)  # Different sensitivity per cluster
)

base_data <- merge(base_data, delivery_cost_params, by = "segment", all.x = TRUE)

base_data[, linear_index := X + (gamma_adj * ship_time) + (delta_cost * delivery_cost) + error]
base_data[, prob_purchase := 1 / (1 + exp(-linear_index))]

# Plot KDE after adding delivery cost
#p3 <- ggplot(base_data, aes(x = prob_purchase, color = segment, fill = segment)) +
 # geom_density(alpha = 0.3) +
 # xlim(0.15, 0.75)+
 # labs(title = "After Adding Segment-Specific Delivery Cost Sensitivity",
 #      x = "Probability of Purchase", y = "Density") +
 # theme_minimal()
#print(p3)

###############################
# 5. Add Seasonality (Christmas Effect)
###############################

# Assume Christmas lasts 3 weeks. For simplicity, assume weeks 50-52 are Christmas.
base_data[, season := ifelse(week %in% 51:52, 1, 0)]

seasonal_effects <- data.table(
  segment = c("Tech-Savvy Millennials", "Loyal High-Spenders", 
              "Price-Conscious Families", "Occasional Deal Hunters", "Rural Traditional Shoppers"),
  psi = c(-0.10, -0.15, -0.23, -0.4, -0.08)
)
base_data <- merge(base_data, seasonal_effects, by = "segment", all.x = TRUE)

base_data[, gamma_final := ifelse(season == 1, gamma_adj + psi, gamma_adj)]

base_data[, linear_index := X + (gamma_final * ship_time) + delta_cost * delivery_cost + error]
base_data[, prob_purchase := 1 / (1 + exp(-linear_index))]

# Plot KDE after adding seasonality
##p5 <- ggplot(base_data, aes(x = prob_purchase, color = segment, fill = segment)) +
 ## geom_density(alpha = 0.3) +
 ## xlim(0.15, 0.75) +
 ## labs(title = "After Adding Seasonality: Purchase Probabilities by Cluster",
 ##      x = "Probability of Purchase", y = "Density") +
 ## theme_minimal()
##print(p5)

###############################
# 6. Add Additional Factor: Promo Engagement (Cluster-Specific)
###############################

# Define promo engagement ranges per cluster (similar to X creation)
cluster_promo_ranges <- list(
  "Tech-Savvy Millennials" = c(0.1, 0.2),    
  "Loyal High-Spenders" = c(0, 0.05),         
  "Price-Conscious Families" = c(0.2, 0.3),  
  "Occasional Deal Hunters" = c(0.25, 0.4),     
  "Rural Traditional Shoppers" = c(0.0, 0.08) 
)

customers[, promo_engagement := {
  range <- cluster_promo_ranges[[.BY$segment]]
  runif(.N, min = range[1], max = range[2])
}, by = segment]


base_data <- merge(base_data, customers[, .(customer_id, promo_engagement)], 
                   by = "customer_id", all.x = TRUE)

base_data[, linear_index := X + (gamma_final * ship_time) + 
            delta_cost * delivery_cost + promo_engagement + error]
base_data[, prob_purchase := 1 / (1 + exp(-linear_index))]

# Final KDE plot
p6 <- ggplot(base_data, aes(x = prob_purchase, color = segment, fill = segment)) +
  geom_density(alpha = 0.3) +
  xlim(0.15, 0.75) +
  labs(title = "Final Model: Purchase Probabilities by Cluster (T0)",
       subtitle = "With Cluster-Specific Promo Engagement (No psi_eng)",
       x = "Probability of Purchase", y = "Density") +
  theme_minimal()
print(p6)
###############################
# 7. Save Final Dataset (T0) as Excel File
###############################


fwrite(base_data, "T0_ADVANCED_3.0_purchase_probability.csv")

#---------------------------------------------------------------------------------

#################################
# 8. T1 Simulation: TRUE Parameters
#################################


# Create a grid of delivery costs from 0 to 12
delivery_costs <- seq(0, 12, length.out = 50) 

# Replicate base_data for each delivery cost
T1_true <- base_data[rep(seq_len(.N), each = length(delivery_costs))]
T1_true[, delivery_cost := rep(delivery_costs, times = nrow(base_data))]

# Set ship_time = 1
T1_true[, ship_time := 1]

T1_true[, gamma_adj := ifelse(product_type == "Expensive", gamma + delta_expensive, gamma)]

# Adjust gamma for Christmas season
T1_true[, gamma_final := ifelse(season == 1, gamma_adj + psi, gamma_adj)]

T1_true[, error := 0]

T1_true[, linear_index_true := X + 
          (gamma_final * ship_time) + 
          (delta_cost * delivery_cost) + 
          promo_engagement + 
          error]

T1_true[, prob_purchase_true := 1 / (1 + exp(-linear_index_true))]

T1_true[, prob_purchase_true := 1 / (1 + exp(-linear_index_true))]

agg_T1_true <- T1_true[, .(prob_purchase_true = mean(prob_purchase_true)), by = .(segment, delivery_cost)]

# Plot
p_T1_true <- ggplot(agg_T1_true, aes(x = delivery_cost, y = prob_purchase_true, color = segment)) +
  geom_line(size = 1.2) +
  labs(title = "T1 Scenario (True Parameters): Purchase Probability vs Delivery Cost",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_T1_true)

# Plot Overall
agg_T1_true_overall <- T1_true[, .(prob_purchase_true = mean(prob_purchase_true)), by = delivery_cost]

p_T1_true_overall <- ggplot(agg_T1_true_overall, aes(x = delivery_cost, y = prob_purchase_true)) +
  geom_line(size = 1.2, color = "blue") +
  labs(title = "T1 Scenario (True Parameters): Overall Purchase Probability vs Delivery Cost",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_T1_true_overall)

#################################
# 9. T1 Simulation: ESTIMATED Parameters
#################################

estimates <- fread(text = '
segment,term,estimate
"Tech-Savvy Millennials",(Intercept),0.271611716
"Tech-Savvy Millennials",X,0.749159713
"Tech-Savvy Millennials",ship_time,-0.239392888
"Tech-Savvy Millennials",delivery_cost,-0.048876483
"Tech-Savvy Millennials",promo_engagement,1.106046291
"Tech-Savvy Millennials",season,-0.404852314
"Loyal High-Spenders",(Intercept),-0.511656649
"Loyal High-Spenders",X,0.606637729
"Loyal High-Spenders",ship_time,-0.168195976
"Loyal High-Spenders",delivery_cost,-0.006961942
"Loyal High-Spenders",promo_engagement,0.888688349
"Loyal High-Spenders",season,-0.435488745
"Price-Conscious Families",(Intercept),-0.178798114
"Price-Conscious Families",X,1.075694554
"Price-Conscious Families",ship_time,-0.118999505
"Price-Conscious Families",delivery_cost,-0.072888823
"Price-Conscious Families",promo_engagement,1.422703714
"Price-Conscious Families",season,-0.970909713
"Occasional Deal Hunters",(Intercept),1.231195944
"Occasional Deal Hunters",X,1.550842699
"Occasional Deal Hunters",ship_time,-0.267164710
"Occasional Deal Hunters",delivery_cost,-0.920221738
"Occasional Deal Hunters",promo_engagement,-1.332804367
"Occasional Deal Hunters",season,-14.741951665
"Rural Traditional Shoppers",(Intercept),0.023257150
"Rural Traditional Shoppers",X,1.101877136
"Rural Traditional Shoppers",ship_time,-0.110060132
"Rural Traditional Shoppers",delivery_cost,-0.024995767
"Rural Traditional Shoppers",promo_engagement,1.124383294
"Rural Traditional Shoppers",season,-0.338546419
')

# -----------------------

param_table <- dcast(estimates, segment ~ term, value.var = "estimate")

T1_est <- merge(T1_true, param_table, by = "segment", suffixes = c("", "_est"))

T1_est[, linear_index_est := 
         `(Intercept)` +
         X * X_est +
         ship_time * ship_time_est +
         delivery_cost * delivery_cost_est +
         promo_engagement * promo_engagement_est +
         season * season_est]

T1_est[, prob_purchase_est := 1 / (1 + exp(-linear_index_est))]

agg_T1_est <- T1_est[, .(prob_purchase_est = mean(prob_purchase_est)), by = .(segment, delivery_cost)]

# Plot 
p_T1_est <- ggplot(agg_T1_est, aes(x = delivery_cost, y = prob_purchase_est, color = segment)) +
  geom_line(size = 1.2, linetype = "dashed") +
  labs(title = "T1 Scenario (Estimated Parameters): Purchase Probability vs Delivery Cost",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_T1_est)

# Plot Overall
agg_T1_est_overall <- T1_est[, .(prob_purchase_est = mean(prob_purchase_est)), by = delivery_cost]

p_T1_est_overall <- ggplot(agg_T1_est_overall, aes(x = delivery_cost, y = prob_purchase_est)) +
  geom_line(size = 1.2, color = "red", linetype = "dashed") +
  labs(title = "T1 Scenario (Estimated Parameters): Overall Purchase Probability vs Delivery Cost",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_T1_est_overall)

#################################
# 10. Comparison Plot
#################################

# Plot True vs Estimated Overall
p_comparison <- ggplot() +
  geom_line(data = agg_T1_true_overall, aes(x = delivery_cost, y = prob_purchase_true), color = "blue", size = 1.2) +
  geom_line(data = agg_T1_est_overall, aes(x = delivery_cost, y = prob_purchase_est), color = "red", size = 1.2, linetype = "dashed") +
  labs(title = "T1 Scenario: Overall Purchase Probability (True vs Estimated)",
       subtitle = "Blue = True Parameters, Red Dashed = Estimated Parameters",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_comparison)

#################################
# 11. T1 Simulation: Pooled (no segment info)
#################################

pooled_intercept <- 0.453
pooled_X <- 0.466
pooled_ship_time <- -0.146
pooled_delivery_cost <- -0.0374
pooled_promo_engagement <- -4.05
pooled_season <- -0.487

T1_true[, linear_index_pooled := 
          pooled_intercept +
          X * pooled_X +
          ship_time * pooled_ship_time +
          delivery_cost * pooled_delivery_cost +
          promo_engagement * pooled_promo_engagement +
          season * pooled_season]

T1_true[, prob_purchase_pooled := 1 / (1 + exp(-linear_index_pooled))]

agg_T1_pooled_overall <- T1_true[, .(prob_purchase_pooled = mean(prob_purchase_pooled)), by = delivery_cost]

p_T1_pooled_overall <- ggplot(agg_T1_pooled_overall, aes(x = delivery_cost, y = prob_purchase_pooled)) +
  geom_line(size = 1.2, color = "green") +
  labs(title = "T1 Scenario: Overall Purchase Probability (Pooled Parameters)",
       subtitle = "Single curve (no clusters)",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_T1_pooled_overall)

#################################
# 12. Comparison Plot: True vs Estimated (Segmented) vs Pooled
#################################

# Full comparison: True vs Estimated Segmented vs Pooled
p_comparison_full <- ggplot() +
  geom_line(data = agg_T1_true_overall, aes(x = delivery_cost, y = prob_purchase_true), color = "blue", size = 1.2) +
  geom_line(data = agg_T1_est_overall, aes(x = delivery_cost, y = prob_purchase_est), color = "red", size = 1.2, linetype = "dashed") +
  geom_line(data = agg_T1_pooled_overall, aes(x = delivery_cost, y = prob_purchase_pooled), color = "green", size = 1.2, linetype = "dotted") +
  labs(title = "T1 Scenario: Overall Purchase Probability Comparison",
       subtitle = "Blue = True / Red Dashed = Segmented Estimate / Green Dotted = Pooled Estimate",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_comparison_full)
#################################
# 13. T1 Simulation: Perturbed Cluster-by-Cluster Estimates
#################################

# 1. Create perturbed estimates
set.seed(123)  

estimates_perturbed <- copy(estimates)
estimates_perturbed[, perturbation := runif(.N, 0.7, 1.3) * sample(c(-1, 1), .N, replace = TRUE)]
estimates_perturbed[, estimate_perturbed := estimate + (perturbation * abs(estimate) * 0.3)]


param_table_perturbed <- dcast(estimates_perturbed, segment ~ term, value.var = "estimate_perturbed")

T1_perturbed <- merge(T1_true, param_table_perturbed, by = "segment", suffixes = c("", "_perturbed"))

T1_perturbed[, linear_index_perturbed := 
               `(Intercept)` +
               X * X_perturbed +
               ship_time * ship_time_perturbed +
               delivery_cost * delivery_cost_perturbed +
               promo_engagement * promo_engagement_perturbed +
               season * season_perturbed]


T1_perturbed[, prob_purchase_perturbed := 1 / (1 + exp(-linear_index_perturbed))]

agg_T1_perturbed_overall <- T1_perturbed[, .(prob_purchase_perturbed = mean(prob_purchase_perturbed)), by = delivery_cost]

# Plot perturbed
p_T1_perturbed_overall <- ggplot(agg_T1_perturbed_overall, aes(x = delivery_cost, y = prob_purchase_perturbed)) +
  geom_line(size = 1.2, color = "purple") +
  labs(title = "T1 Scenario: Overall Purchase Probability (Perturbed Parameters)",
     subtitle = "30% random errors on segmented logit estimates",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_T1_perturbed_overall)

#################################
# 14. Final Comparison Plot: All Scenarios
#################################

p_comparison_all <- ggplot() +
  geom_line(data = agg_T1_true_overall, aes(x = delivery_cost, y = prob_purchase_true), color = "blue", size = 1.2) +
  geom_line(data = agg_T1_est_overall, aes(x = delivery_cost, y = prob_purchase_est), color = "red", size = 1.2, linetype = "dashed") +
  geom_line(data = agg_T1_pooled_overall, aes(x = delivery_cost, y = prob_purchase_pooled), color = "green", size = 1.2, linetype = "dotted") +
  geom_line(data = agg_T1_perturbed_overall, aes(x = delivery_cost, y = prob_purchase_perturbed), color = "purple", size = 1.2, linetype = "twodash") +
  labs(title = "T1 Scenario: Overall Purchase Probability Comparison (All Scenarios)",
       subtitle = "Blue = True / Red Dashed = Segmented Estimate / Green Dotted = Pooled / Purple 2-Dash = Perturbed Segmented",
       x = "Delivery Cost (€)",
       y = "Purchase Probability") +
  theme_minimal()
print(p_comparison_all)


#--------------------------------------------