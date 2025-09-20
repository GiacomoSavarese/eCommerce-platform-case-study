rm(list = ls())
library(data.table)
library(broom)  

T0_data <- fread("T0_ADVANCED_3.0_purchase_probability.csv")

set.seed(123)  
T0_data[, purchase := rbinom(.N, size = 1, prob = prob_purchase)]

segments <- unique(T0_data$segment)
logit_models <- lapply(segments, function(seg) {
  data_seg <- T0_data[segment == seg]
  
  model <- glm(purchase ~ X + ship_time + delivery_cost + promo_engagement + season,
               family = binomial(link = "logit"),
               data = data_seg)
  
  tidy(model)  
})

names(logit_models) <- segments
logit_results <- rbindlist(logit_models, idcol = "segment")
print(logit_results)


fwrite(logit_results, "estimated_logit_parameters_by_segment.csv")

#----------------------------------------------------------------------

#This code refers to a logit assuming the company doesn't know clusters exist

library(data.table)
library(broom)  

T0_data <- fread("T0_ADVANCED_3.0_purchase_probability.csv")

set.seed(123)
T0_data[, purchase := rbinom(.N, size = 1, prob = prob_purchase)]


pooled_model <- glm(purchase ~ X + ship_time + delivery_cost + promo_engagement + season,
                    family = binomial(link = "logit"),
                    data = T0_data)


pooled_results <- tidy(pooled_model)
print(pooled_results)

fwrite(pooled_results, "estimated_logit_parameters_pooled.csv")

