# eCommerce-platform-case-study
This project consists in two steps. First, I modelled the consumer behaviour of five clusters of customers of an eCommerce platform in a region. Second, I evaluated the break-even point of a massive investment in the vertical integration of local logistics by predicting the change in weekly purchases by the clusters, which drives revenues.

Context

This project investigates the potential impact of introducing an integrated logistics system in a European e-commerce setting. At present, deliveries rely on external operators, leading to an average delivery time of 3–4 days, relatively high costs, and occasional delays. By contrast, the adoption of an internal logistics network could reduce the average delivery time to approximately one day, lower the rate of delays, and make free shipping feasible. The central question is whether such an improvement in service would increase customer purchase frequency to an extent that justifies the substantial fixed costs required for implementation. SHipping costs will be also evaluated, to investigate whether it is worth it to introduce the free shipping at all.

Data and Segmentation

Synthetic but business-realistic datasets were generated to reflect customer demographics, behavioral patterns, and delivery experiences. Customers were organized into five clusters, each reflecting distinct sensitivities to delivery time, cost, and promotions:

Tech-Savvy Millennials: digitally engaged, highly sensitive to speed and cost, responsive to delays.

Loyal High-Spenders: stable purchase histories, more concerned with reliability than speed.

Price-Conscious Families: strong sensitivity to delivery costs and reliability, value-oriented.

Occasional Deal Hunters: sporadic engagement, more influenced by promotions than by delivery speed.

Rural Traditional Shoppers: less digitally engaged, moderate sensitivity to costs, tolerant of slower delivery.

Model

Purchase decisions were modeled using a logistic formulation in which the probability of purchase depends on digital engagement, delivery time, delivery cost, promotions, and seasonality. Additional features (e.g., product type and peak periods such as Christmas) were incorporated to increase realism. Weekly decisions were simulated over a one-year horizon for 80,000 customers distributed across clusters.

Analysis

Four cases were compared to account for what the company realistically “knows” about its customers:

True cluster-specific parameters (ideal scenario).
Parameters estimated by segmented logistic regression.
A pooled model ignoring cluster heterogeneity.
Biased parameter estimates.

These cases allow us to contrast the outcomes of an informed versus uninformed approach to customer heterogeneity.

Findings and Implications

Across most cases, introducing one-day delivery with free shipping produced the highest gains in purchase frequency and revenue. Revenue peaks were consistently observed at a delivery cost of zero when the existence of clusters was considered by the firm. The pooled estimates (the company does not know that clusters exists) suggested suboptimal positive costs (shipping fee=5 euros), which if applied to the "Real world" would have generated suboptimal revenues. This highlights how neglecting customer heterogeneity can lead to weaker outcomes and, in some cases, misguided decisions (like discharging the project).
