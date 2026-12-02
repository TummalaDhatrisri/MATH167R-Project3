# Project 3: Customer Analysis
# Note: You only need to install the packages once

install.packages(c(
  "completejourney",
  "tidyverse",
  "tidymodels",
  "factoextra",
  "cluster",
  "car"
))

library(completejourney)
library(tidyverse)
library(tidymodels)
library(factoextra)
library(cluster)
library(car)

set.seed(167)

data(demographics)
data(products)

transactions <- get_transactions()

# Examine the Datasets
head(transactions)
head(demographics)
head(products)

glimpse(transactions)
glimpse(demographics)
glimpse(products)

dim(transactions)
dim(demographics)
dim(products)

summary(transactions)
range(
  as.Date(transactions$transaction_timestamp),
  na.rm = TRUE
)

# Create the Data Variable and Two Periods
transactions <- transactions %>%
  mutate(
    transaction_date = as.Date(transaction_timestamp)
  )
feature_transactions <- transactions %>%
  filter(
    transaction_date >= as.Date("2017-01-01"),
    transaction_date <= as.Date("2017-09-30")
  )
holdout_transactions <- transactions %>%
  filter(
    transaction_date >= as.Date("2017-10-01"),
    transaction_date <= as.Date("2017-12-31")
  )

# Check the Results
range(feature_transactions$transaction_date)
range(holdout_transactions$transaction_date)

nrow(feature_transactions)
nrow(holdout_transactions)

retained_households <- holdout_transactions %>%
  distinct(household_id)

# Customer Behavior Variables

# Calculate recency, frequency, and monetary value
customer_behavior <- feature_transactions %>%
  group_by(household_id) %>%
  summarise(
    recency = as.numeric(
      as.Date("2017-09-30") -
        max(transaction_date)
    ),
    frequency = n_distinct(basket_id),
    monetary = sum(sales_value, na.rm = TRUE),
    .groups = "drop"
  )

# Calculate Average Basket Value
basket_values <- feature_transactions %>%
  group_by(household_id, basket_id) %>%
  summarise(
    basket_spend = sum(sales_value, na.rm = TRUE),
    .groups = "drop"
  )

# Calculate Household Average Basket Value
average_basket <- basket_values %>%
  group_by(household_id) %>%
  summarise(
    avg_basket = mean(basket_spend, na.rm = TRUE),
    .groups = "drop"
  )

# Calculate Product Diversity and Category Count
feature_products <- feature_transactions %>%
  left_join(
    products %>%
      distinct(product_id, .keep_all = TRUE),
    by = "product_id"
  )
product_behavior <- feature_products %>%
  group_by(household_id) %>%
  summarise(
    product_diversity = n_distinct(product_id),
    category_count = n_distinct(
      product_category,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# Combine Customer Features
customer_data <- customer_behavior %>%
  left_join(
    average_basket,
    by = "household_id"
  ) %>%
  left_join(
    product_behavior,
    by = "household_id"
  )

customer_data <- customer_data %>%
  left_join(
    demographics,
    by = "household_id"
  )

customer_data <- customer_data %>%
  mutate(
    retained = as.integer(
      household_id %in%
        retained_households$household_id
    )
  )

glimpse(customer_data)
head(customer_data)
dim(customer_data)

customer_data %>%
  count(retained) %>%
  mutate(
    percentage = n / sum(n) * 100
  )

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)
saveRDS(
  customer_data,
  "data/processed/customer_data.rds"
)

customer_data <- customer_data %>%
  mutate(
    family_size = readr::parse_number(
      as.character(household_size)
    )
  )

# Handle Missing Values
pca_data <- customer_data %>%
  select(
    recency,
    frequency,
    monetary,
    avg_basket,
    product_diversity,
    category_count,
    family_size
  )

# Replace Missing Values
pca_data <- pca_data %>%
  mutate(
    across(
      everything(),
      ~ ifelse(
        is.na(.x),
        median(.x, na.rm = TRUE),
        .x
      )
    )
  )

pca_data <- pca_data %>%
  select(
    where(~ sd(.x, na.rm = TRUE) > 0)
  )

pca_data <- pca_data %>%
  mutate(
    across(
      c(frequency, monetary, avg_basket,
        product_diversity, category_count),
      log1p
    )
  )

# PCA
pca_result <- prcomp(
  pca_data,
  center = TRUE,
  scale. = TRUE
)
summary(pca_result)

# Scree Plot
fviz_eig(
  pca_result,
  addlabels = TRUE
)

explained_variance <- summary(pca_result)$importance
explained_variance

cumulative_variance <- cumsum(
  pca_result$sdev^2 /
    sum(pca_result$sdev^2)
)
cumulative_variance

num_components <- which(
  cumulative_variance >= 0.80
)[1]
num_components

# Interpret PCA Loadings
pca_result$rotation
fviz_pca_var(
  pca_result,
  col.var = "contrib"
)

pca_scores <- as.data.frame(
  pca_result$x[
    ,
    1:num_components,
    drop = FALSE
  ]
)

# Determine Number of Clusters
fviz_nbclust(
  pca_scores,
  kmeans,
  method = "wss"
) +
  labs(
    title = "Elbow Method for Selecting K"
  )

silhouette_results <- data.frame()
for (k in 2:6) {
  set.seed(167)
  km <- kmeans(
    pca_scores,
    centers = k,
    nstart = 50
  )
  sil <- silhouette(
    km$cluster,
    dist(pca_scores)
  )
  silhouette_results <- rbind(
    silhouette_results,
    data.frame(
      k = k,
      average_silhouette =
        mean(sil[, 3])
    )
  )
}
silhouette_results

ggplot(
  silhouette_results,
  aes(
    x = k,
    y = average_silhouette
  )
) +
  geom_line() +
  geom_point(size = 3) +
  labs(
    title = "Average Silhouette Width",
    x = "Number of Clusters",
    y = "Average Silhouette Score"
  ) +
  theme_minimal()

set.seed(167)

final_kmeans <- kmeans(
  pca_scores,
  centers = 4,
  nstart = 50
)

customer_data$cluster <- factor(
  final_kmeans$cluster
)

fviz_cluster(
  final_kmeans,
  data = pca_scores,
  geom = "point",
  ellipse.type = "convex",
  main = "Customer Segmentation Using K-Means"
)

# Cluster Profile Table
cluster_profiles <- customer_data %>%
  group_by(cluster) %>%
  summarise(
    customers = n(),
    percentage = n() /
      nrow(customer_data) * 100,
    median_recency = median(
      recency,
      na.rm = TRUE
    ),
    median_frequency = median(
      frequency,
      na.rm = TRUE
    ),
    median_monetary = median(
      monetary,
      na.rm = TRUE
    ),
    median_avg_basket = median(
      avg_basket,
      na.rm = TRUE
    ),
    median_product_diversity = median(
      product_diversity,
      na.rm = TRUE
    ),
    median_category_count = median(
      category_count,
      na.rm = TRUE
    ),
    return_rate = mean(
      retained,
      na.rm = TRUE
    ) * 100,
    .groups = "drop"
  )
cluster_profiles

# Examining PCA Scores by Cluster
customer_data <- bind_cols(
  customer_data,
  pca_scores
)
pc_profiles <- customer_data %>%
  group_by(cluster) %>%
  summarise(
    across(
      starts_with("PC"),
      mean,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# Preparing Dataset
model_data <- customer_data %>%
  mutate(
    log_frequency = log1p(frequency),
    log_monetary = log1p(monetary),
    log_product_diversity =
      log1p(product_diversity),
    log_category_count =
      log1p(category_count),
    age = as.factor(age),
    income = as.factor(income),
    home_ownership =
      as.factor(home_ownership),
    marital_status =
      as.factor(marital_status),
    cluster = as.factor(cluster)
  )
model_data <- model_data %>%
  mutate(
    across(
      c(
        recency,
        log_frequency,
        log_monetary,
        avg_basket,
        log_product_diversity,
        log_category_count,
        family_size
      ),
      ~ ifelse(
        is.na(.x),
        median(.x, na.rm = TRUE),
        .x
      )
    )
  )
model_data <- model_data %>%
  mutate(
    across(
      c(
        age,
        income,
        home_ownership,
        marital_status
      ),
      ~ forcats::fct_na_value_to_level(
        .x,
        level = "Unknown"
      )
    )
  )

# Splitting into Training and Testing Sets
set.seed(167)

customer_split <- initial_split(
  model_data,
  prop = 0.80,
  strata = retained
)

train_data <- training(customer_split)
test_data <- testing(customer_split)

# First Logistic Regression Model
retention_model <- glm(
  retained ~
    recency +
    log_frequency +
    log_monetary +
    avg_basket +
    log_product_diversity +
    log_category_count +
    family_size +
    age +
    income +
    home_ownership +
    marital_status,
  data = train_data,
  family = binomial
)
family = binomial
summary(retention_model)
exp(coef(retention_model))

predicted_probabilities <- predict(
  retention_model,
  newdata = test_data,
  type = "response"
)
type = "response"

test_results <- test_data %>%
  mutate(
    predicted_probability =
      predicted_probabilities
  )

head(
  test_results %>%
    select(
      household_id,
      retained,
      predicted_probability
    )
)

test_results <- test_results %>%
  mutate(
    predicted_class = ifelse(
      predicted_probability >= 0.50,
      1,
      0
    )
  )

confusion_matrix <- table(
  Predicted = test_results$predicted_class,
  Actual = test_results$retained
)
confusion_matrix

TP <- confusion_matrix["1", "1"]
TN <- confusion_matrix["0", "0"]
FP <- confusion_matrix["1", "0"]
FN <- confusion_matrix["0", "1"]

sensitivity <- TP / (TP + FN)
specificity <- TN / (TN + FP)
precision <- TP / (TP + FP)
accuracy <- (TP + TN) /
  sum(confusion_matrix)

data.frame(
  Accuracy = accuracy,
  Sensitivity = sensitivity,
  Specificity = specificity,
  Precision = precision
)

names(test_data)
names(test_results)

test_results <- test_results %>%
  mutate(
    retained = factor(
      retained,
      levels = c(0, 1)
    )
  )

class(test_results$retained)
table(test_results$retained)

roc_curve_data <- yardstick::roc_curve(
  test_results,
  truth = retained,
  predicted_probability,
  event_level = "second"
)

roc_result <- yardstick::roc_auc(
  test_results,
  truth = retained,
  predicted_probability,
  event_level = "second"
)

roc_result

# Create Probability Groups
calibration_data <- test_results %>%
  mutate(
    probability_group = ntile(
      predicted_probability,
      10
    )
  ) %>%
  group_by(probability_group) %>%
  summarise(
    mean_predicted =
      mean(predicted_probability),
    actual_return_rate =
      mean(as.numeric(as.character(retained))),
    .groups = "drop"
  )

calibration_data

# Plot
ggplot(
  calibration_data,
  aes(
    x = mean_predicted,
    y = actual_return_rate
  )
) +
  geom_point(size = 3) +
  geom_line() +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "Logistic Regression Calibration",
    x = "Mean Predicted Probability",
    y = "Actual Return Rate"
  ) +
  theme_minimal()

# Add PCA Scores to Model Dataset
model_data <- bind_cols(
  model_data,
  pca_scores
)

set.seed(167)

customer_split <- initial_split(
  model_data,
  prop = 0.80,
  strata = retained
)

train_data <- training(customer_split)
test_data <- testing(customer_split)

# Model 2
pca_formula <- as.formula(
  paste(
    "retained ~",
    paste(
      paste0(
        "PC",
        1:num_components
      ),
      collapse = " + "
    ),
    "+ age + income + home_ownership + marital_status"
  )
)

names(train_data)
pca_formula

head(train_data %>%
       select(PC1...18, PC2...19, PC3...20,
              PC1...25, PC2...26, PC3...27))

pca_formula <- retained ~ PC1...18 + PC2...19 + PC3...20 +
  age + income + home_ownership + marital_status

pca_model <- glm(
  pca_formula,
  data = train_data,
  family = binomial
)

# Model 3
cluster_model <- glm(
  retained ~
    recency +
    log_frequency +
    log_monetary +
    avg_basket +
    log_product_diversity +
    log_category_count +
    family_size +
    age +
    income +
    home_ownership +
    marital_status +
    cluster,
  data = train_data,
  family = binomial
)

prob_model1 <- predict(
  retention_model,
  newdata = test_data,
  type = "response"
)
prob_model2 <- predict(
  pca_model,
  newdata = test_data,
  type = "response"
)
prob_model3 <- predict(
  cluster_model,
  newdata = test_data,
  type = "response"
)

model_comparison <- data.frame(
  Model = c(
    "Original Variables",
    "PCA Variables",
    "Original Variables + Clusters"
  ),
  AUC = c(
    roc_auc_vec(
      factor(test_data$retained,
             levels = c(0, 1)),
      prob_model1,
      event_level = "second"
    ),
    roc_auc_vec(
      factor(test_data$retained,
             levels = c(0, 1)),
      prob_model2,
      event_level = "second"
    ),
    roc_auc_vec(
      factor(test_data$retained,
             levels = c(0, 1)),
      prob_model3,
      event_level = "second"
    )
  )
)

model_comparison
vif(retention_model)

customer_data$predicted_return <- predict(
  cluster_model,
  newdata = model_data,
  type = "response"
)

marketing_profiles <- customer_data %>%
  group_by(cluster) %>%
  summarise(
    customers = n(),
    predicted_return_rate =
      mean(predicted_return) * 100,
    median_monetary =
      median(monetary, na.rm = TRUE),
    median_frequency =
      median(frequency, na.rm = TRUE),
    median_recency =
      median(recency, na.rm = TRUE),
    historical_return_rate =
      mean(retained) * 100,
    .groups = "drop"
  )

budget_table <- data.frame(
  cluster = c(
    "1",
    "2",
    "3",
    "4"
  ),
  allocation = c(
    200000,
    350000,
    300000,
    150000
  )
)

budget_table <- budget_table %>%
  mutate(
    budget_percentage =
      allocation / 1000000 * 100
  )

sum(budget_table$allocation)
sum(budget_table$budget_percentage)

final_budget_table <- marketing_profiles %>%
  mutate(
    cluster = as.character(cluster)
  ) %>%
  left_join(
    budget_table,
    by = "cluster"
  )








