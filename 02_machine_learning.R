
# ============================================================
# PROJECT: BeyondBMI
# SCRIPT: 02_machine_learning.R
# PURPOSE: Predict elevated HbA1c using logistic regression
# ============================================================


# 1. Load packages and cleaned data ----

library(tidyverse)
library(pROC)

set.seed(2026)

clean_data <- readRDS("data/nhanes_clean.rds")


# 2. Split data into training and testing sets ----

# 80% training, 20% testing

index <- sample(
  1:nrow(clean_data),
  size = floor(0.8 * nrow(clean_data))
)

train <- clean_data[index, ]
test <- clean_data[-index, ]

dim(train)
dim(test)


# 3. Train logistic regression model ----

model <- glm(
  metabolic_risk ~ age + sex + BMI + waist,
  data = train,
  family = binomial
)

summary(model)


# 4. Predict risk in unseen participants ----

test$predicted_risk <- predict(
  model,
  newdata = test,
  type = "response"
)

head(test$predicted_risk)


# 5. Calculate ROC curves and AUC ----

roc_BMI <- roc(
  test$metabolic_risk,
  test$BMI,
  direction = "<"
)

roc_WHtR <- roc(
  test$metabolic_risk,
  test$WHtR,
  direction = "<"
)

roc_model <- roc(
  test$metabolic_risk,
  test$predicted_risk,
  direction = "<"
)

auc(roc_BMI)
auc(roc_WHtR)
auc(roc_model)


# 6. Visualise model performance ----

plot(roc_BMI,
     col = "red",
     lwd = 2,
     main = "Comparison of metabolic risk models")

plot(roc_WHtR,
     col = "blue",
     lwd = 2,
     add = TRUE)

plot(roc_model,
     col = "darkgreen",
     lwd = 2,
     add = TRUE)

legend(
  "bottomright",
  legend = c("BMI", "Waist-to-height", "Logistic regression"),
  col = c("red", "blue", "darkgreen"),
  lwd = 2
)


# 7. Save model and datasets ----

saveRDS(model, "data/model.rds")
saveRDS(train, "data/train.rds")
saveRDS(test, "data/test.rds")


# 8. Determine comparable screening threshold ----

# Calculate the proportion flagged by existing criteria
# using training data only.

flag_rate <- mean(train$GLP1_criteria)

train$predicted_risk <- predict(
  model,
  newdata = train,
  type = "response"
)

threshold <- quantile(
  train$predicted_risk,
  probs = 1 - flag_rate
)


# 9. Apply threshold to unseen test data ----

test$model_flag <- ifelse(
  test$predicted_risk >= threshold, 1, 0
)

# Compare proportion flagged by each method

mean(test$GLP1_criteria) * 100
mean(test$model_flag) * 100


# 10. Compare percentage of cases missed ----

test_at_risk <- test %>%
  filter(metabolic_risk == 1)

mean(test_at_risk$GLP1_criteria == 0) * 100

mean(test_at_risk$model_flag == 0) * 100


# 11. Compare performance across ethnic groups ----

comparison <- test_at_risk %>%
  group_by(ethnicity) %>%
  summarise(
    total_at_risk = n(),
    BMI_missed = mean(GLP1_criteria == 0) * 100,
    model_missed = mean(model_flag == 0) * 100,
    improvement = BMI_missed - model_missed
  )

print(comparison)


# 12. Save evaluation results ----

saveRDS(test, "data/test.rds")

dir.create("outputs", showWarnings = FALSE)

write.csv(
  comparison,
  "outputs/ethnicity_comparison.csv",
  row.names = FALSE
)