
# ============================================================
# PROJECT: BeyondBMI
# SCRIPT: 03_model_evaluation.R
# PURPOSE: Cross-validation and ethnic disparity analysis
# ============================================================


# 1. Load packages and data ----

library(tidyverse)
library(pROC)

set.seed(2026)

clean_data <- readRDS("data/nhanes_clean.rds")


# 2. Create 10 folds ----

k <- 10

clean_data$fold <- sample(
  rep(1:k, length.out = nrow(clean_data))
)

clean_data$cv_risk <- NA_real_
clean_data$cv_flag <- NA_integer_


# 3. Perform 10-fold cross-validation ----

for (i in 1:k) {
  
  # Separate training and testing data
  
  train <- clean_data %>%
    filter(fold != i)
  
  test <- clean_data %>%
    filter(fold == i)
  
  # Train logistic regression
  
  model <- glm(
    metabolic_risk ~ age + sex + BMI + waist,
    data = train,
    family = binomial
  )
  
  # Calculate predicted risk
  
  train_predictions <- predict(
    model,
    newdata = train,
    type = "response"
  )
  
  test_predictions <- predict(
    model,
    newdata = test,
    type = "response"
  )
  
  # Match screening workload using training data
  
  flag_rate <- mean(train$GLP1_criteria)
  
  threshold <- quantile(
    train_predictions,
    probs = 1 - flag_rate
  )
  
  # Store predictions for unseen participants
  
  clean_data$cv_risk[clean_data$fold == i] <-
    test_predictions
  
  clean_data$cv_flag[clean_data$fold == i] <-
    ifelse(test_predictions >= threshold, 1, 0)
}


# 4. Evaluate cross-validated model performance ----

roc_BMI <- roc(
  clean_data$metabolic_risk,
  clean_data$BMI,
  direction = "<"
)

roc_WHtR <- roc(
  clean_data$metabolic_risk,
  clean_data$WHtR,
  direction = "<"
)

roc_CV <- roc(
  clean_data$metabolic_risk,
  clean_data$cv_risk,
  direction = "<"
)

auc(roc_BMI)
auc(roc_WHtR)
auc(roc_CV)


# 5. Compare screening workload ----

mean(clean_data$GLP1_criteria) * 100
mean(clean_data$cv_flag) * 100


# 6. Compare overall missed cases ----

at_risk <- clean_data %>%
  filter(metabolic_risk == 1)

mean(at_risk$GLP1_criteria == 0) * 100
mean(at_risk$cv_flag == 0) * 100


# 7. Evaluate performance across ethnic groups ----

cv_comparison <- at_risk %>%
  group_by(ethnicity) %>%
  summarise(
    total_at_risk = n(),
    BMI_missed = mean(GLP1_criteria == 0) * 100,
    model_missed = mean(cv_flag == 0) * 100,
    improvement = BMI_missed - model_missed
  )

print(cv_comparison)


# 8. Visualise ethnic disparities ----

plot_data <- cv_comparison %>%
  pivot_longer(
    cols = c(BMI_missed, model_missed),
    names_to = "method",
    values_to = "percentage_missed"
  )

ggplot(
  plot_data,
  aes(x = ethnicity,
      y = percentage_missed,
      fill = method)
) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(
    values = c("grey60", "steelblue"),
    labels = c("Existing criteria", "ML model")
  ) +
  labs(
    title = "Does machine learning reduce ethnic disparities?",
    subtitle = "10-fold cross-validation",
    x = NULL,
    y = "Percentage of elevated HbA1c cases missed",
    fill = "Method"
  ) +
  theme_minimal()


# 9. Save cross-validation results ----

dir.create("outputs", showWarnings = FALSE)

saveRDS(clean_data, "data/cv_results.rds")

write.csv(
  cv_comparison,
  "outputs/cv_comparison.csv",
  row.names = FALSE
)

# 10. Calculate AUC confidence intervals ----

ci.auc(roc_BMI)
ci.auc(roc_WHtR)
ci.auc(roc_CV)


# 11. Calculate subgroup confidence intervals ----

cv_comparison <- at_risk %>%
  group_by(ethnicity) %>%
  summarise(
    total_at_risk = n(),
    BMI_missed_n = sum(GLP1_criteria == 0),
    model_missed_n = sum(cv_flag == 0),
    
    BMI_missed = BMI_missed_n / n() * 100,
    model_missed = model_missed_n / n() * 100,
    
    BMI_lower = binom.test(
      BMI_missed_n, n()
    )$conf.int[1] * 100,
    
    BMI_upper = binom.test(
      BMI_missed_n, n()
    )$conf.int[2] * 100,
    
    model_lower = binom.test(
      model_missed_n, n()
    )$conf.int[1] * 100,
    
    model_upper = binom.test(
      model_missed_n, n()
    )$conf.int[2] * 100,
    
    improvement = BMI_missed - model_missed
  )

print(cv_comparison, width = Inf)


# 12. Save updated results ----

write.csv(
  cv_comparison,
  "outputs/cv_comparison.csv",
  row.names = FALSE
)

# 13. Calculate missed cases per 1,000 adults ----

BMI_missed_per_1000 <- mean(
  clean_data$metabolic_risk == 1 &
    clean_data$GLP1_criteria == 0
) * 1000

ML_missed_per_1000 <- mean(
  clean_data$metabolic_risk == 1 &
    clean_data$cv_flag == 0
) * 1000

BMI_missed_per_1000
ML_missed_per_1000

BMI_missed_per_1000 - ML_missed_per_1000

ci.auc(roc_BMI)
ci.auc(roc_WHtR)
ci.auc(roc_CV)

print(cv_comparison, width = Inf)
