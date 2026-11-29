
# ============================================================
# PROJECT: BeyondBMI
# SCRIPT: 04_robustness_checks.R
# PURPOSE: Alternative criteria and robustness analysis
# ============================================================


# 1. Load packages and cross-validation results ----

library(tidyverse)
library(pROC)

set.seed(2026)

clean_data <- readRDS("data/cv_results.rds")


# 2. Define ethnicity-adjusted BMI criteria ----

clean_data <- clean_data %>%
  mutate(
    adjusted_criteria = ifelse(
      ethnicity == "Non-Hispanic Asian",
      
      BMI >= 27.5 | (BMI >= 24.5 & comorbidity),
      
      BMI >= 30 | (BMI >= 27 & comorbidity)
    )
  )


# 3. Compare all three approaches ----

overall_results <- tibble(
  method = c(
    "Existing criteria",
    "Adjusted BMI criteria",
    "Machine learning"
  ),
  
  percentage_flagged = c(
    mean(clean_data$GLP1_criteria),
    mean(clean_data$adjusted_criteria),
    mean(clean_data$cv_flag)
  ) * 100,
  
  missed_cases = c(
    sum(clean_data$metabolic_risk == 1 &
          clean_data$GLP1_criteria == 0),
    
    sum(clean_data$metabolic_risk == 1 &
          clean_data$adjusted_criteria == 0),
    
    sum(clean_data$metabolic_risk == 1 &
          clean_data$cv_flag == 0)
  )
) %>%
  mutate(
    missed_per_1000 = missed_cases /
      nrow(clean_data) * 1000
  )

print(overall_results)


# 4. Compare ethnic group performance ----

adjusted_comparison <- clean_data %>%
  filter(metabolic_risk == 1) %>%
  group_by(ethnicity) %>%
  summarise(
    total_at_risk = n(),
    BMI_missed = mean(GLP1_criteria == 0) * 100,
    adjusted_missed = mean(adjusted_criteria == 0) * 100,
    model_missed = mean(cv_flag == 0) * 100
  )

print(adjusted_comparison)


# 5. Visualise the three approaches ----

adjusted_comparison %>%
  pivot_longer(
    cols = c(BMI_missed, adjusted_missed, model_missed),
    names_to = "method",
    values_to = "percentage_missed"
  ) %>%
  ggplot(
    aes(x = ethnicity,
        y = percentage_missed,
        fill = method)
  ) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "BMI_missed" = "grey60",
      "adjusted_missed" = "orange",
      "model_missed" = "steelblue"
    ),
    labels = c(
      "BMI_missed" = "Existing criteria",
      "adjusted_missed" = "Adjusted BMI",
      "model_missed" = "Machine learning"
    )
  ) +
  labs(
    title = "Comparing three metabolic risk approaches",
    x = NULL,
    y = "Percentage of elevated HbA1c cases missed",
    fill = "Method"
  ) +
  theme_minimal()

# 6. Define secondary HbA1c outcome ----

clean_data <- clean_data %>%
  mutate(
    high_HbA1c = ifelse(HbA1c >= 6.5, 1, 0)
  )

table(clean_data$high_HbA1c)


# 7. Evaluate detection of higher HbA1c ----

high_risk <- clean_data %>%
  filter(high_HbA1c == 1)

secondary_results <- tibble(
  method = c(
    "Existing criteria",
    "Adjusted BMI criteria",
    "Machine learning"
  ),
  
  total_cases = nrow(high_risk),
  
  missed_cases = c(
    sum(high_risk$GLP1_criteria == 0),
    sum(high_risk$adjusted_criteria == 0),
    sum(high_risk$cv_flag == 0)
  )
) %>%
  mutate(
    percentage_missed = missed_cases /
      total_cases * 100
  )

print(secondary_results)


# 8. Evaluate discrimination for secondary outcome ----

roc_secondary_BMI <- roc(
  clean_data$high_HbA1c,
  clean_data$BMI,
  direction = "<"
)

roc_secondary_ML <- roc(
  clean_data$high_HbA1c,
  clean_data$cv_risk,
  direction = "<"
)

auc(roc_secondary_BMI)
auc(roc_secondary_ML)


# 9. Calculate Brier score ----

# Lower Brier scores indicate better probability accuracy.

brier_model <- mean(
  (clean_data$cv_risk - clean_data$metabolic_risk)^2
)

# Baseline model predicts the training prevalence
# for every participant in each held-out fold.

clean_data$baseline_risk <- NA_real_

for (i in sort(unique(clean_data$fold))) {
  
  prevalence <- mean(
    clean_data$metabolic_risk[clean_data$fold != i]
  )
  
  clean_data$baseline_risk[clean_data$fold == i] <-
    prevalence
}

brier_baseline <- mean(
  (clean_data$baseline_risk -
     clean_data$metabolic_risk)^2
)

brier_model
brier_baseline


# 10. Create calibration data ----

calibration <- clean_data %>%
  mutate(risk_group = ntile(cv_risk, 10)) %>%
  group_by(risk_group) %>%
  summarise(
    predicted = mean(cv_risk),
    observed = mean(metabolic_risk),
    participants = n()
  )

print(calibration)


# 11. Plot model calibration ----

ggplot(calibration,
       aes(x = predicted, y = observed)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_point(size = 3, colour = "steelblue") +
  geom_line(colour = "steelblue") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    title = "Machine learning model calibration",
    x = "Predicted probability",
    y = "Observed proportion with elevated HbA1c"
  ) +
  theme_minimal()


# 12. Save final analytical results ----

write.csv(
  overall_results,
  "outputs/overall_results.csv",
  row.names = FALSE
)

write.csv(
  adjusted_comparison,
  "outputs/adjusted_comparison.csv",
  row.names = FALSE
)

write.csv(
  secondary_results,
  "outputs/secondary_results.csv",
  row.names = FALSE
)

write.csv(
  calibration,
  "outputs/calibration.csv",
  row.names = FALSE
)

saveRDS(clean_data, "data/final_results.rds")


# 9. Calculate Brier score ----

# Lower Brier scores indicate better probability accuracy.

brier_model <- mean(
  (clean_data$cv_risk - clean_data$metabolic_risk)^2
)

# Baseline model predicts the training prevalence
# for every participant in each held-out fold.

clean_data$baseline_risk <- NA_real_

for (i in sort(unique(clean_data$fold))) {

  prevalence <- mean(
    clean_data$metabolic_risk[clean_data$fold != i]
  )

  clean_data$baseline_risk[clean_data$fold == i] <-
    prevalence
}

brier_baseline <- mean(
  (clean_data$baseline_risk -
     clean_data$metabolic_risk)^2
)

brier_model
brier_baseline


# 10. Create calibration data ----

calibration <- clean_data %>%
  mutate(risk_group = ntile(cv_risk, 10)) %>%
  group_by(risk_group) %>%
  summarise(
    predicted = mean(cv_risk),
    observed = mean(metabolic_risk),
    participants = n()
  )

print(calibration)


# 11. Plot model calibration ----

ggplot(calibration,
       aes(x = predicted, y = observed)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_point(size = 3, colour = "steelblue") +
  geom_line(colour = "steelblue") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(
    title = "Machine learning model calibration",
    x = "Predicted probability",
    y = "Observed proportion with elevated HbA1c"
  ) +
  theme_minimal()


# 12. Save final analytical results ----

write.csv(
  overall_results,
  "outputs/overall_results.csv",
  row.names = FALSE
)

write.csv(
  adjusted_comparison,
  "outputs/adjusted_comparison.csv",
  row.names = FALSE
)

write.csv(
  secondary_results,
  "outputs/secondary_results.csv",
  row.names = FALSE
)

write.csv(
  calibration,
  "outputs/calibration.csv",
  row.names = FALSE
)


# 13. Evaluate waist-to-height ratio at matched workload ----

clean_data$WHtR_flag <- NA_integer_

for (i in sort(unique(clean_data$fold))) {
  
  train <- clean_data %>%
    filter(fold != i)
  
  test <- clean_data %>%
    filter(fold == i)
  
  flag_rate <- mean(train$GLP1_criteria)
  
  threshold <- quantile(
    train$WHtR,
    probs = 1 - flag_rate
  )
  
  clean_data$WHtR_flag[clean_data$fold == i] <-
    ifelse(test$WHtR >= threshold, 1, 0)
}


# 14. Calculate waist-to-height ratio performance ----

mean(clean_data$WHtR_flag) * 100

sum(clean_data$metabolic_risk == 1 &
      clean_data$WHtR_flag == 0)

mean(clean_data$metabolic_risk == 1 &
       clean_data$WHtR_flag == 0) * 1000


# 15. Compare all four approaches ----

overall_results <- bind_rows(
  overall_results,
  tibble(
    method = "Waist-to-height ratio",
    
    percentage_flagged =
      mean(clean_data$WHtR_flag) * 100,
    
    missed_cases =
      sum(clean_data$metabolic_risk == 1 &
            clean_data$WHtR_flag == 0),
    
    missed_per_1000 =
      mean(clean_data$metabolic_risk == 1 &
             clean_data$WHtR_flag == 0) * 1000
  )
) %>%
  distinct(method, .keep_all = TRUE)

print(overall_results)


# 16. Compare all four approaches by ethnicity ----

final_comparison <- clean_data %>%
  filter(metabolic_risk == 1) %>%
  group_by(ethnicity) %>%
  summarise(
    total_at_risk = n(),
    BMI_missed = mean(GLP1_criteria == 0) * 100,
    adjusted_missed = mean(adjusted_criteria == 0) * 100,
    WHtR_missed = mean(WHtR_flag == 0) * 100,
    model_missed = mean(cv_flag == 0) * 100
  )

print(final_comparison)


# 17. Save final results ----

write.csv(
  overall_results,
  "outputs/overall_results.csv",
  row.names = FALSE
)

write.csv(
  final_comparison,
  "outputs/final_comparison.csv",
  row.names = FALSE
)

saveRDS(clean_data, "data/final_results.rds")

