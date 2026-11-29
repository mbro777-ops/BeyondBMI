
# ============================================================
# PROJECT: BeyondBMI
# SCRIPT: 01_load_data.R
#
# Research question:
# Do BMI-based GLP-1 eligibility criteria overlook adults
# with elevated metabolic risk across different ethnic groups?
#
# Dataset: NHANES 2021-2023
# ============================================================


# 1. Load packages and set seed ----

library(tidyverse)
library(nhanesA)
library(pROC)

set.seed(2026)


# 2. Download NHANES datasets ----

demographics <- nhanes("DEMO_L")
body <- nhanes("BMX_L")
blood <- nhanes("GHB_L")
diabetes <- nhanes("DIQ_L")
blood_pressure <- nhanes("BPQ_L")


# 3. Explore the original datasets ----

head(demographics)
head(body)
head(blood)
head(diabetes)
head(blood_pressure)

dim(demographics)
names(body)
names(blood)


# 4. Combine datasets using participant ID ----

# SEQN is the unique identification number for each participant.

data <- demographics %>%
  inner_join(body, by = "SEQN") %>%
  inner_join(blood, by = "SEQN") %>%
  inner_join(diabetes, by = "SEQN") %>%
  inner_join(blood_pressure, by = "SEQN")

dim(data)


# 5. Select relevant variables ----

# SEQN      - Participant ID
# RIDAGEYR  - Age
# RIAGENDR  - Sex
# RIDRETH3  - Race and ethnicity
# BMXBMI    - Body mass index
# BMXWAIST  - Waist circumference (cm)
# BMXHT     - Height (cm)
# LBXGH     - HbA1c (%)
# DIQ010    - Diabetes diagnosis
# BPQ020    - High blood pressure history
# BPQ080    - High cholesterol history

data <- data %>%
  select(
    SEQN,
    RIDAGEYR,
    RIAGENDR,
    RIDRETH3,
    BMXBMI,
    BMXWAIST,
    BMXHT,
    LBXGH,
    DIQ010,
    BPQ020,
    BPQ080
  )


# 6. Rename variables for readability ----

data <- data %>%
  rename(
    id = SEQN,
    age = RIDAGEYR,
    sex = RIAGENDR,
    ethnicity = RIDRETH3,
    BMI = BMXBMI,
    waist = BMXWAIST,
    height = BMXHT,
    HbA1c = LBXGH,
    diabetes = DIQ010,
    hypertension = BPQ020,
    cholesterol = BPQ080
  )


# 7. Check data quality and missing values ----

head(data)
summary(data)

colSums(is.na(data))

table(data$diabetes, useNA = "ifany")
table(data$ethnicity, useNA = "ifany")
table(data$hypertension, useNA = "ifany")
table(data$cholesterol, useNA = "ifany")


# 8. Clean data and define study population ----

# Inclusion criteria:
# - Adults aged 18 or above
# - No self-reported diabetes diagnosis
# - Known hypertension and cholesterol status
# - Complete relevant measurements

clean_data <- data %>%
  filter(age >= 18) %>%
  filter(diabetes == "No") %>%
  filter(hypertension %in% c("Yes", "No")) %>%
  filter(cholesterol %in% c("Yes", "No")) %>%
  drop_na(age, sex, ethnicity, BMI,
          waist, height, HbA1c)

dim(clean_data)
table(clean_data$ethnicity)


# 9. Define the primary outcome ----

# Elevated glycaemic risk is defined as HbA1c >= 5.7%.
# 1 = Elevated HbA1c
# 0 = HbA1c below 5.7%

clean_data <- clean_data %>%
  mutate(
    metabolic_risk = ifelse(HbA1c >= 5.7, 1, 0)
  )


# 10. Define simplified GLP-1 eligibility criteria ----

# BMI >= 30, OR
# BMI >= 27 with hypertension or high cholesterol.
#
# This is a simplified proxy for medication eligibility,
# not a complete clinical eligibility assessment.

clean_data <- clean_data %>%
  mutate(
    comorbidity = hypertension == "Yes" |
      cholesterol == "Yes",
    
    GLP1_criteria = ifelse(
      BMI >= 30 | (BMI >= 27 & comorbidity),
      1, 0
    )
  )


# 11. Calculate waist-to-height ratio ----

# Alternative anthropometric measure to BMI.

clean_data <- clean_data %>%
  mutate(WHtR = waist / height)


# 12. Evaluate the existing BMI-based criteria ----

# Compare elevated HbA1c status against GLP-1 criteria.

table(
  clean_data$metabolic_risk,
  clean_data$GLP1_criteria
)

# Select participants with elevated HbA1c.

at_risk <- clean_data %>%
  filter(metabolic_risk == 1)

# Calculate percentage outside the simplified criteria.

mean(at_risk$GLP1_criteria == 0) * 100


# 13. Analyse differences between ethnic groups ----

ethnicity_results <- at_risk %>%
  group_by(ethnicity) %>%
  summarise(
    total_at_risk = n(),
    missed = sum(GLP1_criteria == 0),
    percentage_missed = missed / total_at_risk * 100
  )

print(ethnicity_results)


# 14. Visualise ethnic disparities ----

ggplot(
  ethnicity_results,
  aes(x = ethnicity, y = percentage_missed)
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Who do BMI-based GLP-1 criteria overlook?",
    x = "Ethnicity",
    y = "Percentage of elevated HbA1c cases missed"
  ) +
  theme_minimal()


# 15. Save cleaned dataset ----

dir.create("data", showWarnings = FALSE)

saveRDS(clean_data, "data/nhanes_clean.rds")
