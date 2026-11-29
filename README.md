# BeyondBMI
**Live interactive dashboard:** [Launch BeyondBMI] (https://maggiebrown.shinyapps.io/BeyondBMI/)

### Rethinking metabolic risk identification through machine learning

## Background

Body mass index (BMI) is widely used in determining eligibility for weight-management interventions, including GLP-1 receptor agonists. However, BMI does not directly measure metabolic health, and individuals with similar BMI values may have substantially different metabolic profiles.

BeyondBMI investigates whether a simple machine learning model can improve the identification of adults with elevated HbA1c compared with conventional BMI-based criteria.

## Research question

Can machine learning improve metabolic risk identification beyond conventional BMI-based GLP-1 eligibility criteria without substantially increasing screening workload?

## Dataset

Data were obtained from the National Health and Nutrition Examination Survey (NHANES), 2021–2023, provided by the US Centers for Disease Control and Prevention (CDC).

The final study population included 4,728 adults without self-reported diabetes, of whom 1,337 had elevated HbA1c.

The primary outcome was HbA1c ≥ 5.7%.

## Methodology

Four approaches were compared:

- **Existing BMI criteria:** BMI ≥ 30, or BMI ≥ 27 with self-reported hypertension or high cholesterol.
- **Adjusted BMI criteria:** An exploratory reduction in BMI thresholds by 2.5 units for non-Hispanic Asian participants.
- **Waist-to-height ratio:** A threshold-based anthropometric screening approach.
- **Machine learning:** Logistic regression incorporating age, sex, BMI and waist circumference.

Ten-fold cross-validation was used to generate out-of-sample predictions. Classification thresholds for the machine learning and waist-to-height ratio approaches were determined within training folds to approximate the existing screening workload.

## Evaluation

### Discrimination

| Predictor | AUC | Nominal 95% CI |
|---|---:|---:|
| BMI | 0.627 | 0.610–0.645 |
| Waist-to-height ratio | 0.675 | 0.659–0.692 |
| Logistic regression | 0.733 | 0.718–0.748 |

### Screening performance

| Approach | Cases missed | Missed cases per 1,000 adults |
|---|---:|---:|
| Existing criteria | 503 | 106.4 |
| Adjusted BMI criteria | 484 | 102.4 |
| Waist-to-height ratio | 479 | 101.3 |
| Machine learning | 392 | 82.9 |

The machine learning model identified a net additional 111 adults with elevated HbA1c, representing a 22.1% reduction in missed cases.

This was achieved at approximately the same screening workload: 46.4% of participants were flagged by existing criteria compared with 46.3% by machine learning.

### Ethnic disparities

Improvements were not consistent across ethnic groups.

| Ethnic group | Existing criteria: missed (%) | ML: missed (%) |
|---|---:|---:|
| Mexican American | 37.4 | 51.4 |
| Other Hispanic | 36.4 | 37.1 |
| Non-Hispanic White | 34.5 | 16.2 |
| Non-Hispanic Black | 38.7 | 42.9 |
| Non-Hispanic Asian | 68.1 | 56.5 |
| Other / Multiracial | 38.4 | 43.0 |

These findings demonstrate that improvements in aggregate model performance do not necessarily translate into equitable outcomes.

### Calibration and robustness

The model achieved a Brier score of 0.177 compared with 0.203 for a prevalence-based baseline.

Additional analyses investigated probability calibration, alternative anthropometric screening criteria and performance against a secondary HbA1c threshold of 6.5%.

## Interactive dashboard

The BeyondBMI Shiny dashboard allows users to explore:

- Overall screening performance
- ROC curves and AUC
- Probability calibration
- Ethnic disparities
- Subgroup confidence intervals
- Study methodology and limitations

## Reproducing the analysis

### Requirements

Install R and the following packages:

```r
install.packages(c(
  "tidyverse",
  "nhanesA",
  "pROC",
  "shiny",
  "bslib"
))
```

### Running the pipeline

Download or clone this repository and set the working directory to the project folder.

Run the following commands in order:

```r
dir.create("data", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

source("01_load_data.R")
source("02_machine_learning.R")
source("03_model_evaluation.R")
source("04_robustness_checks.R")
```

An internet connection is required to retrieve the original NHANES datasets.

A random seed of 2026 is used for data splitting and cross-validation.

To launch the interactive dashboard:

```r
shiny::runApp()
```

### Repository structure

| File | Purpose |
|---|---|
| 01_load_data.R | Data retrieval, cleaning and feature engineering |
| 02_machine_learning.R | Initial model development and held-out evaluation |
| 03_model_evaluation.R | Ten-fold cross-validation and subgroup analysis |
| 04_robustness_checks.R | Alternative screening approaches and robustness checks |
| app.R | Interactive Shiny dashboard |

## Who benefits, and who could be harmed?

This research may benefit researchers investigating alternative approaches to metabolic screening, particularly where conventional anthropometric thresholds overlook individuals with elevated HbA1c.

However, implementing the model without further validation could disadvantage populations for whom detection performance deteriorates. False positives could also result in unnecessary investigations, while false negatives could provide inappropriate reassurance.

The model is not intended for individual clinical decision-making.

## Limitations

- Cross-sectional data cannot establish future disease risk or treatment benefit.
- NHANES survey weights were not incorporated.
- Complete-case analysis may introduce selection bias.
- Some ethnic subgroups have relatively small sample sizes.
- Confidence intervals do not fully account for survey design or cross-validation uncertainty.
- Self-reported comorbidities may be subject to measurement error.
- The BMI-based eligibility rule is a simplified research comparator, not a complete prescribing guideline.
- External clinical validation is required.

## Future work

With an additional month, this project would investigate survey-weighted modelling, external validation, subgroup-specific calibration and alternative model specifications. Further work would also explore approaches to improving subgroup performance without substantially increasing screening workload.

## Data and software attribution

- NHANES, National Center
