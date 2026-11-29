
# ============================================================
# PROJECT: BeyondBMI
# SCRIPT: app.R
# PURPOSE: Interactive research dashboard
# ============================================================


# 1. Load packages ----

library(shiny)
library(bslib)
library(tidyverse)
library(pROC)


# 2. Load analytical results ----

data <- readRDS("data/final_results.rds")

overall <- read.csv("outputs/overall_results.csv")

ethnicity <- read.csv("outputs/final_comparison.csv")

calibration <- read.csv("outputs/calibration.csv")

secondary <- read.csv("outputs/secondary_results.csv")

# Calculate subgroup confidence intervals from saved predictions
confidence <- data %>%
  filter(metabolic_risk == 1) %>%
  select(ethnicity, GLP1_criteria, cv_flag) %>%
  pivot_longer(c(GLP1_criteria, cv_flag), names_to = "method", values_to = "flag") %>%
  group_by(ethnicity, method) %>%
  summarise(n = n(), missed = sum(flag == 0), .groups = "drop") %>%
  rowwise() %>%
  mutate(estimate = 100 * missed / n,
         lower = 100 * binom.test(missed, n)$conf.int[1],
         upper = 100 * binom.test(missed, n)$conf.int[2]) %>%
  ungroup() %>%
  mutate(method = recode(method, GLP1_criteria = "Existing criteria",
                         cv_flag = "Machine learning"))


# 3. Prepare dashboard variables ----

roc_BMI <- roc(
  data$metabolic_risk, data$BMI,
  direction = "<", quiet = TRUE
)

roc_WHtR <- roc(
  data$metabolic_risk, data$WHtR,
  direction = "<", quiet = TRUE
)

roc_ML <- roc(
  data$metabolic_risk, data$cv_risk,
  direction = "<", quiet = TRUE
)

methods <- c(
  "Existing criteria",
  "Adjusted BMI criteria",
  "Waist-to-height ratio",
  "Machine learning"
)

colours <- c(
  "Existing criteria" = "#94A3B8",
  "Adjusted BMI criteria" = "#D69E36",
  "Waist-to-height ratio" = "#527DB3",
  "Machine learning" = "#00897B"
)

baseline <- overall %>%
  filter(method == "Existing criteria")

ml <- overall %>%
  filter(method == "Machine learning")

reduction <- 100 * (
  baseline$missed_cases - ml$missed_cases
) / baseline$missed_cases


# 4. Define dashboard appearance ----

ui <- page_navbar(
  fillable = FALSE,
  title = "BeyondBMI",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#00897B"
  ),
  
  
  # TAB 1: Overview ----
  
  nav_panel(
    "Overview",
    
    h2("Beyond BMI: Rethinking metabolic risk"),
    
    p(
      "Can machine learning identify elevated HbA1c more effectively than simplified BMI-based GLP-1 eligibility criteria?"
    ),
    
    p("NHANES 2021-2023 | 10-fold cross-validation"),
    
    layout_columns(
      
      value_box(
        title = "Study population",
        value = format(nrow(data), big.mark = ",")
      ),
      
      value_box(
        title = "ML model AUC",
        value = round(as.numeric(auc(roc_ML)), 3)
      ),
      
      value_box(
        title = "Reduction in missed cases",
        value = paste0(round(reduction, 1), "%")
      ),
      
      value_box(
        title = "Additional cases identified",
        value = baseline$missed_cases - ml$missed_cases
      ),
      
      col_widths = c(3, 3, 3, 3)
    ),
    
    layout_columns(
      
      card(
        card_header("Missed cases per 1,000 adults"),
        plotOutput("overall_plot")
      ),
      
      card(
        card_header("Screening workload"),
        plotOutput("workload_plot")
      )
    ),
    
    card(
      card_header("Key findings"),
      p(
        "Machine learning identifies more adults with
        elevated HbA1c at approximately the same
        screening workload."
      ),
      p(
        "However, improvements are not consistent
        across ethnic groups."
      ),
      tableOutput("overall_table")
    )
  ),
  
  
  # TAB 2: Model performance ----
  
  nav_panel(
    "Model performance",
    
    h2("Evaluating predictive performance"),
    
    layout_columns(
      
      card(
        card_header("ROC curves"),
        plotOutput("roc_plot", height = "400px")
      ),
      
      card(
        card_header("Area under the curve"),
        plotOutput("auc_plot", height = "400px")
      )
    ),
    
    layout_columns(
      
      card(
        card_header("Calibration"),
        plotOutput("calibration_plot")
      ),
      
      card(
        card_header("Secondary outcome: HbA1c >= 6.5%"),
        tableOutput("secondary_table"),
        p(
          "A single elevated HbA1c measurement does
          not establish a confirmed diabetes diagnosis."
        )
      )
    )
  ),
  
  
  # TAB 3: Ethnic disparities ----
  
  nav_panel(
    "Ethnic disparities",
    
    h2("Who is being overlooked?"),
    
    p(
      "Better overall model performance does not
      necessarily mean better performance for
      every population."
    ),
    
    layout_sidebar(
      
      sidebar = sidebar(
        
        selectInput(
          "ethnic_group",
          "Select ethnic group",
          choices = c(
            "All groups",
            ethnicity$ethnicity
          )
        ),
        
        checkboxGroupInput(
          "selected_methods",
          "Select approaches",
          choices = methods,
          selected = methods
        ),
        
        p(
          "Smaller subgroup sample sizes increase
          uncertainty in the estimates."
        )
      ),
      
      fillable = FALSE,
      card(
        card_header("Percentage of elevated HbA1c cases missed"),
        plotOutput("ethnicity_plot", height = "600px", fill = FALSE)
      ),
      card(
        card_header("Uncertainty in subgroup estimates"),
        plotOutput("confidence_plot", height = "450px", fill = FALSE),
        p("Nominal 95% binomial confidence intervals. These do not fully account for survey design or cross-validation uncertainty.")
      ),
      card(
        card_header("Subgroup results"),
        tableOutput("ethnicity_table")
      )
    )
  ),
  
  # TAB 4: Methodology and limitations ----
  
  nav_panel(
    "Methodology",
    
    h2("Study methodology"),
    
    card(
      card_header("Data and study population"),
      
      p(
        "Data were obtained from the US National
        Health and Nutrition Examination Survey
        (NHANES), 2021-2023."
      ),
      
      p(
        "The analysis includes adults aged 18 or
        older without self-reported diabetes and
        with complete relevant measurements."
      )
    ),
    
    card(
      card_header("Outcome and comparators"),
      
      p("Primary outcome: HbA1c >= 5.7%."),
      
      tags$ul(
        tags$li(
          "Existing criteria: BMI >= 30 or BMI >= 27
          with selected comorbidities."
        ),
        tags$li(
          "Adjusted BMI: exploratory reduction of
          BMI thresholds by 2.5 units for Asian
          participants."
        ),
        tags$li(
          "Waist-to-height ratio: threshold selected
          using training data."
        ),
        tags$li(
          "Machine learning: logistic regression
          using age, sex, BMI and waist circumference."
        )
      )
    ),
    
    card(
      card_header("Evaluation"),
      
      p(
        "Ten-fold cross-validation was used to
        generate out-of-sample predictions."
      ),
      
      p(
        "Model and waist-to-height thresholds were
        selected within training folds to approximate
        the existing screening workload."
      ),
      
      p(
        "Evaluation included AUC, missed cases per
        1,000 adults, subgroup performance and
        probability calibration."
      )
    ),
    
    card(
      card_header("Limitations and potential harms"),
      
      tags$ul(
        tags$li(
          "Cross-sectional data cannot establish
          future disease risk or treatment benefit."
        ),
        tags$li(
          "The analysis does not incorporate
          NHANES survey weights."
        ),
        tags$li(
          "Some ethnic subgroups have small
          sample sizes."
        ),
        tags$li(
          "The model improves overall detection
          but worsens detection for some groups."
        ),
        tags$li(
          "Complete-case analysis may introduce
          selection bias."
        ),
        tags$li(
          "External clinical validation is required."
        )
      ),
      
      strong(
        "Research demonstration only. This dashboard
        is not a clinical decision tool and does not
        recommend GLP-1 medication."
      )
    )
    
  )
)

# 5. Define server calculations and plots ----

server <- function(input, output, session) {
  
  
  # Overall performance plot ----
  
  output$overall_plot <- renderPlot({
    
    ggplot(
      overall,
      aes(
        x = reorder(method, -missed_per_1000),
        y = missed_per_1000,
        fill = method
      )
    ) +
      geom_col(width = 0.65) +
      geom_text(
        aes(label = round(missed_per_1000, 1)),
        hjust = -0.15
      ) +
      coord_flip() +
      scale_fill_manual(values = colours) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(x = NULL, y = "Missed cases per 1,000") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })
  
  
  # Screening workload plot ----
  
  output$workload_plot <- renderPlot({
    
    ggplot(
      overall,
      aes(
        x = method,
        y = percentage_flagged,
        fill = method
      )
    ) +
      geom_col(width = 0.65) +
      geom_text(
        aes(label = paste0(
          round(percentage_flagged, 1), "%"
        )),
        hjust = -0.15
      ) +
      coord_flip() +
      scale_fill_manual(values = colours) +
      scale_y_continuous(limits = c(0, 100)) +
      labs(x = NULL, y = "Percentage flagged") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })
  
  
  # Overall results table ----
  
  output$overall_table <- renderTable({
    
    overall %>%
      transmute(
        Approach = method,
        `Flagged (%)` = round(percentage_flagged, 1),
        `Cases missed` = missed_cases,
        `Missed per 1,000` = round(missed_per_1000, 1)
      )
    
  }, digits = 1)
  
  
  # ROC curves ----
  
  output$roc_plot <- renderPlot({
    
    ggroc(
      list(
        "BMI" = roc_BMI,
        "Waist-to-height" = roc_WHtR,
        "Machine learning" = roc_ML
      ),
      legacy.axes = TRUE,
      linewidth = 1.2
    ) +
      scale_colour_manual(values = c("BMI" = "#94A3B8", "Waist-to-height" = "#527DB3", "Machine learning" = "#00897B")) +
      geom_abline(
        intercept = 0,
        slope = 1,
        linetype = "dashed",
        colour = "grey60"
      ) +
      labs(
        x = "False positive rate",
        y = "True positive rate",
        colour = "Approach"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  
  
  # AUC comparison ----
  
  output$auc_plot <- renderPlot({
    
    auc_data <- tibble(
      method = c(
        "BMI",
        "Waist-to-height",
        "Machine learning"
      ),
      AUC = c(
        as.numeric(auc(roc_BMI)),
        as.numeric(auc(roc_WHtR)),
        as.numeric(auc(roc_ML))
      )
    )
    
    ggplot(auc_data, aes(method, AUC, fill = method)) +
      geom_col(width = 0.6) +
      geom_text(
        aes(label = round(AUC, 3)),
        vjust = -0.5
      ) +
      scale_y_continuous(limits = c(0, 1)) +
      scale_fill_manual(
        values = c("#94A3B8", "#00897B", "#527DB3")
      ) +
      labs(x = NULL, y = "AUC") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "none")
  })
  
  
  # Calibration plot ----
  
  output$calibration_plot <- renderPlot({
    
    ggplot(calibration, aes(predicted, observed)) +
      geom_abline(
        intercept = 0,
        slope = 1,
        linetype = "dashed"
      ) +
      geom_point(size = 3, colour = "#00897B") +
      geom_line(colour = "#00897B") +
      coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
      labs(
        x = "Predicted probability",
        y = "Observed proportion"
      ) +
      theme_minimal(base_size = 13)
  })
  
  
  # Secondary outcome table ----
  
  output$secondary_table <- renderTable({
    
    secondary %>%
      transmute(
        Approach = method,
        `Cases missed` = missed_cases,
        `Missed (%)` = round(percentage_missed, 1)
      )
    
  }, digits = 1)
  
  
  # Prepare interactive ethnicity data ----
  
  filtered_ethnicity <- reactive({
    
    result <- ethnicity %>%
      pivot_longer(
        cols = c(
          BMI_missed,
          adjusted_missed,
          WHtR_missed,
          model_missed
        ),
        names_to = "method",
        values_to = "percentage_missed"
      ) %>%
      mutate(
        method = recode(
          method,
          BMI_missed = "Existing criteria",
          adjusted_missed = "Adjusted BMI criteria",
          WHtR_missed = "Waist-to-height ratio",
          model_missed = "Machine learning"
        )
      ) %>%
      filter(method %in% input$selected_methods)
    
    if (input$ethnic_group != "All groups") {
      
      result <- result %>%
        filter(ethnicity == input$ethnic_group)
    }
    
    result
  })
  
  
  # Interactive ethnicity plot ----
  
  output$ethnicity_plot <- renderPlot({
    
    validate(
      need(
        length(input$selected_methods) > 0,
        "Please select at least one approach."
      )
    )
    
    ggplot(
      filtered_ethnicity(),
      aes(
        x = ethnicity,
        y = percentage_missed,
        fill = method
      )
    ) +
      geom_col(position = "dodge") +
      coord_flip() +
      scale_fill_manual(values = colours) +
      scale_y_continuous(limits = c(0, 100)) +
      labs(
        x = NULL,
        y = "Percentage missed",
        fill = "Approach"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  
  
  # Interactive ethnicity table ----
  
  output$ethnicity_table <- renderTable({
    
    filtered_ethnicity() %>%
      transmute(
        Ethnicity = ethnicity,
        Approach = method,
        `Elevated HbA1c cases` = total_at_risk,
        `Missed (%)` = round(percentage_missed, 1)
      )
    
  }, digits = 1)
  
  # Confidence intervals ----
  output$confidence_plot <- renderPlot({
    ci_data <- confidence %>%
      filter(method %in% input$selected_methods)
    if (input$ethnic_group != "All groups") {
      ci_data <- ci_data %>% filter(ethnicity == input$ethnic_group)
    }
    validate(need(nrow(ci_data) > 0,
                  "Select Existing criteria or Machine learning to see confidence intervals."))
    ggplot(ci_data, aes(ethnicity, estimate, colour = method)) +
      geom_pointrange(aes(ymin = lower, ymax = upper),
                      position = position_dodge(width = 0.5)) +
      coord_flip() +
      scale_colour_manual(values = colours) +
      scale_y_continuous(limits = c(0, 100)) +
      labs(x = NULL, y = "Percentage missed (95% CI)", colour = "Approach") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
}


# 6. Launch application ----

shinyApp(ui = ui, server = server)

