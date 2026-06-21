library(shiny)
library(dplyr)
library(ggplot2)
library(scales)

# Files inside app/data are bundled when the app is deployed.
required_app_files <- c(
  "data/nhanes_app_data.rds",
  "data/logistic_model.rds",
  "data/selected_threshold.csv",
  "data/model_comparison.csv"
)

if (!all(file.exists(required_app_files))) {
  stop(
    "App data are missing. From the project root, run the download, cleaning, ",
    "modeling, and R/prepare_app_data.R scripts before launching the app.",
    call. = FALSE
  )
}

nhanes <- readRDS("data/nhanes_app_data.rds")
prediction_model <- readRDS("data/logistic_model.rds")
classification_threshold <- read.csv("data/selected_threshold.csv")$threshold[[1]]
model_comparison <- read.csv("data/model_comparison.csv")

app_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", color = "#17324D"),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

# UI: everything the user sees.
ui <- fluidPage(
  tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")),

  div(
    class = "hero",
    h1("NHANES Diabetes Explorer"),
    p("Explore HbA1c- or fasting-glucose evidence of undiagnosed diabetes, 2021–2023")
  ),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      h3("Filter participants"),
      sliderInput(
        "age_range", "Age range",
        min = min(nhanes$age), max = max(nhanes$age),
        value = range(nhanes$age), step = 1
      ),
      checkboxGroupInput(
        "sex", "Sex",
        choices = levels(nhanes$sex),
        selected = levels(nhanes$sex)
      ),
      selectizeInput(
        "race", "Race/ethnicity",
        choices = levels(nhanes$race_ethnicity),
        selected = levels(nhanes$race_ethnicity),
        multiple = TRUE
      ),
      checkboxGroupInput(
        "outcome", "Laboratory classification",
        choices = c("No evidence" = 0, "Meets study definition" = 1),
        selected = c(0, 1)
      ),
      actionButton("reset", "Reset filters", class = "btn-primary"),
      hr(),
      p(
        class = "small-note",
        "Weighted estimates use the NHANES fasting-subsample weight. The analysis is restricted to adults without a reported diabetes diagnosis who have classifiable laboratory results."
      )
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel(
          "Overview",
          br(),
          fluidRow(
            column(4, uiOutput("sample_card")),
            column(4, uiOutput("prevalence_card")),
            column(4, uiOutput("lab_card"))
          ),
          br(),
          fluidRow(
            column(
              7,
              radioButtons(
                "lab_measure", "Laboratory distribution",
                choices = c(
                  "HbA1c" = "hba1c",
                  "Fasting plasma glucose" = "fasting_glucose"
                ),
                selected = "hba1c",
                inline = TRUE
              ),
              plotOutput("lab_distribution", height = 345)
            ),
            column(5, plotOutput("age_prevalence", height = 390))
          )
        ),
        tabPanel(
          "Explore groups",
          br(),
          selectInput(
            "group_variable", "Compare weighted prevalence by",
            choices = c("Sex" = "sex", "Race/ethnicity" = "race_ethnicity")
          ),
          plotOutput("group_plot", height = 470),
          tableOutput("group_table")
        ),
        tabPanel(
          "Cleaned data",
          br(),
          fluidRow(
            column(
              4,
              selectInput(
                "x_variable", "Horizontal variable",
                choices = c(
                  "Age" = "age", "BMI" = "bmi", "Waist (cm)" = "waist_cm",
                  "Systolic BP" = "mean_systolic_bp",
                  "Sedentary minutes" = "sedentary_minutes",
                  "HbA1c" = "hba1c", "Fasting glucose" = "fasting_glucose"
                ), selected = "age"
              )
            ),
            column(
              4,
              selectInput(
                "y_variable", "Vertical variable",
                choices = c(
                  "HbA1c" = "hba1c", "Fasting glucose" = "fasting_glucose",
                  "BMI" = "bmi", "Waist (cm)" = "waist_cm",
                  "Systolic BP" = "mean_systolic_bp"
                ), selected = "hba1c"
              )
            ),
            column(4, br(), downloadButton("download_cleaned", "Download filtered CSV"))
          ),
          plotOutput("cleaned_scatter", height = 420),
          h4("Filtered cleaned data (first 100 rows)"),
          DT::DTOutput("cleaned_table")
        ),
        tabPanel(
          "Model comparison",
          br(),
          p(
            "All models use the same split and predictor set. Thresholds come from five-fold out-of-fold training predictions."
          ),
          plotOutput("model_auc", height = 410),
          tableOutput("model_table")
        ),
        tabPanel(
          "Risk demonstration",
          br(),
          div(
            class = "warning-box",
            strong("Educational demonstration only."),
            " This model is not validated for diagnosis or patient care."
          ),
          fluidRow(
            column(
              5,
              sliderInput("pred_age", "Age", 20, 80, 50, step = 1),
              selectInput("pred_sex", "Sex", choices = levels(nhanes$sex)),
              selectInput(
                "pred_race", "Race/ethnicity",
                choices = levels(nhanes$race_ethnicity)
              ),
              sliderInput("pred_waist", "Waist circumference (cm)", 55, 170, 95),
              selectInput(
                "pred_education", "Education", choices = levels(nhanes$education)
              ),
              sliderInput("pred_sbp", "Mean systolic BP (mmHg)", 80, 220, 125),
              selectInput(
                "pred_smoking", "Smoking status",
                choices = levels(nhanes$smoking_status)
              ),
              sliderInput(
                "pred_sedentary", "Sedentary minutes/day", 0, 1200, 420,
                step = 30
              ),
              selectInput(
                "pred_insurance", "Health insurance",
                choices = levels(nhanes$health_insurance)
              ),
              selectInput(
                "pred_care", "Usual source of care",
                choices = levels(nhanes$usual_source_of_care)
              )
            ),
            column(
              7,
              div(class = "prediction-card", uiOutput("predicted_risk")),
              h4("How this works"),
              p(
                "The app sends the selected values to the logistic model and converts the model's log-odds into a probability. The displayed classification cutoff was selected using the training set only."
              ),
              verbatimTextOutput("prediction_code")
            )
          )
        ),
        tabPanel(
          "About",
          h3("Outcome definition"),
          p(
            "Undiagnosed diabetes is defined here among adults without a reported previous diagnosis as HbA1c ≥ 6.5% or fasting plasma glucose ≥ 126 mg/dL. Single survey measurements are not a confirmed clinical diagnosis."
          ),
          h3("Data source"),
          p(
            tags$a(
              href = "https://wwwn.cdc.gov/nchs/nhanes/continuousnhanes/default.aspx?Cycle=2021-2023",
              target = "_blank",
              "CDC NHANES August 2021–August 2023"
            )
          ),
          h3("What to notice in the code"),
          tags$ul(
            tags$li("Inputs live in the UI."),
            tags$li("Reactive expressions recompute only when their inputs change."),
            tags$li("renderPlot(), renderUI(), and renderTable() create outputs."),
            tags$li("req() prevents calculations when a required selection is empty.")
          )
        )
      )
    )
  )
)

# Server: the reactive logic behind the UI.
server <- function(input, output, session) {

  observeEvent(input$reset, {
    updateSliderInput(session, "age_range", value = range(nhanes$age))
    updateCheckboxGroupInput(
      session, "sex", selected = levels(nhanes$sex)
    )
    updateSelectizeInput(
      session, "race", selected = levels(nhanes$race_ethnicity)
    )
    updateCheckboxGroupInput(session, "outcome", selected = c(0, 1))
  })

  # This reactive dataset is shared by every overview output.
  filtered_data <- reactive({
    req(length(input$sex) > 0, length(input$race) > 0, length(input$outcome) > 0)

    nhanes %>%
      filter(
        age >= input$age_range[1],
        age <= input$age_range[2],
        sex %in% input$sex,
        race_ethnicity %in% input$race,
        undiagnosed_diabetes %in% as.integer(input$outcome)
      )
  })

  weighted_prevalence <- reactive({
    dat <- filtered_data()
    req(nrow(dat) > 0)
    weighted.mean(
      dat$undiagnosed_diabetes,
      dat$fasting_subsample_weight,
      na.rm = TRUE
    )
  })

  output$sample_card <- renderUI({
    value_card("Filtered sample", comma(nrow(filtered_data())), "Unweighted participants")
  })

  output$prevalence_card <- renderUI({
    value_card(
      "Weighted prevalence",
      percent(weighted_prevalence(), accuracy = 0.1),
      "HbA1c ≥6.5% or FPG ≥126 mg/dL"
    )
  })

  output$lab_card <- renderUI({
    dat <- filtered_data()
    if (identical(input$lab_measure, "fasting_glucose")) {
      value_card(
        "Weighted mean FPG",
        paste0(
          round(weighted.mean(
            dat$fasting_glucose, dat$fasting_subsample_weight
          )),
          " mg/dL"
        ),
        "Fasting plasma glucose"
      )
    } else {
      value_card(
        "Weighted mean HbA1c",
        paste0(round(weighted.mean(
          dat$hba1c, dat$fasting_subsample_weight
        ), 1), "%"),
        "Glycated hemoglobin"
      )
    }
  })

  output$lab_distribution <- renderPlot({
    # UPDATED: the same reactive chart teaches switching measures in Shiny.
    is_fpg <- identical(input$lab_measure, "fasting_glucose")
    measure <- if (is_fpg) "fasting_glucose" else "hba1c"
    threshold <- if (is_fpg) 126 else 6.5
    bin_width <- if (is_fpg) 5 else 0.25
    measure_title <- if (is_fpg) "Fasting plasma glucose" else "HbA1c"
    x_label <- if (is_fpg) "Fasting plasma glucose (mg/dL)" else "HbA1c (%)"

    ggplot(
      filtered_data(),
      aes(x = .data[[measure]], weight = fasting_subsample_weight)
    ) +
      geom_histogram(
        binwidth = bin_width, boundary = 0,
        fill = "#2C7FB8", color = "white"
      ) +
      geom_vline(
        xintercept = threshold,
        linetype = 2, color = "#D95F02", linewidth = 1
      ) +
      annotate("text", x = threshold, y = Inf, label = "Diagnostic threshold",
               vjust = 1.5,
               hjust = 0, color = "#A94700") +
      labs(
        title = paste(measure_title, "distribution"),
        subtitle = "Weighted fasting-subsample distribution",
        x = x_label, y = "Weighted count"
      ) +
      app_theme
  })

  output$age_prevalence <- renderPlot({
    age_summary <- filtered_data() %>%
      mutate(age_group = cut(
        age,
        breaks = c(20, 40, 50, 60, 70, Inf),
        right = FALSE,
        labels = c("20–39", "40–49", "50–59", "60–69", "70+")
      )) %>%
      group_by(age_group) %>%
      summarise(
        prevalence = weighted.mean(
          undiagnosed_diabetes, fasting_subsample_weight, na.rm = TRUE
        ),
        n = n(),
        .groups = "drop"
      ) %>%
      filter(n > 0)

    ggplot(age_summary, aes(x = age_group, y = prevalence)) +
      geom_col(fill = "#D95F02", width = 0.7) +
      geom_text(aes(label = percent(prevalence, accuracy = 0.1)), vjust = -0.35) +
      scale_y_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.14))) +
      labs(
        title = "Prevalence by age",
        subtitle = "Weighted estimate within the selected filters",
        x = "Age group", y = "Weighted prevalence"
      ) +
      app_theme
  })

  group_summary <- reactive({
    dat <- filtered_data()
    group_name <- input$group_variable

    dat %>%
      mutate(group = .data[[group_name]]) %>%
      group_by(group) %>%
      summarise(
        prevalence = weighted.mean(
          undiagnosed_diabetes, fasting_subsample_weight, na.rm = TRUE
        ),
        mean_hba1c = weighted.mean(
          hba1c, fasting_subsample_weight, na.rm = TRUE
        ),
        mean_fpg = weighted.mean(
          fasting_glucose, fasting_subsample_weight, na.rm = TRUE
        ),
        participants = n(),
        .groups = "drop"
      ) %>%
      arrange(prevalence)
  })

  output$group_plot <- renderPlot({
    ggplot(group_summary(), aes(x = prevalence, y = reorder(group, prevalence))) +
      geom_col(fill = "#2C7FB8", width = 0.68) +
      geom_text(
        aes(label = percent(prevalence, accuracy = 0.1)),
        hjust = -0.15
      ) +
      scale_x_continuous(labels = label_percent(), expand = expansion(mult = c(0, 0.18))) +
      labs(
        title = "Weighted prevalence comparison",
        subtitle = "Descriptive estimates; differences are not adjusted for confounding",
        x = "Weighted prevalence", y = NULL
      ) +
      app_theme
  })

  output$group_table <- renderTable({
    group_summary() %>%
      mutate(
        prevalence = percent(prevalence, accuracy = 0.1),
        mean_hba1c = round(mean_hba1c, 2),
        mean_fpg = round(mean_fpg, 1)
      ) %>%
      rename(
        Group = group,
        `Weighted prevalence` = prevalence,
        `Weighted mean HbA1c` = mean_hba1c,
        `Weighted mean FPG` = mean_fpg,
        Participants = participants
      )
  }, striped = TRUE, bordered = FALSE)

  output$cleaned_scatter <- renderPlot({
    dat <- filtered_data()
    req(input$x_variable != input$y_variable)
    ggplot(
      dat,
      aes(
        x = .data[[input$x_variable]], y = .data[[input$y_variable]],
        color = factor(undiagnosed_diabetes)
      )
    ) +
      geom_point(alpha = 0.45, size = 1.8, na.rm = TRUE) +
      geom_smooth(method = "loess", se = FALSE, linewidth = 0.8, na.rm = TRUE) +
      scale_color_manual(
        values = c("0" = "#2C7FB8", "1" = "#D95F02"),
        labels = c("No evidence", "Meets study definition")
      ) +
      labs(
        title = "Explore relationships in the cleaned dataset",
        subtitle = "Points are participants; curves are descriptive smooths",
        x = input$x_variable, y = input$y_variable,
        color = "Classification"
      ) +
      app_theme
  })

  output$cleaned_table <- DT::renderDT({
    filtered_data() %>%
      select(-fasting_subsample_weight) %>%
      head(100) %>%
      DT::datatable(
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE)
      )
  })

  output$download_cleaned <- downloadHandler(
    filename = function() paste0("nhanes_cleaned_filtered_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_data(), file, row.names = FALSE)
  )

  output$model_auc <- renderPlot({
    model_comparison %>%
      mutate(label = paste(model, training_weighting, sep = " - ")) %>%
      ggplot(aes(
        x = auc_weighted, y = reorder(label, auc_weighted),
        color = training_weighting
      )) +
      geom_point(size = 3.2) +
      geom_vline(xintercept = 0.5, linetype = 2, color = "grey60") +
      scale_color_manual(values = c(Weighted = "#0B6E75", Unweighted = "#D95F02")) +
      labs(
        title = "Survey-weighted test-set ROC AUC",
        subtitle = "Small differences should not be over-interpreted",
        x = "Weighted ROC AUC", y = NULL, color = "Training"
      ) + app_theme
  })

  output$model_table <- renderTable({
    model_comparison %>%
      transmute(
        Model = model, Training = training_weighting,
        `Weighted AUC` = round(auc_weighted, 3),
        `Weighted sensitivity` = percent(sensitivity_weighted, accuracy = 0.1),
        `Weighted specificity` = percent(specificity_weighted, accuracy = 0.1)
      )
  }, striped = TRUE)

  prediction_input <- reactive({
    data.frame(
      age = input$pred_age,
      sex = factor(input$pred_sex, levels = levels(nhanes$sex)),
      race_ethnicity = factor(
        input$pred_race,
        levels = levels(nhanes$race_ethnicity)
      ),
      waist_cm = input$pred_waist,
      education = factor(
        input$pred_education, levels = levels(nhanes$education)
      ),
      mean_systolic_bp = input$pred_sbp,
      smoking_status = factor(
        input$pred_smoking, levels = levels(nhanes$smoking_status)
      ),
      sedentary_minutes = input$pred_sedentary,
      health_insurance = factor(
        input$pred_insurance, levels = levels(nhanes$health_insurance)
      ),
      usual_source_of_care = factor(
        input$pred_care, levels = levels(nhanes$usual_source_of_care)
      )
    )
  })

  predicted_probability <- reactive({
    as.numeric(predict(
      prediction_model,
      newdata = prediction_input(),
      type = "response"
    ))
  })

  output$predicted_risk <- renderUI({
    risk <- predicted_probability()
    classification <- if (risk >= classification_threshold) {
      "Above the demonstration cutoff"
    } else {
      "Below the demonstration cutoff"
    }

    tagList(
      div(class = "prediction-label", "Model-estimated probability"),
      div(class = "prediction-value", percent(risk, accuracy = 0.1)),
      div(class = "prediction-class", classification),
      div(
        class = "small-note",
        paste("Training-derived cutoff:", percent(classification_threshold, accuracy = 0.1))
      )
    )
  })

  output$prediction_code <- renderText({
    paste0(
      "predict(model, newdata = selected_values, type = \"response\")\n",
      "# Result: ", round(predicted_probability(), 4)
    )
  })
}

# A small reusable UI helper. Defining it outside server avoids recreating it.
value_card <- function(title, value, note) {
  div(
    class = "value-card",
    div(class = "value-title", title),
    div(class = "value-number", value),
    div(class = "value-note", note)
  )
}

shinyApp(ui, server)
