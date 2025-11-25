# ADS 506 Module 5 - Australian Wines Forecasting Shiny App
# Time Series Forecasting with TSLM, ETS, and ARIMA
# Michael Ha

library(shiny)
library(shinyjs)
library(fpp3)
library(plotly)
library(DT)
library(lubridate)
library(readr)
library(stringr)

# Load and prepare data
wine_data <- read_csv("AustralianWines.csv", show_col_types = FALSE) |>
  # Clean column names (remove trailing spaces)
  rename_with(str_trim) |>
  # Convert all columns except Month to numeric (handles * and other non-numeric values)
  mutate(across(-Month, ~as.numeric(as.character(.)))) |>
  # Parse Month as yearmonth
  mutate(Month = yearmonth(my(Month))) |>
  # Remove rows with missing values
  drop_na() |>
  # Pivot to long format
  pivot_longer(cols = -Month, 
               names_to = "Varietal", 
               values_to = "Sales") |>
  as_tsibble(index = Month, key = Varietal)

# Helper function for About tab 
includeMarkdown_text <- function() {
  HTML("
    <div style='padding: 20px;'>
      <h4>Data Source</h4>
      <p>This dashboard uses Australian wine sales data from <code>AustralianWines.csv</code>, 
      containing monthly sales volumes (in kilolitres) for six wine varietals from January 1980 
      through May 1994. The dataset includes:</p>
      <ul>
        <li><strong>Fortified:</strong> Fortified wines</li>
        <li><strong>Red:</strong> Red table wines</li>
        <li><strong>Rose:</strong> Rosé wines</li>
        <li><strong>sparkling:</strong> Sparkling wines</li>
        <li><strong>Sweet white:</strong> Sweet white wines</li>
        <li><strong>Dry white:</strong> Dry white wines</li>
      </ul>
      
      <h4>Modeling Approach</h4>
      <p>Three forecasting methods are implemented:</p>
      <ul>
        <li><strong>TSLM (Time Series Linear Model):</strong> Linear regression with trend and seasonal components</li>
        <li><strong>ETS (Error, Trend, Seasonal):</strong> Exponential smoothing state space model with automatic selection</li>
        <li><strong>ARIMA:</strong> AutoRegressive Integrated Moving Average with automatic order selection</li>
      </ul>
      
      <h4>How to Use</h4>
      <ol>
        <li>Select one or more wine varietals from the sidebar</li>
        <li>Choose date range to analyze</li>
        <li>Set training end date for train/validation split</li>
        <li>Select forecast horizon (months ahead)</li>
        <li>Choose which models to fit</li>
        <li>Click 'Fit Models & Forecast'</li>
        <li>Explore results across tabs</li>
      </ol>
      
      <h4>Reproducing Figures</h4>
      <p>To reproduce any visualization:</p>
      <ol>
        <li>Note the sidebar settings (varietal, date range, train end, horizon, models)</li>
        <li>Apply those exact settings in the dashboard</li>
        <li>Click 'Fit Models & Forecast'</li>
        <li>Navigate to the corresponding tab</li>
      </ol>
      
      <h4>Model Selection Criteria</h4>
      <ul>
        <li><strong>TSLM:</strong> Best for data with clear linear trends and stable seasonality</li>
        <li><strong>ETS:</strong> Automatically adapts to multiplicative or additive components; good for varying seasonal patterns</li>
        <li><strong>ARIMA:</strong> Flexible for various autocorrelation structures; handles non-stationary data via differencing</li>
      </ul>
      
      <h4>Accuracy Metrics</h4>
      <ul>
        <li><strong>RMSE:</strong> Root Mean Square Error (lower is better)</li>
        <li><strong>MAE:</strong> Mean Absolute Error (lower is better)</li>
        <li><strong>MAPE:</strong> Mean Absolute Percentage Error (lower is better)</li>
        <li><strong>MASE:</strong> Mean Absolute Scaled Error (< 1 indicates better than naive forecast)</li>
      </ul>
      
      <p><em>Built with R Shiny, fpp3, and plotly for ADS-506 Module 5.</em></p>
    </div>
  ")
}

# UI
ui <- fluidPage(
  useShinyjs(),
  titlePanel("Australian Wine Sales Forecasting Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      h4("Data Selection"),
      selectInput("varietal",
                  "Select Varietal(s):",
                  choices = unique(wine_data$Varietal),
                  selected = unique(wine_data$Varietal)[1],
                  multiple = TRUE),
      
      dateRangeInput("date_range",
                     "Date Range:",
                     start = min(wine_data$Month),
                     end = max(wine_data$Month),
                     min = min(wine_data$Month),
                     max = max(wine_data$Month)),
      
      hr(),
      
      h4("Model Configuration"),
      dateInput("train_end",
                "Training End Date:",
                value = as.Date("1991-12-01"),
                min = min(wine_data$Month),
                max = max(wine_data$Month)),
      
      numericInput("forecast_horizon",
                   "Forecast Horizon (months):",
                   value = 24,
                   min = 6,
                   max = 60,
                   step = 6),
      
      hr(),
      
      checkboxGroupInput("models",
                        "Select Models:",
                        choices = c("TSLM" = "tslm",
                                  "ETS" = "ets", 
                                  "ARIMA" = "arima"),
                        selected = c("tslm", "ets", "arima")),
      
      hr(),
      
      checkboxInput("show_decomp",
                    "Show STL Decomposition",
                    value = TRUE),  # Changed to TRUE for checked by default
      
      actionButton("fit_models", 
                   "Fit Models & Forecast",
                   class = "btn-primary",
                   width = "100%"),
      
      hr(),
      
      downloadButton("download_report", "Download Report")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        
        tabPanel("Overview",
                 h3("Selected Data Overview"),
                 plotlyOutput("overview_plot", height = "400px"),
                 br(),
                 h4("Data Summary"),
                 verbatimTextOutput("data_summary")),
        
        tabPanel("Decomposition",
                 h3("STL Decomposition"),
                 plotOutput("decomp_plot", height = "700px")),
        
        tabPanel("Model Specifications",
                 h3("Fitted Model Details"),
                 verbatimTextOutput("model_specs"),
                 br(),
                 h4("Model Information"),
                 DTOutput("model_info_table")),
        
        tabPanel("Accuracy Metrics",
                 h3("Model Performance Comparison"),
                 h4("Training Accuracy"),
                 DTOutput("train_accuracy_table"),
                 br(),
                 h4("Validation Accuracy"),
                 DTOutput("validation_accuracy_table"),
                 br(),
                 plotOutput("accuracy_comparison_plot", height = "400px")),
        
        tabPanel("Forecasts",
                 h3("Comparative Forecasts with Prediction Intervals"),
                 plotlyOutput("forecast_plot", height = "600px"),
                 br(),
                 h4("Forecast Values (Next 12 Months)"),
                 DTOutput("forecast_table")),
        
        tabPanel("Residual Diagnostics",
                 h3("Residual Analysis"),
                 plotOutput("residual_plot", height = "800px")),
        
        tabPanel("About",
                 h3("About This Dashboard"),
                 includeMarkdown_text())
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Auto-fit models on startup (with small delay to ensure inputs are ready)
  observeEvent(TRUE, {
    shinyjs::delay(100, click("fit_models"))
  }, once = TRUE)
  
  # Reactive: Filtered data
  filtered_data <- reactive({
    req(input$varietal, input$date_range)
    
    wine_data |>
      filter(Varietal %in% input$varietal) |>
      filter_index(as.character(input$date_range[1]) ~ as.character(input$date_range[2]))
  })
  
  # Reactive: Train/validation split
  train_data <- reactive({
    req(input$train_end)
    filtered_data() |>
      filter(Month <= yearmonth(input$train_end))
  })
  
  validation_data <- reactive({
    req(input$train_end)
    filtered_data() |>
      filter(Month > yearmonth(input$train_end))
  })
  
  # Reactive: Fitted models
  fitted_models <- eventReactive(input$fit_models, {
    req(input$models)
    
    withProgress(message = 'Fitting models...', value = 0, {
      
      train <- train_data()
      model_list <- list()
      
      incProgress(0.2, detail = "Building model specifications")
      
      if ("tslm" %in% input$models) {
        model_list$TSLM <- TSLM(Sales ~ trend() + season())
      }
      if ("ets" %in% input$models) {
        model_list$ETS <- ETS(Sales)
      }
      if ("arima" %in% input$models) {
        model_list$ARIMA <- ARIMA(Sales, stepwise = TRUE, approximation = FALSE)
      }
      
      incProgress(0.5, detail = "Fitting models to data")
      
      models <- train |>
        model(!!!model_list)
      
      incProgress(0.3, detail = "Complete")
      
      models
    })
  })
  
  # Reactive: Forecasts
  forecasts <- eventReactive(input$fit_models, {
    req(fitted_models())
    
    fitted_models() |>
      forecast(h = input$forecast_horizon)
  })
  
  # Reactive: Validation forecasts
  validation_forecasts <- eventReactive(input$fit_models, {
    req(fitted_models(), nrow(validation_data()) > 0)
    
    val_data <- validation_data()
    h_val <- nrow(val_data |> filter(Varietal == input$varietal[1]))
    
    fitted_models() |>
      forecast(h = h_val)
  })
  
  # Output: Overview plot
  output$overview_plot <- renderPlotly({
    data <- filtered_data()
    
    p <- data |>
      ggplot(aes(x = Month, y = Sales, color = Varietal)) +
      geom_line(linewidth = 1) +
      geom_vline(xintercept = as.numeric(yearmonth(input$train_end)),
                 linetype = "dashed", color = "red", linewidth = 0.8) +
      labs(title = "Wine Sales Over Time",
           subtitle = "Red line shows train/validation split",
           x = "Month",
           y = "Sales (kilolitres)") +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    ggplotly(p)
  })
  
  # Output: Data summary
  output$data_summary <- renderPrint({
    data <- filtered_data()
    train <- train_data()
    val <- validation_data()
    
    cat("Data Overview\n")
    cat("=============\n\n")
    cat("Varietals selected:", paste(input$varietal, collapse = ", "), "\n")
    cat("Date range:", format(min(data$Month)), "to", format(max(data$Month)), "\n\n")
    
    cat("Training period:", format(min(train$Month)), "to", format(max(train$Month)), "\n")
    cat("Training observations:", nrow(train), "\n\n")
    
    if (nrow(val) > 0) {
      cat("Validation period:", format(min(val$Month)), "to", format(max(val$Month)), "\n")
      cat("Validation observations:", nrow(val), "\n\n")
    } else {
      cat("Validation: No data available\n\n")
    }
    
    cat("Sales Statistics (Training):\n")
    train |>
      as_tibble() |>
      group_by(Varietal) |>
      summarise(
        Mean = mean(Sales, na.rm = TRUE),
        Median = median(Sales, na.rm = TRUE),
        SD = sd(Sales, na.rm = TRUE),
        Min = min(Sales, na.rm = TRUE),
        Max = max(Sales, na.rm = TRUE)
      ) |>
      print()
  })
  
  # Output: Decomposition plot
  output$decomp_plot <- renderPlot({
    req(input$show_decomp)
    
    train <- train_data()
    
    decomp <- train |>
      model(STL = STL(Sales ~ season(window = "periodic"))) |>
      components()
    
    # Check if single varietal
    if (length(unique(train$Varietal)) == 1) {
      decomp |>
        autoplot() +
        labs(title = paste("STL Decomposition of", unique(train$Varietal), "Sales")) +
        theme_minimal()
    } else {
      decomp |>
        autoplot() +
        facet_wrap(~ Varietal, ncol = 1, scales = "free_y") +
        labs(title = "STL Decomposition of Wine Sales") +
        theme_minimal()
    }
  })
  
  # Output: Model specifications
  output$model_specs <- renderPrint({
    req(fitted_models())
    
    cat("Fitted Model Specifications\n")
    cat("============================\n\n")
    
    models <- fitted_models()
    
    for (var in unique(models$Varietal)) {
      cat("\nVarietal:", var, "\n")
      cat(strrep("-", 50), "\n")
      
      var_models <- models |> filter(Varietal == var)
      
      for (model_name in names(var_models)[!names(var_models) %in% c("Varietal")]) {
        if (model_name == ".model") next
        
        cat("\n", model_name, ":\n", sep = "")
        model_obj <- var_models[[model_name]][[1]]
        print(model_obj)
        cat("\n")
      }
    }
  })
  
  # Output: Model info table
  output$model_info_table <- renderDT({
    req(fitted_models())
    
    models <- fitted_models()
    
    # Manually extract model specifications for each varietal
    model_specs <- list()
    
    for (var in unique(models$Varietal)) {
      var_models <- models %>% filter(Varietal == var)
      
      # Check each model type and extract specification
      if ("TSLM" %in% names(var_models)) {
        model_specs[[length(model_specs) + 1]] <- list(
          Varietal = var,
          Model = "TSLM",
          Specification = "TSLM(Sales ~ trend() + season())"
        )
      }
      
      if ("ETS" %in% names(var_models)) {
        tryCatch({
          ets_model <- var_models$ETS[[1]]
          ets_spec <- ets_model$spec$method
          model_specs[[length(model_specs) + 1]] <- list(
            Varietal = var,
            Model = "ETS",
            Specification = paste0("ETS(", ets_spec, ")")
          )
        }, error = function(e) {
          model_specs[[length(model_specs) + 1]] <<- list(
            Varietal = var,
            Model = "ETS",
            Specification = "ETS (fitted)"
          )
        })
      }
      
      if ("ARIMA" %in% names(var_models)) {
        tryCatch({
          arima_model <- var_models$ARIMA[[1]]
          arima_spec <- format(arima_model$spec)
          model_specs[[length(model_specs) + 1]] <- list(
            Varietal = var,
            Model = "ARIMA",
            Specification = paste0("ARIMA", arima_spec)
          )
        }, error = function(e) {
          model_specs[[length(model_specs) + 1]] <<- list(
            Varietal = var,
            Model = "ARIMA",
            Specification = "ARIMA (fitted)"
          )
        })
      }
    }
    
    # Convert to data frame
    model_info_df <- bind_rows(model_specs)
    
    datatable(model_info_df,
              options = list(pageLength = 20, dom = 't'),
              rownames = FALSE)
  })
  
  # Output: Training accuracy
  output$train_accuracy_table <- renderDT({
    req(fitted_models())
    
    acc <- accuracy(fitted_models()) |>
      select(Varietal, .model, .type, RMSE, MAE, MAPE, MASE) |>
      as_tibble()
    
    datatable(acc,
              options = list(pageLength = 20, scrollX = TRUE),
              rownames = FALSE) |>
      formatRound(columns = c('RMSE', 'MAE', 'MAPE', 'MASE'), digits = 3)
  })
  
  # Output: Validation accuracy
  output$validation_accuracy_table <- renderDT({
    req(validation_forecasts())
    
    if (nrow(validation_data()) == 0) {
      return(datatable(data.frame(Message = "No validation data available")))
    }
    
    acc <- accuracy(validation_forecasts(), filtered_data()) |>
      select(Varietal, .model, .type, RMSE, MAE, MAPE, MASE) |>
      as_tibble()
    
    datatable(acc,
              options = list(pageLength = 20, scrollX = TRUE),
              rownames = FALSE) |>
      formatRound(columns = c('RMSE', 'MAE', 'MAPE', 'MASE'), digits = 3)
  })
  
  # Output: Accuracy comparison plot
  output$accuracy_comparison_plot <- renderPlot({
    req(fitted_models())
    
    train_acc <- accuracy(fitted_models()) |>
      mutate(Dataset = "Training")
    
    if (nrow(validation_data()) > 0) {
      val_acc <- accuracy(validation_forecasts(), filtered_data()) |>
        mutate(Dataset = "Validation")
      
      combined_acc <- bind_rows(train_acc, val_acc)
    } else {
      combined_acc <- train_acc
    }
    
    combined_acc |>
      select(Varietal, .model, Dataset, RMSE, MAE) |>
      pivot_longer(cols = c(RMSE, MAE), names_to = "Metric", values_to = "Value") |>
      ggplot(aes(x = .model, y = Value, fill = Dataset)) +
      geom_col(position = "dodge") +
      facet_grid(Metric ~ Varietal, scales = "free_y") +
      labs(title = "Model Accuracy Comparison",
           x = "Model",
           y = "Error Value") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.position = "bottom")
  })
  
  # Output: Forecast plot
  output$forecast_plot <- renderPlotly({
    req(forecasts())
    
    fc <- forecasts()
    data <- filtered_data()
    
    # Check if single varietal
    if (length(unique(data$Varietal)) == 1) {
      p <- data |>
        autoplot(Sales) +
        autolayer(fc, level = c(80, 95)) +
        labs(title = paste("Forecasts for", unique(data$Varietal)),
             subtitle = paste("Horizon:", input$forecast_horizon, "months"),
             x = "Month",
             y = "Sales (kilolitres)") +
        theme_minimal() +
        theme(legend.position = "bottom")
    } else {
      p <- data |>
        autoplot(Sales) +
        autolayer(fc, level = c(80, 95)) +
        facet_wrap(~ Varietal, ncol = 1, scales = "free_y") +
        labs(title = "Comparative Forecasts with Prediction Intervals",
             subtitle = paste("Horizon:", input$forecast_horizon, "months"),
             x = "Month",
             y = "Sales (kilolitres)") +
        theme_minimal() +
        theme(legend.position = "bottom")
    }
    
    ggplotly(p)
  })
  
  # Output: Forecast table
  output$forecast_table <- renderDT({
    req(forecasts())
    
    fc <- forecasts() |>
      as_tibble() |>
      filter(Month <= yearmonth(min(Month)) + 11) |>
      select(Varietal, .model, Month, .mean) |>  # Remove Sales column - it's a distribution
      rename(Point_Forecast = .mean) |>
      mutate(Month = as.character(Month))  # Convert yearmonth to character for DT
    
    datatable(fc,
              options = list(pageLength = 12, scrollX = TRUE),
              rownames = FALSE) |>
      formatRound(columns = c('Point_Forecast'), digits = 2)
  })
  
  # Output: Residual diagnostics
  output$residual_plot <- renderPlot({
    req(fitted_models())
    
    models <- fitted_models()
    
    # Check if single varietal
    if (length(unique(models$Varietal)) == 1) {
      models |>
        augment() |>
        ggplot(aes(x = Month, y = .resid)) +
        geom_point(alpha = 0.5) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
        facet_wrap(~ .model, ncol = 1, scales = "free_y") +
        labs(title = paste("Residuals Over Time -", unique(models$Varietal)),
             x = "Month",
             y = "Residuals") +
        theme_minimal()
    } else {
      models |>
        augment() |>
        ggplot(aes(x = Month, y = .resid)) +
        geom_point(alpha = 0.5) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
        facet_grid(.model ~ Varietal, scales = "free_y") +
        labs(title = "Residuals Over Time",
             x = "Month",
             y = "Residuals") +
        theme_minimal()
    }
  })
  
  # Download handler
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("wine-forecast-report-", Sys.Date(), ".html")
    },
    content = function(file) {
      req(fitted_models())
      
      train_acc <- accuracy(fitted_models())
      
      html_content <- paste0(
        "<html><head><title>Wine Forecast Report</title>",
        "<style>body{font-family:Arial;margin:20px;}",
        "table{border-collapse:collapse;width:100%;}",
        "th,td{border:1px solid #ddd;padding:8px;text-align:left;}",
        "th{background-color:#4CAF50;color:white;}</style>",
        "</head><body>",
        "<h1>Australian Wine Sales Forecast Report</h1>",
        "<p>Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "</p>",
        "<h2>Configuration</h2>",
        "<ul>",
        "<li>Varietals: ", paste(input$varietal, collapse = ", "), "</li>",
        "<li>Training end: ", input$train_end, "</li>",
        "<li>Forecast horizon: ", input$forecast_horizon, " months</li>",
        "<li>Models: ", paste(input$models, collapse = ", "), "</li>",
        "</ul>",
        "<h2>Training Accuracy</h2>",
        "<pre>", paste(capture.output(print(as_tibble(train_acc))), collapse = "\n"), "</pre>",
        "</body></html>"
      )
      
      writeLines(html_content, file)
    }
  )
}

# Run the application
shinyApp(ui = ui, server = server)
