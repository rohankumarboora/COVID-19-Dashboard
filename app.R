library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(leaflet)
library(lubridate)
library(scales)
library(RColorBrewer)
library(shinyWidgets)

covid_data <- read.csv("covid19_data_1.csv")
covid_data$Date <- as.Date(covid_data$date)

# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "Interactive COVID-19 Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Data Preprocessing", tabName = "data_quality", icon = icon("database")),
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Regional Analysis", tabName = "regional", icon = icon("globe")),
      menuItem("Age Group Analysis", tabName = "age", icon = icon("users")),
      menuItem("Time Trends", tabName = "trends", icon = icon("chart-line")),
      menuItem("Map View", tabName = "map", icon = icon("map")),
      menuItem("Comparison", tabName = "comparison", icon = icon("bar-chart"))
    )
  ),
  dashboardBody(
    tabItems(
      # Data Quality Tab
      tabItem(tabName = "data_quality",
              fluidRow(
                box(width = 12,
                    radioButtons("imputation_method", "Filling Null Values Method",
                                 choices = c("Forward Fill", "Backward Fill", "Mean", "Median"),
                                 selected = "Forward Fill"),
                    actionButton("apply_imputation", "Fill Null Values"),
                    tags$br(),
                    h4("Original Data Summary by Region"),
                    dataTableOutput("data_completeness"),
                    h4("Imputed Data Summary"),
                    dataTableOutput("imputed_summary")
                )
              )
      ),
      
      # Overview Tab
      tabItem(tabName = "overview",
              fluidRow(
                box(
                  title = "Date Range Selection",
                  dateRangeInput("date_range", "Select Date Range:",
                                 start = min(covid_data$Date),
                                 end = max(covid_data$Date),
                                 min = min(covid_data$Date),
                                 max = max(covid_data$Date))
                ),
                box(
                  title = "Region Selection",
                  pickerInput("region_select", "Select Regions:",
                              choices = unique(covid_data$who_region),
                              selected = unique(covid_data$who_region),
                              multiple = TRUE,
                              options = list(`actions-box` = TRUE))
                )
              ),
              fluidRow(
                box(plotlyOutput("new_cases_plot"), width = 6),
                box(plotlyOutput("cumulative_cases_plot"), width = 6)
              ),
              fluidRow(
                box(plotlyOutput("cfr_plot"), width = 12)
              )
      ),
      
      # Regional Analysis Tab
      tabItem(tabName = "regional",
              fluidRow(
                box(
                  title = "Metric Selection",
                  radioButtons("regional_metric", "Select Metric:",
                               choices = c("Cases", "Deaths", "Recoveries"),
                               selected = "Cases")
                )
              ),
              fluidRow(
                box(plotlyOutput("regional_plot"), width = 12)
              )
      ),
      
      # Age Group Analysis Tab
      tabItem(tabName = "age",
              fluidRow(
                box(
                  title = "Age Group Selection",
                  checkboxGroupInput("age_groups", "Select Age Groups:",
                                     choices = unique(covid_data$age_group),
                                     selected = unique(covid_data$age_group))
                ),
                box(
                  title = "Metric Selection",
                  radioButtons("age_metric", "Select Metric:",
                               choices = c("Cases", "Deaths", "Recoveries"),
                               selected = "Cases")
                )
              ),
              fluidRow(
                box(plotlyOutput("age_group_plot"), width = 12)
              )
      ),
      
      # Time Trends Tab
      tabItem(tabName = "trends",
              fluidRow(
                box(
                  title = "Trend Analysis",
                  selectInput("trend_type", "Select Trend Analysis:",
                              choices = c("Week-over-Week Change", "Deaths vs Recoveries"),
                              selected = "Week-over-Week Change")
                )
              ),
              fluidRow(
                box(plotlyOutput("trend_plot"), width = 12)
              )
      ),
      
      # Map View Tab
      tabItem(tabName = "map",
              fluidRow(
                box(
                  title = "Map Metric",
                  radioButtons("map_metric", "Select Metric for Map:",
                               choices = c("Cumulative Cases", "Cumulative Deaths", "Cumulative Recoveries"),
                               selected = "Cumulative Cases")
                )
              ),
              fluidRow(
                box(leafletOutput("covid_map"), width = 12, height = 600)
              )
      ),
      
      # Comparison Tab
      tabItem(tabName = "comparison",
              fluidRow(
                box(
                  title = "Comparison Case 1",
                  dateRangeInput("comparison_date_range1", "Date Range:",
                                 start = min(covid_data$Date),
                                 end = max(covid_data$Date)),
                  pickerInput("comparison_region1", "Regions:",
                              choices = unique(covid_data$who_region),
                              selected = unique(covid_data$who_region),
                              multiple = TRUE,
                              options = list(`actions-box` = TRUE)),
                  radioButtons("comparison_metric1", "Metric:",
                               choices = c("new_cases", "cumulative_cases", "new_deaths", 
                                           "cumulative_deaths", "new_recoveries", "cumulative_recoveries"),
                               selected = "cumulative_cases")
                ),
                box(
                  title = "Comparison Case 2",
                  dateRangeInput("comparison_date_range2", "Date Range:",
                                 start = min(covid_data$Date),
                                 end = max(covid_data$Date)),
                  pickerInput("comparison_region2", "Regions:",
                              choices = unique(covid_data$who_region),
                              selected = unique(covid_data$who_region),
                              multiple = TRUE,
                              options = list(`actions-box` = TRUE)),
                  radioButtons("comparison_metric2", "Metric:",
                               choices = c("new_cases", "cumulative_cases", "new_deaths",
                                           "cumulative_deaths", "new_recoveries", "cumulative_recoveries"),
                               selected = "new_deaths")
                )
              ),
              fluidRow(
                box(plotlyOutput("comparison_plot1"), width = 6),
                box(plotlyOutput("comparison_plot2"), width = 6)
              )
      )
    )
  )
)

# Define Server
server <- function(input, output, session) {
  
  # Reactive value for imputed data
  imputed_data <- reactiveVal(covid_data)
  
  # Quartile deviation function
  qd <- function(x) (quantile(x, 0.75, na.rm = TRUE) - quantile(x, 0.25, na.rm = TRUE))/2
  
  # Data completeness analysis
  output$data_completeness <- renderDataTable({
    covid_data %>%
      group_by(who_region) %>%
      summarise(
        Missing_Values = sum(is.na(new_cases) | is.na(new_deaths) | is.na(new_recoveries)),
        Mean_Cases = mean(new_cases, na.rm = TRUE),
        Median_Cases = median(new_cases, na.rm = TRUE),
        QD_Cases = qd(new_cases),
        Mean_Deaths = mean(new_deaths, na.rm = TRUE),
        Median_Deaths = median(new_deaths, na.rm = TRUE),
        QD_Deaths = qd(new_deaths),
        Mean_Recoveries = mean(new_recoveries, na.rm = TRUE),
        Median_Recoveries = median(new_recoveries, na.rm = TRUE),
        QD_Recoveries = qd(new_recoveries)
      )
  })
  
  # Imputation logic
  observeEvent(input$apply_imputation, {
    tryCatch({
      temp_data <- covid_data
      
      if(input$imputation_method == "Forward Fill") {
        temp_data <- temp_data %>%
          group_by(who_region, age_group) %>%
          arrange(Date) %>%
          fill(everything(), .direction = "down")
      } else if(input$imputation_method == "Backward Fill") {
        temp_data <- temp_data %>%
          group_by(who_region, age_group) %>%
          arrange(Date) %>%
          fill(everything(), .direction = "up")
      } else if(input$imputation_method == "Mean") {
        temp_data <- temp_data %>%
          group_by(who_region, age_group) %>%
          mutate(across(where(is.numeric), ~ifelse(is.na(.), mean(., na.rm = TRUE), .)))
      } else if(input$imputation_method == "Median") {
        temp_data <- temp_data %>%
          group_by(who_region, age_group) %>%
          mutate(across(where(is.numeric), ~ifelse(is.na(.), median(., na.rm = TRUE), .)))
      }
      
      imputed_data(temp_data)
      showNotification("Filled Null Values successfully!", type = "message")
    }, error = function(e) {
      showNotification(paste("Imputation failed:", e$message), type = "error")
    })
  })
  
  # Imputed data summary
  output$imputed_summary <- renderDataTable({
    req(imputed_data())
    imputed_data() %>%
      group_by(who_region) %>%
      summarise(
        Remaining_NAs = sum(is.na(new_cases) | is.na(new_deaths) | is.na(new_recoveries)),
        New_Mean_Cases = mean(new_cases, na.rm = TRUE),
        New_Median_Cases = median(new_cases, na.rm = TRUE),
        New_QD_Cases = qd(new_cases),
        New_Mean_Deaths = mean(new_deaths, na.rm = TRUE),
        New_Median_Deaths = median(new_deaths, na.rm = TRUE),
        New_QD_Deaths = qd(new_deaths),
        New_Mean_Recoveries = mean(new_recoveries, na.rm = TRUE),
        New_Median_Recoveries = median(new_recoveries, na.rm = TRUE),
        New_QD_Recoveries = qd(new_recoveries)
      )
  })
  
  # Filtered data reactive
  filtered_data <- reactive({
    req(input$date_range)
    imputed_data() %>%
      filter(Date >= input$date_range[1] & Date <= input$date_range[2],
             who_region %in% input$region_select)
  })
  
  # Custom theme
  custom_theme <- function() {
    theme_minimal() +
      theme(
        plot.title = element_text(size = 16, face = "bold"),
        axis.title = element_text(size = 12),
        legend.title = element_text(size = 10),
        legend.text = element_text(size = 8)
      )
  }
  
  # Overview Plots
  output$new_cases_plot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Date, y = new_cases, color = who_region)) +
      geom_line() +
      scale_y_continuous(labels = comma) +
      labs(title = "New COVID-19 Cases Over Time", x = "Date", y = "New Cases") +
      custom_theme()
    ggplotly(p)
  })
  
  output$cumulative_cases_plot <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x = Date, y = cumulative_cases, color = who_region)) +
      geom_line() +
      scale_y_continuous(labels = comma) +
      labs(title = "Cumulative COVID-19 Cases Over Time", x = "Date", y = "Cumulative Cases") +
      custom_theme()
    ggplotly(p)
  })
  
  output$cfr_plot <- renderPlotly({
    cfr_data <- filtered_data() %>%
      group_by(who_region) %>%
      summarise(cfr = sum(cumulative_deaths) / sum(cumulative_cases) * 100)
    
    p <- ggplot(cfr_data, aes(x = who_region, y = cfr, fill = who_region)) +
      geom_bar(stat = "identity") +
      labs(title = "Case Fatality Rate by WHO Region", x = "WHO Region", y = "CFR (%)") +
      scale_fill_brewer(palette = "Set3") +
      custom_theme() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    ggplotly(p)
  })
  
  # Regional Analysis
  output$regional_plot <- renderPlotly({
    metric <- switch(input$regional_metric,
                     "Cases" = "cumulative_cases",
                     "Deaths" = "cumulative_deaths",
                     "Recoveries" = "cumulative_recoveries")
    
    p <- ggplot(filtered_data(), aes(x = Date, y = .data[[metric]], color = who_region)) +
      geom_line() +
      scale_y_continuous(labels = comma) +
      labs(title = paste("Cumulative", input$regional_metric, "by WHO Region"),
           x = "Date", y = paste("Cumulative", input$regional_metric)) +
      custom_theme()
    ggplotly(p)
  })
  
  # Age Group Analysis
  output$age_group_plot <- renderPlotly({
    metric <- switch(input$age_metric,
                     "Cases" = "cumulative_cases",
                     "Deaths" = "cumulative_deaths",
                     "Recoveries" = "cumulative_recoveries")
    
    age_data <- filtered_data() %>%
      filter(age_group %in% input$age_groups)
    
    p <- ggplot(age_data, aes(x = Date, y = .data[[metric]], color = age_group)) +
      geom_line() +
      scale_y_continuous(labels = comma) +
      labs(title = paste("Cumulative", input$age_metric, "by Age Group"),
           x = "Date", y = paste("Cumulative", input$age_metric)) +
      custom_theme()
    ggplotly(p)
  })
  
  # Time Trends Analysis
  output$trend_plot <- renderPlotly({
    if (input$trend_type == "Week-over-Week Change") {
      weekly_data <- filtered_data() %>%
        mutate(week = floor_date(Date, "week")) %>%
        group_by(who_region, week) %>%
        summarise(weekly_cases = sum(new_cases, na.rm = TRUE)) %>%
        mutate(prev_week_cases = lag(weekly_cases),
               change = (weekly_cases - prev_week_cases)/prev_week_cases * 100)
      
      p <- ggplot(weekly_data, aes(x = week, y = change, color = who_region)) +
        geom_line() +
        geom_point() +
        labs(title = "Week-over-Week Change in COVID-19 Cases", 
             x = "Week", y = "Percent Change") +
        custom_theme()
    } else {
      p <- ggplot(filtered_data(), aes(x = cumulative_deaths, y = cumulative_recoveries, color = who_region)) +
        geom_point(alpha = 0.6) +
        scale_x_continuous(labels = comma) +
        scale_y_continuous(labels = comma) +
        labs(title = "Cumulative Deaths vs Recoveries",
             x = "Cumulative Deaths", y = "Cumulative Recoveries") +
        custom_theme()
    }
    ggplotly(p)
  })
  
  # Map Visualization
  output$covid_map <- renderLeaflet({
    metric <- switch(input$map_metric,
                     "Cumulative Cases" = "cumulative_cases",
                     "Cumulative Deaths" = "cumulative_deaths",
                     "Cumulative Recoveries" = "cumulative_recoveries")
    
    map_data <- filtered_data() %>%
      group_by(who_region) %>%
      summarise(value = max(.data[[metric]], na.rm = TRUE))
    
    leaflet() %>%
      addTiles() %>%
      setView(lng = 0, lat = 20, zoom = 2) %>%
      addCircleMarkers(
        lng = c(-100, 15, 20, 50, 90, 135),
        lat = c(40, 50, 0, 30, 20, 35),
        radius = sqrt(map_data$value)/100,
        color = "red",
        fillOpacity = 0.8,
        popup = paste(map_data$who_region, "<br>",
                      input$map_metric, ": ", format(map_data$value, big.mark = ","))
      )
  })
  
  # Comparison Data
  comparison_data1 <- reactive({
    req(input$comparison_date_range1)
    imputed_data() %>%
      filter(Date >= input$comparison_date_range1[1],
             Date <= input$comparison_date_range1[2],
             who_region %in% input$comparison_region1)
  })
  
  comparison_data2 <- reactive({
    req(input$comparison_date_range2)
    imputed_data() %>%
      filter(Date >= input$comparison_date_range2[1],
             Date <= input$comparison_date_range2[2],
             who_region %in% input$comparison_region2)
  })
  
  # Comparison Plots
  output$comparison_plot1 <- renderPlotly({
    req(input$comparison_metric1)
    p <- ggplot(comparison_data1(), aes(x = Date, y = .data[[input$comparison_metric1]], color = who_region)) +
      geom_line() +
      labs(title = paste("Comparison Case 1:", input$comparison_metric1),
           x = "Date", y = input$comparison_metric1) +
      custom_theme()
    ggplotly(p)
  })
  
  output$comparison_plot2 <- renderPlotly({
    req(input$comparison_metric2)
    p <- ggplot(comparison_data2(), aes(x = Date, y = .data[[input$comparison_metric2]], color = who_region)) +
      geom_line() +
      labs(title = paste("Comparison Case 2:", input$comparison_metric2),
           x = "Date", y = input$comparison_metric2) +
      custom_theme()
    ggplotly(p)
  })
}

# Run the application
shinyApp(ui, server)
