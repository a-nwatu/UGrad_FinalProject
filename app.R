## 1. Business Logic Section ------------
# UGraduate App
# Evan Blizzard, Natalie Cope, Myles Nwatu

## Library Packages
library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(ggplot2)

load("data/master_data.RData")

# year filter
master_data <- master_data |>
  mutate(year_num = as.numeric(substr(academic_year, 1, 4)))
# ------------------------------------------------------------------------------

## Begin User Interface Section
ui <- page_sidebar(
  title = "AU Retention & Peer Benchmarking",
  sidebar = sidebar(
    selectInput("peer_select", "Select Peer Institution:",
                choices = unique(master_data$instnm),
                selected = "American University",
                multiple = TRUE),
    
    selectInput("metric", "Select Metric:",
                choices = c("Retention" = "ret_pres",
                            "Pell %" = "pell_pct",
                            "HHI (Specialization)" = "hhi_score")),
    
    sliderInput("year_range",
                "Select Academic Year Range:",
                min = min(master_data$year_num, na.rm = TRUE),
                max = max(master_data$year_num, na.rm = TRUE),
                value = c(min(master_data$year_num, na.rm = TRUE),
                          max(master_data$year_num, na.rm = TRUE)))
  ),
  
  card(
    card_header("Trend Over Time"),
    plotlyOutput("trend_plot")
  ),
  card(
    card_header("Comparison Across Institutions"),
    plotlyOutput("bar_plot")
  )
  
)
# ------------------------------------------------------------------------------
server <- function(input, output) {
  
  # reactive filter based on ui selections
  filtered_data <- reactive({
    master_data |> 
      filter(instnm %in% input$peer_select,
             year_num >= input$year_range[1],
             year_num <= input$year_range[2])
  })
  
  # rendering trend_plot
  output$trend_plot <- renderPlotly({
    p <- ggplot(filtered_data(),
                aes(x = academic_year,
                    y = .data[[input$metric]],
                    group = instnm,
                    color = instnm)) +
      geom_line(size = 1) +
      geom_point() +
      labs(y = "Value", x = "Academic Year", color = "Institution") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # rendering bar_plot (comparison)
  output$bar_plot <- renderPlotly({
    
    summary_data <- filtered_data() |>
      group_by(instnm) |>
      summarise(avg_value = mean(.data[[input$metric]], na.rm = TRUE))
    
    p <- ggplot(summary_data,
                aes(x = instnm,
                    y = avg_value,
                    fill = instnm)) +
      geom_col() +
      labs(x = "Institution",
           y = "Average Value",
           fill = "Institution") +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
}
# ------------------------------------------------------------------------------

shinyApp(ui, server)