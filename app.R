# app.R

library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(shinythemes)

# Load CSV
data <- read_csv("student_data.csv")

# Convert year fields to factor for proper sorting
data$ACAD_YEAR_RETENTION <- factor(data$ACAD_YEAR_RETENTION, levels = sort(unique(data$ACAD_YEAR_RETENTION)))
data$ACAD_YEAR_COMPLETION <- factor(data$ACAD_YEAR_COMPLETION, levels = sort(unique(data$ACAD_YEAR_COMPLETION)))
data$ACAD_YEAR_DROPPED_OUT <- factor(data$ACAD_YEAR_DROPPED_OUT, levels = sort(unique(data$ACAD_YEAR_DROPPED_OUT)))

# UI
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("📊 Student Success Analysis by SIMD Quintile"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("metric", "Select Metric:",
                  choices = c("Retention", "Completion", "Dropped Out"),
                  selected = "Retention"),
      
      checkboxGroupInput("simd", "SIMD Quintiles:",
                         choices = sort(unique(data$SIMD_QUINTILE)),
                         selected = sort(unique(data$SIMD_QUINTILE))),
      
      selectInput("faculty", "Select Faculty:",
                  choices = c("All", sort(unique(data$FACULTY))),
                  selected = "All")
    ),
    
    mainPanel(
      plotOutput("trendPlot", height = "550px"),
      br(),
      textOutput("summaryText")
    )
  )
)

# Server
server <- function(input, output) {
  
  filtered_data <- reactive({
    d <- data
    
    if (input$faculty != "All") {
      d <- d %>% filter(FACULTY == input$faculty)
    }
    
    d <- d %>% filter(SIMD_QUINTILE %in% input$simd)
    
    metric_col <- case_when(
      input$metric == "Retention" ~ "ACAD_YEAR_RETENTION",
      input$metric == "Completion" ~ "ACAD_YEAR_COMPLETION",
      input$metric == "Dropped Out" ~ "ACAD_YEAR_DROPPED_OUT"
    )
    
    d <- d %>%
      filter(!is.na(.data[[metric_col]])) %>%
      group_by(SIMD_QUINTILE, Year = .data[[metric_col]]) %>%
      summarise(Count = n(), .groups = "drop")
    
    return(d)
  })
  
  output$trendPlot <- renderPlot({
    plot_data <- filtered_data()
    
    ggplot(plot_data, aes(x = Year, y = Count, group = SIMD_QUINTILE, color = factor(SIMD_QUINTILE))) +
      geom_line(size = 1.5) +
      geom_point(size = 3, shape = 21, fill = "white") +
      scale_color_brewer(palette = "Set1") +
      labs(title = paste("Trend of", input$metric, "by SIMD Quintile"),
           x = "Academic Year",
           y = paste("Number of Students"),
           color = "SIMD Quintile") +
      theme_minimal(base_size = 15) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(face = "bold", size = 18))
  })
  
  output$summaryText <- renderText({
    paste("You are viewing the", tolower(input$metric), "trend by SIMD quintile.",
          if (input$faculty != "All") paste("Filtered for faculty:", input$faculty) else "")
  })
}

# Run the app
shinyApp(ui = ui, server = server)
