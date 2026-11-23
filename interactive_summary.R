# Interactive Summary Statistics
# BHDS 2010 Shiny App

library(shiny)
library(dplyr)

source("summary_statistics.R")

ui <- fluidPage(
  titlePanel("Heart Disease Summary Statistics"),
  
  selectInput(
    "variable",
    "Select a Variable:",
    choices = c(
      "Age" = "age",
      "Cholesterol" = "chol",
      "Resting Blood Pressure" = "trestbps",
      "Maximum Heart Rate" = "thalach"
    )
  ),
  
  tableOutput("summary_table")
)

server <- function(input, output, session) {
  
  output$summary_table <- renderTable({
    
    heart %>%
      group_by(disease_status) %>%
      summarise(
        Count = sum(!is.na(.data[[input$variable]])),
        Mean = round(mean(.data[[input$variable]], na.rm = TRUE), 2),
        SD = round(sd(.data[[input$variable]], na.rm = TRUE), 2),
        .groups = "drop"
      )
    
  })
}

shinyApp(ui = ui, server = server)
