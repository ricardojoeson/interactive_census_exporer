library(shiny)
library(datasets) 
library(ggplot2)
library(DT)
library(tidycensus)
library(tidyverse)
library(shinythemes)


census_api_key("e097ec4ff44afc65362f5a2ecdbb8b5d986112f0", install = TRUE, overwrite = TRUE)


my_vars <- c(
  median_income = "B19013_001",  
  median_rent   = "B25064_001",  
  median_age    = "B01002_001",  
  total_pop     = "B01003_001",  
  house_value   = "B25077_001"   
)


df_census <- get_acs(
  geography = "state",
  variables = my_vars,
  year = 2022,
  output = "wide"
)


clean_census_data <- df_census %>%
  rename(State = NAME) %>%            
  select(State, ends_with("E")) %>%   
  rename_with(~ str_remove(., "E"), ends_with("E")) 


numeric_cols <- names(clean_census_data)[-c(1,2)] 



ui = fluidPage(
  theme = shinythemes::shinytheme("flatly"),
  titlePanel("ZHouxiang Sun - Census Data Explorer"), 
  
  sidebarLayout(
    sidebarPanel(
      textInput("name",
                "What's your name?",
                "Dean"),
      textInput("rowsnumber",
                "Number of rows to show in the table",
                10),
      selectInput("Y",
                  "Y-Axis Variable",
                  choices = numeric_cols,
                  selected = "median_income"),
      selectInput("X",
                  "X-Axis Variable",
                  choices = numeric_cols,
                  selected = "house_value"),
      hr(),
      helpText("Data source: 2022 American Community Survey (ACS5)")
    ),
    
    mainPanel(
      h3(textOutput("G")), 
      tabsetPanel(
        type = "tabs",
        tabPanel("Plot", 
                 br(),
                 plotOutput("Scatter", height = "500px")), 
        tabPanel("Table", 
                 br(),
                 tableOutput("census_table"))
      )
    )
  )
)



server = function(input, output){
  

  output$G = renderText({
    paste("Hello,", input$name, "- Exploring US Census Data")
  })
  

  output$Scatter = renderPlot({
    

    ggplot(data = clean_census_data,
           aes(x = .data[[input$X]], 
               y = .data[[input$Y]])) +

      geom_point(color = "#2c3e50", 
                 size = 3, 
                 alpha = 0.7) + 

      geom_smooth(method = "lm", color = "#e74c3c", se = FALSE) +

      geom_text(aes(label = State), vjust = 1.5, size = 3, check_overlap = TRUE) +

      labs(x = input$X,
           y = input$Y,
           title = paste("Relationship between", input$X, "and", input$Y)) +
      theme_minimal() +
      theme(axis.text = element_text(size = 12),
            axis.title = element_text(size = 14, face = "bold"))
  })
  

  output$census_table = renderTable({

    n_rows <- as.numeric(input$rowsnumber)
    if(is.na(n_rows)) n_rows <- 5
    
    head(clean_census_data, n = n_rows)
  }, hover = TRUE, striped = TRUE) 
}


shinyApp(ui = ui, server = server)