## Load the packages
library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(lubridate)

## LOAD DATA
setwd("C:/Users/ADMIN/Desktop/Data Science/R Programming/Shiny/Medical Dashboard/")
medical <- read.csv(
  "medical_dashboard_dataset.csv",
  stringsAsFactors = FALSE
)

medical$Admission_Date <- as.Date(medical$Admission_Date)
medical$Discharge_Date <- as.Date(medical$Discharge_Date)

## UI

ui <- dashboardPage(
  
  dashboardHeader(
    title = "Medical Analytics Dashboard"
  ),
  
  dashboardSidebar(
    
    sidebarMenu(
      
      menuItem(
        "Dashboard",
        tabName = "dashboard",
        icon = icon("hospital")
      ),
      
      hr(),
      
      selectInput(
        "department",
        "Department",
        choices = c("All", sort(unique(medical$Department))),
        selected = "All"
      ),
      
      selectInput(
        "gender",
        "Gender",
        choices = c("All", sort(unique(medical$Gender))),
        selected = "All"
      ),
      
      selectInput(
        "insurance",
        "Insurance",
        choices = c("All", sort(unique(medical$Insurance_Type))),
        selected = "All"
      ),
      
      selectInput(
        "city",
        "City",
        choices = c("All", sort(unique(medical$City))),
        selected = "All"
      ),
      
      selectInput(
        "quarter",
        "Quarter",
        choices = c("All", sort(unique(medical$Quarter))),
        selected = "All"
      ),
      
      dateRangeInput(
        "daterange",
        "Admission Timeline",
        start = min(medical$Admission_Date),
        end = max(medical$Admission_Date)
      )
      
    )
  ),
  
  dashboardBody(
    
    fluidRow(
      
      valueBoxOutput("patients"),
      valueBoxOutput("revenue"),
      valueBoxOutput("cost"),
      valueBoxOutput("avgstay")
      
    ),
    
    fluidRow(
      
      box(
        width = 6,
        title = "Diagnosis Distribution",
        status = "primary",
        solidHeader = TRUE,
        plotlyOutput("diag_plot")
      ),
      
      box(
        width = 6,
        title = "Patient Outcomes",
        status = "success",
        solidHeader = TRUE,
        plotlyOutput("outcome_plot")
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 6,
        title = "Revenue Analysis",
        status = "warning",
        solidHeader = TRUE,
        plotlyOutput("revenue_plot")
      ),
      
      box(
        width = 6,
        title = "Treatment Cost Distribution",
        status = "danger",
        solidHeader = TRUE,
        plotlyOutput("cost_plot")
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 6,
        title = "Age Distribution",
        status = "info",
        solidHeader = TRUE,
        plotlyOutput("age_plot")
      ),
      
      box(
        width = 6,
        title = "BMI vs Treatment Cost",
        status = "primary",
        solidHeader = TRUE,
        plotlyOutput("scatter_plot")
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 12,
        title = "Data Table",
        status = "primary",
        solidHeader = TRUE,
        DTOutput("table")
      )
      
    )
    
  )
)

# SERVER
server <- function(input, output) {
  
  filtered_data <- reactive({
    
    df <- medical
    
    if(input$department != "All"){
      df <- df %>% filter(Department == input$department)
    }
    
    if(input$gender != "All"){
      df <- df %>% filter(Gender == input$gender)
    }
    
    if(input$insurance != "All"){
      df <- df %>% filter(
        Insurance_Type == input$insurance
      )
    }
    
    if(input$city != "All"){
      df <- df %>% filter(City == input$city)
    }
    
    if(input$quarter != "All"){
      df <- df %>% filter(Quarter == input$quarter)
    }
    
    df <- df %>%
      filter(
        Admission_Date >= input$daterange[1],
        Admission_Date <= input$daterange[2]
      )
    
    df
    
  })
  
  # KPI CARDS

  output$patients <- renderValueBox({
    
    valueBox(
      format(nrow(filtered_data()), big.mark = ","),
      "Total Patients",
      icon = icon("users"),
      color = "aqua"
    )
    
  })
  
  output$revenue <- renderValueBox({
    
    valueBox(
      paste0(
        "$",
        format(
          round(sum(filtered_data()$Revenue_USD),0),
          big.mark = ","
        )
      ),
      "Total Revenue",
      icon = icon("dollar-sign"),
      color = "green"
    )
    
  })
  
  output$cost <- renderValueBox({
    
    valueBox(
      paste0(
        "$",
        format(
          round(sum(filtered_data()$Treatment_Cost_USD),0),
          big.mark = ","
        )
      ),
      "Treatment Cost",
      icon = icon("money-bill"),
      color = "yellow"
    )
    
  })
  
  output$avgstay <- renderValueBox({
    
    valueBox(
      round(mean(filtered_data()$Length_of_Stay),1),
      "Avg Length of Stay",
      icon = icon("bed"),
      color = "red"
    )
    
  })
  
  ## CHART 1

  output$diag_plot <- renderPlotly({
    
    p <- filtered_data() %>%
      count(Diagnosis) %>%
      ggplot(
        aes(
          reorder(Diagnosis,n),
          n
        )
      ) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(
        x = "",
        y = "Patients"
      )
    
    ggplotly(p)
    
  })
  
  ## CHART 2

  output$outcome_plot <- renderPlotly({
    
    p <- filtered_data() %>%
      count(Outcome) %>%
      ggplot(
        aes(
          Outcome,
          n,
          fill = Outcome
        )
      ) +
      geom_col()
    
    ggplotly(p)
    
  })
  
  ## CHART 3

  output$revenue_plot <- renderPlotly({
    
    p <- ggplot(
      filtered_data(),
      aes(Revenue_USD)
    ) +
      geom_histogram(
        bins = 30,
        fill = "darkgreen"
      )
    
    ggplotly(p)
    
  })
  
  ## CHART 4

  output$cost_plot <- renderPlotly({
    
    p <- ggplot(
      filtered_data(),
      aes(y = Treatment_Cost_USD)
    ) +
      geom_boxplot(fill = "orange")
    
    ggplotly(p)
    
  })
  
  ## CHART 5

  output$age_plot <- renderPlotly({
    
    p <- ggplot(
      filtered_data(),
      aes(Age)
    ) +
      geom_histogram(
        bins = 25,
        fill = "purple"
      )
    
    ggplotly(p)
    
  })
  
  ## CHART 6

  output$scatter_plot <- renderPlotly({
    
    p <- ggplot(
      filtered_data(),
      aes(
        BMI,
        Treatment_Cost_USD
      )
    ) +
      geom_point(alpha = 0.5)
    
    ggplotly(p)
    
  })
  
  ## TABLE

  output$table <- renderDT({
    
    datatable(
      filtered_data(),
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
    
  })
  
}

## RUN APP

shinyApp(ui, server)
