library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)

# Load data
heart_clean <- read.csv("heart_clean.csv")

# -----------------------------
# UI
# -----------------------------

ui <- dashboardPage(
  
  dashboardHeader(
    title = "CVD Risk Dashboard"
  ),
  
  dashboardSidebar(
    
    sidebarMenu(
      
      menuItem(
        "Overview",
        tabName = "overview",
        icon = icon("dashboard")
      ),
      
      menuItem(
        "Risk Analysis",
        tabName = "risk",
        icon = icon("heartbeat")
      )
      
    )
    
  ),
  
  dashboardBody(
    
    tabItems(
      
      # =====================
      # OVERVIEW TAB
      # =====================
      
      tabItem(
        
        tabName = "overview",
        
        fluidRow(
          
          box(
            width = 12,
            title = "CVD Risk Distribution",
            
            plotlyOutput("riskPlot")
          )
          
        )
        
      ),
      
      # =====================
      # RISK ANALYSIS TAB
      # =====================
      
      tabItem(
        
        tabName = "risk",
        
        fluidRow(
          
          box(
            width = 6,
            title = "BMI vs CVD Risk",
            
            plotlyOutput("bmiPlot")
          ),
          
          box(
            width = 6,
            title = "Blood Pressure Category vs Risk",
            
            plotlyOutput("bpPlot")
            
          ),
          box(
            width = 6,
            title = "Age vs CVD Risk",
            
            plotlyOutput("agePlot")
          ),
          box(
            width = 6,
            title = "Physical Activity vs CVD Risk",
            
            plotlyOutput("activityPlot")
          )
          
        )
        
      )
      
    )
    
  )
  
)

# -----------------------------
# SERVER
# -----------------------------

server <- function(input, output) {
  
  # -------------------------
  # CVD Risk Distribution
  # -------------------------
  
  output$riskPlot <- renderPlotly({
    
    p <- ggplot(
      heart_clean,
      aes(
        x = cvd_risk_level,
        fill = cvd_risk_level
      )
    ) +
      
      geom_bar() +
      
      scale_fill_manual(values = c(
        "HIGH" = "red",
        "INTERMEDIARY" = "orange",
        "LOW" = "blue"
      )) +
      
      theme_minimal()
    
    ggplotly(p)
    
  })
  
  # -------------------------
  # BMI vs Risk
  # -------------------------
  
  output$bmiPlot <- renderPlotly({
    
    p <- ggplot(
      heart_clean,
      aes(
        x = cvd_risk_level,
        y = bmi,
        fill = cvd_risk_level
      )
    ) +
      
      geom_boxplot() +
      
      scale_fill_manual(values = c(
        "HIGH" = "red",
        "INTERMEDIARY" = "orange",
        "LOW" = "blue"
      )) +
      
      theme_minimal()
    
    ggplotly(p)
    
  })
  
  # -------------------------
  # Blood Pressure Category
  # -------------------------
  
  output$bpPlot <- renderPlotly({
    
    p <- ggplot(
      heart_clean,
      aes(
        x = blood_pressure_category,
        fill = cvd_risk_level
      )
    ) +
      
      geom_bar(position = "dodge") +
      
      scale_fill_manual(values = c(
        "HIGH" = "red",
        "INTERMEDIARY" = "orange",
        "LOW" = "blue"
      )) +
      
      theme_minimal()
    
    ggplotly(p)
    
  })
  #Age category
  output$agePlot <- renderPlotly({
    
    p <- ggplot(
      heart_clean,
      aes(
        x = age,
        fill = cvd_risk_level
      )
    ) +
      
      geom_histogram(
        alpha = 0.5,
        position = "identity",
        binwidth = 5
      ) +
      
      scale_fill_manual(values = c(
        "HIGH" = "red",
        "INTERMEDIARY" = "orange",
        "LOW" = "blue"
      )) +
      
      theme_minimal()
    
    ggplotly(p)
    
  })
  #Physical Activity Category
  output$activityPlot <- renderPlotly({
    
    p <- ggplot(
      heart_clean,
      aes(
        x = physical_activity_level,
        fill = cvd_risk_level
      )
    ) +
      
      geom_bar(position = "dodge") +
      
      scale_fill_manual(values = c(
        "HIGH" = "red",
        "INTERMEDIARY" = "orange",
        "LOW" = "blue"
      )) +
      
      theme_minimal()
    
    ggplotly(p)
    
  })
  
}

# -----------------------------
# RUN APP
# -----------------------------

shinyApp(ui = ui, server = server)





