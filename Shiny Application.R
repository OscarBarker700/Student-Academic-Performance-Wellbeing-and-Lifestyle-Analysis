
# 1. LOAD PACKAGES
library(ggplot2)
library(shiny)
library(dplyr)
library(tidyr)

# 2. Loading data

library(readxl)

df <- read_excel("MentalHealthSurvey.xlsx")


# 3, UI - controls what the dashboard looks like

ui <- fluidPage(
  
  titlePanel("Student Wellbeing and Academic Performance"),
  
  tabsetPanel(
    tabPanel("CGPA Distribution", plotOutput("cgpaPlot")),
    tabPanel("Financial Concerns", plotOutput("financialPlot")),
    tabPanel("Sleep and CGPA", plotOutput("sleepPlot")),
    tabPanel("Mental Health and CGPA", plotOutput("mentalPlot")),
    tabPanel("CGPA Comparison", plotOutput("comparisonPlot"))
  )
  
)

# 4. SERVER - controls what the dashboard does

server <- function(input, output) {
  
  # Graph 1 - CGPA distribution
  output$cgpaPlot <- renderPlot({
    
    ggplot(df, aes(x = cgpa)) +
      geom_bar(fill = "blue") +
      labs(
        title = "Distribution of CGPA",
        x = "CGPA",
        y = "Number of Students"
      )
    
  })
  
  # Graph 2 - Financial concerns distribution
  output$financialPlot <- renderPlot({
    
    ggplot(df, aes(x = factor(financial_concerns))) +
      geom_bar(fill = "blue") +
      geom_text(
        stat = "count",
        aes(label = after_stat(count)),
        vjust = -0.5
      ) +
      labs(
        title = "Distribution of Financial Concerns",
        x = "Financial Concern Level",
        y = "Number of Students"
      )
    
  })
  
  # Graph 3 - Average sleep and CGPA
  output$sleepPlot <- renderPlot({
    
    ggplot(df, aes(x = average_sleep, fill = cgpa)) +
      geom_bar(position = "fill") +
      labs(
        title = "Average Sleep and CGPA",
        x = "Average Sleep",
        y = "Proportion of Students",
        fill = "CGPA"
      )
    
  })

    # Graph 4 - Anxiety, Depression and CGPA
  output$mentalPlot <- renderPlot({
    
    mental_data <- df %>%
      group_by(cgpa) %>%
      summarise(
        Anxiety = mean(anxiety, na.rm = TRUE),
        Depression = mean(depression, na.rm = TRUE)
      ) %>%
      pivot_longer(
        cols = c(Anxiety, Depression),
        names_to = "Mental_Health",
        values_to = "Average_Rating"
      )
    
    ggplot(mental_data, 
           aes(x = cgpa, y = Average_Rating, fill = Mental_Health)) +
      geom_col(position = "dodge") +
      labs(
        title = "Anxiety and Depression Across CGPA Categories",
        x = "CGPA",
        y = "Average Rating",
        fill = "Mental Health Factor"
      )
    
  })
  
  # Graph 5 - Workload, Study Satisfaction and CGPA
  output$comparisonPlot <- renderPlot({
    
    study_data <- df %>%
      group_by(cgpa) %>%
      summarise(
        Workload = mean(academic_workload, na.rm = TRUE),
        Satisfaction = mean(study_satisfaction, na.rm = TRUE)
      ) %>%
      pivot_longer(
        cols = c(Workload, Satisfaction),
        names_to = "Study_Factor",
        values_to = "Average_Rating"
      )
    
    ggplot(study_data,
           aes(x = cgpa, y = Average_Rating, fill = Study_Factor)) +
      geom_col(position = "dodge") +
      labs(
        title = "Academic Workload and Study Satisfaction Across CGPA",
        x = "CGPA",
        y = "Average Rating",
        fill = "Study Factor"
      )
    
  })
  
} 


# 5. RUN APP - connects the UI and server
shinyApp(ui = ui, server = server)
