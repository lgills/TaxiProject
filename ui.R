source("rag_code.R")
#source("Taxi_Script.R")
library(shiny)
library(ggplot2)
library(tidyverse)
library(scales)
library(hms)


ui <- fluidPage(
  
  # App title ----
  titlePanel("NYC Taxi Model"),
  # Sidebar layout with input and output definitions ----
  sidebarLayout(
    #Sidebar panel for inputs ----
    conditionalPanel(
      condition = "input.tabs == 'Ask Taxi'",
      sidebarPanel(
        selectInput("select", label = h3("Select Model to Show"), 
                    choices = list("Full Model" = 1, "Conservative Model" = 2), 
                    selected = 1),
        sliderInput("bins",
                    "Number of bins:",
                    min = 1,
                    max = 50,
                    value = 30),
        sliderInput(
          "max", 
          "Maximum tip: ",
          min = 0,
          max = 400,
          value = c(0,10)),
        sliderInput(
          "distance",
          "Distance: ",
          min = 0,
          max = 100,
          value = c(0,100)
        ),
        checkboxInput(
          inputId = "check",
          label = "Only include tipped rides?",
          value = TRUE)
      )
    ),
    
    # Main panel for displaying outputs ----
    mainPanel(
      tabsetPanel(id="tabs", type = "tabs",
                  tabPanel("Ask Taxi",
                           plotOutput("distPlot"), #Histogram plot
                           br(),
                           p("Have a question about NYC Taxi Data? Ask our model!"),
                           textInput("question", "Your Question:", 
                                     placeholder = "Type question here..."),#Text box input for LLM
                           actionButton("ask", label = "Ask"), # Button to run script
                           br(), br(),
                           wellPanel(
                             h4("Answer:"),
                             uiOutput("rag_answer")#Output LLM answer
                             
                             
                           )),
      ),
    ),
    
  )
)