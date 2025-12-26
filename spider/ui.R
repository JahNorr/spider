#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(dplyr)
library(purrr)
library(pcards)

# Define UI for spider application

fluidPage(
  
  tags$script(HTML("
    $(window).on('resize', function() {
      Shiny.setInputValue(
        'window_size',
        {
          width: $(window).width(),
          height: $(window).height()
        },
        {priority: 'event'}
      );
    });
  ")),
  
  # Sidebar with a slider input for number of bins
  sidebarLayout(
    sidebarPanel(
      width = 2,
      div(style = "font-size: 20pt;", 
          # textOutput(outputId = "title")
      ),
      actionButton("new_btn",label = "Play", width = "30%"),
      
      hr(),
      fluidRow(
        actionButton("deal_btn",label = "Deal", width = "30%")
      ),
      
      numericInput("txt_sz", label = "Font sz:", 
                   value = 1.9, min = .4, max = 3.5, 
                   step = .2, width = "50%"),
      fluidRow(
        column(12,
               "Font:",
               actionButton("cex_dec", label = NULL, icon = icon("caret-down")),
               actionButton("cex_inc", label = NULL, icon = icon("caret-up"))
        )
      ),
      
      
      div(style = "padding-top:50px",
          textOutput("remaining")
          
      ),
      
      div(style = "padding-top:50px",
          actionButton("test_btn", label = "Test"),
          actionButton("hint_btn", label = "Hint", icon = icon("circle-question"))
          
      )
      
    ),
    
    # Show a plot of the generated distribution
    mainPanel(width = 10,
              div(
                style = "background-color: #337733;",
                plotOutput("gamePlot", width = "100%", height = "1020px", click = "game_click")
              )
    )
  )
  
)
