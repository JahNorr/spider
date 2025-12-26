#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# source("../code/libs/lib_spider.R")
source("../code/libs/r6_spider.R", local = TRUE)

# Define server logic required to draw a histogram
function(input, output, session) {

  source("./plot.R", local = TRUE)
  source("./card_info.R", local = TRUE)
  source("./observers.R", local = TRUE)
  source("./utils.R", local = TRUE)
  source("./matching.R", local = TRUE)
  source("./hint.R", local = TRUE)
  
  
  redraw <- reactiveVal(FALSE)
  updated_piles <- reactiveVal(FALSE)
  cex <- reactiveVal(1.9)
  
 # my_pile <- reactiveVal(0)
  
  from_selected <- reactiveVal(0)
  hint_row <- reactiveVal(0)
  
  deck_remaining <- reactiveVal(0)
  
  spider <- SpiderGame$new()
  spider$new_game()
  
  deck <- spider$deck
  piles <- spider$piles
  
  y_row0 <- 94
  card_start <- 2
  card_width <- 8
  card_ht_hidden <- 2
  card_ht_shown <- 4
  card_ht <- 12
  
  card_space <- 2
  
  card_fill <- c(shown = "#edefff", hidden = "#000099", 
                 selected = "#ccccff", 
                 matches_from = "#ccffee", 
                 matches_to = "#ffccee")
  
  card_border <- c(shown = "grey30", hidden = "yellow")
  

}
