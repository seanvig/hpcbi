library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(plotly)


## top chart ------------------------

topChartOutput <- function(id, label="topChart") {
  ns <- NS(id)
  
    plotlyOutput(ns('top'))
}

topChartServer <- function(id, df, cols, line.color, point.color, tooltip, ...) {
  
  moduleServer(
    id,
    
    function(input, output, session){
      
      
      data <- reactive({
        if(is.null(df())){
          validate("No usage during specified period")
        }
        
        data <- df() %>%
          slice(1:10)
      })
      
      output$top<- renderPlotly({
        
        p<-ggplot(data(), aes_string(x=cols()[1], y=cols()[2], label=cols()[3], label2=cols()[4], label3=cols()[5])) +
          geom_segment(aes_string(xend=cols()[1], yend=0), color=line.color)+
          geom_point(size = 3, color = point.color) +
          scale_x_discrete(label = function(x) stringr::str_trunc(x, 12)) +
          coord_flip()+
          xlab(cols()[1])
        
        ggplotly(p, tooltip=tooltip)
      })
    }
  )
}


