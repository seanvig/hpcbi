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

## utilization chart ----------------

utilChartOutput <- function(id, label="utilChart") {
  ns <- NS(id)
  plotlyOutput(ns("utilization"))
}

utilChartServer <- function(id, data, group, showMilestones=reactive(FALSE)) {
  moduleServer(
    id,
    function(input, output, session) {
      output$utilization <- renderPlotly({
        
        if(is.null(data())){
          validate("No usage during specified period")
        }
        
        
        p<- ggplot(data()) +
          geom_bar(aes(x=rundate, y=Utilization, fill=.data[[group()]]), stat='identity') +
          scale_x_date(date_labels = "%b %Y")
        
        if(showMilestones()){
          p <- p + 
            geom_vline(data=milestones, aes(xintercept=as.numeric(ym(date))), linetype="dotted") +
            geom_text(data=milestones, aes(x=ym(date), y= c(2.75e7, 2.75e7, 2.25e7, 2.5e7,2.75e7,2.75e7), label=event))
          
        }
        
        
        ggplotly(p)

      })
      
    }
  )
}

