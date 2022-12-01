#' utilChart output Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param data a data frame containing the data to be plotted
#' @param group The grouping variable for the plot
#' @param showMilestones A reactive input that toggles markers for important date
#'     milestones
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @importFrom plotly plotlyOutput renderPlotly ggplotly
#' @import ggplot2
#' @import lubridate

mod_utilChart_output <- function(id, label="utilChart") {
  ns <- NS(id)
  plotlyOutput(ns("utilization"))
}

#' utilChart Server Functions
#'
#' @noRd 
mod_utilChart_server <- function(id, df, group, showMilestones=reactive(FALSE)) {
  moduleServer(
    id,
    function(input, output, session) {
      
      data <- reactive({
        if(is.null(df())){
          validate("No usage during specified period")
        }
        
        data <- df()
      })
      
      output$utilization <- renderPlotly({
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

## To be copied in the UI
# mod_utilChart_output("utilChart_1")
    
## To be copied in the server
# mod_utilChart_server("utilChart_1")
