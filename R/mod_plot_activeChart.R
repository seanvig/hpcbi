#' plot_activeChart UI Function
#'
#' @description Submodule for displaying line chart of active users, projects, etc.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param df A dataframe containing the data to be plotted
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @importFrom plotly plotlyOutput renderPlotly ggplotly
#' @import ggplot2
mod_plot_activeChart_ui <- function(id, label="activeChart"){
  ns <- NS(id)
  
  plotlyOutput(ns('active'))
}
    
#' activeChart Server Functions
#'
#' @noRd 
mod_plot_activeChart_server <- function(id, df, group, ...){
  stopifnot(is.reactive(df))
  stopifnot(is.reactive(group))
  
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    data <- reactive({
      if(is.null(df())){
        validate("No usage during specified period")
      }
      
      data <- df()
    })
    
    
    output$active <- renderPlotly({
      
      p<- ggplot(data())+
        geom_line(aes(x=rundate, y=count, color=.data[[group()]])) +
        scale_x_date(date_labels = "%Y %b",
                     date_breaks = "3 months") +
        theme(axis.text.x = element_text(angle = 45, hjust=1),
              legend.position = 'right') +
        scale_color_manual(values = c("#C77CFF", "#00A9FF")) +
        xlab("") +
        ylab("# Active")
      
      ggplotly(p)
      
    })
  })
}
    
## To be copied in the UI
# mod_plot_activeChart_ui("activeChart_1")
    
## To be copied in the server
# mod_plot_activeChart_server("activeChart_1")
