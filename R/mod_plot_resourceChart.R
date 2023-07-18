#' plot_resourceChart UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param df A dataframe containing the data to be plotted
#' @param cols,line.color,point.color,tooltip Parameters to be passed to ggplot and plotly
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @importFrom plotly plotlyOutput renderPlotly ggplotly
#' @import ggplot2

mod_plot_resourceChart_ui <- function(id, label="resourceChart"){
  ns <- NS(id)
  plotlyOutput(ns('resources'))
}
    
#' plot_resourceChart Server Functions
#'
#' @noRd 
mod_plot_resourceChart_server <- function(id, df, cols){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    data <- reactive({
      if(is.null(df())){
        validate("No usage during specified period")
      }
      
      data <- df()
    })
    
    output$resources <- renderPlotly({
      p <- ggplot(data(), aes_string(x='variable', y=cols()[1], fill='variable')) +
        geom_boxplot() +
        ylab(cols()[1]) +
        theme(legend.position="none")
      
      ggplotly(p)
    })
    
 
  })
}
    
## To be copied in the UI
# mod_plot_resourceChart_ui("plot_resourceChart_1")
    
## To be copied in the server
# mod_plot_resourceChart_server("plot_resourceChart_1")
