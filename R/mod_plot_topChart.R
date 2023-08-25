#' plot_topChart Output Function
#'
#' @description Submodule for displaying a lollipop top chart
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
mod_plot_topChart_output <- function(id, label="topChart") {
  ns <- NS(id)
  
  plotlyOutput(ns('top'))
}

#' topChart Server Functions
#'
#' @noRd 
mod_plot_topChart_server <- function(id, df, cols, line.color, point.color, tooltip, ...) {
  stopifnot(is.reactive(df))
  stopifnot(is.reactive(cols))
  
  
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

## To be copied in the UI
# mod_plot_topChart_output("topChart_1")
    
## To be copied in the server
# mod_plot_topChart_server("topChart_1")
