#' plot_utilChart output Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param data a data frame containing the data to be plotted
#' @param group The grouping variable for the plot
#' @param markers A dataframe containing milestones to be plotted on the chart
#' @param showMilestones A reactive input that toggles markers for important date
#'     milestones
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @importFrom plotly plotlyOutput renderPlotly ggplotly
#' @importFrom ggrepel geom_label_repel
#' @import ggplot2
#' @import lubridate
#' @importFrom scales label_scientific

mod_plot_utilChart_output <- function(id, label="utilChart") {
  ns <- NS(id)
  plotlyOutput(ns("utilization"))
}

#' utilChart Server Functions
#'
#' @noRd 
mod_plot_utilChart_server <- function(id, df, group, markers=milestones, showMilestones=reactive(FALSE)) {
  stopifnot(is.reactive(df))
  stopifnot(is.reactive(group))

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
        
        p <- ggplot(data())
        
        if(is.null(group()) | !group() %in% colnames(data())){
          p <- p + geom_bar(aes(x=rundate, y=Utilization,
                                text = paste0("Date: ", rundate, "<br>",
                                              "Utilization: ", format(Utilization, scientific=TRUE, digits=4))),
                            stat='identity')
        } else {
          p <- p + geom_bar(aes(x=rundate, y=Utilization, fill=.data[[group()]],
                            text = paste0("Date: ", rundate, "<br>",
                                          "Utilization: ", format(Utilization, scientific=TRUE, digits=4), "<br>",
                                          .data[[group()]])),
                            stat='identity')
                  }
        
        p<- p +
          scale_x_date(date_labels = "%b %Y") +
          scale_y_continuous(labels = scales::label_scientific())
        
        if(showMilestones()){
          
          p <- p + 
            geom_vline(data=markers(), aes(xintercept=as.numeric(date), 
                                           text = paste0("Date: ", date, "<br>",
                                                         "Event: ", event)), 
                       linetype="dotted") 
          
        } 
        
        ggplotly(p, tooltip = "text")
      })
      
    }
  )
}

## To be copied in the UI
# mod_plot_utilChart_output("utilChart_1")
    
## To be copied in the server
# mod_plot_utilChart_server("utilChart_1")
