#' plot_utilChart output Function
#'
#' @description A sub-module used to plot usage charts
#' 
#' @param id,label Internal parameters for {shiny}.#'
#' @noRd 
#'

mod_plot_utilChart_output <- function(id, label="utilChart") {
  ns <- NS(id)
  plotlyOutput(ns("usage"))
}

#' utilChart Server Functions
#' 
#' @importFrom shiny NS tagList 
#' @importFrom plotly plotlyOutput renderPlotly ggplotly
#' @importFrom ggrepel geom_label_repel
#' @import ggplot2
#' @import lubridate
#' @importFrom scales label_scientific
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param df Tbl_df of summarized logs, usually from `getUsage`
#' @param groups Character vector, usually of length 1, for aggregating and summarizing the data. See `summarizeUsage()` and `getUsage()`
#' @param markers A dataframe containing milestones to be plotted on the chart
#' @param showMilestones A reactive input that toggles markers for important date
#'     milestones
#' @noRd 
mod_plot_utilChart_server <- function(id, df, 
                                      groups=reactive(NULL), 
                                      markers=reactive(milestones), showMilestones=reactive(FALSE)) {
  stopifnot(
    is.reactive(df),
    is.reactive(groups),
    is.reactive(markers),
    is.reactive(showMilestones)
  )
  

  moduleServer(
    id,
    function(input, output, session) {
      
      ## Get filtered, summarized usage data

      data <- reactive({
        if(is.null(df())){
          validate("No usage during specified period")
        }

        data <- df()
      })
      
      ## Plot usage
      output$usage <- renderPlotly({
        p <- ggplot(data())
        
        ## If groups variable is null or not present, do not perform grouping
        if(is.null(groups()) || !groups() %in% colnames(data())){
          p <- p + geom_bar(aes(x=rundate, y=Usage,
                                text = paste0("Date: ", rundate, "<br>",
                                              "Usage: ", format(Usage, scientific=TRUE, digits=4), "<br>",
                                              "Cost: ", Cost)),
                            stat='identity')
        } else {
          p <- p + geom_bar(aes(x=rundate, y=Usage, fill=.data[[groups()]],
                            text = paste0("Date: ", rundate, "<br>",
                                          "Usage: ", format(Usage, scientific=TRUE, digits=4), "<br>",
                                          "Cost: ", Cost, "<br>",
                                          .data[[groups()]])),
                            stat='identity')
                  }
        
        p<- p +
          scale_x_date(date_labels = "%b %Y") +
          scale_y_continuous(labels = scales::label_scientific())
        
        ## If Milestones box is checked, display markers on the plot
        if(showMilestones() & nrow(markers())){
          p <- p + 
            geom_vline(data=markers(), aes(xintercept=as.numeric(date), 
                                           text = paste0("Date: ", date, "<br>",
                                                         "Event: ", event)), 
                       linetype="dotted") 
        } 
        
        ## Return the plot.
        ggplotly(p, tooltip = "text")
      })
      
    }
  )
}


#' Test app to ensure components work properly
#' 
#' @noRd
mod_plot_utilChart_app <- function() {
  ui <- tagList(
    mod_sub_selector_inputDates('selector', min=service_date, start=today()-365),
    mod_sub_selector_inputSelection('selector', 'Usage'),
    mod_sub_selector_inputGroups('selector'),
    mod_sub_selector_inputInterval('selector'),
    checkboxInput("milestones", 
                  label = paste('Show Milestones'), 
                  value = FALSE),
    
    mod_plot_utilChart_output('test')
  )
  
  server <- function(input, output, session){
    selector <- mod_sub_selector_server('selector',screenname = "Usage")

    logs <- reactive({
      annotateLogs(start = selector$dates()[1],
                   end = selector$dates()[2],
                   interval = selector$interval())
    })
    
    usage <- reactive({
      getUsage(logs=logs(), 
               groups = selector$group())
    })
    
    
    markers <- reactive({
      filterMilestones(start = selector$dates()[1], end = selector$dates()[2])
    })
    
    mod_plot_utilChart_server('test', df = usage, groups = selector$group, markers = markers, showMilestones = reactive(input$milestones))
  }
  
  shinyApp(ui, server)
}

## To be copied in the UI
# mod_plot_utilChart_output("utilChart_1")
    
## To be copied in the server
# mod_plot_utilChart_server("utilChart_1")
