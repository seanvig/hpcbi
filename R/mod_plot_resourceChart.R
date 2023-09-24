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
mod_plot_resourceChart_server <- function(id, df, cols, index=reactive(NULL)){
  stopifnot(is.reactive(df))
  stopifnot(is.reactive(cols))
  stopifnot(is.reactive(index))
  
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    data <- reactive({
      if(is.null(df())){
        validate("No usage during specified period")
      }
      
      data <- df()
    })

    output$resources <- renderPlotly({
      p <- ggplot() +
        geom_boxplot(data(), mapping=aes_string(x='variable', y=cols()[1], fill='variable')) +
        ylab(cols()[1]) +
        theme(legend.position="none")
      
      if(length(index())){
        selected <- data() %>%
          filter(event_jobid %in% index())
        
        p <- p + 
          geom_jitter(selected, mapping=aes_string(x = 'variable', y=cols()[1], color = 'event_jobid',
                                                   label = 'event_jobid', label2='variable', label3 = cols()[1], label4='Cost'), 
                      position=position_jitter(0.2), cex=1.2)
      }
      
      ggplotly(p, tooltip=c("label2", "label", "label3", "label4"))
    })
  })
}

mod_plot_resourceChart_app <- function(){
  ui <- tagList(
    mod_sub_selector_inputSelection('user', "User"),
    mod_sub_selector_inputDates('user', min=core_date, start=today()-30),
    mod_plot_resourceChart_ui('test')
  )
  
  server <- function(input, output, session) {
    selector <- mod_sub_selector_server('user')
    memory_usage <- reactive({
      getMemoryUsage(start=selector$dates()[1], end=selector$dates()[2], usercode=selector$selection())
    })

    mod_plot_resourceChart_server('test', df = memory_usage, cols = reactive('memory_gb'))
  }
  
  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_plot_resourceChart_ui("plot_resourceChart_1")
    
## To be copied in the server
# mod_plot_resourceChart_server("plot_resourceChart_1")
