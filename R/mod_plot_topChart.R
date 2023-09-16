#' plot_topChart Output Function
#'
#' @description Sub-module for displaying a lollipop top chart
#'
#' @param id Internal parameters for {shiny}.
#' @noRd 
#'
mod_plot_topChart_output <- function(id, label="topChart") {
  ns <- NS(id)
  
  plotlyOutput(ns('top'))
}

#' topChart Server Functions
#' 
#' @importFrom shiny NS tagList 
#' @importFrom plotly plotlyOutput renderPlotly ggplotly
#' @import ggplot2
#' 
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param start,end Start and end dates to filter logs
#' @param projectcode,usercode,queuename Character vectors passed to subfunctions to filter hpc logs. See `filterLog()`
#' @param groups Character vector, usually of length 1, for aggregating and summarizing the data. See `summarizeUsage()` and `getUsage()`
#' @param line.color,point.color,... Parameters to be passed to ggplot and plotly
#'
#' @noRd 
mod_plot_topChart_server <- function(id, df, 
                                     # start, end, projectcode=reactive(NULL), usercode=reactive(NULL), 
                                     # queuename=reactive(NULL), 
                                     groups=reactive(NULL), 
                                     line.color="#7CAE00", point.color= "#00BE67", ...) {
  stopifnot(
    is.reactive(df),
    # is.reactive(start),
    # is.reactive(end),
    # is.reactive(projectcode),
    # is.reactive(usercode),
    # is.reactive(queuename),
    is.reactive(groups)
  )
  
  moduleServer(
    id,
    
    function(input, output, session){

      data <- reactive({
        if(groups()=="none"){
          validate("No grouping specified")
        }
        if(is.null(df())){
          validate("No usage during specified period")
        }
        
        data <- df() %>%
          slice(1:10)
      })
      
      # data <-reactive({
      #   if(groups()=="none"){
      #     validate("No grouping specified")
      #   }
      #   df <- summarizeUsage(start = start(), end=end(),
      #                  projectcode=projectcode(),
      #                  usercode=usercode(),
      #                  queuename=queuename(), 
      #                  groups=groups()
      #   )
      #   
      #   if(is.null(df)){
      #     validate("No usage during specified period")
      #   }
      #   
      #   df %>%
      #     slice(1:10)
      # })
      
      output$top<- renderPlotly({
        
        p<-ggplot(data(), aes_string(x=groups(), y="Usage", label=groups(), label2="Cost")) +
          geom_segment(aes_string(xend=groups(), yend=0), color=line.color)+
          geom_point(size = 3, color = point.color) +
          scale_x_discrete(label = function(x) stringr::str_trunc(x, 12)) +
          coord_flip()+
          xlab(groups())
        
        ggplotly(p, tooltip=c("label", "Usage", "label2"))
      })
    }
  )
}

#' Test app to ensure components work properly
#' 
#' @noRd
mod_plot_topChart_app <- function(){
  ui <- tagList(
    mod_sub_selector_inputSelection('selector', "User"),
    mod_sub_selector_inputDates('selector', min=core_date, start=today()-365),
    mod_sub_selector_inputGroups('selector'),
    mod_plot_topChart_output('test')
  )
  
  server <- function(input, output, session){
    selector <- mod_sub_selector_server('selector', tabname = "Usage")
    
    logs <- reactive({
      annotateLogs(start = selector$dates()[1],
                   end = selector$dates()[2],
                   interval = selector$interval())
    })

    userUsage <- reactive({
      summarizeUsage(logs(), groups=selector$group())
    })
    
    mod_plot_topChart_server('test',
                             df=userUsage,
                             groups=selector$group
    )
    
    

    # mod_plot_topChart_server('test', start = reactive(selector$dates()[1]), end=reactive(selector$dates()[2]),
    #                          queuename=selector$selection, groups=selector$group)
  }
  
  shinyApp(ui, server)
}

## To be copied in the UI
# mod_plot_topChart_output("topChart_1")
    
## To be copied in the server
# mod_plot_topChart_server("topChart_1")
