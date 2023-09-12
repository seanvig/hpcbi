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
.mod_plot_topChart_server <- function(id, df, cols, line.color="#7CAE00", point.color= "#00BE67", tooltip=NULL, ...) {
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

mod_plot_topChart_server <- function(id, start, end, projectcode=reactive(NULL), usercode=reactive(NULL), 
                                     queuename=reactive(NULL), groups=reactive(NULL), 
                                     line.color="#7CAE00", point.color= "#00BE67", ...) {
  stopifnot(
    is.reactive(start),
    is.reactive(end),
    is.reactive(projectcode),
    is.reactive(usercode),
    is.reactive(queuename),
    is.reactive(groups)
  )
  
  moduleServer(
    id,
    
    function(input, output, session){
      
      data <-reactive({
        df <- summarizeUsage(start = start(), end=end(),
                       projectcode=projectcode(),
                       usercode=usercode(),
                       queuename=queuename(), 
                       groups=groups()
        )
        
        if(is.null(df)){
          validate("No usage during specified period")
        }
        
        df %>%
          slice(1:10)
      })
      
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

mod_plot_topChart_app <- function(){
  ui <- tagList(
    mod_sub_selector_inputSelection('selector', "Queue"),
    mod_sub_selector_inputDates('selector', min=core_date, start=today()-365),
    mod_sub_selector_inputGroups('selector', "Queue"),
    mod_plot_topChart_output('test')
  )
  
  server <- function(input, output, session){
    selector <- mod_sub_selector_server('selector')
    # projUtil <- reactive({
    #   getProjectUsage(start = selector$dates()[1], end=selector$dates()[2],
    #                   usercode=selector$selection()
    #   )
    # })
    # 
    # mod_plot_topChart_server('test', df=projUtil, cols=reactive(c("Project", "Usage")),
    #                          tooltip = c("Project", "Usage"))
    
    mod_plot_topChart_server('test', start = reactive(selector$dates()[1]), end=reactive(selector$dates()[2]),
                             queuename=selector$selection, groups=selector$group)
  }
  
  shinyApp(ui, server)
}

## To be copied in the UI
# mod_plot_topChart_output("topChart_1")
    
## To be copied in the server
# mod_plot_topChart_server("topChart_1")
