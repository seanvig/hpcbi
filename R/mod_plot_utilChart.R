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
#' @param start,end Start and end dates to filter logs
#' @param projectcode,usercode,queuename Character vectors passed to subfunctions to filter hpc logs. See `filterLog()`
#' @groups Character vector, usually of length 1, for aggregating and summarizing the data. See `summarizeUsage()` and `getUsage()`
#' @param markers A dataframe containing milestones to be plotted on the chart
#' @param showMilestones A reactive input that toggles markers for important date
#'     milestones
#' @noRd 
mod_plot_utilChart_server <- function(id, start, end, projectcode=reactive(NULL), usercode=reactive(NULL), 
                                      queuename=reactive(NULL), groups=reactive(NULL), interval=reactive('month'),
                                      markers=reactive(milestones), showMilestones=reactive(FALSE)) {
  stopifnot(
    is.reactive(start),
    is.reactive(end),
    is.reactive(projectcode),
    is.reactive(usercode),
    is.reactive(queuename),
    is.reactive(groups),
    is.reactive(interval),
    is.reactive(markers),
    is.reactive(showMilestones)
  )
  

  moduleServer(
    id,
    function(input, output, session) {
      
      ## Get filtered, summarized usage data
      data <- reactive({
        df<- getUsage(start = start(), end=end(),
                      projectcode=projectcode(),
                      usercode=usercode(),
                      queuename=queuename(), 
                      groups=groups(),
                      interval=interval()
        )
        
        if(is.null(df)){
          validate("No usage during specified period")
        }
        
        return(df)
      })
      
      ## Plot usage
      output$usage <- renderPlotly({
        p <- ggplot(data())
        
        ## If groups variable is null or not present, do not perform grouping
        if(is.null(groups()) | !groups() %in% colnames(data())){
          p <- p + geom_bar(aes(x=rundate, y=Usage,
                                text = paste0("Date: ", rundate, "<br>",
                                              "Usage: ", format(Usage, scientific=TRUE, digits=4))),
                            stat='identity')
        } else {
          p <- p + geom_bar(aes(x=rundate, y=Usage, fill=.data[[groups()]],
                            text = paste0("Date: ", rundate, "<br>",
                                          "Usage: ", format(Usage, scientific=TRUE, digits=4), "<br>",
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

.mod_plot_utilChart_server <- function(id, df, group, markers=reactive(milestones), showMilestones=reactive(FALSE)) {
  stopifnot(is.reactive(df))
  stopifnot(is.reactive(group))
  stopifnot(is.reactive(markers))
  stopifnot(is.reactive(showMilestones))
  
  moduleServer(
    id,
    function(input, output, session) {
      
      data <- reactive({
        if(is.null(df())){
          validate("No usage during specified period")
        }
        
        data <- df()
      })
      
      output$usage <- renderPlotly({
        
        p <- ggplot(data())
        
        if(is.null(group()) | !group() %in% colnames(data())){
          p <- p + geom_bar(aes(x=rundate, y=Usage,
                                text = paste0("Date: ", rundate, "<br>",
                                              "Usage: ", format(Usage, scientific=TRUE, digits=4))),
                            stat='identity')
        } else {
          p <- p + geom_bar(aes(x=rundate, y=Usage, fill=.data[[group()]],
                                text = paste0("Date: ", rundate, "<br>",
                                              "Usage: ", format(Usage, scientific=TRUE, digits=4), "<br>",
                                              .data[[group()]])),
                            stat='identity')
        }
        
        p<- p +
          scale_x_date(date_labels = "%b %Y") +
          scale_y_continuous(labels = scales::label_scientific())
        
        if(showMilestones() & nrow(markers())){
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

#' Test app to ensure components work properly
#' 
#' @noRd
mod_plot_utilChart_app <- function() {
  ui <- tagList(
    mod_sub_selector_inputDates('user', min=core_date, start=today()-365),
    mod_sub_selector_inputSelection('user', 'User'),
    mod_sub_selector_inputGroups('user', 'User'),
    checkboxInput("milestones", 
                  label = paste('Show Milestones'), 
                  value = FALSE),
    
    mod_plot_utilChart_output('test')
  )
  
  server <- function(input, output, session){
    selector <- mod_sub_selector_server('user')
    usage <- reactive({
      getUsage(start = selector$dates()[1], end=selector$dates()[2], usercode = selector$selection(), groups = selector$group())
    })
    
    markers <- reactive({
      filterMilestones(start = selector$dates()[1], end = selector$dates()[2])
    })
    
    mod_plot_utilChart_server('test', df = usage, group = selector$group, markers = markers, showMilestones = reactive(input$milestones))
  }
  
  shinyApp(ui, server)
}

## To be copied in the UI
# mod_plot_utilChart_output("utilChart_1")
    
## To be copied in the server
# mod_plot_utilChart_server("utilChart_1")
