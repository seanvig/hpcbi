#' tab_job UI Function
#'
#' @description Module function that contains logic and layout for the 
#'     job tab
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param date The start date for processing HPC utilization logs
#' 
#' @noRd 
#'
#' @import dplyr
#' @importFrom shiny NS tagList 
#' @importFrom lubridate today
#' @importFrom magrittr "%<>%" "%>%"
#' @importFrom shinycssloaders withSpinner
#' 
mod_tab_job_ui <- function(id, label = "Job"){
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      column(width = 3,
             fluidRow(
               
               box(title = "User selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   selectInput(ns("user"), "User",
                               choices = getUserList(),
                               selected = staylo),
                   width = 12
               ),
               
               box(title = "Date selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   dateRangeInput(ns("dates"), "Date range:",
                                  min = core_date,
                                  start = today()-30,
                                  format = "yyyy-mm-dd"), width=12),
               
             )
        
      ),
      
      column(width = 9,
             box(title = 'Job', 
                 status = 'primary',
                 solidHeader = TRUE, collapsible = TRUE,
                 width = NULL,
                 withSpinner(plotlyOutput(ns("jobstats")))
             )
             
      )
    )
  )
}
    
#' tab_job Server Functions
#'
#' @noRd 
mod_tab_job_server <- function(id){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## General job profile charts ------------------
    ### Get memory profile for jobs
    
    memory_usage <- reactive({
      getMemoryUsage(start = input$dates[1], end = input$dates[2], usercode = input$user)
    })
    
    output$jobstats <- renderPlotly({
      p <- ggplot(memory_usage(), aes(x=variable, y=memory_gb, fill=variable)) +
        geom_boxplot()
      
      ggplotly(p)
    })
 
  })
}
    
## To be copied in the UI
# mod_tab_job_ui("tab_job_1")
    
## To be copied in the server
# mod_tab_job_server("tab_job_1")
