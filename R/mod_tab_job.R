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
      
      column(width = 3,
             box(title = 'Memory Usage', 
                 background = 'light-blue',
                 solidHeader = TRUE, collapsible = TRUE,
                 width = NULL,
                 withSpinner(mod_plot_resourceChart_ui(ns('memory')))
             )
             
      ),
      
      column(width = 3,
             box(title = 'CPU Usage', 
                 background = 'green',
                 solidHeader = TRUE, collapsible = TRUE,
                 width = NULL,
                 withSpinner(mod_plot_resourceChart_ui(ns('cpus')))
             )
             
      ),
      
      column(width = 3,
             box(title = 'Time Usage', 
                 background = 'purple',
                 solidHeader = TRUE, collapsible = TRUE,
                 width = NULL,
                 withSpinner(mod_plot_resourceChart_ui(ns('time')))
             )
             
      )
      
    ),
    
    fluidRow(
      box(title = "Job Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          status = 'primary',
          DT::DTOutput(ns("logs")),
          width = 12)
    ),
  )
}
    
#' tab_job Server Functions
#'
#' @noRd 
mod_tab_job_server <- function(id){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Get logs for jobs --------------------
    ### Get log table
    job_logs <- reactive({
      getJobLogs(start = input$dates[1], end = input$dates[2], usercode = input$user) %>% 
        collect() %>%
        arrange(event_jobid)
    })
    
    output$logs <- DT::renderDT({
      DT::datatable(job_logs(), 
                    options = list(
                      autoWidth = TRUE,
                      scrollX = TRUE
      ))
    })
    
    ### Capture selected event_jobid
    jobid <- reactive({
      job_logs()$event_jobid[input$logs_rows_selected]
    })
    
    
    
    ## General job profile charts ------------------
    ### Get memory profile for jobs
    
    memory_usage <- reactive({
      getMemoryUsage(start = input$dates[1], end = input$dates[2], usercode = input$user)
    })
    
    mod_plot_resourceChart_server('memory', df = memory_usage, cols = reactive('memory_gb'), index=jobid)
    
    ### Get cpu profile for jobs
    
    cpu_usage <- reactive({
      getCpuUsage(start = input$dates[1], end = input$dates[2], usercode = input$user)
    })
    
    mod_plot_resourceChart_server('cpus', df = cpu_usage, cols = reactive('ncpus'), index=jobid)
    
    ### Get time profile for jobs
    
    time_usage <- reactive({
      getTimeUsage(start = input$dates[1], end = input$dates[2], usercode = input$user)
    })
    
    mod_plot_resourceChart_server('time', df = time_usage, cols = reactive('time'), index=jobid)
    

  })
}
    
## To be copied in the UI
# mod_tab_job_ui("tab_job_1")
    
## To be copied in the server
# mod_tab_job_server("tab_job_1")
