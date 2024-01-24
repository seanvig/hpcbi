#' sub_job UI Function
#'
#' @description Module function that contains logic and layout for the 
#'     job submodule
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param dates A date range consisting of start and end dates to parse logs. Usually passed through a data range input selector.
#' @param user A user code for selecting a user to filter on. Usually passed through a selectInput selector.
#' 
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @importFrom lubridate today
#' @importFrom shinycssloaders withSpinner
#' @import readr
#' 
mod_sub_job_ui <- function(id, label = "Job"){
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      column(
        width = 4,
        box(
          title = 'Memory Usage', 
          background = 'light-blue',
          solidHeader = TRUE, collapsible = FALSE,
          width = NULL,
          withSpinner(mod_plot_resourceChart_ui(ns('memory')))
        )
      ),
      
      column(
        width = 4,
        box(
          title = 'CPU Usage', 
          background = 'green',
          solidHeader = TRUE, collapsible = FALSE,
          width = NULL,
          withSpinner(mod_plot_resourceChart_ui(ns('cpus')))
        )
      ),
      
      column(
        width = 4,
        box(
          title = 'Time Usage', 
          background = 'purple',
          solidHeader = TRUE, collapsible = FALSE,
          width = NULL,
          withSpinner(mod_plot_resourceChart_ui(ns('time')))
        )
      )
    ),
    
    fluidRow(
      p(class = "text-muted",
        "*Note: Stats limited to the most recent 5000 jobs.",
        style = "color:black"
      ),
      box(
        title = "Job Information",
        solidHeader = TRUE, 
        collapsible = TRUE, collapsed = FALSE,
        status = 'primary',
        withSpinner(DT::DTOutput(ns("logs"))),
        width = 12
      )
    )
  )
}
    
#' sub_job Server Functions
#' 
#' @importFrom magrittr "%<>%" "%>%"
#' @import dplyr
#' 
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param dates A date range consisting of start and end dates to parse logs. Usually passed through a data range input selector.
#' @param projectcode,usercode,queuename Character vectors passed to subfunctions to filter hpc logs. See `filterLog()`
#'
#' @noRd 
mod_sub_job_server <- function(id, dates, projectcode=reactive(NULL), usercode=reactive(NULL),
                               queuename=reactive(NULL)){
  stopifnot(
    is.reactive(dates),
    is.reactive(projectcode),
    is.reactive(usercode),
    is.reactive(queuename)
    )
  
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Get logs for jobs --------------------
    ### Get log table
    job_logs <- reactive({
      data <- getJobLogs(start = dates()[1], end = dates()[2], usercode = usercode(), 
                         projectcode = projectcode(), queuename=queuename()
      )
      
      if(is.null(data)) {
        return(NULL)
      }
      
      data %<>% 
        arrange(desc(end_datetm)) %>%
        head(5000) %>% 
        collect() %>% 
        mutate(Cost = mycurrency(units * unitrate)) %>% 
        relocate(Cost, .after=units)
      
    })
    
    output$logs <- DT::renderDT({
      if(is.null(job_logs())){
        validate("No usage during specified period")
      }
      
      DT::datatable(
        job_logs(), 
        options = list(
          autoWidth = TRUE,
          scrollX = TRUE
        )
      )
    })
    
    ### Capture selected event_jobid
    jobid <- reactive({
      job_logs()$event_jobid[input$logs_rows_selected]
    })

    ## General job profile charts ------------------
    ### Get memory profile for jobs
    memory_usage <- reactive({
      getMemoryUsage(start = dates()[1], end = dates()[2], usercode = usercode(), 
                     projectcode = projectcode(), queuename=queuename()) %>% 
      mutate(Cost = mycurrency(units * unitrate)) %>% 
        relocate(Cost, .after=units)
    })
    
    mod_plot_resourceChart_server('memory', df = memory_usage, cols = reactive('memory_gb'), index=jobid)
    
    ### Get cpu profile for jobs
    cpu_usage <- reactive({
      getCpuUsage(start = dates()[1], end = dates()[2], usercode = usercode(), 
                  projectcode = projectcode(), queuename=queuename()) %>% 
        mutate(Cost = mycurrency(units * unitrate)) %>% 
        relocate(Cost, .after=units)
    })
    
    mod_plot_resourceChart_server('cpus', df = cpu_usage, cols = reactive('ncpus'), index=jobid)
    
    ### Get time profile for jobs
    time_usage <- reactive({
      getTimeUsage(start = dates()[1], end = dates()[2], usercode = usercode(), 
                   projectcode = projectcode(), queuename=queuename()) %>% 
        mutate(Cost = mycurrency(units * unitrate)) %>% 
        relocate(Cost, .after=units)
    })
    
    mod_plot_resourceChart_server('time', df = time_usage, cols = reactive('time'), index=jobid)

  })
}


#' Test app to ensure components work properly
#' 
#' @noRd
mod_sub_job_app <- function(screenname="Project"){
  ui <- tagList(
    mod_sub_selector_inputSelection("selector", screenname = screenname),
    mod_sub_selector_inputDates("selector", min=service_date, start = core_date),
    mod_sub_job_ui('test')
  )
  
  server <- function(input, output, session) {
    selector <- mod_sub_selector_server('selector', screenname=screenname)
    mod_sub_job_server('test', project=reactive(selector$projectcode()), dates=reactive(selector$dates()))
  }
  
  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_sub_job_ui("sub_job_1")
    
## To be copied in the server
# mod_sub_job_server("sub_job_1")
