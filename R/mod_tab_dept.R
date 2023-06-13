#' tab_dept UI Function
#'
#' @description A shiny Module  that contains logic and layout for the 
#'     department tab.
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
mod_tab_dept_ui <- function(id, label = "Department", date){
  ns <- NS(id)
  
  fluidPage(
    ## Total utilization --------
    fluidRow(
      column(width = 3,
             fluidRow(   
               box(title = "Department selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   selectInput(ns("dept"), "Department",
                               choices = getDeptList(),
                               selected = 'Research Scientific Computing'),
                   selectInput(ns("group"), "Group",
                               choices = c(Queue="queue", 
                                           Tier="tier", 
                                           User="user_name", 
                                           Project = "project_name",
                                           None = "none"),
                               selected = "project_name"),
                   width = 12
               ),
               
               box(title = "Date selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   dateRangeInput(ns("dates"), "Date range:",
                                  min = date,
                                  start = date,
                                  format = "yyyy-mm-dd"), width=12),
               
               
             )
      ),
      
      column(width = 9,
             box(title = 'Total utilization', 
                 status = 'primary',
                 solidHeader = TRUE, collapsible = TRUE,
                 width = NULL,
                 withSpinner(mod_plot_utilChart_output(ns("util")))
             )
      )
    ),
    
    fluidRow(
      box(title = "Project Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          status = 'primary',
          DT::DTOutput(ns("project")),
          width = 12)
    ),
    
    fluidRow(
      box(title = "Top Users",
          background = "green",
          mod_plot_topChart_output(ns('users')),
          width = 4),
      
      box(title = "Top Projects",
          background = "blue",
          mod_plot_topChart_output(ns('projects')),
          width = 4),
      
      box(title = "Top Queues and Charges",
          background = "purple",
          mod_plot_topChart_output(ns('queues')),
          width = 4)
    )
    
    
  )
}
    
#' tab_dept Server Functions
#'
#' @noRd 
mod_tab_dept_server <- function(id, date, ...){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Total utilization ---------------
    ### Total utilization query
    deptProjCodes <- reactive({
      getDeptProjects(input$dept) %>% 
        select(project_code) %>% 
        pull()
    })
    
    utilization <- reactive({
      getUtilization(start = input$dates[1], end = input$dates[2], projectcode = deptProjCodes(), groups = input$group)
    })
    
    mod_plot_utilChart_server('util', df = utilization, group = reactive(input$group))
    
    ## Project & LANs associated with Dept ----------------
    
    output$project <- DT::renderDT({
      getDeptProjects(dept= input$dept, start = input$dates[1], end = input$dates[2])
    })
    
    ## Top Users by Department ---------------
    userUtil <- reactive({
      getUserUtilization(start = input$dates[1], end=input$dates[2], projectcode = deptProjCodes())
      
    })
    
    mod_plot_topChart_server('users', df=userUtil, cols=reactive(c("User", "Utilization", "user_email", "User")),
                             line.color = "#7CAE00", point.color = "#00BE67",
                             tooltip = c("label", "label2", "Utilization"))
    
    
    ## Top Projects used by Department ---------------
    projUtil <- reactive({
      getProjectUtilization(start = input$dates[1], end=input$dates[2], 
                            projectcode=deptProjCodes()
      )
    })
    
    
    mod_plot_topChart_server('projects', df=projUtil, cols=reactive(c("Project", "Utilization")),
                             line.color = "#00BFC4", point.color = "#00A9FF",
                             tooltip = c("Project", "Utilization"))
    
    ## Top Queues and Charges used by User ---------------
    
    queueUtil <- reactive({
      getQueueUtilization(start=input$dates[1], end=input$dates[2], projectcode = deptProjCodes())
    })
    
    mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Utilization", "Cost")),
                             line.color = "#FF61CC", point.color = "#C77CFF",
                             tooltip = c("label", "Utilization"))
    
    
    
  })
}
    
## To be copied in the UI
# mod_tab_dept_ui("tab_dept_1")
    
## To be copied in the server
# mod_tab_dept_server("tab_dept_1")
