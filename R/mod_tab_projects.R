#' tab_projects UI Function
#'
#' @description A shiny Module that contains logic and layout for the 
#'     projects tab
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
mod_tab_projects_ui <- function(id, label = "Utilization", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    
    ## Total utilization --------
    fluidRow(
      column(width = 3,
             fluidRow(   
               box(title = "Project selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   selectInput(ns("project"), "Project",
                               choices = getProjectList(),
                               selected = RSC),
                   selectInput(ns("group"), "Group",
                               choices = c(Queue="queue", 
                                           Tier="tier", 
                                           User="user_name",
                                           None = "none"),
                               selected = "queue"),
                   width = 12
               )
             ),
             fluidRow(
               box(
                 title = "Project info",
                 solidHeader = TRUE, collapsible = TRUE,
                 background = "purple",
                 htmlOutput(ns("info")),
                 width = 12
               )
               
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
      box(title = "LAN Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          status = "primary",
          DT::DTOutput(ns("lan")),
          width = 12)
    ),
    
    fluidRow(
      box(title = "User Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          status = "success",
          DT::DTOutput(ns("user")),
          width = 12)
    ),
    
    fluidRow(
      box(title = "Date selection", 
          solidHeader = TRUE, collapsible = TRUE,
          background = "light-blue",
          dateRangeInput(ns("dates"), "Date range:",
                         min = date,
                         start = core_date,
                         format = "yyyy-mm-dd"), width=3),
      
      box(title = "Top Users",
          background = "green",
          mod_plot_topChart_output(ns('users')),
          width = 4),
      
      box(title = "Top Queues and Charges",
          background = "blue",
          mod_plot_topChart_output(ns('queues')),
          width = 4)
    )
  )
}
    
#' projects Server Functions
#'
#' @noRd 
mod_tab_projects_server <- function(id, date,...){
  moduleServer(
    id,
    
    function(input, output, session) {
      
      ## Total utilization ---------------
      ### Total utilization query
      utilization <- reactive({
        getUtilization(start = input$dates[1], end = input$dates[2], projectcode = input$project, groups = input$group)
      })
      
      mod_plot_utilChart_server('util',df = utilization, group = reactive(input$group))
      
      ## Project information ------------
      projectInfo <- reactive({
        getProjectInfo(projectcode=input$project)
      })
      
      output$info <- renderUI ({
        str1 <- paste0("<h4>Project Name:</h4> ",projectInfo()$project_name)
        str2 <- paste0("<h4>Project Code:</h4> ",projectInfo()$project_code)
        
        HTML(paste(str1, str2, sep='<br/>'))
        
      })
      
      ## Project Lan ----------------
      
      output$lan <- DT::renderDT({
        getLanInfo(projectcode=input$project)
      })
      
      ## Project Users -----------------
      
      projectUser <- reactive({
        getProjectUsers(projectcode = input$project)
      })
      
      output$user <- DT::renderDT({
        projectUser()
      })
      
      ## Top Users ---------------
      userUtil <- reactive({
        getUserUtilization(start = input$dates[1], end=input$dates[2], 
                           projectcode=input$project
        )
      })
      
      
      mod_plot_topChart_server('users', df=userUtil, cols=reactive(c("User", "Utilization", "user_email", "User", "Cost")),
                     line.color = "#7CAE00", point.color = "#00BE67",
                     tooltip = c("label", "label2", "label3", "Utilization"))
      
      
      
      ## Top Queues and Charges ---------------
      
      queueUtil <- reactive({
        getQueueUtilization(start=input$dates[1], end=input$dates[2], projectcode = input$project)
      })
      
      mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Utilization", "Cost")),
                     line.color = "#00BFC4", point.color = "#00A9FF",
                     tooltip = c("label", "Utilization"))
    }
  )
}
    
## To be copied in the UI
# mod_tab_projects_ui("projects_1")
    
## To be copied in the server
# mod_tab_projects_server("projects_1")
