#' tab_user UI Function
#'
#' @description A shiny Module  that contains logic and layout for the 
#'     users tab.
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

mod_tab_user_ui <- function(id, label="User", date){
  # Namespace function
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
                   selectInput(ns("group"), "Group",
                               choices = c(Queue = "queue", 
                                           Tier = "tier", 
                                           Project = "project_name",
                                           None = "none"),
                               selected = "project_name"),
                   width = 12
               )
             ),
             fluidRow(
               box(
                 title = "User info",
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
      box(title = "Project Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          status = 'primary',
          DT::DTOutput(ns("project")),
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
      
      box(title = "Top Projects",
          background = "green",
          mod_plot_topChart_output(ns('projects')),
          width = 4),
      
      box(title = "Top Queues and Charges",
          background = "blue",
          mod_plot_topChart_output(ns('queues')),
          width = 4)
    )
    
 
  )
}
    
#' tab_user Server Functions
#'
#' @noRd 
mod_tab_user_server <- function(id, date, ...){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Total utilization ---------------
    ### Total utilization query
    utilization <- reactive({
      getUtilization(start = input$dates[1], end=input$dates[2], usercode = input$user, groups = input$group)
    })
    
    mod_plot_utilChart_server('util',df = utilization, group = reactive(input$group))
    
    ## User information ------------
    userInfo <- reactive({
      getUserInfo(usercode=input$user)
    })
    
    output$info <- renderUI ({
      str1 <- paste0("<h4>User ID:</h4> ", userInfo()$username)
      str2 <- paste0("<h4>User email:</h4> ",userInfo()$user_email)
      str3 <- paste0("<h4>Department:</h4> ",userInfo()$department)
      str4 <- paste0("<h4>Title:</h4> ",userInfo()$job_title)
      
      
      HTML(paste(str1, str2, str3, str4, sep='<br/>'))
      
    })
    
    ## Project & LANs associated with User ----------------
    
    output$project <- DT::renderDT({
      getProjectLanInfo(usercode=input$user)
    })
    
    ## Top Projects used by User ---------------
    projUtil <- reactive({
      getProjectUtilization(start = input$dates[1], end=input$dates[2], 
                         usercode=input$user
      )
    })
    
    
    mod_plot_topChart_server('projects', df=projUtil, cols=reactive(c("Project", "Utilization")),
                        line.color = "#7CAE00", point.color = "#00BE67",
                        tooltip = c("Project", "Utilization"))
    
    ## Top Queues and Charges used by User ---------------
    
    queueUtil <- reactive({
      getQueueUtilization(start=input$dates[1], end=input$dates[2], usercode = input$user)
    })
    
    mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Utilization", "Cost")),
                        line.color = "#00BFC4", point.color = "#00A9FF",
                        tooltip = c("label", "Utilization"))
    
    
    
    
    
 
  })
}
    
## To be copied in the UI
# mod_tab_user_ui("tab_user_1")
    
## To be copied in the server
# mod_tab_user_server("tab_user_1")
