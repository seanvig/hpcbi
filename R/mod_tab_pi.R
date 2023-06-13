#' tab_pi UI Function
#'
#' @description Module function that contains logic and layout for the 
#'     investigator tab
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
mod_tab_pi_ui <- function(id, label = "Investigator", date){
  ns <- NS(id)
  
  fluidPage(
    ## Total utilization --------
    fluidRow(
      column(width = 3,
             fluidRow(   
               box(title = "Investigator selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   selectInput(ns("pi"), "Investigator",
                               choices = setNames(getPIList()$user_code, getPIList()$PI.name),
                               selected = staylo),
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
               
               
             ),
             
             fluidRow(
               box(
                 title = "Investigator info",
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
      box(title = "User Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          status = "success",
          DT::DTOutput(ns("user")),
          width = 12)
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
    
#' tab_pi Server Functions
#'
#' @noRd 
mod_tab_pi_server <- function(id, date, ...){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Total utilization Chart---------------
    ### Get project codes for investigator
    project_codes <- reactive({
      data <- getPIProjects(user = input$pi, start = input$dates[1], end = input$dates[2]) %>%
        select(project_code) %>% 
        pull()
    })
    
    ### Total utilization query
    utilization <- reactive({
      getUtilization(start = input$dates[1], end = input$dates[2], projectcode = project_codes(), groups = input$group)
    })
    
    mod_plot_utilChart_server('util',df = utilization, group = reactive(input$group))
    
    ## PI information box ------------
    userInfo <- reactive({
      getUserInfo(usercode=input$pi)
    })
    
    output$info <- renderUI ({
      str1 <- paste0("<h4>User ID:</h4> ", userInfo()$username)
      str2 <- paste0("<h4>User email:</h4> ",userInfo()$user_email)
      str3 <- paste0("<h4>Department:</h4> ",userInfo()$department)
      str4 <- paste0("<h4>Title:</h4> ",userInfo()$job_title)
      
      
      HTML(paste(str1, str2, str3, str4, sep='<br/>'))
      
    })
    

    ## PI Users DT -----------------
    
    projectUser <- reactive({
      getProjectUsers(projectcode = project_codes())
    })
    
    output$user <- DT::renderDT({
      projectUser()
    })
    
    ## Project & LANs DT ----------------
    
    output$project <- DT::renderDT({
      getPIProjects(user=input$pi)
    })
    
    ## Top Users ---------------
    userUtil <- reactive({
      getUserUtilization(start = input$dates[1], end=input$dates[2], 
                         projectcode=project_codes()
      )
    })
    
    
    mod_plot_topChart_server('users', df=userUtil, cols=reactive(c("User", "Utilization", "user_email", "User", "Cost")),
                             line.color = "#7CAE00", point.color = "#00BE67",
                             tooltip = c("label", "label2", "label3", "Utilization"))
    
    
    ## Top Projects ---------------
    projUtil <- reactive({
      getProjectUtilization(start = input$dates[1], end=input$dates[2], 
                            projectcode = project_codes()
      )
    })
    
    
    mod_plot_topChart_server('projects', df=projUtil, cols=reactive(c("Project", "Utilization")),
                             line.color = "#7CAE00", point.color = "#00BE67",
                             tooltip = c("Project", "Utilization"))
    
    ## Top Queues and Charges  ---------------
    
    queueUtil <- reactive({
      getQueueUtilization(start=input$dates[1], end=input$dates[2], projectcode = project_codes())
    })
    
    mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Utilization", "Cost")),
                             line.color = "#00BFC4", point.color = "#00A9FF",
                             tooltip = c("label", "Utilization"))
    
    
    
    
    
 
  })
}
    
## To be copied in the UI
# mod_tab_pi_ui("tab_pi_1")
    
## To be copied in the server
# mod_tab_pi_server("tab_pi_1")
