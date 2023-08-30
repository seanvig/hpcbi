#' tab_projects UI Function
#'
#' @description A shiny Module that contains logic and layout for the 
#'     projects tab
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param date The start date for processing HPC usage logs
#'
#' @noRd 
#'
#' @import dplyr
#' @importFrom shiny NS tagList 
#' @importFrom lubridate today "%m-%"
#' @importFrom magrittr "%<>%" "%>%"
#' @importFrom shinycssloaders withSpinner
mod_tab_projects_ui <- function(id, label = "Projects", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    ## Total usage --------
    fluidRow(
      column(width = 3,
             fluidRow(   
               box(title = "Project selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   mod_sub_selector_input(ns("selector"), selectionName = "Project", min=date, start=today()%m-% months(6)),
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
             tabBox(width = NULL,
                    tabPanel(title = 'Total Usage',
                             box(title = 'Total usage', 
                                 status = 'primary',
                                 solidHeader = TRUE, collapsible = FALSE,
                                 width = NULL,
                                 mod_sub_selector_inputGroups(ns("selector"), selectionName="Project", width='25%'),
                                 withSpinner(mod_plot_utilChart_output(ns("util")))
                             ),
                             
                             fluidRow(width = NULL,
                                      box(title = "Top Users",
                                          background = "purple",
                                          mod_plot_topChart_output(ns('users')),
                                          width = 6),
                                      
                                      box(title = "Top Queues and Charges",
                                          background = "blue",
                                          mod_plot_topChart_output(ns('queues')),
                                          width = 6)
                             )
                    ),
                    
                    tabPanel(title = "Job Stats",
                             mod_sub_job_ui(ns('jobs'))
                    ),
                    
                    tabPanel(title = "LANs",
                             box(title = "LAN Information",
                                 solidHeader = TRUE, 
                                 collapsible = TRUE, collapsed = FALSE,
                                 status = "primary",
                                 DT::DTOutput(ns("lan")),
                                 width = NULL
                             )
                    ),
                    
                    tabPanel(title = "Users",
                             box(title = "User Information",
                                 solidHeader = TRUE, 
                                 collapsible = TRUE, collapsed = FALSE,
                                 status = "success",
                                 DT::DTOutput(ns("user")),
                                 width = NULL
                             )
                    )
             )
      )
    )
  )
}
    
#' projects Server Functions
#'
#' @noRd 
mod_tab_projects_server <- function(id,...){
  
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector')
    
    ## Project information ------------
    projectInfo <- reactive({
      getProjectInfo(projectcode=selector$selection())
    })
    
    output$info <- renderUI ({
      str1 <- paste0("<h4>Project Name:</h4> ",projectInfo()$project_name)
      str2 <- paste0("<h4>Project Code:</h4> ",projectInfo()$project_code)
      str3 <- paste0("<h4>Date project created:</h4> ",projectInfo()$project_created_datetm)
      str4 <- paste0("<h4>Date project modified:</h4> ",projectInfo()$project_updated_datetm)
      
      HTML(paste(str1, str2, str3, str4, sep='<br/>'))
    })
    
    
    ## Total usage ---------------
    ### Total usage query
    usage <- reactive({
      getUsage(start = selector$dates()[1], end = selector$dates()[2], projectcode = selector$selection(), groups = selector$group())
    })
    
    mod_plot_utilChart_server('util',df = usage, group = selector$group)
    
    ### Top Users
    userUtil <- reactive({
      getUserUsage(start = selector$dates()[1], end=selector$dates()[2], 
                   projectcode=selector$selection()
      )
    })
    
    mod_plot_topChart_server('users', df=userUtil, cols=reactive(c("User", "Usage", "user_email", "User", "Cost")),
                             line.color = "#FF61CC", point.color = "#C77CFF",
                             tooltip = c("label", "label2", "label3", "Usage"))
    
    ### Top Queues and Charges
    queueUtil <- reactive({
      getQueueUsage(start=selector$dates()[1], end=selector$dates()[2], 
                    projectcode = selector$selection())
    })
    
    mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Usage", "Cost")),
                             line.color = "#00BFC4", point.color = "#00A9FF",
                             tooltip = c("label", "Usage"))
    
    
    ## Job statistics ----------------------
    mod_sub_job_server('jobs', project=selector$selection, dates=selector$dates)
    
    ## Lans ----------------
    output$lan <- DT::renderDT({
      records <- projectFilter(start = selector$dates()[1], 
                               end=selector$dates()[2], 
                               projectcode = selector$selection())
      
      getLanInfo(lancode=records$lan_code)
    })
    
    ##Users -----------------
    output$user <- DT::renderDT({
      records <- userFilter(start = selector$dates()[1],
                               end = selector$dates()[2],
                               projectcode = selector$selection())
      getUserInfo(usercode = records$user_code)
    })
    
  })
}

mod_tab_projects_app <- function(date=core_date) {
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_projects_ui('test', date = date)
    )
  )
  
  server <- function(input, output, session) {
    mod_tab_projects_server('test')
  }
  
  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_tab_projects_ui("projects_1")
    
## To be copied in the server
# mod_tab_projects_server("projects_1")
