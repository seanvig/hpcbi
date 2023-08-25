#' tab_usage UI Function
#'
#' @description Module function that contains logic and layout for the 
#' usage tab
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

mod_tab_usage_ui <- function(id, label = "Usage", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    
    ## Total usage --------
    fluidRow(
      tabBox(
        tabPanel(title = 'Total usage',
                 fluidRow(
                   column(width = 3,
                          box(title = "Usage Chart Options",
                              solidHeader = TRUE, collapsible = FALSE,
                              background = 'blue', width = NULL,
                              dateRangeInput(ns("dates"), "Usage date range:",
                                             min = date,
                                             start = today() %m-% months(12),
                                             end = today(),
                                             format = "yyyy-mm-dd"),
                              selectInput(ns("group"), "Group",
                                          choices = c(Tier = "tier", 
                                                      Queue="queue", 
                                                      User = "user_name",
                                                      Project = "project_name",
                                                      Department = "department",
                                                      None = 'none'),
                                          selected = 'department'),
                              
                              checkboxInput(ns("milestones"), 
                                            label = paste('Show Milestones'), 
                                            value = FALSE),
                              p(class = "text-muted",
                                "Tip: Hover over barchart to reveal labels. For milestone markers, hover over the top or bottom.",
                                style = "color:white"
                              )
                          )
                   ),
                   column(width = 9,
                          withSpinner(mod_plot_utilChart_output(ns("util"))),
                   ),
                 ),
                 status = 'primary',
                 solidHeader = TRUE),
        
        tabPanel(title = 'Active Users', 
                 fluidRow(
                   column(width = 3,
                          box(title = "Active User Chart Options",
                              solidHeader = TRUE, collapsible=FALSE,
                              collapsed = FALSE,
                              background = 'green', width = NULL,
                              dateRangeInput(ns('activeuserdates'), "Active user date range:",
                                             min = date,
                                             start = service_date,
                                             end=today(),
                                             format = "yyyy-mm-dd"),
                              numericInput(ns("threshold"), "Units Threshold",
                                           value=1000000,
                                           step=500000
                              )
                          )
                   ),
                   column(width = 9,
                          withSpinner(mod_plot_activeChart_ui(ns('activeuser'))),
                   )
                 ),
                 solidHeader = TRUE,
                 status = 'success'),
        width = NULL
        
      )
    ),
    
    
    ## Info cards -----------
    fluidRow(
      valueBoxOutput(ns("activeUsers"), width = 2),
      infoBox(getTotalUsers(), 
              title = "Total Users", 
              icon=icon("user"), 
              color="green", width =2),
      
      valueBoxOutput(ns("activeProjects"), width = 2),
      infoBox(getTotalProjects(), 
              title = "Total Projects", 
              icon=icon("file"), 
              color="light-blue", width=2),
      
      valueBoxOutput(ns("activeDepts"), width = 2),
      infoBox(getTotalDepts(), 
              title = "Total Departments", 
              icon=icon("building"), 
              color="purple", width=2)
    ),
    
    ## Top plots -----------
    fluidRow(
      box(title = "Top Users",
          background = "green",
          mod_plot_topChart_output(ns('users')),
          width = 4),
      box(title = "Top Projects",
          background = "light-blue",
          mod_plot_topChart_output(ns('projects')),
          width = 4),
      box(title = "Top Departments",
          background = "purple",
          mod_plot_topChart_output(ns('depts')),
          width = 4)
    )
  )
}
    
#' usage Server Functions
#'
#' @noRd 
mod_tab_usage_server <- function(id,...) {
  moduleServer(
    id,
    
    function(input, output, session) {
      
      ## Total usage ---------------
      usage <- reactive({
        getUsage(start = input$dates[1], end=input$dates[2], groups = input$group)
      })
      
      markers <- reactive({
        milestones %>%
        filter(date>=input$dates[1] & date<=input$dates[2])
      })
      
      ### plot overall usage
      mod_plot_utilChart_server('util', df = usage, group = reactive(input$group), markers=markers, showMilestones = reactive(input$milestones))
      
      
      ## Active users -------------------
      activeusers <- reactive({
        getActiveUsers(start=input$activeuserdates[1], end=input$activeuserdates[2], threshold=input$threshold)
      })
      
      ### plot active and power users
      mod_plot_activeChart_server('activeuser', df=activeusers, group=reactive('usertype'))
      
      ## Top Users ---------------
      ### Query to pull top users
      userUtil <- reactive({
        getUserUsage(start = input$dates[1], end=input$dates[2])
        
      })
      
      ### Total users value box
      output$activeUsers <- renderValueBox({
        valueBox(subtitle = "Active Users", countRecords(userUtil()), icon=icon("user"), color="green", width = NULL)
      })
      
      ### plot top users
      mod_plot_topChart_server('users', df=userUtil, cols=reactive(c("User", "Usage", "user_email", "User")),
                     line.color = "#7CAE00", point.color = "#00BE67",
                     tooltip = c("label", "label2", "Usage"))
      
      ## Top Projects -----------------
      ### Query to pull top projects
      projUtil <- reactive({
        getProjectUsage(start=input$dates[1], end=input$dates[2])
      })
      
      ### Total projects value box
      output$activeProjects <- renderValueBox({
        valueBox(subtitle = "Active Projects", countRecords(projUtil()), icon=icon("file"), color="light-blue", width = NULL)
      })
      
      ### plot top projects
      mod_plot_topChart_server('projects', df=projUtil, cols=reactive(c("Project", "Usage", "Project")),
                     line.color = "#00BFC4", point.color = "#00A9FF",
                     tooltip = c("label", "Usage"))
      
      
      
      ## Top Departments -----------
      ### Query to pull top departments
      deptUtil <- reactive({
        getDeptUsage(start=input$dates[1], end=input$dates[2]) 
      })
      
      ### Total departments value box
      output$activeDepts <- renderValueBox({
        valueBox(subtitle = "Active Depts", countRecords(deptUtil()), icon=icon("building"), color="purple", width = NULL)
      })
      
      ### plot top departments
      mod_plot_topChart_server('depts', df=deptUtil, cols=reactive(c("Department", "Usage", "Department")),
                     line.color = "#FF61CC", point.color = "#C77CFF", 
                     tooltip = c("label", "Usage"))
      
    }
  )
  
}

mod_tab_usage_app <- function(date = service_date) {
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_usage_ui('test', date = date)
    )
  )
  
  server <- function(input, output, session) {
    mod_tab_usage_server('test')
  }
  
  
  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_tab_usage_ui("usage_1")
    
## To be copied in the server
# mod_tab_usage_server("usage_1")
