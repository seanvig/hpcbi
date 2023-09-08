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
    fluidRow(
      column(
        width = 3,
        fluidRow(   
          box(
            title = "Date selection", 
            solidHeader = TRUE, collapsible = TRUE,
            background = "light-blue",
            mod_sub_selector_inputDates(ns("selector"), min=date, start=today()%m-% months(12)),
            width = 12
          )
        ),
      ),
      
      column(
        width = 9,
        tabBox(
          width = NULL,
          tabPanel(
            title = 'Total Usage',
            
            ## Usage chart ------------
            box(
              title = 'Total usage', 
              status = 'primary',
              solidHeader = TRUE, collapsible = FALSE,
              width = NULL,
              mod_sub_selector_inputGroups(ns("selector"), selectionName="Usage", width='25%'),
              checkboxInput(ns("milestones"), 
                            label = paste('Show Milestones'), 
                            value = FALSE),
              withSpinner(mod_plot_utilChart_output(ns("util"))),
              p(class = "text-muted",
                "Tip: Hover over barchart to reveal labels. For milestone markers, hover over the top or bottom.",
                style = "color:red"
              )
              
            ),
          ),
          
          tabPanel(
            title = 'Active Users', 
            box(
              title = 'Active Users', 
              status = 'success',
              solidHeader = TRUE, collapsible = FALSE,
              width = NULL,
              numericInput(ns("threshold"), "Units Threshold", 
                           value=1000000,
                           step=500000,
                           width='25%'
              ),
              withSpinner(mod_plot_activeChart_ui(ns('activeuser'))),
            )
          )
        )
      ),
      
      ## Info cards -----------
      fluidRow(
        valueBoxOutput(ns("activeUsers"), width = 2),
        infoBox(
          getTotalUsers(), 
          title = "Total Users", 
          icon=icon("user"), 
          color="green", width =2
        ),
        
        valueBoxOutput(ns("activeProjects"), width = 2),
        infoBox(
          getTotalProjects(), 
          title = "Total Projects", 
          icon=icon("file"), 
          color="light-blue", width=2
        ),
        
        valueBoxOutput(ns("activeDepts"), width = 2),
        infoBox(
          getTotalDepts(), 
          title = "Total Departments", 
          icon=icon("building"), 
          color="purple", width=2
        )
      ),
      
      ## Top plots -----------
      fluidRow(
        box(
          title = "Top Users",
          background = "green",
          mod_plot_topChart_output(ns('users')),
          width = 4
        ),
        box(
          title = "Top Projects",
          background = "light-blue",
          mod_plot_topChart_output(ns('projects')),
          width = 4
        ),
        box(
          title = "Top Departments",
          background = "purple",
          mod_plot_topChart_output(ns('depts')),
          width = 4
        )
      )
    )
  )
}

  

#' usage Server Functions
#'
#' @noRd 
mod_tab_usage_server <- function(id,...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector')
    
    
    ## Total usage ---------------
    usage <- reactive({
      getUsage(start = selector$dates()[1], end=selector$dates()[2], groups = selector$group())
    })
    
    markers <- reactive({
      # milestones %>%
      #   filter(date>=selector$dates()[1] & date<=selector$dates()[2])
      filterMilestones(start = selector$dates()[1], end = selector$dates()[2])
    })
    
    ### plot overall usage
    mod_plot_utilChart_server('util', df = usage, group = selector$group, markers=markers, showMilestones = reactive(input$milestones))
    
    
    ## Active users -------------------
    activeusers <- reactive({
      getActiveUsers(start = selector$dates()[1], end=selector$dates()[2], threshold=input$threshold)
    })
    
    ### plot active and power users
    mod_plot_activeChart_server('activeuser', df=activeusers, group=reactive('usertype'))
    
    ## Top Users ---------------
    ### Query to pull top users
    userUtil <- reactive({
      getUserUsage(start = selector$dates()[1], end=selector$dates()[2])
    })
    
    ### Total users value box
    output$activeUsers <- renderValueBox({
      valueBox(
        subtitle = "Active Users", 
        countRecords(userUtil()), 
        icon=icon("user"), 
        color="green", 
        width = NULL
      )
    })
    
    ### plot top users
    mod_plot_topChart_server(
      'users', 
      df=userUtil, cols=reactive(c("User", "Usage", "user_email", "User")),
      line.color = "#7CAE00", 
      point.color = "#00BE67",
      tooltip = c("label", "label2", "Usage")
    )
    
    ## Top Projects -----------------
    ### Query to pull top projects
    projUtil <- reactive({
      getProjectUsage(start=selector$dates()[1], end=selector$dates()[2])
    })
    
    ### Total projects value box
    output$activeProjects <- renderValueBox({
      valueBox(
        subtitle = "Active Projects", 
        countRecords(projUtil()), 
        icon=icon("file"), 
        color="light-blue", width = NULL
      )
    })
    
    ### plot top projects
    mod_plot_topChart_server(
      'projects',
      df=projUtil, 
      cols=reactive(c("Project", "Usage", "Project")),
      line.color = "#00BFC4", 
      point.color = "#00A9FF",
      tooltip = c("label", "Usage")
    )
    
    ## Top Departments -----------
    ### Query to pull top departments
    deptUtil <- reactive({
      getDeptUsage(start=selector$dates()[1], end=selector$dates()[2]) 
    })
    
    ### Total departments value box
    output$activeDepts <- renderValueBox({
      valueBox(
        subtitle = "Active Depts", 
        countRecords(deptUtil()), 
        icon=icon("building"), 
        color="purple", 
        width = NULL
      )
    })
    
    ### plot top departments
    mod_plot_topChart_server(
      'depts', 
      df=deptUtil, 
      cols=reactive(c("Department", "Usage", "Department")),
      line.color = "#FF61CC", 
      point.color = "#C77CFF", 
      tooltip = c("label", "Usage")
    )
  })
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
