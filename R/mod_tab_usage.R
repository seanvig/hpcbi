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
          ## Usage chart ------------
          tabPanel(
            title = 'Total Usage',
            
            mod_sub_selector_inputGroups(ns("selector"), width='25%'),
            mod_sub_selector_inputInterval(ns('selector'), width = '25%'),
            checkboxInput(ns("milestones"), 
                          label = paste('Show Milestones'), 
                          value = FALSE),
            withSpinner(mod_plot_utilChart_output(ns("util"))),
            p(class = "text-muted",
              "Tip: Hover over barchart to reveal labels. For milestone markers, hover over the top or bottom.",
              style = "color:red"
            )
          ),
          
          ## Active Users
          tabPanel(
            title = 'Active Users', 
            numericInput(ns("threshold"), "Units Threshold", 
                         value=1000000,
                         step=500000,
                         width='25%'
            ),
            withSpinner(mod_plot_activeChart_ui(ns('activeuser'))),
          )
        )
      ),
      
      # Info cards -----------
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

        valueBoxOutput(ns("activePIs"), width = 2),
        infoBox(
          getTotalPIs(),
          title = "Total Investigators",
          icon=icon("flask"),
          color="purple", width=2
        )
      ),
      
      ## Top plots -----------
      fluidRow(
        box(
          title = "Top Users",
          background = "green",
          withSpinner(mod_plot_topChart_output(ns('users'))),
          width = 4
        ),
        box(
          title = "Top Projects",
          background = "light-blue",
          withSpinner(mod_plot_topChart_output(ns('projects'))),
          width = 4
        ),
        box(
          title = "Top Investigators",
          background = "purple",
          withSpinner(mod_plot_topChart_output(ns('pis'))),
          width = 4
        ),
      ),
      fluidRow(
        box(
          title = "Top Departments",
          background = "navy",
          withSpinner(mod_plot_topChart_output(ns('depts'))),
          width = 4
        ),
        box(
          title = "Top Queues",
          background = "orange",
          withSpinner(mod_plot_topChart_output(ns('queue'))),
          width = 4
        ),
        box(
          title = "Top Tier",
          background = "maroon",
          withSpinner(mod_plot_topChart_output(ns('tier'))),
          width = 4
        ),
      )
    )
  )
}

  

#' usage Server Functions
#'
#' @noRd 
mod_tab_usage_server <- function(id, ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector', tabname = "Usage")
    
    
    ## Query logs --------------
    logs <- reactive({
      annotateLogs(start = selector$dates()[1],
                   end = selector$dates()[2],
                   interval = selector$interval())
    })
    
    ## Total usage ---------------
    usage <- reactive({
      getUsage(logs=logs(), 
               groups = selector$group())
    })
    
    markers <- reactive({
      filterMilestones(start = selector$dates()[1], end = selector$dates()[2])
    })
    
    ### plot overall usage
    mod_plot_utilChart_server('util', 
                              df = usage,
                              groups = selector$group,
                              markers = markers,
                              showMilestones = reactive(input$milestones)
    )

    ## Active users -------------------
    activeusers <- reactive({
      getActiveUsers(start = selector$dates()[1], end=selector$dates()[2], threshold=input$threshold)
    })
    
    ### plot active and power users
    mod_plot_activeChart_server('activeuser', df=activeusers, group=reactive('usertype'))
    
    ## Top Users ---------------
    ### Query to pull top users
    userUsage <- reactive({
      summarizeUsage(logs(), groups="User")
    })
    
    mod_plot_topChart_server('users',
                             df=userUsage,
                             groups=reactive('User')
    )
    

    ### Total users value box
    output$activeUsers <- renderValueBox({
      valueBox(
        subtitle = "Active Users",
        countRecords(userUsage()),
        icon=icon("user"),
        color="green",
        width = NULL
      )
    })



    ## Top Projects -----------------
    ### Query to pull top projects
    projUsage <- reactive({
      summarizeUsage(logs(), groups="Project")
    })
    
    mod_plot_topChart_server('projects',
                             df=projUsage,
                             groups=reactive('Project'),
                             line.color = "#00BFC4", point.color = "#00A9FF"
    )
    

    ### Total projects value box
    output$activeProjects <- renderValueBox({
      valueBox(
        subtitle = "Active Projects",
        countRecords(projUsage()),
        icon=icon("file"),
        color="light-blue", width = NULL
      )
    })


    ## Top Investigators -----------
    # ### Query to pull top investigators
    piUsage <- reactive({
      summarizeUsage(logs(), groups="PI")
    })
    
    mod_plot_topChart_server('pis',
                             df=piUsage,
                             groups=reactive('PI'),
                             line.color = "#FF61CC", point.color = "#C77CFF"
    )
    

    ### Total investigators value box
    output$activePIs <- renderValueBox({
      valueBox(
        subtitle = "Active Investigators",
        countRecords(piUsage()),
        icon=icon("flask"),
        color="purple",
        width = NULL
      )
    })

    mod_plot_topChart_server('depts',
                             df=reactive(summarizeUsage(logs(), groups="Department")),
                             groups=reactive('Department'),
                             line.color = "#0000AE", point.color = "#000080"
    )

    mod_plot_topChart_server('queue',
                             df=reactive(summarizeUsage(logs(), groups="Queue")),
                             groups=reactive('Queue'),
                             line.color = "#754C00", point.color = "#FFA500"
    )

    mod_plot_topChart_server('tier',
                             df=reactive(summarizeUsage(logs(), groups="Tier")),
                             groups=reactive('Tier'),
                             line.color = "#800000", point.color = "#AE0000"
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
