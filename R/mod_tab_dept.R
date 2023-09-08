#' tab_dept UI Function
#'
#' @description A shiny Module  that contains logic and layout for the 
#'     department tab.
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
mod_tab_dept_ui <- function(id, label = "Department", date){
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      column(
        width = 3,
        fluidRow(   
          box(
            title = "Department selection", 
            solidHeader = TRUE, collapsible = TRUE,
            background = "light-blue",
            mod_sub_selector_inputSelection(ns("selector"), selectionName = "Department"),
            mod_sub_selector_inputDates(ns("selector"), min=date, start=today()%m-% months(6)),
            width = 12
          )
        )
      ),  
        
      column(
        width = 9,
        tabBox(
          width = NULL,
          tabPanel(
            title = 'Total Usage',
            box(
              title = 'Total usage', 
              status = 'primary',
              solidHeader = TRUE, collapsible = FALSE,
              width = NULL,
              mod_sub_selector_inputGroups(ns("selector"), selectionName="Department", width='25%'),
              withSpinner(mod_plot_utilChart_output(ns("util")))
            ),
            
            fluidRow(
              width = NULL,
              box(
                title = "Top Users",
                background = "green",
                mod_plot_topChart_output(ns('users')),
                width = 4
              ),
              
              box(
                title = "Top Projects",
                background = "blue",
                mod_plot_topChart_output(ns('projects')),
                width = 4
              ),
              
              box(
                title = "Top Queues and Charges",
                background = "purple",
                mod_plot_topChart_output(ns('queues')),
                width = 4
              )
            )
          ),
          
          tabPanel(
            title = "Job Stats",
            mod_sub_job_ui(ns('jobs'))
          ),
          
          tabPanel(
            title = "Projects/LANS",
            box(
              title = "Project/LAN Information",
              solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              status = 'primary',
              DT::DTOutput(ns("lan")),
              width = NULL
            )
          ),
          
          tabPanel(
            title = "Investigators",
            box(
              title = "Investigator Information",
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
    
#' tab_dept Server Functions
#'
#' @noRd 
mod_tab_dept_server <- function(id, ...){
  
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector')

    ## Total usage ---------------
    ### Get project codes for department
    records <- reactive({
      data <- projectFilter(start = selector$dates()[1], 
                            end = selector$dates()[2], 
                            departmentcode = selector$selection()
      )
    })
    
    ### Total usage query
    # deptProjCodes <- reactive({
    #   getDeptProjects(input$dept) %>% 
    #     select(project_code) %>% 
    #     pull()
    # })
    
    ### Total usage query
    usage <- reactive({
      getUsage(start = selector$dates()[1], end=selector$dates()[2], 
               projectcode = records()$project_code, groups = selector$group()
      )
    })
    
    mod_plot_utilChart_server('util', df = usage, group = selector$group)
    
    ### Top Users 
    userUtil <- reactive({
      getUserUsage(start = selector$dates()[1], end=selector$dates()[2],
                   projectcode=records()$project_code
      )
    })
    
    mod_plot_topChart_server('users', df=userUtil, cols=reactive(c("User", "Usage", "user_email", "User", "Cost")),
                             line.color = "#7CAE00", point.color = "#00BE67",
                             tooltip = c("label", "label2", "label3", "Usage")
    )
    
    ### Top Projects
    projUtil <- reactive({
      getProjectUsage(start = selector$dates()[1], end=selector$dates()[2],
                      projectcode = records()$project_code
      )
    })
    
    mod_plot_topChart_server('projects', df=projUtil, cols=reactive(c("Project", "Usage")),
                             line.color = "#7CAE00", point.color = "#00BE67",
                             tooltip = c("Project", "Usage")
    )
    
    ## Top Queues and Charges  ---------------
    queueUtil <- reactive({
      getQueueUsage(start=selector$dates()[1], end=selector$dates()[2], 
                    projectcode = records()$project_code
      )
    })
    
    mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Usage", "Cost")),
                             line.color = "#00BFC4", point.color = "#00A9FF",
                             tooltip = c("label", "Usage")
    )
    
    ## Job statistics ----------------------
    mod_sub_job_server('jobs', dates=selector$dates, project = reactive(records()$project_code))
    
    ## Projects/LANs --------------
    ### Project & LANs associated with Department
    
    output$lan <- DT::renderDT({
      DT::datatable(getProjectLanInfo(projectcode = records()$project_code), 
                    options = list(
                      autoWidth = TRUE,
                      scrollX = TRUE
                    ))
    })
    
    ## Investigators -----------------
    ### Investigators associated with Department
    output$user <- DT::renderDT({
      userrecords <- projectFilter(start = selector$dates()[1],
                                   end = selector$dates()[2],
                                   projectcode = records()$project_code
      )
      
      DT::datatable(getUserInfo(usercode = userrecords$user_code), 
                    options = list(
                      autoWidth = TRUE,
                      scrollX = TRUE
                    )
      )
    })
  })
}

#' Test app to ensure components work properly
#' 
#' @noRd
mod_tab_dept_app <- function(date=service_date){
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_dept_ui('test', date = date)
    )
  )
  
  server <- function(input, output, session){
    mod_tab_dept_server('test')
  }
  
  shinyApp(ui, server)
}

    
## To be copied in the UI
# mod_tab_dept_ui("tab_dept_1")
    
## To be copied in the server
# mod_tab_dept_server("tab_dept_1")
