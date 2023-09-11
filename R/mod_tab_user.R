#' tab_user UI Function
#'
#' @description A shiny Module  that contains logic and layout for the 
#'     users tab.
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
#' 
#'  
mod_tab_user_ui <- function(id, label="User", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      column(
        width = 3,
        fluidRow(   
          box(
            title = "User selection", 
            solidHeader = TRUE, collapsible = TRUE,
            background = "light-blue",
            mod_sub_selector_inputSelection(ns("selector"), selectionName = "User"),
            mod_sub_selector_inputDates(ns("selector"), min=date, start=today() %m-% months(6)),
            width = 12
          )
        ),
        
        fluidRow(
          box(
            title = "User info",
            solidHeader = TRUE, collapsible = TRUE,
            background = "purple",
            withSpinner(htmlOutput(ns("info"))),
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
              mod_sub_selector_inputGroups(ns("selector"), selectionName="User", width='25%'),
              withSpinner(mod_plot_utilChart_output(ns("util")))
            ),
            
            fluidRow(
              width = NULL,
              box(title = "Top Projects",
                  background = "green",
                  withSpinner(mod_plot_topChart_output(ns('projects'))),
                  width = 6
              ),
              
              box(
                title = "Top Queues and Charges",
                background = "blue",
                withSpinner(mod_plot_topChart_output(ns('queues'))),
                width = 6
              )
            )
          ),
          
          tabPanel(
            title = "Job Stats",
            mod_sub_job_ui(ns('jobs'))
          ),
          
          tabPanel(
            title = "Projects/LANs",
            box(
              title = "Project/LAN Information",
              solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              status = 'primary',
              withSpinner(DT::DTOutput(ns("lan"))),
              width = NULL
            )
          )
        )
      )
    )
  )
}

#' tab_user Server Functions
#'
#' @noRd 
mod_tab_user_server <- function(id, ...){

  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector')
    
    ## User information ------------
    userInfo <- reactive({
      getUserInfo(usercode=selector$selection())
    })
    
    output$info <- renderUI ({
      str1 <- paste0("<h4>User ID:</h4> ", userInfo()$username)
      str2 <- paste0("<h4>User email:</h4> ",userInfo()$user_email)
      str3 <- paste0("<h4>Department:</h4> ",userInfo()$department)
      str4 <- paste0("<h4>Title:</h4> ",userInfo()$job_title)
      str5 <- paste0("<h4>User code:</h4> ",userInfo()$user_code)
      
      HTML(paste(str1, str2, str3, str4, str5, sep='<br/>'))
    })
    
    ## Total usage ---------------
    ### Total usage query
    usage <- reactive({
      getUsage(start = selector$dates()[1], end=selector$dates()[2], 
               usercode = selector$selection(), groups = selector$group())
    })

    mod_plot_utilChart_server('util', df = usage, group = selector$group)
    
    ### Top Projects used by User
    projUtil <- reactive({
      getProjectUsage(start = selector$dates()[1], end=selector$dates()[2],
                            usercode=selector$selection()
      )
    })
    
    mod_plot_topChart_server('projects', df=projUtil, cols=reactive(c("Project", "Usage")),
                             line.color = "#7CAE00", point.color = "#00BE67",
                             tooltip = c("Project", "Usage"))
    
    ### Top Queues and Charges used by User
    queueUtil <- reactive({
      getQueueUsage(start=selector$dates()[1], end=selector$dates()[2], usercode = selector$selection())
    })
    
    mod_plot_topChart_server('queues', df=queueUtil, cols=reactive(c("Queue", "Usage", "Cost")),
                             line.color = "#00BFC4", point.color = "#00A9FF",
                             tooltip = c("label", "Usage"))
    
    ## Job statistics ----------------------
    mod_sub_job_server('jobs', user=selector$selection, dates=selector$dates)

    ## Projects/LANs --------------
    ### Project & LANs associated with User
    
    output$lan <- DT::renderDT({
      userrecords <- userFilter(start = selector$dates()[1],
                                 end = selector$dates()[2],
                                 usercode = selector$selection())
      
      records <- projectFilter(start = selector$dates()[1], 
                               end=selector$dates()[2], 
                               projectcode = userrecords$project_code)
      
      DT::datatable(getProjectLanInfo(projectcode = records$project_code), 
                    options = list(
                      autoWidth = TRUE,
                      scrollX = TRUE
                    ))
    })
    
  })
}

#' Test app to ensure components work properly
#' 
#' @noRd
mod_tab_user_app <- function(date=service_date){
 ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_user_ui('test', date = date)
    )
  )

  server <- function(input, output, session){
    mod_tab_user_server('test')
  }

  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_tab_user_ui("tab_user_1")
    
## To be copied in the server
# mod_tab_user_server("tab_user_1")
