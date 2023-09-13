#' tab_lan UI Function
#'
#' @description A shiny Module that contains logic and layout for the 
#'     queue tab.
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
mod_tab_queue_ui <- function(id, label = "Queue", date){
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      ## Input selector interface ----
      column(
        width = 3,
        fluidRow(   
          box(
            title = "Queue selection", 
            solidHeader = TRUE, collapsible = TRUE,
            background = "light-blue",
            mod_sub_selector_inputSelection(ns("selector"), selectionName = "Queue"),
            mod_sub_selector_inputDates(ns("selector"), min=date, start=today()%m-% months(6)),
            width = 12
          )
        ),
      ),  
      
      column(
        width = 9,
        tabBox(
          width = NULL,
          ## Usage panel -----
          tabPanel(
            title = 'Total Usage',
            fluidRow(
              width = NULL,
              ### Usage chart ----
              box(
                title = 'Total usage', 
                status = 'primary',
                solidHeader = TRUE, collapsible = FALSE,
                width = 12,
                mod_sub_selector_inputGroups(ns("selector"), width='25%'),
                mod_sub_selector_inputInterval(ns("selector"), width='25%'),
                withSpinner(mod_plot_utilChart_output(ns("util")))
              ),
            ),
            ### Top chart ----
            fluidRow(
              width = NULL,
              box(
                title = "Top Users",
                status = 'success',
                solidHeader = TRUE, collapsible = FALSE,
                width = 12,
                withSpinner(mod_plot_topChart_output(ns('users'))),
              ),
            )
          ),
          ## Job stats ---
          tabPanel(
            title = "Job Stats",
            mod_sub_job_ui(ns('jobs'))
          ),
          ## Project/LAN table ----
          tabPanel(
            title = "Projects/LANS",
            box(
              title = "Project/LAN Information",
              solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              status = 'primary',
              withSpinner(DT::DTOutput(ns("lan"))),
              width = NULL
            )
          ),
          ## Users table ----
          tabPanel(
            title = "Users",
            box(
              title = "User Information",
              solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              status = "success",
              withSpinner(DT::DTOutput(ns("user"))),
              width = NULL
            )
          ),
          ## Investigator table ----
          tabPanel(
            title = "Investigators",
            box(
              title = "Investigator Information",
              solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              status = "success",
              withSpinner(DT::DTOutput(ns("pi"))),
              width = NULL
            )
          )
        )
      )
    )
  )
}
    
#' tab_queue Server Functions
#'
#' @noRd 
mod_tab_queue_server <- function(id){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
 
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector')
    
    projectrecords <- reactive({
      data <- projectFilter(start = selector$dates()[1], 
                            end = selector$dates()[2], 
                            queuename = selector$selection()
      )
    })

    userrecords <- reactive({
      data <- userFilter(start = selector$dates()[1],
                         end = selector$dates()[2],
                         projectcode = projectrecords()$project_code
      )
    })
    
    ## Total usage ---------------
    ### Usage chart ----
    mod_plot_utilChart_server('util', 
                              start = reactive(selector$dates()[1]), 
                              end=reactive(selector$dates()[2]),
                              queuename=selector$selection, 
                              groups=selector$group, 
                              interval=reactive(selector$interval())
    )
    
    ### Top chart ----
    mod_plot_topChart_server('users', 
                             start = reactive(selector$dates()[1]), 
                             end=reactive(selector$dates()[2]),
                             queuename=selector$selection, 
                             groups=selector$group
    )
    
    ## Job statistics ----------------------
    mod_sub_job_server('jobs', dates=selector$dates, queue=selector$selection)
    
    ## Projects/LANs table --------------
    output$lan <- DT::renderDT({
      DT::datatable(
        getProjectLanInfo(projectcode = projectrecords()$project_code), 
        options = list(
          autoWidth = TRUE,
          scrollX = TRUE
        )
      )
    })
    
    ## Users table -----------------
    output$user <- DT::renderDT({
      DT::datatable(
        getUserInfo(usercode = userrecords()$user_code), 
        options = list(
          autoWidth = TRUE,
          scrollX = TRUE
        )
      )
    })
    
    ## Investigators table-----------------
    output$pi <- DT::renderDT({
      DT::datatable(
        getUserInfo(
          usercode = projectrecords()$pi_code), 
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
mod_tab_queue_app <- function(date=service_date){
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_queue_ui('test', date = date)
    )
  )
  
  server <- function(input, output, session){
    mod_tab_queue_server('test')
  }
  
  shinyApp(ui, server)
}

    
## To be copied in the UI
# mod_tab_queue_ui("tab_queue_1")
    
## To be copied in the server
# mod_tab_queue_server("tab_queue_1")
