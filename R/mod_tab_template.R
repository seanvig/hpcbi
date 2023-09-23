#' tab_template UI Function
#'
#' @description A shiny Module that contains logic and layout for a subject 
#'      tab.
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
mod_tab_template_ui <- function(id, tabname, date){
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      column(
        width = 3,
        fluidRow(
          ## Input selector interface ----
          box(
            title = paste0(tabname, " selection"), 
            solidHeader = TRUE, collapsible = TRUE,
            background = "light-blue",
            mod_sub_selector_inputSelection(ns("selector"), tabname = tabname),
            mod_sub_selector_inputDates(ns("selector"), min=date, start=today()%m-% months(6)),
            width = 12
          )
        ),
        ## Info box
        fluidRow(
          box(
            title = paste0(tabname, " info"),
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
                withSpinner(mod_plot_topChart_output(ns('top'))),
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
            title = "Project Users",
            box(
              title = "User Information",
              solidHeader = TRUE,
              collapsible = TRUE, collapsed = FALSE,
              status = "success",
              checkboxInput(ns("activeusers"), 
                            label = paste('Show active users only'), 
                            value = FALSE),
              withSpinner(DT::DTOutput(ns("user"))),
              width = NULL
            )
          ),
          ## Investigator table ----
          tabPanel(
            title = "Project Investigators",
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
mod_tab_template_server <- function(id, tabname){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector', tabname=tabname)
    
    projectrecords <- reactive({
      if(tabname=="User"){
        projectcode <- userFilter(start=selector$dates()[1],
                                  end=selector$dates()[2], 
                                  usercode = selector$usercode()
        ) %>% 
          select(project_code) %>% 
          pull()
      } else {
        projectcode <- selector$projectcode()
      }
      
      data <- projectFilter(start = selector$dates()[1], 
                            end = selector$dates()[2], 
                            projectcode = projectcode,
                            picode = selector$picode(), 
                            lancode = selector$lancode(),
                            departmentcode = selector$departmentcode(),
                            queuename = selector$queuename()
      ) %>% collect()
    })
    
    userrecords <- reactive({
      data <- userFilter(start = selector$dates()[1],
                         end = selector$dates()[2],
                         projectcode = projectrecords()$project_code,
      ) %>% collect()
    })
    
    
    ## Query logs --------------
    # logs <- reactive({
    #   annotateLogs(start = selector$dates()[1],
    #                end = selector$dates()[2],
    #                interval = selector$interval(),
    #                projectcode = projectrecords()$project_code,
    #                usercode = selector$usercode(),
    #                queuename = selector$queuename()
    #   ) %>% 
    #     collect()
    # })
    
    ## Info Box ------------
    output$info <- renderUI ({
      parseInfo(tabname = tabname, 
                usercode = selector$usercode(), 
                projectcode=selector$projectcode(),
                picode=selector$picode(),
                lancode=selector$lancode()
      )
    })
    
    ## Total usage ---------------
    ### Usage chart ----
    usage <- reactive({
      getUsage(start = selector$dates()[1],
               end = selector$dates()[2],
               interval = selector$interval(),
               projectcode = projectrecords()$project_code,
               usercode = selector$usercode(),
               queuename = selector$queuename(), 
               groups = selector$group())
    })
    
    mod_plot_utilChart_server('util', 
                              df = usage,
                              groups = selector$group
    )
    
    ### Top chart ----
    mod_plot_topChart_server('top',
                             df=reactive(
                               summarizeUsage(
                                 start = selector$dates()[1],
                                 end = selector$dates()[2],
                                 interval = selector$interval(),
                                 projectcode = projectrecords()$project_code,
                                 usercode = selector$usercode(),
                                 queuename = selector$queuename(), 
                                 groups=selector$group()
                               )
                             ),
                             groups=selector$group
    )
    
    ## Job statistics ----------------------
    mod_sub_job_server('jobs', dates=selector$dates, 
                       projectcode=reactive(projectrecords()$project_code), 
                       usercode=selector$usercode,
                       queuename=selector$queuename
    )
    
    ## Projects/LANs table --------------
    output$lan <- DT::renderDT({
      # Users userFilter(selector$usercode) to get projectcodes
      # Project: selector$projectcode
      # Investigator, LAN, Dept, Queue: projectFilter() to get projectcodes
      
      
      DT::datatable(
        getProjectLanInfo(
          projectcode = projectrecords()$project_code,
          lancode = projectrecords()$lan_code
        ),
        options = list(
          autoWidth = TRUE,
          scrollX = TRUE
        )
      )
    })
    
    ## Users table -----------------
    #Users logs()$jobcode
    #Project userFilter(project)
    
    
    output$user <- DT::renderDT({
      if(input$activeusers){
        
        usercode <- getJobLogs(
          start = selector$dates()[1], 
          end = selector$dates()[2], 
          usercode = selector$usercode(), 
          projectcode = selector$projectcode(), 
          queuename=selector$queuename()
        ) %>% 
          distinct(user_name) %>% 
          left_join(users, by = c("user_name" = "username")) %>% 
          pull(user_code)
      } 
      else {
        usercode <- userrecords()$user_code
      }
      
      DT::datatable(
        getUserInfo(usercode = usercode),
        options = list(
          autoWidth = TRUE,
          scrollX = TRUE
        )
      )
    })
    
    ## Investigators table-----------------
    output$pi <- DT::renderDT({
      DT::datatable(
        getUserInfo(usercode = projectrecords()$pi_code), 
        options = list(
          autoWidth = TRUE,
          scrollX = TRUE
        )
      )
    },
    server = FALSE
    )
  })
}

#' Test app to ensure components work properly
#' 
#' @noRd
mod_tab_template_app <- function(tabname="User", date=service_date){
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_template_ui('test', tabname=tabname, date = date)
    )
  )
  
  server <- function(input, output, session){
    mod_tab_template_server('test', tabname=tabname)
  }
  
  shinyApp(ui, server)
}


## To be copied in the UI
# mod_tab_queue_ui("tab_queue_1")

## To be copied in the server
# mod_tab_queue_server("tab_queue_1")
