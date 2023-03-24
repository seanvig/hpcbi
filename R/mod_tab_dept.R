#' tab_dept UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_tab_dept_ui <- function(id, label = "Department", date){
  ns <- NS(id)
  
  fluidPage(
    ## Total utilization --------
    fluidRow(
      column(width = 3,
             fluidRow(   
               box(title = "Department selection", 
                   solidHeader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   selectInput(ns("dept"), "Department",
                               choices = getDeptList(),
                               selected = 'Research Scientific Computing'),
                   selectInput(ns("group"), "Group",
                               choices = c(Queue="queue", Tier="tier", User="user_name", Project = "project_name"),
                               selected = "project_name"),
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
    )
  )
}
    
#' tab_dept Server Functions
#'
#' @noRd 
mod_tab_dept_server <- function(id, date, ...){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Total utilization ---------------
    ### Total utilization query
    deptProjCodes <- reactive({
      getDeptProjects(input$dept) %>% 
        select(project_code) %>% 
        pull()
    })
    
    utilization <- reactive({
      getUtilization(start = date, projectcode = deptProjCodes(), groups = input$group)
    })
    
    mod_plot_utilChart_server('util', df = utilization, group = reactive(input$group))
    
 
  })
}
    
## To be copied in the UI
# mod_tab_dept_ui("tab_dept_1")
    
## To be copied in the server
# mod_tab_dept_server("tab_dept_1")
