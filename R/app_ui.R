#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @import shinydashboard
#' @import fontawesome
#' @noRd
app_ui <- function(request) {
  
  ## Sidebar layout -------
  sidebar <- dashboardSidebar(
    sidebarMenu(

      menuItem("User", tabName='user', icon=icon("user")),      
      # menuItem("Jobs", tabName='jobs', icon=icon("building")),
      
      menuItem("Usage", tabName='util', icon = icon("dashboard")),

      menuItem("Project", tabName='proj', icon=icon("file")),
      menuItem("Investigator", tabName='pi', icon=icon("flask")),
      menuItem("Department", tabName='dept', icon=icon("building")),
      
      menuItem("Cost Recovery", tabName='etm', icon=icon("file-invoice-dollar", lib = "font-awesome")),
      
      tags$footer(title="Your footer here", align = "right", style = "
                  position:absolute;
                  bottom:0;
                  width:100%;
                  height:50px; /* Height of the footer */
                  color: white;
                  padding: 10px;
                  text-align: left;
                  z-index: 1000;",
                  tags$p(paste0("hpcbi version: v", packageVersion("hpcbi")))
      )
    )
  )
  
  ## Body layout -----------
  body <- dashboardBody(
    # Font options for validation messages
    tags$head(
      tags$style(HTML("
      .shiny-output-error-validation {
        color: black;
      }
    "))
    ),
    
    tabItems(
      # Utilization tab content
      tabItem(tabName='util',
              mod_tab_utilization_ui('util', date=service_date)
      ),
      # Project tab content
      tabItem(tabName='proj',
              mod_tab_projects_ui('proj', date=core_date)
      ),
      
      # User tab content
      tabItem(tabName='user',
              mod_tab_user_ui('user', date=core_date)
      ),
      
      # Investigator tab content
      tabItem(tabName='pi',
              mod_tab_pi_ui('pi', date=core_date)
      ),
      
      
      # Department tab content
      tabItem(tabName='dept',
              mod_tab_dept_ui('dept', date=core_date)
      ),
      
      # Cost recovery tab content
      tabItem(tabName='etm',
              mod_tab_etm_ui('etm')
      )
      
      # Jobs tab content
      # tabItem(tabName='jobs',
      #         mod_tab_job_ui('jobs')
      # )
    )
  )
  
  
  tagList(
    # Leave this function for adding external resources
    golem_add_external_resources(),
    # Your application UI logic
    dashboardPage(
      dashboardHeader(title = "HPC Utilization"),
      sidebar,
      body
    )
  )

}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )

  tags$head(
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "hpcbi"
    )
    # Add here other external resources
    # for example, you can add shinyalert::useShinyalert()
  )
}
