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
      menuItem("Usage", tabName='util', icon = icon("dashboard")),
      menuItem("User", tabName='user', icon=icon("user")),      
      menuItem("Project", tabName='proj', icon=icon("file")),
      menuItem("Investigator", tabName='pi', icon=icon("flask")),
      menuItem("LAN", tabName='lan', icon=icon("sack-dollar")),
      menuItem("Department", tabName='dept', icon=icon("building")),
      menuItem("Queue", tabName='queue', icon=icon("laptop")),
      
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
      # Usage screen content
      tabItem(tabName='util',
              mod_screen_usage_ui('util', date=service_date)
      ),
      
      # Project screen content
      tabItem(tabName='proj',
              mod_screen_template_ui('proj', screenname = "Project", date=service_date)
      ),
      
      # User screen content
      tabItem(tabName='user',
              mod_screen_template_ui('user', screenname = "User", date=service_date)
      ),
      
      # Investigator screen content
      tabItem(tabName='pi',
              mod_screen_template_ui('pi', screenname = "Investigator", date=service_date)
      ),
      
      # Investigator screen content
      tabItem(tabName='lan',
              mod_screen_template_ui('lan', screenname = "LAN", date=service_date)
      ),
      # Department screen content
      tabItem(tabName='dept',
              mod_screen_template_ui('dept', screenname = "Department", date=service_date)
      ),
      # Queue screen content
      tabItem(tabName='queue',
              mod_screen_template_ui('queue', screenname = "Queue", date=service_date)
      )
    )
  )
  
  tagList(
    # Leave this function for adding external resources
    golem_add_external_resources(),
    # Your application UI logic
    dashboardPage(
      dashboardHeader(title = "HPC Usage"),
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
