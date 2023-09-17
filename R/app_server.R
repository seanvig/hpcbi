#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  mod_tab_usage_server('util', date=service_date)
  
  mod_tab_template_server('user', tabname="User")

  mod_tab_template_server('proj', tabname="Project")

  mod_tab_template_server('pi', tabname="Investigator")
  
  mod_tab_template_server('lan', tabname="LAN")
  
  mod_tab_template_server('dept', tabname="Department")
  
  mod_tab_template_server('queue', tabname="Queue")
}

