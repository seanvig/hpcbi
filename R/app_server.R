#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  mod_screen_usage_server('util', date=service_date)
  
  mod_screen_template_server('user', screenname="User")

  mod_screen_template_server('proj', screenname="Project")

  mod_screen_template_server('pi', screenname="Investigator")
  
  mod_screen_template_server('lan', screenname="LAN")
  
  mod_screen_template_server('dept', screenname="Department")
  
  mod_screen_template_server('queue', screenname="Queue")
}

