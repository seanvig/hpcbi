#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  mod_utilization_server('util', date=service_date)
  
  mod_projects_server('proj', date=core_date)
  
  mod_tab_user_server('user', date=core_date)
  
  mod_etm_server('etm')
}

