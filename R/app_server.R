#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  mod_tab_utilization_server('util', date=service_date)
  
  mod_tab_projects_server('proj', date=core_date)
  
  mod_tab_user_server('user', date=core_date)
  
  mod_tab_pi_server('pi', date=core_date)
  
  mod_tab_dept_server('dept', date=core_date)
  
  mod_tab_etm_server('etm')
  
  mod_tab_job_server('jobs')
  
}

