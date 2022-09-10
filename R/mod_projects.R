#' projects UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_projects_ui <- function(id){
  ns <- NS(id)
  tagList(
 
  )
}
    
#' projects Server Functions
#'
#' @noRd 
mod_projects_server <- function(id){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
 
  })
}
    
## To be copied in the UI
# mod_projects_ui("projects_1")
    
## To be copied in the server
# mod_projects_server("projects_1")
