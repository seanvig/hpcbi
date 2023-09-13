#' sub_selector UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param selectionName Value, such as 'User', 'Project', that defines the values for the dropdown selector
#' @param min,start Date values that define the Date selection input selector
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @importFrom zeallot "%<-%"
#' 
mod_sub_selector_inputDates <- function(id, min, start){
  stopifnot(!is.reactive(min))
  stopifnot(!is.reactive(start))
  
  
  ns <- NS(id)
  tagList(
    dateRangeInput(ns("dates"), "Date range:",
                   min = min,
                   start = start,
                   format = "yyyy-mm-dd"),
    actionButton(ns('month'), 'Last month' ),
    actionButton(ns('year'), 'Last year' ),
    actionButton(ns('coredates'), "Core dates"),
    actionButton(ns('alldates'), "All dates")
  )
}

mod_sub_selector_inputGroups <- function(id, ...){

  ns <- NS(id)
  tagList(
    selectInput(ns("group"), "Group",
                choices = c(User="User",
                            Project = "Project",
                            Department = "Department",
                            PI = "PI",
                            Queue = "Queue",
                            Tier = "Tier",
                            None = "none"),
                selected = 'Project',
                ...
    ),
  )
}

mod_sub_selector_inputSelection <- function(id, selectionName,...){
  stopifnot(!is.reactive(selectionName))
  
  c(selectionChoices, selectionDefault) %<-% selectChoices(selectionName)[1:2]
  
  ns <- NS(id)
  tagList(
    selectInput(ns("selection"), selectionName,
                choices = selectionChoices,
                selected = selectionDefault
    )
  )
}

mod_sub_selector_inputInterval <- function(id, ...){
  ns <- NS(id)
  tagList(
    selectInput(ns("interval"), "Interval",
                choices = c("Week", "Month", "Year"),
                selected = "Month"
    )
  )
}


  
    
#' sub_selector Server Functions
#'
#'@return list with following components
#' \describe{
#'   \item{selection}{reactive character string indicating input selection}
#'   \item{group}{reactive character string indicating grouping variable selection}
#'   \item{dates}{reactive datelist indicating the start and end date selection}
#'   }
#' @noRd 
mod_sub_selector_server <- function(id){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    observeEvent(
      input$month, {
        updateDateRangeInput(session, "dates", start = today()-30, end=today())
    })
    
    observeEvent(
      input$year, {
        updateDateRangeInput(session, "dates", start = today()-365, end=today())
      })
    
    observeEvent(
      input$coredates, {
        updateDateRangeInput(session, "dates", start = core_date, end=today())
      })
    
    observeEvent(
      input$alldates, {
        updateDateRangeInput(session, "dates", start = service_date, end=today())
      })
    
    list(
      selection = reactive(input$selection),
      group = reactive(input$group),
      dates = reactive(input$dates),
      interval = reactive(input$interval)
    )
  })
}

#' Test app to ensure components work properly
#' 
#' @noRd
mod_sub_selector_app <- function(){
  ui <- fluidPage(
    mod_sub_selector_inputSelection('test', 'User'),
    mod_sub_selector_inputDates('test', min=service_date, start = core_date),
    mod_sub_selector_inputGroups('test', 'User'),
    mod_sub_selector_inputInterval('test'),
    verbatimTextOutput("user"),
    verbatimTextOutput("group"),
    verbatimTextOutput("dates"),
    verbatimTextOutput("interval")
  )
  
  server <- function(input, output, session) {
   selector <- mod_sub_selector_server('test')
   output$user <- renderPrint(selector$selection())
   output$group <- renderPrint(selector$group())
   output$dates <- renderPrint(selector$dates())
   output$interval <- renderPrint(selector$interval())
  }
  
  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_sub_selector_input("sub_selector_1")
    
## To be copied in the server
# mod_sub_selector_server("sub_selector_1")
