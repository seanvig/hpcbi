#' sub_selector UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param screenname Value, such as 'User', 'Project', that defines the values for the dropdown selector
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

mod_sub_selector_inputGroups <- function(id, label="Group", selected="Project", ...){

  ns <- NS(id)
  tagList(
    selectInput(ns("group"), 
                label =label,
                choices = c(User="User",
                            Project = "Project",
                            Department = "Department",
                            PI = "PI",
                            Queue = "Queue",
                            Tier = "Tier",
                            None = "none"),
                selected = selected,
                ...
    ),
  )
}

mod_sub_selector_inputSelection <- function(id, screenname,...){
  stopifnot(!is.reactive(screenname))
  
  c(selectionChoices, selectionDefault) %<-% selectChoices(screenname)[1:2]
  
  ns <- NS(id)
  tagList(
    selectInput(ns("selection"), screenname,
                choices = selectionChoices,
                selected = selectionDefault
    )
  )
}

mod_sub_selector_inputInterval <- function(id, ...){
  ns <- NS(id)
  tagList(
    selectInput(ns("interval"), "Interval",
                choices = c("Week", "Month", "Year", "Billing"),
                selected = "Billing",
                ...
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
mod_sub_selector_server <- function(id, screenname){
  moduleServer( id, function(input, output, session){
    ns <- session$ns
    
    ## Action observers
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
    
    ## Intialize return variables
    usercode=reactive(NULL)
    projectcode=reactive(NULL)
    picode=reactive(NULL)
    lancode=reactive(NULL)
    departmentcode=reactive(NULL)
    queuename=reactive(NULL)
    
    if(screenname=="User"){
      usercode = reactive(input$selection)
    }
    
    if(screenname=="Project"){
      projectcode=reactive(input$selection)
    }
    
    if(screenname=="Investigator"){
      picode=reactive(input$selection)
    }
    
    if(screenname=="LAN"){
      lancode=reactive(input$selection)
    }
    
    if(screenname=="Department"){
      departmentcode=reactive(input$selection)
    }
    
    if(screenname=="Queue"){
      queuename=reactive(input$selection)
    }
    
    return(
      list(
        usercode = usercode,
        projectcode = projectcode,
        picode = picode,
        lancode = lancode,
        departmentcode = departmentcode,
        queuename = queuename,
        group = reactive(input$group),
        dates = reactive(input$dates),
        interval = reactive(input$interval)
      )
    )
  })
}

#' Test app to ensure components work properly
#' 
#' @noRd
mod_sub_selector_app <- function(screenname='User'){
  ui <- fluidPage(
    mod_sub_selector_inputSelection('test', screenname),
    mod_sub_selector_inputDates('test', min=service_date, start = core_date),
    mod_sub_selector_inputGroups('test', selected="Queue"),
    mod_sub_selector_inputInterval('test'),
    verbatimTextOutput("usercode"),
    verbatimTextOutput("projectcode"),
    verbatimTextOutput("picode"),
    verbatimTextOutput("lancode"),
    verbatimTextOutput("departmentcode"),
    verbatimTextOutput("queuename"),
    verbatimTextOutput("group"),
    verbatimTextOutput("dates"),
    verbatimTextOutput("interval")
  )
  
  server <- function(input, output, session) {
   selector <- mod_sub_selector_server('test', screenname)
   output$usercode <- renderPrint(selector$usercode())
   output$projectcode <- renderPrint(selector$projectcode())
   output$picode <- renderPrint(selector$picode())
   output$lancode <- renderPrint(selector$lancode())
   output$departmentcode <- renderPrint(selector$departmentcode())
   output$queuename <- renderPrint(selector$queuename())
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
