library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
options(bitmapType='cairo') ## solves "unable to open connection to X11 display" issue

#' These files are auto-sourced by the package
# source("utilization.R")
# source("projects.R")
# source("util.R")
# source("moduleUtil.R")
# source("dbconnection.R")

hpcbi <- function(...) {
  # UI --------------------------------
  
  ## Sidebar layout 
  sidebar <- dashboardSidebar(
    sidebarMenu(
      menuItem("Utilization", tabName='util', icon = icon("dashboard")),
      menuItem("Project", tabName='proj', icon=icon("file"))
    )
  )
  
  ## Body layout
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
              utilizationUI('util', date=service_date)
      ),
      # Project tab content
      tabItem(tabName='proj',
              projectUI('proj', date=core_date)
      )
    )
  )
  
  
  ## UI object
  ui <- dashboardPage(
    
    dashboardHeader(title = "HPC Utilization"),
    sidebar,
    body
  )
  
  # Server -----------------------
  server <- function(input, output) {
    utilizationServer('util', date=service_date)
    
    projectServer('proj', date=core_date)
  }
  
  
  
  # App -------------------------
  shinyApp(ui, server)
}
