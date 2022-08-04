library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
options(bitmapType='cairo') ## solves "unable to open connection to X11 display" issue


## Initialize variables
service_date <- parse_date_time('2017-09', "ym")
core_date <- parse_date_time('2020-08', "ym")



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
