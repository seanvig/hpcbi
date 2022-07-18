library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
options(bitmapType='cairo') ## solves "unable to open connection to X11 disply" issue


## Initialize variables
service_date <- parse_date_time('2017-09', "ym")


# UI --------------------------------

## Sidebar layout 
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Utilization", tabName='util', icon = icon("dashboard"))
  )
)

## Body layout
body <- dashboardBody(
  tabItems(
    # Utilization tab content
    tabItem(tabName='util',
            utilizationUI('util', date=service_date)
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
}



# App -------------------------
shinyApp(ui, server)