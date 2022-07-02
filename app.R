library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
options(bitmapType='cairo') ## solves "unable to open connection to X11 disply" issue

# DB connection ---------------------

## Set up connection
pgdrv <- dbDriver(drvName = "PostgreSQL")

db <- DBI::dbConnect(
  pgdrv,
  dbname="p_hpc_registration",
  host="ppldss01",
  user="svc_rsc_hpc_log",
  password = system("cat /depot/apps/.svc/.ro", intern=TRUE)
)

## connect to hpc log
hpclog <- tbl(db, "hpc_log")
project <- tbl(db, "project")
users <- tbl(db, "users")
project_lan <- tbl(db, "project_lan")
lan <- tbl(db, "lan")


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