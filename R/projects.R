library(shiny)
library(shinydashboard)
library(ggplot2)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)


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

RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
# date <- core_date

projectlist <- project %>%
  select(project_name, project_code) %>%
  arrange(project_name) %>%
  collect() %>%
  deframe()


## UI logic ------------------
projectUI <- function(id, label = "Utilization", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    
    ## Total utilization --------
    fluidRow(
      box(title = "Project selection", 
          solidHEader = TRUE, collapsible = TRUE,
          background = "light-blue",
          selectInput(ns("project"), "Project",
                      choices = projectlist,
                      selected = RSC), 
          width=3),
      box(title = "Total utilization", status = "primary",
          solidHeader = TRUE, collapsible = TRUE,
          plotlyOutput(ns("util")), width=9)
    )
  )
}

## Server logic -------------
projectServer <- function(id, date,...){
  moduleServer(
    id,
    
    function(input, output, session) {
      
      ## Total utilization ---------------
      ### Total utilization query
      utilization <- reactive({
        hpclog %>%
        filter(start_datetm >= to_date(date, 'yyyy-MM')) %>%
        mutate(
          rundate = date_trunc('month', start_datetm)
        ) %>%
        select(event_jobid, queue, ncpus, duration_min, units, rundate, project_code) %>%
        inner_join(project, by="project_code") %>%
        filter(project_code == !!input$project) %>%
        group_by(rundate, queue) %>%
        summarize(cpu_hours = (sum(ncpus * duration_min / 60)), 
                  Utilization = sum(units),
                  .groups = 'keep') %>%
        # show_query()
        collect() %>%
        mutate(rundate = as.Date(rundate))
      })
      
      ### plot overall utilization
      output$util <- renderPlotly({
        
        p<- ggplot(utilization()) +
          geom_bar(aes(x=rundate, y=Utilization, fill=queue), stat='identity') 
        
        ggplotly(p)
        
      })
      
      
    }
  )
  
}
