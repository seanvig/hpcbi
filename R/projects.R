library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)
library(DT)


## DB connection ---------------------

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
project_user <- tbl(db, "project_user")
lan <- tbl(db, "lan")

## Initial variables/queries ------------------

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
      column(3,
             fluidRow(   
               box(title = "Project selection", 
                   solidHEader = TRUE, collapsible = TRUE,
                   background = "light-blue",
                   selectInput(ns("project"), "Project",
                               choices = projectlist,
                               selected = RSC),
                   width = 12
                   )
             ),
             fluidRow(
               box(
                 title = "Project info",
                 solidHeader = TRUE, collapsible = TRUE,
                 background = "purple",
                 htmlOutput(ns("info")),
                 width = 12
               )
               
             )
      ),
      
      box(title = "Total utilization", status = "primary",
          solidHeader = TRUE, collapsible = TRUE,
          plotlyOutput(ns("util")), width=9)
    ),
    
    fluidRow(
      box(title = "LAN Information",
          solidHeader = TRUE, collapsible = TRUE,
          background = 'green',
          dataTableOutput(ns("lan")),
          width = 12)
    ),
    
    fluidRow(
      box(title = "User Information",
          solidHeader = TRUE, collapsible = TRUE,
          background = 'blue',
          dataTableOutput(ns("user")),
          width = 12)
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
      
      
      
      ## Project information ------------
      projectInfo <- reactive({
        project %>%
          filter(project_code==!!input$project) %>%
          collect()
      })
        
      output$info <- renderUI ({
        str1 <- paste0("<h4>Project Name:</h4> ",projectInfo()$project_name)
        str2 <- paste0("<h4>Project Code:</h4> ",projectInfo()$project_code)
        
        HTML(paste(str1, str2, sep='<br/>'))
        
      })
      
      ## Project Lan ----------------

      output$lan <- renderDataTable({
        dt <- project_lan %>%
          # filter(project_code==!!input$project) %>%
          filter(project_code==!!RSC) %>%
          inner_join(lan, by = "lan_code") %>%
          select(lan, accounting_unit, pi_email_or_group_id, owner_email,
                 expiration_date, effective_start_date, effective_end_date) %>%
          # show_query()
          collect()

      })
      
      ## Project Users -----------------
      
      projectUser <- reactive({
        # projectUser <- project_user %>%
        #   # filter(project_code==!!input$project) %>%
        #   filter(project_code==!!RSC) %>%
        #   inner_join(users, by = "user_code") %>%
        #   select(username, user_email, department, job_title) %>%
        #   # show_query()
        #   collect()
        
        query <- ""
        query <- paste(query, "SELECT")
        query <- paste(query, " u.username, u.user_email, u.department, u.job_title")
        query <- paste(query, "FROM")
        query <- paste(query, " users AS u")
        query <- paste(query, "INNER JOIN")
        query <- paste(query, "(")
        query <- paste(query, " SELECT *")
        query <- paste(query, " FROM")
        query <- paste(query, "  project_user")
        query <- paste0(query, " WHERE project_code = '", RSC,"'")
        # query <- paste(query, "  project_code = ", RSC)
        query <- paste(query, ") AS pu")
        query <- paste(query, "ON u.user_code = pu.user_code")
        query
        
        projectUser <- dbGetQuery(db, query)
        projectUser
        return(projectUser)
        
        
        
        
        
        
        
      })
      
      output$user <- renderDataTable({
        projectUser()
      })
    }
  )
  
}
