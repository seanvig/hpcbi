library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)
library(DT)


# source("R/dbconnection.R")
# source("R/util.R")

## Initial variables/queries ------------------

RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
# date <- core_date

projectlist <- getProjectList()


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
                   selectInput(ns("group"), "Group",
                               choices = c("queue", "user_name", "tier"),
                               selected = "queue"),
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
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          background = 'blue',
          dataTableOutput(ns("lan")),
          width = 12)
    ),
    
    fluidRow(
      box(title = "User Information",
          solidHeader = TRUE, 
          collapsible = TRUE, collapsed = TRUE,
          background = 'green',
          dataTableOutput(ns("user")),
          width = 12)
    ),

    fluidRow(
      box(title = "Date selection", 
          solidHEader = TRUE, collapsible = TRUE,
          background = "light-blue",
          dateRangeInput(ns("dates"), "Date range:",
                         min = date,
                         start = today() - months(1),
                         format = "yyyy-mm-dd"), width=3),
      
      box(title = "Top Users",
          background = "green",
          topChartOutput(ns('users')),
          width = 4),
      
      box(title = "Top Queues and Charges",
          background = "blue",
          topChartOutput(ns('queues')),
          width = 4)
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
        getUtilization(date = date, projectcode = input$project, groups = input$group)
      })
      
      ### plot overall utilization
      output$util <- renderPlotly({
        if(is.null(utilization())){
          validate("No usage during specified period")
        }
        
        
        p<- ggplot(utilization()) +
          geom_bar(aes(x=rundate, y=Utilization, fill=.data[[input$group]]), stat='identity') +
          scale_x_date(date_labels = "%b %Y")
          
        
        ggplotly(p)
        
      })
      
      
      
      ## Project information ------------
      projectInfo <- reactive({
        getProjectInfo(projectcode=input$project)
      })
        
      output$info <- renderUI ({
        str1 <- paste0("<h4>Project Name:</h4> ",projectInfo()$project_name)
        str2 <- paste0("<h4>Project Code:</h4> ",projectInfo()$project_code)
        
        HTML(paste(str1, str2, sep='<br/>'))
        
      })
      
      ## Project Lan ----------------

      output$lan <- renderDataTable({
        getLanInfo(projectcode=input$project)
      })
      
      ## Project Users -----------------
      
      projectUser <- reactive({
        getProjectUsers(projectcode = input$project)
      })
      
      output$user <- renderDataTable({
        projectUser()
      })
      
      ## Top Users ---------------
      userUtil <- reactive({
        getUserUtilization(start = input$dates[1], end=input$dates[2], 
                           projectcode=input$project
                           )
      })
      

      topChartServer('users', df=userUtil, cols=reactive(c("User", "Utilization", "user_email", "user_name", "Cost")),
                     line.color = "#7CAE00", point.color = "#00BE67",
                     tooltip = c("label", "label2", "label3", "Utilization"))

      
      
      ## Top Queues and Charges ---------------
      
      queueUtil <- reactive({
        getQueueUtilization(start=input$dates[1], end=input$dates[2], projectcode = input$project)
      })
      
      topChartServer('queues', df=queueUtil, cols=reactive(c("Queue", "Utilization", "Cost")),
                     line.color = "#00BFC4", point.color = "#00A9FF",
                     tooltip = c("label", "Utilization"))
    }
  )
  
}
