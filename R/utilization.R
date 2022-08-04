library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)

# source("R/dbconnection.R")
# source("R/util.R")

## UI logic ------------------

utilizationUI <- function(id, label = "Utilization", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    
    ## Total utilization --------
    fluidRow(
      box(title = "Total utilization", status = "primary",
          solidHeader = TRUE, collapsible = TRUE,
          plotlyOutput(ns("util")), width=9),
      box(title = "Date selection", 
          solidHEader = TRUE, collapsible = TRUE,
          background = "light-blue",
          dateRangeInput(ns("dates"), "Date range:",
                         min = date,
                         start = today() - months(1),
                         format = "yyyy-mm-dd"), width=3)
    ),
    
    ## Info cards -----------
    fluidRow(
      valueBoxOutput(ns("activeUsers"), width = 2),
      infoBox(getTotalUsers(), 
              title = "Total Users", 
              icon=icon("user"), 
              color="green", width =2),
      
      valueBoxOutput(ns("activeProjects"), width = 2),
      infoBox(getTotalProjects(), 
              title = "Total Projects", 
              icon=icon("file"), 
              color="light-blue", width=2),
      
      valueBoxOutput(ns("activeDepts"), width = 2),
      infoBox(getTotalDepts(), 
              title = "Total Departments", 
              icon=icon("building"), 
              color="purple", width=2)
    ),
    
    ## Top plots -----------
    fluidRow(
      box(title = "Top Users",
          background = "green",
          topChartOutput(ns('users')),
          width = 4),
      box(title = "Top Projects",
          background = "light-blue",
          topChartOutput(ns('projects')),
          width = 4),
      box(title = "Top Departments",
          background = "purple",
          topChartOutput(ns('depts')),
          width = 4)
    )
  )
}


## Server logic -------------
utilizationServer <- function(id, date,...) {
  moduleServer(
    id,
    
    function(input, output, session) {
      
      ## Total utilization ---------------
      utilization <- getUtilization(date=date, groups='tier')
      ### plot overall utilization
      output$util <- renderPlotly({
        dates <- data.frame(
          date=c("2018-10", "2020-03", "2020-04", "2020-07", "2021-05", "2022-05"),
          event=c("CIDR", "COVID", "Showback", "Chargeback", "T2 Rate increase", "2022 DT")
        )
        
        
        p<- ggplot(utilization) +
          geom_bar(aes(x=rundate, y=Utilization, fill=tier), stat='identity') +
          geom_vline(data=dates, aes(xintercept=as.numeric(ym(date))), linetype="dotted") +
          geom_text(data=dates, aes(x=ym(date), y= c(2.75e7, 2.75e7, 2.25e7, 2.5e7,2.75e7,2.75e7), label=event))

        ggplotly(p)
        
      })
      
      
      ## Top Users ---------------
      ### Query to pull top users
      userUtil <- reactive({
        getUserUtilization(start = input$dates[1], end=input$dates[2])
      })
      
      ### Total users value box
      output$activeUsers <- renderValueBox({
        valueBox(subtitle = "Active Users", countRecords(userUtil()), icon=icon("user"), color="green", width = NULL)
      })
      
      ### plot top users
      topChartServer('users', df=userUtil, cols=reactive(c("User", "Utilization", "user_email", "user_name")),
                     line.color = "#7CAE00", point.color = "#00BE67",
                     tooltip = c("label", "label2", "Utilization"))
      
      ## Top Projects -----------------
      ### Query to pull top projects
      projUtil <- reactive({
        getProjectUtilization(start=input$dates[1], end=input$dates[2])
      })
      
      ### Total projects value box
      output$activeProjects <- renderValueBox({
        valueBox(subtitle = "Active Projects", countRecords(projUtil()), icon=icon("file"), color="light-blue", width = NULL)
      })
      
      ### plot top projects
      topChartServer('projects', df=projUtil, cols=reactive(c("Project", "Utilization", "Project", "PI")),
                     line.color = "#00BFC4", point.color = "#00A9FF",
                     tooltip = c("label", "label2", "Utilization"))

      
      
      ## Top Departments -----------
      ### Query to pull top departments
      deptUtil <- reactive({
        getDeptUtilization(start=input$dates[1], end=input$dates[2]) 
      })
      
      ### Total departments value box
      output$activeDepts <- renderValueBox({
        valueBox(subtitle = "Active Depts", countRecords(deptUtil()), icon=icon("building"), color="purple", width = NULL)
      })
      
      ### plot top departments
      topChartServer('depts', df=deptUtil, cols=reactive(c("Department", "Utilization", "Department")),
                     line.color = "#FF61CC", point.color = "#C77CFF", 
                     tooltip = c("label", "Utilization"))
      
    }
  )
  
}
