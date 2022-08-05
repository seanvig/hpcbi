library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)

## UI logic ------------------

utilizationUI <- function(id, label = "Utilization", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    
    ## Total utilization --------
    fluidRow(
      column(width=3,
             fluidRow(
               box(title = "Utilization Chart Options",
                   background = 'blue', width = NULL,
                   selectInput(ns("group"), "Group",
                               choices = c("queue", "tier"),
                               selected = "tier"),
                   
                   checkboxInput(ns("MilestonesCheckbox"), 
                                 label = "Show Milestones", 
                                 value = TRUE)
               )
             ),

             fluidRow(
               dateSliderInput(ns('dates'), date = date, width = NULL, 
                               background= 'green', title = 'Top Chart Controls'),
             )
             
             
      ),
      column(width=9,
             utilChartOutput(ns('util'), title = "Total utilization", width = NULL)
      )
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
      
      ## Date slider values
      inputdates <- dateSliderServer('dates')
      
      ## Total utilization ---------------
      utilization <- reactive({
        getUtilization(date = date, groups = input$group)
      })
      
      ### plot overall utilization
      utilChartServer('util', data = utilization, group = reactive(input$group), showMilestones = reactive(input$MilestonesCheckbox))
      
      ## Top Users ---------------
      ### Query to pull top users
      userUtil <- reactive({
        getUserUtilization(start = inputdates$start(), end=inputdates$end())
        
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
        getProjectUtilization(start=inputdates$start(), end=inputdates$end())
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
        getDeptUtilization(start=inputdates$start(), end=inputdates$end()) 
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
