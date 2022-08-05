library(shiny)
library(shinydashboard)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)
library(shinycssloaders)


#' These files are auto-sourced by the package
#' source("R/util.R")
#' source("R/moduleUtil.R")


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
                               choices = c("tier", "queue"),
                               selected = "tier"),
                   
                   checkboxInput(ns("milestones"), 
                                 label = "Show Milestones", 
                                 value = TRUE)
               )
             ),

             fluidRow(

               box(title = 'Top Chart Controls',
                   solidHEader = TRUE, collapsible = TRUE,
                   width = NULL,
                   background = 'green',
                   dateRangeInput(ns("dates"), "Date range:",
                                  min = date,
                                  start = today() - months(1),
                                  format = "yyyy-mm-dd")
                   )
             )
             
             
      ),
      column(width=9,
             box(title = 'Total utilization', 
                 status = 'primary',
                 solidHeader = TRUE, collapsible = TRUE,
                 width = NULL,
                 withSpinner(utilChartOutput(ns("util")))
                 )
             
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
      
      ## Total utilization ---------------
      utilization <- reactive({
        getUtilization(date = date, groups = input$group)
      })
      
      ### plot overall utilization
      utilChartServer('util', data = utilization, group = reactive(input$group), showMilestones = reactive(input$milestones))
      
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
