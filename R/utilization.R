library(shiny)
library(shinydashboard)
library(ggplot2)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)

source("R/buildingBlocks.R")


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


## Initial queries -------------
totalusers <- users %>%
  select(user_code) %>%
  summarize(n()) %>%
  pull()

totalprojects <- project %>%
  select(project_code) %>%
  summarize(n()) %>%
  pull()

totaldept <- users %>%
  select(department) %>%
  pull() %>%
  n_distinct()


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
      infoBox(totalusers, title = "Total Users", icon=icon("user"), color="green", width =2),
      
      valueBoxOutput(ns("activeProjects"), width = 2),
      infoBox(totalprojects, title = "Total Projects", icon=icon("file"), color="light-blue", width=2),
      
      valueBoxOutput(ns("activeDepts"), width = 2),
      infoBox(totaldept, title = "Total Departments", icon=icon("building"), color="purple", width=2)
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
      ### Total utilization query
      utilization <- hpclog %>%
        filter(start_datetm >= to_date(date, 'yyyy-MM')) %>%
        mutate(
          rundate = date_trunc('month', start_datetm),
          tier = case_when(
            queue == 'freeq' ~ 'Tier 1',
            queue == 'paidq' ~ 'Tier 2',
            queue == 'longq' ~ 'LongQ',
            queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
            TRUE ~ 'Tier 3'
          )
        ) %>%
        select(event_jobid, queue, ncpus, duration_min, units, rundate, tier) %>%
        group_by(rundate, tier) %>%
        summarize(cpu_hours = (sum(ncpus * duration_min / 60)), 
                  Utilization = sum(units),
                  .groups = 'keep') %>%
        collect() %>%
        mutate(rundate = as.Date(rundate))
      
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
      util_slice <- reactive({
        util_slice <- hpclog %>%
          filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
          select(user_name, units) %>%
          left_join(
            (users %>%
               select(username, user_email)
            ), by=c("user_name"="username")) %>%
          group_by(user_name, user_email) %>%
          summarize(Utilization = sum(units)) %>%
          select(user_name, user_email, Utilization )%>%
          collect() %>%
          ungroup() %>%
          arrange(desc(Utilization)) %>%
          mutate(User = fct_reorder(user_name, Utilization)) 
        
        util_slice$user_name <- with(util_slice, reorder(User, Utilization))
        return(util_slice)
      })
      
      ### Total users value box
      output$activeUsers <- renderValueBox({

        users <- util_slice() %>%
          summarise(n()) %>%
          pull()

        valueBox(subtitle = "Active Users", users, icon=icon("user"), color="green", width = NULL)
      })
      
      ### plot top users
      topChartServer('users', foo=util_slice, cols=reactive(c("User", "Utilization", "user_email", "user_name")),
                     line.color = "#7CAE00", point.color = "#00BE67",
                     tooltip = c("label", "label2", "Utilization"))
      
      ## Top Projects -----------------
      ### Query to pull top projects
      proj_slice <- reactive({
        proj_slice <- hpclog %>%
          filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
          left_join(project, by="project_code") %>%
          left_join(project_lan, by="project_code") %>%
          left_join(lan, by="lan_code") %>%
          mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
          select(project_name, PI, units, end_datetm) %>%
          group_by(project_name, PI) %>%
          summarize(Utilization = sum(units)) %>%
          collect() %>%
          mutate(Project = project_name) %>%
          replace_na(list(Project="Unknown")) %>%
          ungroup() %>%
          arrange(desc(Utilization)) %>%
          mutate(Project = fct_reorder(Project, Utilization)) 
      })
      
      ### Total projects value box
      output$activeProjects <- renderValueBox({

        proj <- proj_slice() %>%
          summarise(n()) %>%
          pull()

        valueBox(subtitle = "Active Projects", proj, icon=icon("file"), color="light-blue", width = NULL)
      })
      
      ### plot top projects
      topChartServer('projects', foo=proj_slice, cols=reactive(c("Project", "Utilization", "Project", "PI")),
                     line.color = "#00BFC4", point.color = "#00A9FF",
                     tooltip = c("label", "label2", "Utilization"))

      
      
      ## Top Departments -----------
      ### Query to pull top departments
      dept_slice <- reactive({
        dept_slice <- hpclog %>%
          filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
          left_join(users, by=c("user_name"="username")) %>%
          select(department, units, end_datetm, user_name) %>%
          group_by(department) %>%
          summarize(Utilization = sum(units)) %>%
          collect() %>%
          mutate(Department = replace(department, department =="", "Unknown")) %>%
          ungroup() %>%
          arrange(desc(Utilization)) %>%
          mutate(Department = fct_reorder(Department, Utilization)) 
        
      })
      
      ### Total departments value box
      output$activeDepts <- renderValueBox({

        dept <- dept_slice() %>%
          summarise(n()) %>%
          pull()

        valueBox(subtitle = "Active Depts", dept, icon=icon("building"), color="purple", width = NULL)
      })
      
      ### plot top departments
      topChartServer('depts', foo=dept_slice, cols=reactive(c("Department", "Utilization", "Department")),
                     line.color = "#FF61CC", point.color = "#C77CFF", 
                     tooltip = c("label", "Utilization"))
      
      
      
      
      

      
    }
  )
  
}
