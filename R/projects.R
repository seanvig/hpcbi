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
                   selectInput(ns("group"), "Group",
                               choices = c("queue", "user_name"),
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
      
      ## Helper functions --------------
      mycurrency <- function(x){
        return(paste("$", formatC(as.numeric(x), format="f", digits=2, big.mark=",")))
      }
      
      
      ## Total utilization ---------------
      ### Total utilization query
      utilization <- reactive({
        hpclog %>%
        filter(start_datetm >= to_date(date, 'yyyy-MM')) %>%
        mutate(rundate = date_trunc('month', start_datetm)) %>%
        select(event_jobid, queue, ncpus, duration_min, units, rundate, project_code, user_name) %>%
        inner_join(project, by="project_code") %>%
        filter(project_code == !!input$project) %>%
        group_by(rundate, .data[[!!input$group]]) %>%
        summarize(cpu_hours = (sum(ncpus * duration_min / 60)), 
                  Utilization = sum(units),
                  .groups = 'keep') %>%
        collect() %>%
        mutate(rundate = as.Date(rundate))
      })
      
      ### plot overall utilization
      output$util <- renderPlotly({
        
        p<- ggplot(utilization()) +
          geom_bar(aes(x=rundate, y=Utilization, fill=.data[[input$group]]), stat='identity') +
          scale_x_date(date_labels = "%b %Y")
          
        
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
          filter(project_code==!!input$project) %>%
          # filter(project_code==!!RSC) %>%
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
        query <- paste0(query, " WHERE project_code = '", input$project,"'")
        # query <- paste(query, "  project_code = ", RSC)
        query <- paste(query, ") AS pu")
        query <- paste(query, "ON u.user_code = pu.user_code")
        query
        
        projectUser <- dbGetQuery(db, query)
        return(projectUser)
      })
      
      output$user <- renderDataTable({
        projectUser()
      })
      
      ## Top Users ---------------
      util_slice <- reactive({
        data <- hpclog %>%
          filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & 
                   end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD') &
                   project_code == !!input$project) %>%
          select(user_name, units) %>%
          inner_join(
            (users %>%
               select(username, user_email) %>%
               filter(username %in% !!projectUser()$username)
            ), by=c("user_name"="username")) %>%
          group_by(user_name, user_email) %>%
          summarize(utilization = sum(units),
                    cost = sum(units) * 0.0002 ) %>%
          select(user_name, user_email, utilization, cost )%>%
          ungroup() %>%
          collect() %>%
          arrange(desc(utilization)) %>%
          mutate(User = fct_reorder(user_name, utilization),
                 Utilization = utilization,
                 Cost = mycurrency(cost))
        
        return(data)
        
        # query <- ""
        # query <- paste(query, "SELECT")
        # query <- paste(query, " hpc.user_name, u.user_email,")
        # query <- paste(query, " SUM(hpc.units) AS Utilization")
        # query <- paste(query, "FROM")
        # 
        # query <- paste(query, "(")
        # query <- paste(query, " SELECT user_name, units")
        # query <- paste(query, " FROM hpc_log")
        # query <- paste0(query, " WHERE (end_datetm >= to_date('", input$dates[1], "', 'yyyy-MM-DD') ")
        # query <- paste0(query, " AND end_datetm < to_date('", input$dates[2], "', 'yyyy-MM-DD'))")
        # query <- paste(query, ") AS hpc")
        # 
        # query <- paste(query, "INNER JOIN")
        # query <- paste(query, "(")
        # query <- paste(query, " SELECT username, user_email")
        # query <- paste(query, " FROM users")
        # query <- paste0(query, " WHERE username IN (", toString(sprintf("'%s'", projectUser()$username)), ")")
        # query <- paste(query, ") AS u")
        # query <- paste(query, "ON hpc.user_name = u.username")
        # query <- paste(query, "GROUP BY hpc.user_name, u.user_email")
        # query
        # 
        # result <- dbGetQuery(db, query)
        # 
        # data <- result %>%
        #   arrange(desc(.data[['utilization']])) %>%
        #   mutate(User = fct_reorder(.data[['user_name']], .data[['utilization']]),
        #          Utilization = .data[['utilization']])
        
        # return(data)
      })
      

      topChartServer('users', df=util_slice, cols=reactive(c("User", "Utilization", "user_email", "user_name", "Cost")),
                     line.color = "#7CAE00", point.color = "#00BE67",
                     tooltip = c("label", "label2", "label3", "Utilization"))

      
      
      ## Top Queues and Charges ---------------
      
      queue_slice <- reactive({
        data <- hpclog %>%
          filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & 
                   end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD') &
                   project_code == !!input$project) %>%
          select(queue, units, user_name) %>%
          inner_join(
            (users %>%
               select(username, user_email) %>%
               filter(username %in% !!projectUser()$username)
            ), by=c("user_name"="username")) %>%
          group_by(queue) %>%
          summarize(utilization = sum(units),
                    cost = sum(units) * 0.0002) %>%
          select(queue, utilization, cost )%>%
          ungroup() %>%
          collect() %>%
          arrange(desc(utilization)) %>%
          mutate(Queue = fct_reorder(queue, utilization),
                 Utilization = utilization,
                 Cost = mycurrency(cost))
        
        return(data)
        
      })
      
      
      topChartServer('queues', df=queue_slice, cols=reactive(c("Queue", "Utilization", "Cost")),
                     line.color = "#00BFC4", point.color = "#00A9FF",
                     tooltip = c("label", "Utilization"))
      
      
      
    }
  )
  
}
