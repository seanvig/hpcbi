library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
options(bitmapType='cairo') ## solves "unable to open connection to X11 disply" issue

## DB connection ---------------------

### Set up connection
pgdrv <- dbDriver(drvName = "PostgreSQL")

db <- DBI::dbConnect(
  pgdrv,
  dbname="p_hpc_registration",
  host="ppldss01",
  user="svc_rsc_hpc_log",
  password = system("cat /depot/apps/.svc/.ro", intern=TRUE)
)

### connect to hpc log
hpclog <- tbl(db, "hpc_log")
project <- tbl(db, "project")
users <- tbl(db, "users")



## Initialize variables
service_date <- parse_date_time('2017-09', "ym")



## UI --------------------------------


sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Utilization", tabName='util', icon = icon("dashboard"))
  )
)

body <- dashboardBody(
  tabItems(
    # First tab content
    tabItem(tabName='util',
            fluidRow(
              box(plotlyOutput("util"), width=12)
            ),
            fluidRow(
              box(dateRangeInput("dates", h5("Date range"), 
                                 start = today() - months(1),
                                 format = "yyyy-mm-dd"), width=3)
              
            ),
            fluidRow(
              box(plotlyOutput('util_parse'), width = 4),
              box(plotlyOutput('proj_parse'), width = 4),
              box(plotlyOutput('dept_parse'), width = 4)
            )
    )
  )
)


ui <- dashboardPage(
  dashboardHeader(title = "HPC Utilization"),
  sidebar,
  body
)


## Server -----------------------
server <- function(input, output) {
  
  
  ### Query---
  
  
  ## This version of the query pushes the entire operation to the 
  ## postgres server. Not sure if it is more efficient than 
  ## pulling a base query and using R functions to parse
  
  utilization <- hpclog %>%
    filter(start_datetm >= to_date(service_date, 'yyyy-MM')) %>%
    select(project_code, queue, ncpus, duration_min, units)%>%
    mutate(rundate=to_char(start_datetm, 'yyyy-MM'),
           tier=case_when(
             queue == 'freeq' ~ 'Tier 1',
             queue == 'paidq' ~ 'Tier 2',
             queue == 'longq' ~ 'LongQ',
             queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
             TRUE ~ 'Tier 3'
           )) %>%
    group_by(rundate, tier) %>%
    summarize (job_units=sum(units),
               cpu_hours=(sum(ncpus * duration_min/60)),
               util=(sum(ncpus * duration_min/60/46080)),
               .groups='keep') %>%
    collect() %>%
    mutate(rundate=ym(rundate))
  
  

  ## This version of the query pulls a base query and then uses R functions to parse
  # hpclogparse <- hpclog %>%
  #   filter(start_datetm >= to_date(service_date, 'yyyy-MM')) %>%
  #   select(project_code, user_name, queue, ncpus, duration_min, units, start_datetm) %>%
  #   collect() %>%
  #   mutate(rundate=format(start_datetm, '%Y-%m'),
  #          tier=case_when(
  #            queue == 'freeq' ~ 'Tier 1',
  #            queue == 'paidq' ~ 'Tier 2',
  #            queue == 'longq' ~ 'LongQ',
  #            queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
  #            TRUE ~ 'Tier 3'
  #          ))
  
  ## local variables to use for debugging
  # start <- "2021-10-01"
  # end <- "2022-06-20"
  # input <- data.frame(dates=c(start, end))
  
  user_slice <- reactive ({
    user_slice <- hpclog %>%
      left_join(users, by=c("user_name"="username")) %>%
      select(user_name, user_email, departments, units, start_datetm )%>%
      filter(start_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & start_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD'))
  })
  
  util_slice <- reactive({
    util_slice <- user_slice() %>%
      group_by(user_name, user_email) %>%
      summarize(Utilization = sum(units)) %>%
      # show_query()
      collect() %>%
      mutate(User = user_name) %>%
      arrange(desc(Utilization)) %>%
      ungroup() %>%
      slice(1:10)
  })
  
  util_slice <- reactive({
    util_slice <- hpclog %>%
      left_join(users, by=c("user_name"="username")) %>%
      select(user_name, user_email, units, start_datetm )%>%
      filter(start_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & start_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
      group_by(user_name, user_email) %>%
      summarize(Utilization = sum(units)) %>%
      # show_query()
      collect() %>%
      mutate(User = user_name) %>%
      arrange(desc(Utilization)) %>%
      ungroup() %>%
      slice(1:10)
  })
  
  
  
  proj_slice <- reactive({
    proj_slice <- hpclog %>%
      left_join(project, by="project_code") %>%
      select(project_name, units, start_datetm) %>%
      filter(start_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & start_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
      group_by(project_name) %>%
      summarize(Utilization = sum(units)) %>%
      # show_query()
      collect() %>%
      arrange(desc(Utilization)) %>%
      mutate(Project = project_name) %>%
      replace_na(list(Project="Unknown")) %>%
      slice(1:10)
  })

  dept_slice <- reactive({
    dept_slice <- hpclog %>%
      left_join(users, by=c("user_name"="username")) %>%
      select(department, units, start_datetm) %>%
      filter(start_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & start_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
      group_by(department) %>%
      summarize(Utilization = sum(units)) %>%
      # show_query()
      collect() %>%
      arrange(desc(Utilization)) %>%
      mutate(Department = department) %>%
      replace_na(list(Department="Unknown")) %>%
      slice(1:10)
  })
  
    
  ### outputs
  
  output$util <- renderPlotly({
    dates <- data.frame(
      date=c("2018-10", "2020-03", "2020-04", "2020-07", "2021-05", "2022-05"),
      event=c("CIDR", "COVID", "Showback", "Chargeback", "T2 Rate increase", "2022 DT")
    )
    

    p<- ggplot(utilization) +
      geom_bar(aes(x=rundate, y=cpu_hours, fill=tier), stat='identity') +
      geom_vline(data=dates, aes(xintercept=as.numeric(ym(date))), linetype="dotted") +
      geom_text(data=dates, aes(x=ym(date), y= c(5e5, 4.5e5, 5e5, 4.75e5,5e5,5e5), label=event))+
      # theme(axis.text.x=element_text(angle = 90)) +
      ggtitle("Total utilization")
    
    ggplotly(p)
    
  })
  
  output$util_parse <- renderPlotly({
    
    p<- ggplot(util_slice(), aes(x=reorder(User, Utilization), y=Utilization, label=user_email)) +
      geom_segment(aes(xend=User, yend=0), color="skyblue")+
      geom_point(size = 3, color = "blue") +
      coord_flip()+
      xlab("User") +
      ggtitle("Top Users")
    
    ggplotly(p, tooltip = c("label", "Utilization"))
  })
  
  output$proj_parse <- renderPlotly({

    p<- ggplot(proj_slice(), aes(x=reorder(Project, Utilization), y=Utilization, label=Project)) +
      geom_segment(aes(xend=Project, yend=0), color="skyblue")+
      geom_point(size = 3, color = "blue") +
      scale_x_discrete(label = function(x) stringr::str_trunc(x, 12)) +
      coord_flip()+
      xlab("Project") +
      ggtitle("Top Projects")
    
    ggplotly(p, tooltip = c("label", "Utilization"))
  })
  
  output$dept_parse <- renderPlotly({
    
    p<- ggplot(dept_slice(), aes(x=reorder(Department, Utilization), y=Utilization, label=Department)) +
      geom_segment(aes(xend=Department, yend=0), color="skyblue")+
      geom_point(size = 3, color = "blue") +
      scale_x_discrete(label = function(x) stringr::str_trunc(x, 12)) +
      coord_flip()+
      xlab("Department") +
      ggtitle("Top Departments")
    
    ggplotly(p, tooltip = c("label", "Utilization"))
  })
  
}


##Plotly seems to be broken...Rstudio issue with plotting?

## App -------------------------
shinyApp(ui, server)