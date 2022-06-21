library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)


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
              box(plotOutput("util"), width=12)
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
               .groups='keep')
  
  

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
  
  ## This performs transformations for the global utilization table.
  ## I don't want this to be reactive to the date picker
  # utilization <- hpclogparse  %>%
  #   group_by(project_code, queue, rundate, tier, user_name) %>%
  #   summarize (job_units=sum(units),
  #              cpu_hours=(sum(ncpus * duration_min/60)),
  #              util=(sum(ncpus * duration_min/60/46080)),
  #              .groups='keep')

  ## This is a date reactive version of the above query. Is there a way 
  ## to do this more efficiently so I don't have to replicate the same query?
  # util_slice <- reactive({
  #   hpclogparse  %>%
  #     filter(start_datetm >= format(input$dates[1])  & start_datetm < format(input$dates[2])) %>%
  #     group_by(project_code, queue, rundate, tier, user_name) %>%
  #     summarize (job_units=sum(units),
  #                cpu_hours=(sum(ncpus * duration_min/60)),
  #                util=(sum(ncpus * duration_min/60/46080)),
  #                .groups='keep')
  # })
  
  # start <- "2021-10-01"
  # end <- "2022-06-20"
  # 
  # input <- data.frame(dates=c(start, end))

  util_slice <- reactive({
    hpclog %>%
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
    hpclog %>%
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
    foo<- hpclog %>%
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
      # reorder(Department, Utilization) %>%
      slice(1:10)
  })
  
    
  ### outputs
  
  output$util <- renderPlot({
    dates <- data.frame(
      date=c("2018-10", "2020-03", "2020-04", "2020-07", "2021-05", "2022-05"),
      event=c("CIDR", "COVID", "Showback", "Chargeback", "T2 Rate increase", "2022 DT")
    )
    

    ggplot(utilization) +
      geom_bar(aes(x=rundate, y=cpu_hours, fill=tier), stat='identity') +
      geom_vline(data=dates, aes(xintercept=date), linetype="dotted") +
      geom_text(data=dates, aes(x=date, y= c(5e5, 4.5e5, 5e5, 4.75e5,5e5,5e5), label=event))+
      theme(axis.text.x=element_text(angle = 90)) +
      ggtitle("Total utilization")
  })
  
  output$util_parse <- renderPlot({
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