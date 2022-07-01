library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
options(bitmapType='cairo') ## solves "unable to open connection to X11 disply" issue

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


## Initial queries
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


## Initialize variables
service_date <- parse_date_time('2017-09', "ym")



# UI --------------------------------


## Sidebar layout 
sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Utilization", tabName='util', icon = icon("dashboard"))
  )
)

## Body layout
body <- dashboardBody(
  tabItems(
    # Utilization tab content
    tabItem(tabName='util',
            fluidRow(
              box(title = "Total utilization", status = "primary",
                  solidHeader = TRUE, collapsible = TRUE,
                  plotlyOutput("util"), width=9),
              box(title = "Date selection", 
                  solidHEader = TRUE, collapsible = TRUE,
                  background = "light-blue",
                  dateRangeInput("dates", "Date range:",
                                 min = service_date,
                                 start = today() - months(1),
                                 format = "yyyy-mm-dd"), width=3)
            ),
            
            # fluidRow(
            #   column(width = 4,
            #          infoBox(totalusers, title = "Total Users", icon=icon("user"), color="green", width =NULL),
            #          valueBoxOutput("activeUsers", width = NULL)
            #          ),
            #   column(width = 4,
            #          infoBox(totalprojects, title = "Total Projects", icon=icon("file"), color="light-blue", width=NULL),
            #          valueBoxOutput("activeProjects", width = NULL)
            #          ),
            #   column(width = 4,
            #          infoBox(totaldept, title = "Total Departments", icon=icon("building"), color="purple", width=NULL),
            #          valueBoxOutput("activeDepts", width = NULL)
            #          )
            # ),
            
            fluidRow(
              valueBoxOutput("activeUsers", width = 2),
              infoBox(totalusers, title = "Total Users", icon=icon("user"), color="green", width =2),
              
              valueBoxOutput("activeProjects", width = 2),
              infoBox(totalprojects, title = "Total Projects", icon=icon("file"), color="light-blue", width=2),
              
              valueBoxOutput("activeDepts", width = 2),
              infoBox(totaldept, title = "Total Departments", icon=icon("building"), color="purple", width=2)
            ),
             
            fluidRow(
              box(title = "Top Users",
                  background = "green", 
                  plotlyOutput('util_parse'), width = 4),
              box(title = "Top Projects",
                  background = "light-blue", 
                  plotlyOutput('proj_parse'), width = 4),
              box(title = "Top Departments",
                  background = "purple", 
                  plotlyOutput('dept_parse'), width = 4)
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
  
  
  ### Query -----
  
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
  
  
  ## This version of the query pushes the entire operation to the 
  ## postgres server. Not sure if it is more efficient than 
  ## pulling a base query and using R functions to parse
  
  # utilization <- hpclog %>%
  #   filter(start_datetm >= to_date(service_date, 'yyyy-MM')) %>%
  #   select(event_jobid, queue, ncpus, duration_min, units, )%>%
  #   mutate(rundate=to_char(start_datetm, 'yyyy-MM'),
  #          tier=case_when(
  #            queue == 'freeq' ~ 'Tier 1',
  #            queue == 'paidq' ~ 'Tier 2',
  #            queue == 'longq' ~ 'LongQ',
  #            queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
  #            TRUE ~ 'Tier 3'
  #          )) %>%
  #   # filter(rundate == "2017-09") %>%
  #   # show_query()
  #   # collect()
  #   group_by(rundate, tier) %>%
  #   summarize (cpu_hours=(sum(ncpus * duration_min/60)), #job_units=sum(units)
  #             .groups='keep') %>% #util=(sum(ncpus * duration_min/60/46080))
  #   # show_query()
  #   collect() %>%
  #   mutate(rundate=ym(rundate))
  
  utilization <- hpclog %>%
    filter(start_datetm >= to_date(service_date, 'yyyy-MM')) %>%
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
    summarize(cpu_hours = (sum(ncpus * duration_min / 60)), .groups = 'keep') %>%
    # show_query()
    collect() %>%
    mutate(rundate = as.Date(rundate))
  
  
  ## local variables to use for debugging
  # start <- "2022-06-20"
  # end <- "2022-06-30"
  # input <- data.frame(dates=c(start, end))
  # 

  ## Query to pull top users
  util_slice <- reactive({
    util_slice <- hpclog %>%
      filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
      select(user_name, units) %>%
      left_join(
        (users %>% 
           select(username, user_email)
        ), by=c("user_name"="username")) %>%
      # show_query()     
    
    group_by(user_name, user_email) %>%
      summarize(Utilization = sum(units)) %>%
      select(user_name, user_email, Utilization )%>%
      # show_query()
      collect() %>%
      mutate(User = user_name) %>%
      arrange(desc(Utilization)) %>%
      ungroup()
  })
  

  ## Query to pull top projects 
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
      # show_query()
      collect() %>%
      arrange(desc(Utilization)) %>%
      mutate(Project = project_name) %>%
      replace_na(list(Project="Unknown")) %>%
      ungroup()
  })
  
  
  ## Query to pull top departments
  dept_slice <- reactive({
    dept_slice <- hpclog %>%
      filter(end_datetm >= to_date((!!input$dates[1]), 'yyyy-MM-DD') & end_datetm < to_date((!!input$dates[2]), 'yyyy-MM-DD')) %>%
      left_join(users, by=c("user_name"="username")) %>%
      select(department, units, end_datetm, user_name) %>%
      group_by(department) %>%
      summarize(Utilization = sum(units)) %>%
      # show_query()
      collect() %>%
      arrange(desc(Utilization)) %>%
      mutate(Department = department) %>%
      replace_na(list(Department="Unknown")) 
  })

  
  ## Query to count users
  
  ### outputs ----
  
  ## Total users value box
  output$activeUsers <- renderValueBox({
    
    users <- util_slice() %>%
      summarise(n()) %>%
      pull()
    
    valueBox(subtitle = "Active Users", users, icon=icon("user"), color="green", width = NULL)
  })
  
  ## Total projects value box
  output$activeProjects <- renderValueBox({
    
    proj <- proj_slice() %>%
      summarise(n()) %>%
      pull()
    
    valueBox(subtitle = "Active Projects", proj, icon=icon("file"), color="light-blue", width = NULL)
  })
  
  ## Total departments value box
  output$activeDepts <- renderValueBox({
    
    dept <- dept_slice() %>%
      summarise(n()) %>%
      pull()
    
    valueBox(subtitle = "Active Depts", dept, icon=icon("building"), color="purple", width = NULL)
  })
  
  
  ## plot overall utilization
  output$util <- renderPlotly({
    dates <- data.frame(
      date=c("2018-10", "2020-03", "2020-04", "2020-07", "2021-05", "2022-05"),
      event=c("CIDR", "COVID", "Showback", "Chargeback", "T2 Rate increase", "2022 DT")
    )
    
    
    p<- ggplot(utilization) +
      geom_bar(aes(x=rundate, y=cpu_hours, fill=tier), stat='identity') +
      geom_vline(data=dates, aes(xintercept=as.numeric(ym(date))), linetype="dotted") +
      geom_text(data=dates, aes(x=ym(date), y= c(5e5, 4.5e5, 5e5, 4.75e5,5e5,5e5), label=event)) #+
      # theme(axis.text.x=element_text(angle = 90)) +
      # ggtitle("Total utilization")
    
    ggplotly(p)
    
  })
  
  
  ## plot top users
  output$util_parse <- renderPlotly({
    util <- util_slice() %>%
      slice(1:10)
    
    p<- ggplot(util, aes(x=reorder(User, Utilization), y=Utilization, label=user_email)) +
      geom_segment(aes(xend=User, yend=0), color="#7CAE00")+
      geom_point(size = 3, color = "#00BE67") +
      coord_flip()+
      xlab("User") #+
      #ggtitle("Top Users")
    
    ggplotly(p, tooltip = c("label", "Utilization"))
  })
  
  ## plot top projects
  output$proj_parse <- renderPlotly({
    
    proj <- proj_slice() %>%
      slice(1:10)
    
    p<- ggplot(proj, aes(x=reorder(Project, Utilization), y=Utilization, label=Project, label2=PI)) +
      geom_segment(aes(xend=Project, yend=0), color="#00BFC4")+
      geom_point(size = 3, color = "#00A9FF") +
      scale_x_discrete(label = function(x) stringr::str_trunc(x, 12)) +
      coord_flip()+
      xlab("Project") #+
      #ggtitle("Top Projects")
    
    ggplotly(p, tooltip = c("label", "label2", "Utilization"))
  })
  
  ## plot top departments
  output$dept_parse <- renderPlotly({
    dept <- dept_slice() %>%
      slice(1:10)

    p<- ggplot(dept, aes(x=reorder(Department, Utilization), y=Utilization, label=Department)) +
      geom_segment(aes(xend=Department, yend=0), color="#FF61CC")+
      geom_point(size = 3, color = "#C77CFF") +
      scale_x_discrete(label = function(x) stringr::str_trunc(x, 12)) +
      coord_flip()+
      xlab("Department") #+
      #ggtitle("Top Departments")
    
    ggplotly(p, tooltip = c("label", "Utilization"))
  })
  
}



# App -------------------------
shinyApp(ui, server)