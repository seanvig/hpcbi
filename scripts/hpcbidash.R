library(shiny)
library(shinydashboard)
library(RPostgreSQL)
library(ggplot2)
library(tidyverse)
library(lubridate)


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



## UI --------------------------------


sidebar <- dashboardSidebar(
  sidebarMenu(
    menuItem("Utilization", tabName='util', icon = icon("dashboard"))
  )
)

body <- dashboardBody(
  tabItems(
    #First tab content
    tabItem(tabName='util',
            fluidRow(
              box(plotOutput("util"), width=12)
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
  
  
  ### Query
  start_date <- '2017-09'
  
  utilization2 <- hpclog %>%
    filter(start_datetm >= to_date(start_date, 'yyyy-MM')) %>%
    select(project_code, queue, ncpus, duration_min, units)%>%
    mutate(rundate=to_char(start_datetm, 'yyyy-MM'),
           tier=case_when(
             queue == 'freeq' ~ 'Tier 1',
             queue == 'paidq' ~ 'Tier 2',
             queue == 'longq' ~ 'LongQ',
             queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
             TRUE ~ 'Tier 3'
           )) %>%
    group_by(project_code, queue, rundate, tier) %>%
    summarize (job_units=sum(units), 
               cpu_hours=(sum(ncpus * duration_min/60)),
               util=(sum(ncpus * duration_min/60/46080)),
               .groups='keep')
  
  ### outputs
  
  output$util <- renderPlot({
    dates <- data.frame(
      date=c("2018-10", "2020-03", "2020-04", "2020-07", "2021-05", "2022-05"),
      event=c("CIDR", "COVID", "Showback", "Chargeback", "T2 Rate increase", "2022 DT")
    )
    
    ggplot(utilization2) +
      geom_bar(aes(x=rundate, y=cpu_hours, fill=tier), stat='identity') +
      geom_vline(data=dates, aes(xintercept=date), linetype="dotted") +
      geom_text(data=dates, aes(x=date, y= c(5e5, 4.5e5, 5e5, 4.75e5,5e5,5e5), label=event))+
      theme(axis.text.x=element_text(angle = 90))
  })
}

##############
shinyApp(ui, server)