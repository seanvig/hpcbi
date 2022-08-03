library(ggplot2)
library(tidyverse)
library(lubridate)
library(plotly)
library(RPostgreSQL)

# source("R/dbconnection.R")

## Helper functions ----------------
countRecords <- function(querydf){
  count <- querydf %>%
    summarise(n()) %>%
    pull()
}

mycurrency <- function(x){
  return(paste("$", formatC(as.numeric(x), format="f", digits=2, big.mark=",")))
}


## Unparameterized queries -------------
getTotalUsers <- function() {
  totalusers <- users %>%
    select(user_code) %>%
    summarize(n()) %>%
    pull()
}


getTotalProjects <- function() {
  totalprojects <- project %>%
    select(project_code) %>%
    summarize(n()) %>%
    pull()
}

getTotalDepts <- function() {
  totaldept <- users %>%
    select(department) %>%
    pull() %>%
    n_distinct()
}



## Parameterized queries ----------------
getUtilization <- function(date, projectcode=NULL, groups){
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
    select(event_jobid, queue, ncpus, duration_min, units, rundate, tier, project_code, user_name) 
  
  if(!is.null(projectcode)){
    utilization %<>%
      inner_join(project, by="project_code") %>%
      filter(project_code == projectcode)
  }
  
  utilization %<>%
    group_by(rundate, .data[[groups]]) %>%
    summarize(cpu_hours = (sum(ncpus * duration_min / 60)), 
              Utilization = sum(units),
              .groups = 'keep') %>%
    collect() %>%
    mutate(rundate = as.Date(rundate))
}

getUserUtilization <- function(start, end, usernames=NULL, projectcode=NULL){
    data <- hpclog %>%
      filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
               end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
      select(user_name, units, project_code)
    
    
    if(!is.null(projectcode)){
      data <- data %>%
        filter(project_code == projectcode)
    }
    
    if(countRecords(data)==0){
      return(NULL)
    }
    
    if(is.null(usernames)){
      data <- data %>%
        inner_join(
          (users %>%
             select(username, user_email)
          ), 
          by=c("user_name"="username"))
    } else {
      data <- data %>%
        inner_join(
          (users %>%
             select(username, user_email) %>%
             filter(username %in% usernames)
          ), 
          by=c("user_name"="username"))
    }
    
    if(countRecords(data)==0){
      return(NULL)
    }
    
    
    data %<>%
      group_by(user_name, user_email) %>%
      summarize(utilization = sum(units),
                cost = sum(units) * 0.0002 ) %>%
      select(user_name, user_email, utilization,cost )%>%
      collect() %>%
      ungroup() %>%
      arrange(desc(utilization)) %>%
      mutate(User = fct_reorder(user_name, utilization),
             Utilization = utilization,
             Cost = mycurrency(cost))
}



