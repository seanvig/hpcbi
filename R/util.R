library(ggplot2)
library(tidyverse)
library(magrittr)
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
      data %<>%
        filter(project_code == projectcode)
    }
    
    if(countRecords(data)==0){
      return(NULL)
    }
    
    if(is.null(usernames)){
      data %<>%
        inner_join(
          (users %>%
             select(username, user_email)
          ), 
          by=c("user_name"="username"))
    } else {
      data %<>%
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
      summarize(utilization = sum(units, na.rm=TRUE),
                cost = sum(units, na.rm=TRUE) * 0.0002 ) %>%
      select(user_name, user_email, utilization,cost )%>%
      collect() %>%
      ungroup() %>%
      arrange(desc(utilization)) %>%
      mutate(User = fct_reorder(user_name, utilization),
             Utilization = utilization,
             Cost = mycurrency(cost))
}

getProjectUtilization <- function(start, end){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    left_join(project, by="project_code") %>%
    left_join(project_lan, by="project_code") %>%
    left_join(lan, by="lan_code") %>%
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
    select(project_name, PI, units, end_datetm) %>%
    group_by(project_name, PI) %>%
    summarize(utilization = sum(units, na.rm=TRUE)) %>%
    collect() 
  
  data %<>%
    replace_na(list(projec_name="Unknown")) %>%
    ungroup() %>%
    arrange(desc(utilization)) %>%
    mutate(Project = fct_reorder(project_name, utilization),
           Utilization = utilization) 
  
}

getDeptUtilization <- function(start, end){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    left_join(users, by=c("user_name"="username")) %>%
    select(department, units, end_datetm, user_name) %>%
    group_by(department) %>%
    summarize(utilization = sum(units, na.rm=TRUE)) %>%
    collect() %>%
    mutate(department = replace(department, department =="", "Unknown")) %>%
    ungroup() %>%
    arrange(desc(utilization)) %>%
    mutate(Department = fct_reorder(department, utilization),
           Utilization = utilization) 
  
}

