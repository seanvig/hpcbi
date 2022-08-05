library(ggplot2)
library(tidyverse)
library(magrittr)
library(lubridate)
library(plotly)
library(RPostgreSQL)

# source("R/dbconnection.R")

## Initial variables
service_date <- parse_date_time('2017-09', "ym")
core_date <- parse_date_time('2020-08', "ym")
RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"

milestones <- data.frame(
  date=c("2018-10", "2020-03", "2020-04", "2020-07", "2021-05", "2022-05"),
  event=c("CIDR", "COVID", "Showback", "Chargeback", "T2 Rate increase", "2022 Downtime")
)



## Helper functions ----------------
countRecords <- function(querydf){
  count <- querydf %>%
    summarise(n()) %>%
    pull()
  return(count)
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

getProjectList <- function(){
  data <- project %>%
    select(project_name, project_code) %>%
    arrange(project_name) %>%
    collect() %>%
    deframe()
}


## Parameterized queries ----------------
getUtilization <- function(date, projectcode=NULL, groups){
  data <- hpclog %>%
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
  
  if(countRecords(data)==0){
    return(NULL)
  }

  if(!is.null(projectcode)){
    data %<>%
      inner_join(project, by="project_code") %>%
      filter(project_code == projectcode)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  
  data %<>%
    group_by(rundate, .data[[groups]]) %>%
    summarize(cpu_hours = (sum(ncpus * duration_min / 60, na.rm=TRUE)), 
              Utilization = sum(units, na.rm = TRUE)) %>%
    collect() %>%
    mutate(rundate = as.Date(rundate))
}

filterUtilization <- function(start, end, usernames=NULL, projectcode=NULL){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    select(queue, units, user_name, project_code)
  
  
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
  
  return(data)
  
}

getUserUtilization <- function(start, end, usernames=NULL, projectcode=NULL){
    data <- filterUtilization(start, end, usernames, projectcode)
    
    if(is.null(data)){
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

getQueueUtilization <- function(start, end, usernames=NULL, projectcode=NULL){
  data <- filterUtilization(start, end, usernames, projectcode)
  
  if(is.null(data)){
    return(NULL)
  }
  
  data %<>%
    group_by(queue) %>%
    summarize(utilization = sum(units, na.rm=TRUE),
              cost = sum(units, na.rm=TRUE) * 0.0002) %>%
    select(queue, utilization, cost )%>%
    collect() %>%
    ungroup() %>%
    arrange(desc(utilization)) %>%
    mutate(Queue = fct_reorder(queue, utilization),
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

getLanInfo <- function(projectcode){
  data <- project_lan %>%
    filter(project_code==projectcode) %>%
    inner_join(lan, by = "lan_code") %>%
    select(lan, accounting_unit, pi_email_or_group_id, owner_email,
           expiration_date, effective_start_date, effective_end_date) %>%
    collect()
  
  return(data)
}

getProjectInfo <- function(projectcode){
  data <- project %>%
    filter(project_code==projectcode) %>%
    collect()
  return(data)
}

getProjectUsers <- function(projectcode){
  data <- project_user %>%
    filter(project_code==projectcode) %>%
    inner_join(users, by = "user_code") %>%
    select(username, user_email, department, job_title) %>%
    collect()

    return(data)
}
