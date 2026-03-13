#' Summarize logs
#'
#' @description Annotate hpc logs with human readable metadata
#'
#' @param start,end The start date and end dates to filter on. Jobs are filtered
#'   on end_datetm (i.e. when the job completes, not when it was queued or
#'   started.) Lan information is also mapped to the end_datetm field.
#' @param interval A character string with value of either `week`, `month`, or
#'   `year`. Used to determine the time interval to aggregate and summarize
#'   logs.
#' @param groups A character vector specifying how the data will be grouped and
#'   what metadata to annotate the logs with
#' @param projectcode,usercode,queuename A character vector specifying one or
#'   more project codes, user codes, or queues to filter on to filter on

#' @param showQuery If TRUE, display the sql query
#'
#' @return A tbl_lzy object or NULL
#' @examples 
#' start = '2022-07-20'
#' end = '2022-08-20'
#' logs <- summarizeLogs(start, end, groups="PI")
#' logs <- summarizeLogs(start, end, groups="Department")
#' logs <- summarizeLogs(start, end, groups="User")
#' logs <- summarizeLogs(start, end, groups='none')
#' logs <- summarizeLogs(start, end)

summarizeLogs <- function(start, end, interval='Month', groups='none', 
                          projectcode=NULL, usercode=NULL, queuename=NULL, 
                          showQuery = FALSE, summarize=TRUE) {
  
  stopifnot(interval %in% c("Week", "Month", "Year", "Billing"))
  stopifnot(!is.null(groups))

  ## Filter hpclogs------
  logs <- hpclog %>%
    filter(end_datetm >= !!start &
             end_datetm < !!end) %>%
    select(event_jobid, queue, ncpus, duration_min, start_datetm, end_datetm,
           units, project_code, user_name, account)
  
  if(countRecords(logs)==0){
    return(NULL)
  }
  
  if(!is.null(projectcode)){
    logs %<>%
      filter(project_code %in% projectcode)
  }
  
  if(!is.null(usercode)){
    
    userid <- users %>%
      filter(user_code %in% usercode) %>%
      select(username) %>%
      pull()
    
    logs %<>%
      filter(user_name %in% userid)
  }
  
  if(!is.null(queuename)){
    logs %<>%
      filter(queue %in% queuename)
  }
  
  if(countRecords(logs)==0){
    return(NULL)
  }
  
  ## Add additional fields to support LAN and Department annotation -----
  if(groups == "PI" | groups == "Department") {
    
    ## Join data to valid lancodes and filter such that job end date is within
    ## the effective range of the project-lan association. Jobs submitted before
    ## core_date will not have valid project-lan associations but should not be
    ## excluded
    
    ## Filter valid lan codes
    logs %<>% 
      left_join(project_lan %>% select(-c(create_datetm, update_datetm)), by = "project_code") %>% 
      filter(is.na(lan_code) ||
               (substr(end_datetm, 1, 10) >= effective_start_date &&
                  substr(end_datetm, 1, 10) < effective_end_date))
    
    ## Join PI and Department codes
    logs %<>% 
      left_join(projectFilter(start=start, end=end), by=c("lan_code", "project_code"))
    
    ## Populate pi_code from accout field if missing
    logs %<>%
      mutate(pi_code = coalesce(pi_code, account))
  }
  
  ## Collect to R before date calculations (floor_date/as.Date not SQL-translatable)
  logs <- dplyr::collect(logs) %>%
    mutate(end_datetm = as.POSIXct(end_datetm, tz = "UTC"))

  ## Calculate rundate based on interval -------
  if(interval == 'Billing'){
    # logs %<>% billingCycle()
    
    logs %<>%
      mutate(day = lubridate::day(end_datetm),
             month = lubridate::month(end_datetm),
             year = lubridate::year(end_datetm)) %>%
      mutate(billing_month = ifelse(day >= 20, month + 1L, month),
             billing_year  = ifelse(day >= 20 & month == 12L, year + 1L, year),
             billing_month = ifelse(billing_month > 12L, 1L, billing_month)) %>%
      mutate(rundate = as.Date(paste(billing_year, billing_month, '20', sep="-"))) %>%
      select(-c(day, month, year, billing_month, billing_year))
    
  } else {
    logs %<>%
      mutate(rundate = floor_date(end_datetm, tolower(interval)))
  }
  
  ## return logs if requested -------
  if(!summarize){
    return(logs)
  }
  
  ## Summarize the table ------
  
  groupingvar <- switch(
    groups,
    "User" = "user_name",
    "Queue" = "queue",
    "Tier" = "queue",
    "Project" = "project_code",
    "PI" = "pi_code",
    "Department" = "department",
    NULL
  )
  
  ## Check if the data can be grouped by the value in groups parameter
  if(!is.null(groupingvar) && !groupingvar%in%colnames(logs)) {
    message("groups is not in colnames(logs)")
  }

  if(is.null(groupingvar) || !groupingvar%in%colnames(logs)) {
    logs %<>% group_by(rundate)
  } else {
    logs %<>% group_by(rundate, .data[[groupingvar]])
  } 
  
  ## Aggregate the data to show usage across rundate and groups
  logs %<>%
    summarize(Usage = sum(units, na.rm = TRUE))
  
  ## User ----
  ## Join to user table to add user_code, username, and user_email
  if(groups == "User"){
    logs %<>%
      left_join(dplyr::collect(users %>% select(username, user_email)),
                by=c("user_name"="username")
      ) %>%
      mutate(User = user_email) %>%
      mutate(User = coalesce(User, user_name)) %>% 
      select(User, rundate, Usage)
  }
  
  ## Queue ----
  ## Rename the queue field to a pretty name
  if(groups == "Queue") {
    logs %<>%
      rename("Queue"="queue") %>% 
      select(Queue, rundate, Usage)
  }
  
  ## Tier ----
  ## Calculate tier based on queue
  if (groups == "Tier"){
    logs %<>%
      mutate(
        Tier = case_when(
          queue == 'freeq' ~ 'Tier 1',
          queue == 'paidq' ~ 'Tier 2',
          queue == 'longq' ~ 'LongQ',
          queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
          TRUE ~ 'Tier 3'
        )
      ) %>% 
      select(Tier, rundate, Usage)
  }
  
  ## Project ----
  ## Join to project table to add Project field containing project pretty name
  if(groups == "Project"){
    logs %<>%
      left_join(dplyr::collect(project %>% select(project_code, project_name)),
                by="project_code") %>%
      rename("Project"="project_name") %>% 
      select(Project, rundate, Usage)
  }
  
  ## PI ----
  ## Join to user table to get PI information
  if(groups == "PI"){
    logs %<>%
      left_join(dplyr::collect(users %>% select(user_code, user_email) %>%
                                rename("pi_email"="user_email")),
                by=c("pi_code"="user_code"))
    
    ## create PI fields
    logs %<>%
      mutate(PI = coalesce(pi_email, pi_code)) %>% 
      select(PI, rundate, Usage)
  }
  
  ## Department ----
  if(groups == "Department") {
    logs %<>%
      rename("Department"='department') %>%
      select(Department, rundate, Usage)
  }
  
  ## Show query ----
  if(showQuery){
    logs %>% show_query()
  }
  
  ## Return ----
  return(logs)
}
