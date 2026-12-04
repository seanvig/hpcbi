
## Parameterized queries ----------------

#' Return job logs
#' 
#' @description Utility function that returns job log data for the specified jobs.
#' 
#' @param start,end Start and end date
#' @param usercode,projectcode,queuename A character vector specifying the user code, project code, or queue to
#'   filter on.
#'   
#' @return A tbl_Pool object or NULL
#' 
#' @examples 
#' data <- getJobLogs(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data 
#' data <- getJobLogs(start='2022-06-20', end='2022-07-20') %>% distinct(user_name)
#' data  

getJobLogs <- function(start, end, usercode=NULL, projectcode=NULL, queuename=NULL) {
  data <- hpclog %>% 
    filter(end_datetm >= !!start &
             end_datetm < !!end) %>%
    relocate(event_jobid) %>% 
    relocate(ends_with("datetm"), .after=event_type) 
  
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  if(!is.null(queuename)){
    data %<>%
      filter(queue %in% queuename)
  }
  
  if(!is.null(usercode)){
    user <- users %>%
      filter(user_code %in% usercode) %>%
      select(username) %>%
      pull()
    
    data %<>%
      filter(user_name %in% user)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  return (data)
}


#' Return memory usage
#' 
#' @description Utility function that returns memory profile for specified jobs.
#' 
#' @param ... Parameters to pass on to `getJobLogs`
#'   
#' @return A tibble or NULL
#' 
#' @examples 
#' data <- getMemoryUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data   
#' 
getMemoryUsage <- function(...) {
  data <- getJobLogs(...)
  
  if(is.null(data)){
    return(NULL)
  }
  
  data %<>% 
    select(event_jobid, jobname, queue, user_name, exit_status, start_datetm, end_datetm, 
           units, memory_gb, peak_memory_gb, avg_memory_gb) %>% 
    mutate(lying = memory_gb - peak_memory_gb) %>% 
    arrange(desc(end_datetm)) %>%
    head(5000) %>% 
    collect() %>% 
    rename(requested = memory_gb,
           peak = peak_memory_gb,
           avg = avg_memory_gb) %>% 
    tidyr::pivot_longer(cols = c(requested, peak, avg, lying),
                        names_to = "variable",
                        names_transform = list(
                          variable = ~ readr::parse_factor(.x, levels = c("requested", "peak", "avg", "lying"))
                        ),
                        values_to = "memory_gb",
                        
    )
  
  return(data)
}


#' Return cpu usage
#' 
#' @description Utility function that returns cpu profile for specified jobs.
#' 
#' @param ... Parameters to pass on to `getJobLogs`
#'   
#' @return A tibble or NULL
#' 
#' @examples 
#' data <- getCpuUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' 

getCpuUsage <- function(...) {
  data <- getJobLogs(...)
  
  if(is.null(data)){
    return(NULL)
  }
  
  data %<>% 
    select(event_jobid, jobname, queue, user_name, exit_status, start_datetm, end_datetm, 
           units, ncpus, ngpus, peak_cpu_pct) %>% 
    rename(peak = peak_cpu_pct) %>% 
    mutate(lying = ncpus - peak) %>% 
    arrange(desc(end_datetm)) %>%
    head(5000) %>% 
    collect() %>% 
    rename(requested = ncpus) %>% 
    tidyr::pivot_longer(cols = c(requested, peak, ngpus, lying),
                        names_to = "variable",
                        names_transform = list(
                          variable = ~ readr::parse_factor(.x, levels = c("requested", "peak", "ngpus", "lying"))
                        ),
                        values_to = "ncpus",
                        values_drop_na = TRUE
                        
    ) 
  
  return(data)
  
}

#' Return time usage
#' 
#' @description Utility function that returns time profile for specified jobs.
#' 
#' @param ... Parameters to pass on to `getJobLogs`
#'   
#' @return A tibble or NULL
#' 
#' @examples 
#' data <- getTimeUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' 

getTimeUsage <- function(...) {
  data <- getJobLogs(...)

    if(is.null(data)){
    return(NULL)
  }
  
  data %<>%
    select(event_jobid, jobname, queue, user_name, exit_status, start_datetm, end_datetm, 
           units, queue_datetm, duration_min) %>% 
    arrange(desc(end_datetm)) %>%
    head(5000) %>%
    collect() %>%
    mutate(
      start_datetm  = as.POSIXct(start_datetm,  tz = "UTC"),
      queue_datetm  = as.POSIXct(queue_datetm,  tz = "UTC"),
      queue = lubridate::time_length(start_datetm - queue_datetm, unit = "minute")
    ) %>%
    rename(execution = duration_min) %>% 
    tidyr::pivot_longer(cols = c(queue, execution),
                        names_to = "variable",
                        names_transform = list(
                          variable = ~ readr::parse_factor(.x, levels = c("queue", "execution"))
                        ),
                        values_to = "time",
                        values_drop_na = TRUE
                        
    ) 
  
  return(data)
}