
## Parameterized queries ----------------

#' Return job logs
#' 
#' @description Utility function that returns job log data for the specified jobs.
#' 
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code to
#'   filter on.
#'   
#' @return A tbl or NULL
#' 
#' @examples 
#' data <- getJobLogs(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data   

getJobLogs <- function(start, end, usercode=NULL, projectcode=NULL) {
  data <- hpclog %>% 
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>% 
    relocate(event_jobid) %>% 
    relocate(ends_with("datetm"), .after=event_type) 
  
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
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
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code to
#'   filter on.
#'   
#' @return A tibble or NULL
#' 
#' @examples 
#' data <- getMemoryUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data   
#' 
getMemoryUsage <- function(start, end, usercode=NULL, projectcode=NULL) {
  data <- getJobLogs(start, end, usercode, projectcode)
  
  if(is.null(data)){
    return(NULL)
  }
  
  data %<>% 
    select(event_jobid, jobname, queue, user_name, exit_status, start_datetm, end_datetm, memory_gb, peak_memory_gb, avg_memory_gb) %>% 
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
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code to
#'   filter on.
#'   
#' @return A tibble or NULL
#' 
#' @examples 
#' data <- getCpuUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' 

getCpuUsage <- function(start, end, usercode=NULL, projectcode=NULL) {
  data <- getJobLogs(start, end, usercode, projectcode)
  
  if(is.null(data)){
    return(NULL)
  }
  
  data %<>% 
    select(event_jobid, jobname, queue, user_name, exit_status, start_datetm, end_datetm, ncpus, ngpus, peak_cpu_pct) %>% 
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
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code to
#'   filter on.
#'   
#' @return A tibble or NULL
#' 
#' @examples 
#' data <- getTimeUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' 

getTimeUsage <- function(start, end, usercode=NULL, projectcode=NULL) {
  data <- getJobLogs(start, end, usercode, projectcode)

    if(is.null(data)){
    return(NULL)
  }
  
  data %<>%
    select(event_jobid, jobname, queue, user_name, exit_status, start_datetm, end_datetm, queue_datetm, duration_min) %>% 
    arrange(desc(end_datetm)) %>%
    head(5000) %>% 
    collect() %>% 
    mutate(queue = lubridate::time_length(start_datetm - queue_datetm, unit = "minute")) %>% 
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