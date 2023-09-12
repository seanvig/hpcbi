# These files are auto-sourced by the package
# source("R/dbconnection.R")

## Initial variables ----------------
service_date <- lubridate::parse_date_time('2017-09', "ym")
core_date <- lubridate::parse_date_time('2020-08', "ym")
cli_date <- as.Date('2022-04-29')
RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
RSClan <- "c2ad554a-c32c-45b7-bd47-6b0e01c46e8e"

milestones <- data.frame(
  date=as.Date(c("2018-10-01", "2020-03-01", "2020-03-15", "2020-07-01", 
         "2021-05-01", "2022-05-01")),
  event=c("CIDR", "COVID", "Showback", "Chargeback", 
          "T2 Rate increase", "T2 Rate decrease")
)



## Helper functions ----------------


#' Count rows in a data frame
#' 
#' Counts the number of records returned from a data query. Used in several
#' places in the package to either display a result or to catch null results.
#' 
#' @param df A data frame.
#' @return The number of rows in `df`
#' @examples 
#' countRecords(mtcars)

countRecords <- function(df){
  count <- df %>%
    summarise(n()) %>%
    pull()
  return(count)
}

#' Format currency
#' 
#' Custom function for formatting currency for pretty display
#' 
#' @param x A vector, usually of length one, of type numeric, float, or double.
#' @return A character string of the value formatted as US dollars.
#' @examples
#' mycurrency(2.00)

mycurrency <- function(x){
  return(paste("$", formatC(as.numeric(x), format="f", digits=2, big.mark=",")))
}

#' Generate choices for selectInput
#'
#' A helper function designed to be used with mod_sub_selector. As input, the
#' function receives a character string corresponding to the specific tab that
#' the selector is appearing in. It then generates an appropriate set of choices
#' for the common set of selectInput boxes for that tab.
#'
#' @param x A character string indicating which tab to format the return values for.
#' @return list with following components
#' \describe{
#'   \item{selectionChoices}{A named character vector of all valid values of the chosen parameter, 
#'         e.g. users, projects, investigators, departments, etc.}
#'   \item{selectionDefault}{The default value for selectionChoices.}
#'   \item{groupChoices}{A named character vector of possible grouping variables for plotting.}
#'   \item{groupDefault}{The default value for groupChoices.}
#'   }
#' @examples
#' data <- selectChoices("User")
#' data
#' 
#' data <- selectChoices("Project")
#' data

selectChoices <- function(x){
  
  stopifnot(x %in% c("User", "Project", "Investigator", "Department", "Usage", "LAN", "Queue"))
  
  selectionChoices <- switch(x,
                             "User" =  getUserList(),
                             "Project" = getProjectList(),
                             "Investigator" = getUserList(projectFilter()$user_code),
                             "Department" = getDeptList(),
                             "LAN" = getLanList(),
                             "Queue" = getQueueList(),
                             NULL
  )
  
  selectionDefault <- switch(x,
                             "User" =  staylo,
                             "Project" = RSC,
                             "Investigator" = staylo,
                             "Department" = 'Research Scientific Computing',
                             "LAN" = RSClan,
                             "Queue" = "sceaq",
                             NULL
                             
  )
  
  groupChoices <- switch(x,
                         "User" =  c(Queue = "queue",
                                     Tier = "tier",
                                     Project = "project_name",
                                     None = "none"),
                         "Project" = c(Queue="queue",
                                       Tier="tier",
                                       User="user_name",
                                       None = "none"),
                         "Investigator" = c(Queue="queue",
                                            Tier="tier",
                                            User="user_name",
                                            Project = "project_name",
                                            None = "none"),
                         "Department" = c(Queue="queue",
                                          Tier="tier",
                                          User="user_name",
                                          Project = "project_name",
                                          None = "none"),
                         "Usage" = c(Tier = "tier",
                                     Queue="queue",
                                     User = "user_name",
                                     Project = "project_name",
                                     Department = "department",
                                     None = 'none'),
                         "LAN" = c(Queue="queue",
                                   Tier="tier",
                                   User="user_name",
                                   Project = "project_name",
                                   None = "none"),
                         "Queue" = c(User="User",
                                   Project = "Project",
                                   Department = "Department",
                                   PI = "PI",
                                   Queue = "Queue",
                                   Tier = "Tier",
                                   None = "none"),
                         NULL
  )
  
  groupDefault <- switch(x,
                         "User" =  "project_name",
                         "Project" = "queue",
                         "Investigator" = "project_name",
                         "Department" = "project_name",
                         "Usage" = "department",
                         "LAN" = "project_name",
                         "Queue" = "Project",
                         NULL
  )
  
  return(
    list(
      selectionChoices, selectionDefault, groupChoices, groupDefault
    )
  )
}

#' Filter milestones data table
#' 
#' @description 
#' Simple helper function to filter the milestones data table on a date range.
#' 
#' @param start,end The start and end dates to filter on
#' 
#' @param return A tibble
#' 
#' @examples 
#' data <- filterMilestones(start=core_date, end = '2022-09-30')
#' data

filterMilestones <- function (start=service_date, end=today()) {
  data <- milestones %>%
    filter(date>=start & date<=end)
  return(data)
}

#' Parse email address
#'
#' @description Simple helper function to parse SCH email addresses and return a
#' name formatted as "Lname, Fname"
#'
#' @param email An email address formatted as firstname.lastname
#'
#' @param return A character string formatted as Lname, Fname
#'
#' @examples
#' data <- parseEmail(email="sean.taylor@seattlechildrens.org")
#' data

parseEmail <- function (email) {
  gsub("(.+)\\.(.+)@.+", "\\2, \\1", email) %>%
    stringr::str_to_title()
  }

## Unparameterized queries -------------

#' Count total users in the database
#'
#' Convenience function for counting the total number of records in the users
#' table.
#'
#' @return A numeric vector of length 1
#' @examples
#' \dontrun{
#' getTotalUsers()
#' }

getTotalUsers <- function() {
  totalusers <- users %>%
    select(user_code) %>%
    summarize(n()) %>%
    pull()
}

#' Count total projects in the database
#'
#' Convenience function for counting the total number of records in the projects
#' table.
#'
#' @return A numeric vector of length 1
#' @examples
#' \dontrun{
#' getTotalProjects()
#' }

getTotalProjects <- function() {
  totalprojects <- project %>%
    select(project_code) %>%
    summarize(n()) %>%
    pull()
}

#' Count total user departments in the database
#'
#' Convenience function for counting the total number of Departments found in
#' the users table.
#'
#' @return A numeric vector of length 1
#' @examples
#' \dontrun{
#' getTotalDepts()
#' }

getTotalDepts <- function() {
  totaldept <- users %>%
    select(department) %>%
    pull() %>%
    n_distinct()
}

#' List all the projects in the project registry
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A named character vector of project codes
#' @examples
#' \dontrun{
#' data <- getProjectList()
#' data
#' }

getProjectList <- function(){
  data <- project %>%
    select(project_name, project_code) %>%
    arrange(project_name) %>%
    collect() %>%
    tibble::deframe()
  
  names(data) <- paste0(names(data), " (", data, ")")
  return(data)
}


#' List all the users in the users registry
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A named character vector of user codes
#' @examples
#' \dontrun{
#' data <- getUserList()
#' data
#' }
#' @import stringr

getUserList <- function(usercode=NULL){
  data <- users %>%
    select(user_code, username, user_email) %>%
    arrange(username) %>%
    collect() 
  
  if(!is.null(usercode)){
    data %<>%
      filter(user_code %in% usercode)
  }

  # user.name <- gsub("(.+)\\.(.+)@.+", "\\2, \\1", data$user_email) %>%
  #   stringr::str_to_title()
  
  user.name <- parseEmail(data$user_email)
  
  name <- paste0(user.name, " (",  data$username, ") ", 
                 "[", data$user_code, "]")
  usercode <- data$user_code
  names(usercode) <- name
  
  usercode <- usercode[sort(name)]
  
  return(usercode)
}

#' List all the departments associated with any user
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A character vector of department names
#' @examples
#' \dontrun{
#' getDeptList()
#' }

getDeptList <- function(){
  data <- users %>%
    select(department) %>%
    distinct() %>%
    arrange(department) %>% 
    pull()
  
  return(data)
  
}

#' List all the lans in the project registry
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A named character vector of lan codes
#' @examples
#' \dontrun{
#' data <- getLanList()
#' data
#' }

getLanList <- function(){
  data <- lan %>%
    select(lan, accounting_unit, lan_code) %>%
    arrange(lan) %>%
    collect()
  
  lans <- data$lan_code
  names(lans) <- paste0(data$lan, " ", data$accounting_unit, " (", data$lan_code, ")")
  return(lans)
}

#' List all the queues in the job logs
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A named character vector of queues
#' @examples
#' \dontrun{
#' data <- getQueueList()
#' data
#' }

getQueueList <- function(){
  
  data <- hpclog %>% 
    select(queue) %>% 
    distinct() %>%
    arrange(queue) %>% 
    pull() 
  
  return(data)
}


## Parameterized queries ----------------

#' Return usage summary
#' 
#' @description 
#' Returns summary of usage between a specified start date and the
#' present. Usage is binned by month and tier. Additional filters can be
#' added using the projectcode and groups parameters. If a given query yields no
#' records, a NULL result is returned. 
#' 
#' This function is mostly used in conjunction with `utilChartServer` to
#' generate the total utilzation plots.
#'
#' @param start,end The start date and end dates to filter on. Jobs are filtered
#'   on end_datetm (i.e. when the job completes, not when it was queued or
#'   started.) Lan information is also mapped to the end_datetm field.
#' @param groups A character vector specifying one field to group by for
#'   summarizing, usually queue or tier
#'   
#' @return A tibble or NULL
#'
#' @examples
#' service_date <- lubridate::parse_date_time('2017-09', "ym")
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#' 
#' data <- getUsage(start='2022-06-20', end='2022-07-20', projectcode=RSC, groups='queue')
#' data
#' data <- getUsage(start='2022-06-20', end='2022-07-20', usercode=staylo, groups='project_name')
#' data
#' 
#' data1 <- .getUsage(start='2022-06-20', end='2022-07-20', usercode=staylo, groups='project_name')
#' data1

#' ## Get usage for a queue, grouped by project
#' data <- getUsage(start='2022-06-20', end='2022-07-20', queuename='sceaq', groups='Project')
#' data
#' ## Get usage for a queue, no grouping
#' data <- getUsage(start='2022-06-20', end='2022-07-20', queuename='sceaq')
#' data

.getUsage <- function(start, end=today()+1, projectcode=NULL, usercode=NULL, queuename=NULL, groups=NULL, threshold = 1000000){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    mutate(
      rundate = date_trunc('month', end_datetm),
      tier = case_when(
        queue == 'freeq' ~ 'Tier 1',
        queue == 'paidq' ~ 'Tier 2',
        queue == 'longq' ~ 'LongQ',
        queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
        TRUE ~ 'Tier 3'
      )
    ) %>%
    
    select(event_jobid, queue, ncpus, duration_min, start_datetm, end_datetm,
           units, rundate, tier, project_code, user_name)
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  data %<>%
    left_join((project %>%
                  select(project_code, project_name)), 
               by="project_code")
  
  data %<>%
    left_join((project_lan %>% 
                 select(project_code, lan_code)), 
              by = "project_code") %>%
    left_join((lan %>% 
                 mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>% 
                 select(lan_code, PI)), 
              by = "lan_code") %>% 
    left_join((users %>% 
                 select(user_email, department)), 
              by=c("PI"="user_email"))
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  if(!is.null(usercode)){
    
    user <- users %>%
      filter(user_code == usercode) %>%
      select(username) %>%
      pull()
    
    data %<>%
      filter(user_name == user)
  }
  
  if(!is.null(queuename)){
    data %<>%
      filter(queue %in% queuename)
  }

  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(is.null(groups) | !groups%in%colnames(data)) {
    data %<>% group_by(rundate)
  } else {
    data %<>% group_by(rundate, .data[[groups]])
  }
  
  data %<>%
    summarize(cpu_hours = (sum(ncpus * duration_min / 60, na.rm=TRUE)), 
              Usage = sum(units, na.rm = TRUE)) %>%
    arrange(rundate) %>% 
    collect() %>%
    mutate(rundate = as.Date(rundate))
}


getUsage <- function(start, end=today()+1, groups=NULL, ...){
  data <- annotateLogs(start, end, ...)
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(!is.null(groups) & !groups%in%colnames(data)) {
    message("groups is not in colnames(data)")
  } 

  if(is.null(groups) | !groups%in%colnames(data)) {
    data %<>% group_by(rundate)
  } else {
    data %<>% group_by(rundate, .data[[groups]])
  }
  
  data %<>%
    summarize(cpu_hours = (sum(ncpus * duration_min / 60, na.rm=TRUE)), 
              Usage = sum(units, na.rm = TRUE)) %>%
    arrange(rundate) %>% 
    collect() %>%
    mutate(rundate = as.Date(rundate))
  
  return(data)
}

#' Summarize usage
#' 
#' @description Create a summary table of usage, grouped by a given field. Used to produce
#'   a top chart
#'
#' @param start,end The start date and end dates to filter on. Jobs are filtered
#'   on end_datetm (i.e. when the job completes, not when it was queued or
#'   started.) Lan information is also mapped to the end_datetm field.
#' @param ... Parameters to be passed to annotateLogs
#' 
#' @return A tbl or NULL
#' 
#' @examples 
#' ## Summarize by user, no filter
#' data <- summarizeUsage(start='2022-06-20', end='2022-07-20', groups="User")
#' data
#' 
#' ## Summarize by user, filter on project
#' data1 <- summarizeUsage(start='2022-06-20', end='2022-07-20', groups="User", projectcode=RSC)
#' data1
#' 
#' ## Summarize by queue, filter on project
#' data2 <- summarizeUsage(start='2022-06-20', end='2022-07-20', groups="Queue", projectcode=RSC)
#' data2
#' 
#' ## Summarize by project, filter on user
#' data3 <- summarizeUsage(start='2022-06-20', end='2022-07-20', groups="Project", usercode=staylo)
#' data3
#' 
#' ## Summarize by Department
#' data4 <- summarizeUsage(start='2022-06-20', end='2022-07-20', groups="Department")
#' data4
#' 
#' ## No grouping
#' data5 <- summarizeUsage(start='2022-06-20', end='2022-07-20', queuename="sceaq", groups="User")
#' data5
summarizeUsage <- function(start, end, groups, ...){
  data <- annotateLogs(start, end, ...)
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  stopifnot(groups%in%colnames(data)) 

  data %<>%
    group_by(.data[[groups]]) %>% 
    summarize(Usage = sum(units, na.rm=TRUE),
              Cost = mycurrency(sum(units, na.rm=TRUE) * 0.0002 )) %>%
    # select(.data[[groups]], Usage, Cost )%>%
    # ungroup() %>%
    arrange(desc(Usage))
  
  data[[groups]] <- forcats::fct_reorder(data[[groups]], data$Usage)
  
  return(data)
}

#' Annotate logs
#' 
#' @description Annotate hpc logs with human readable metadata
#' 
#' @param ... Parameters to passed to filterLogs
#' 
#' @return A tbl or NULL
#' 
#' @examples 
#' data <- annotateLogs(start='2022-06-20', end='2022-07-20', projectcode=RSC)
#' data
annotateLogs <- function(start, end, interval='month', ...) {
  data <- filterLogs(start, end, ...) 
  
  ## Tier metadata
  data %<>%
    mutate(
      rundate = date_trunc(interval, end_datetm),
      Tier = case_when(
        queue == 'freeq' ~ 'Tier 1',
        queue == 'paidq' ~ 'Tier 2',
        queue == 'longq' ~ 'LongQ',
        queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
        TRUE ~ 'Tier 3'
      )
    ) %>% 
    rename("Queue"="queue")
  
  ## project name
  data %<>%
    left_join((project %>%
                 select(project_code, project_name)), 
              by="project_code") %>%
    rename("Project"="project_name")
  
  ## user_code and user name
  data %<>%
    left_join((users %>%
                 select(user_code, username, user_email)), 
              by=c("user_name"="username")
    ) %>% 
    collect() %>% 
    mutate(User = parseEmail(.data$user_email)) %>% 
    mutate(User = stringr::str_to_title(User))
  
  
  ## PI and department
  data %<>%
    collect() %>% 
    left_join((projectFilter(start=start, end=end)), by = "project_code") %>% 
    left_join((users %>% 
                 select(user_code, user_email) %>% 
                 rename("pi_email"="user_email") %>% 
                 collect()),
              by=c("pi_code"="user_code")
    ) %>% 
    mutate(department = replace(department, (department =="" | is.na(department)), "Unknown"),
           pi_email = parseEmail(pi_email)) %>% 
    rename("PI"="pi_email",
           "Department"='department')
  
}


#' Return filtered, annotated hpc logs
#'
#' @description Function for filtering hpc logs based on a variety of criteria.
#'
#' @param start,end The start date and end dates to filter on. Jobs are filtered
#'   on end_datetm (i.e. when the job completes, not when it was queued or
#'   started.) Lan information is also mapped to the end_datetm field.
#' @param projectcode,usercode,queuename A character vector specifying one or
#'   more project codes, user codes, or queues to filter on to filter on
#'
#' @return A tbl-Pool object or NULL
#'
#' @examples
#' data <- filterLogs(start='2022-06-20', end='2022-07-20', projectcode=RSC)
#' data
#' data <- filterLogs(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' data <- filterLogs(start='2022-06-20', end='2022-07-20', queuename='sceaq')
#' data

filterLogs <- function(start, end=today()+1, projectcode=NULL, usercode=NULL, queuename=NULL){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    select(event_jobid, queue, ncpus, duration_min, start_datetm, end_datetm,
           units, project_code, user_name)
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  if(!is.null(usercode)){
    
    userid <- users %>%
      filter(user_code %in% usercode) %>%
      select(username) %>%
      pull()
    
    data %<>%
      filter(user_name == userid)
  }
  
  if(!is.null(queuename)){
    data %<>%
      filter(queue %in% queuename)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  return(data)
}


#' Return usage
#'
#' @description A finer grained version of `getUsage`. This calculates
#'   usage per user, usually filtered by projectcode.If a given query
#'   yields no records, a NULL result is returned.
#'
#'   The output is usually further summarized and refined using
#'   `getUserUsage` or `getQueueUsage`.
#'
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code to
#'   filter on.
#' @param projectcode A character vector specifying the project codes
#'   to filter on
#' @param queuename A character vector specifying one or more queue names
#'   to filter on
#'
#' @return A tbl_Pool object or NULL
#'
#' @examples
#' data <- filterUsage(start='2022-06-20', end='2022-07-19', usercode=staylo, projectcode=RSC)
#' data
#' 
#' data <- filterUsage(start='2022-06-20', end='2022-07-19', projectcode=RSC, queuename = "paidq")
#' data

.filterUsage <- function(start, end, usercode=NULL, projectcode=NULL, queuename = NULL){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    select(queue, units, user_name, project_code)
  
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  if(!is.null(queuename)){
    data %<>%
      filter(queue %in% queuename)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(is.null(usercode)){
    data %<>%
      left_join(
        (users %>%
           select(username, user_email)
        ), 
        by=c("user_name"="username"))
  } else {
    username <- users %>% 
      filter(user_code %in% usercode) %>% 
      select(username) %>% 
      pull() %>% 
      unique ()
    
    data %<>%
      filter(user_name %in% username) %>% 
      left_join(
        (users %>%
           select(username, user_email, user_code) %>%
           filter(user_code %in% usercode)
        ), 
        by=c("user_name"="username"))
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  return(data)
  
}

#' Summarize usage by user
#'
#' @description Further refinement of `filterUsage`. Summarizes
#'   usage and cost per user, usually for a given project. Used to produce
#'   a top chart by user.
#'
#' @param start Start date
#' @param end End date
#' @param usernames A character vector specifying one or more usernames to
#'   filter on.
#' @param projectcode A character vector specifying one or more project codes
#'   to filter on
#' @param queuename A character vector specifying one or more queue names
#'   to filter on
#'
#' @return A tibble or NULL
#'
#' @examples
#'  RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#' 
#' data <- getUserUsage(start='2022-06-20', end='2022-07-20', usercode=staylo, projectcode=RSC)
#' data
#' 
.getUserUsage <- function(start, end, usercode=NULL, projectcode=NULL, queuename=NULL){
  data <- .filterUsage(start, end, usercode, projectcode, queuename)
  
  if(is.null(data)){
    return(NULL)
  }
  
  
  data %<>%
    group_by(user_name, user_email) %>%
    summarize(usage = sum(units, na.rm=TRUE),
              cost = sum(units, na.rm=TRUE) * 0.0002 ) %>%
    select(user_name, user_email, usage,cost )%>%
    collect() %>%
    ungroup() %>%
    arrange(desc(usage)) %>%
    mutate(user_name = forcats::fct_reorder(user_name, usage),
           cost = mycurrency(cost)) %>% 
    rename(User = user_name,
           Usage = usage,
           Cost = cost)
}


#' Count the active users
#'
#' @description Produces a table of the number of active users for a given date 
#'   interval, as well as the number of power users whose monthly usage exceeds the 
#'   specified threshold.
#'
#' @param start Start date
#' @param end End date
#' @param threshold An integer value specifiying the monthly usage threshold 
#'   over which a user is considered a power user.
#'   
#' @return A tibble or NULL
#'
#' @examples
#' data <- getActiveUsers(start="2022-06-20", end="2022-07-20")
#' data
#' 
getActiveUsers <- function(start, end, threshold = 100000){
  hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    mutate(
      rundate = date_trunc('month', end_datetm),
    ) %>%
    group_by(user_name, rundate) %>%
    summarise(usage = sum(units, na.rm=TRUE)) %>%
    
    group_by(rundate) %>%
    mutate(
      usertype = case_when(
        usage >= threshold ~ "Power users",
        usage > 0 ~ "Regular users"
        )
      ) %>%
    
    group_by(rundate, usertype) %>%
    summarize(count=n()) %>%
    arrange(desc(rundate)) %>%
    collect() %>%
    mutate(rundate = as.Date(rundate))
  }

#' Summarize usage by queue
#'
#' @description Further refinement of `filterUsage`. Summarizes
#'   usage and cost per queue, usually for a given project.Used to produce
#'   a top chart by queue.
#'
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 the user code to
#'   filter on.
#' @param projectcode A character vector specifying the project codes
#'   to filter on
#' @param queuename A character vector specifying one or more queue names
#'   to filter on
#'
#' @return A tibble or NULL
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- getQueueUsage(start="2022-06-20", end="2022-07-20", projectcode=RSC)
#' data
#'
.getQueueUsage <- function(start, end, usercode=NULL, projectcode=NULL, queuename=NULL){
  data <- .filterUsage(start, end, usercode, projectcode, queuename)
  
  if(is.null(data)){
    return(NULL)
  }
  
  data %<>%
    group_by(queue) %>%
    summarize(usage = sum(units, na.rm=TRUE),
              cost = sum(units, na.rm=TRUE) * 0.0002) %>%
    select(queue, usage, cost )%>%
    collect() %>%
    ungroup() %>%
    arrange(desc(usage)) %>%
    mutate(queue = forcats::fct_reorder(queue, usage),
           cost = mycurrency(cost)) %>% 
    rename(Queue = queue,
           Usage = usage,
           Cost =cost)
  
}

#' Summarize usage by project
#'
#' @description Summarizes usage and cost per project, for a given date
#'   range. Used to produce a top chart by project.
#'
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code
#'   to filter on
#' @param projectcode A character vector specifying the project codes
#'   to filter on
#' @param queuename A character vector specifying one or more queue names
#'   to filter on
#'   
#' @return A tibble or NULL
#'
#' @examples
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#' data <- getProjectUsage(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' 
#' projectcode <- c('207f23bf-acb6-4835-8bfe-142436acb58c', '9164fb2f-42f9-4075-a1f9-e5e52f22fcfc')
#' data <- getProjectUsage(start='2022-06-20', end='2022-07-20', projectcode=projectcode)
#' data
#' 
    
.getProjectUsage <- function(start, end, usercode=NULL, projectcode=NULL, queuename=NULL){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    left_join(project, by="project_code")
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  
  if(!is.null(usercode)){
    user <- users %>%
      filter(user_code == usercode) %>%
      select(username) %>%
      pull()
    
    data %<>%
      filter(user_name == user)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  
  if(!is.null(queuename)){
    data %<>%
      filter(queue %in% queuename)
  }
  
  if(countRecords(data)==0){
    return(NULL)
  }
  

  data %<>%
    select(project_name, units, end_datetm) %>%
    group_by(project_name) %>%
    summarize(usage = sum(units, na.rm=TRUE),
              cost = sum(units, na.rm=TRUE) * 0.0002) %>%
    collect() 
  
  data %<>%
    tidyr::replace_na(list(project_name="Unknown")) %>%
    ungroup() %>%
    arrange(desc(usage)) %>%
    mutate(project_name = forcats::fct_reorder(project_name, usage),
           cost = mycurrency(cost)) %>% 
    rename(Project = project_name,
           Usage = usage,
           Cost = cost)
}

#' Summarize usage by department
#'
#' @description Summarizes usage and cost per department, for a given date
#'   range. Used to produce a top chart by department
#'
#' @param start Start date
#' @param end End date
#'
#' @return A tibble or NULL
#'
#' @examples
#' data <- getDeptUsage(start='2022-06-20', end='2022-07-20')
#' data
#' data1 <- .getDeptUsage(start='2022-06-20', end='2022-07-20')
#' data1

..getDeptUsage <- function(start, end,...){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>% 
    collect() %>%
    left_join(projectFilter(start=start, end=end,...), by='project_code') %>% 
    select(department, units, end_datetm, user_name) %>%
    group_by(department) %>%
    summarize(usage = sum(units, na.rm=TRUE)) %>%
    mutate(department = replace(department, (department =="" | is.na(department)), "Unknown")) %>%
    ungroup() %>%
    arrange(desc(usage)) %>%
    mutate(department = forcats::fct_reorder(department, usage)) %>% 
    rename(Department = department,
           Usage = usage) 
}
    
.getDeptUsage <- function(start, end){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>% 
    left_join(
      (project_lan %>% filter(effective_start_date < to_date(end, 'yyyy-MM-DD') &
                                effective_end_date >= to_date(start, 'yyyy-MM-DD'))),
      by = "project_code") %>%
    left_join(
      (lan %>% mutate(PI = coalesce(owner_email, pi_email_or_group_id))),
      by = "lan_code"
    ) %>%
    left_join(users, by=c("PI"="user_email")) %>%
    select(department, units, end_datetm, user_name) %>%
    group_by(department) %>%
    summarize(usage = sum(units, na.rm=TRUE)) %>%
    collect() %>%
    mutate(department = replace(department, (department =="" | is.na(department)), "Unknown")) %>%
    ungroup() %>%
    arrange(desc(usage)) %>%
    mutate(department = forcats::fct_reorder(department, usage)) %>% 
    rename(Department = department,
           Usage = usage) 
}

#' Get data on projects and their corresponding LANs
#'
#' @description Returns a data table containing the record of the specified
#'   project from project table in registry joined to relevant LAN information
#'   associated with that project. Designed for use in the users tab to show
#'   project-LAN associations that are available to the user.
#'
#' @param projectcode A character vector  specifying the project code(s)
#'   to filter on.
#' @param nolan Boolean switch whether or not to include LAN associations   
#'
#' @return A tibble with meta data on projects along with (optionally) associated LANs
#'
#' @examples
#'
#' data <- getProjectLanInfo(projectcode = RSC)
#' data
#'

getProjectLanInfo <- function(projectcode, nolan=FALSE){
  
  data <- project %>% 
    filter(project_code %in% projectcode) %>% 
    select(project_code, project_name, project_created_datetm, project_updated_datetm) 

  if(nolan){
    data %<>% collect()
    return(data)
  }
  
  landata <- getLanInfo()
    
  data %<>% 
    left_join(project_lan, by = "project_code") %>%
    left_join(landata, by = "lan_code") %>%
    select(project_code, project_name, lan, accounting_unit, PI, expiration_date,
           effective_start_date, effective_end_date, create_datetm, update_datetm,
           project_created_datetm, project_updated_datetm) %>%
    arrange(project_name) %>%
    collect()
  
  return(data)
}

#' Get summary information describing a given user
#'
#' @description Returns a data table detailing information relating to a given
#'   user, including the user id, user email, department, and job title.
#'
#' @param usercode A character vector specifying the user code(s)
#'   to filter on.
#'   
#' @return A tibble
#' 
#' @examples 
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#' 
#' data <- getUserInfo(usercode = staylo)
#' data
#' 

getUserInfo <- function(usercode){
  data <- users %>%
    filter(user_code %in% usercode) %>%
    collect()
  
  uname <- gsub("(.+)\\.(.+)@.+", "\\2, \\1", data$user_email) %>%
    stringr::str_to_title()
  
  data %<>%
    mutate(user = uname) %>% 
    relocate(user) %>% 
    relocate(user_code, .after = job_title) %>% 
    arrange(user)
  
  return(data)
}

#' Get summary information describing a given LAN
#'
#' @description Returns a data table detailing information relating to a given
#'   LAN, including the LAN, accounting unit, PI, and expiration.
#'
#' @param lancode A character vector specifying the lan code(s)
#'   to filter on.
#'   
#' @return A tibble
#' 
#' @examples 
#' data <- getLanInfo(lancode = RSClan)
#' data
#' 

getLanInfo <- function(lancode=NULL){
  data <- lan 
  
  if(!is.null(lancode)){
    data %<>%
      filter(lan_code %in% lancode)
  }
  
  data %<>% 
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>% 
    select(lan_code, lan, accounting_unit, PI, expiration_date) 
  
  return(data)
}

#' Generate a set of associated codes
#'
#' @description Returns a data table with a set of associated project, lan, pi
#'   and department codes. The table can be filtered according to any of the
#'   afore-mentioned fields in order to generate sets of related codes.
#'   Additionally, will filter on effective project-lan association dates to
#'   only show data valid during a specified time interval. This convenience
#'   function is useful for passing in sets of codes to be used in other query
#'   and filtering functions.
#'
#' @param start,end Start and end dates for effective project-lan associations
#' @param projectcode,lancode,picode,departmentcode A vector of codes for
#'   filtering the associations
#'
#' @return A tibble with several columns containing codes pertaining to the
#'   defined associations
#'
#' @examples
#' data <- projectFilter(start = "2022-06-20", end = "2022-07-20", picode=staylo)
#' data
#' data <- projectFilter(start = "2022-06-20", end = "2022-07-20", queuename="sceaq")
#' data
#' 

projectFilter <- function(start=service_date, 
                          end=today(), 
                          projectcode=NULL, 
                          lancode=NULL, 
                          picode=NULL, 
                          departmentcode=NULL,
                          queuename=NULL) {
  data <- project_lan %>% 
    filter(effective_end_date >= start &
             effective_start_date < end
    ) %>% 
    select(project_code, lan_code)
  
  investigator <- lan %>% 
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
    select(PI, lan_code) %>% 
    left_join(users, by=c("PI"="user_email")) %>% 
    select(user_code, department, lan_code) %>% 
    rename(pi_code = user_code)
  
  data %<>%
    left_join(investigator, by="lan_code")
  
  if(!is.null(projectcode)) {
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  if(!is.null(lancode)) {
    data %<>%
      filter(lan_code %in% lancode)
  }
  
  if(!is.null(picode)) {
    data %<>%
      filter(pi_code %in% picode)
  }
  
  if(!is.null(departmentcode)) {
    data %<>%
      filter(department %in% departmentcode)
  }
  
  if(!is.null(queuename)){
    queuedata <- hpclog %>% 
      filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
               end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
      filter(queue %in% queuename) %>% 
      select(project_code) %>% 
      distinct() %>% 
      pull()
    
    data %<>%
      filter(project_code %in% queuedata)
  }
  
  data %<>% collect()
  return(data)
}


#' Generate a set of user codes
#' 
#' @description Returns a data table with a set of associated project and user
#'   codes. The table can be filtered according to any of the afore-mentioned
#'   fields in order to generate sets of related codes. Additionally, will
#'   filter on effective project-user association dates to only show data valid
#'   during a specified time interval. Note however, that the project-user
#'   association table underlying this function was created on 2022-04-29, well
#'   after the implementation of the HPC core and the use of project codes. Thus
#'   the `create_datetm` field is not an exact proxy for an `effective_datetm`
#'   stamp, which in many cases would extend back to 2020-08. Thus if a value is
#'   supplied to `end` that is earlier than `cli_date`, the value for `end` will
#'   be adjusted. This convenience function is useful for passing in sets of
#'   codes to be used in other query and filtering functions.
#'
#' @param start,end Start and end dates for effective project-lan associations
#' @param projectcode,usercode A vector of codes for filtering the associations
#'
#' @return A tibble with several columns containing codes pertaining to the
#'   defined associations
#'
#' @examples
#' data <- userFilter(start = "2022-06-20", end = "2022-07-20", projectcode=RSC)
#' data
#' data <- userFilter(start = "2022-06-20", end = "2022-07-20", userid="staylo")
#' data

userFilter <- function(start=cli_date, end=today(), usercode = NULL, projectcode=NULL, userid=NULL) {
  
  if(end <= cli_date) {
    end <- cli_date + 1
  }

  data <- project_user %>% 
    filter(expiration_date >= start &
             create_datetm < end
    ) 
  
  if(!is.null(usercode)){
    data %<>%
      filter(user_code %in% usercode)
  }
  
  if(!is.null(projectcode)){
    data %<>% 
      filter(project_code %in% projectcode) 
  }
  
  if(!is.null(userid)){
    userdata <- users %>% 
      filter(username %in% userid) %>% 
      select(user_code) %>% 
      pull()
    
    data %<>%
      filter(user_code %in% userdata)
  }
  
  data %<>% collect()
  
  return(data)
}