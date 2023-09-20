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
#'   }
#' @examples
#' data <- selectChoices("User")
#' data
#' 
#' data <- selectChoices("Project")
#' data

selectChoices <- function(x){
  
  stopifnot(x %in% c("User", "Project", "Investigator", "Department", "Usage", "LAN", "Queue"))
  
  selectionChoices <- switch(
    x,
    "User" =  getUserList(),
    "Project" = getProjectList(),
    "Investigator" = getUserList(projectFilter() %>% pull(pi_code)),
    "Department" = getDeptList(),
    "LAN" = getLanList(),
    "Queue" = getQueueList(),
    NULL
  )
  
  selectionDefault <- switch(
    x,
    "User" =  staylo,
    "Project" = RSC,
    "Investigator" = staylo,
    "Department" = 'Research Scientific Computing',
    "LAN" = RSClan,
    "Queue" = "sceaq",
    NULL
  )
  
  return(
    list(
      selectionChoices, 
      selectionDefault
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

##' Clean summarized logs
##'
##' @description  Several data transformations cannot be performed on the
##'   Postgres server side. To speed data queries, the data should be pulled
##'   after aggregation. This helper function performs some final data
##'   transformations after aggregation. Used within `getUsage` and `summarizeUsage`
##'   
##' @param data A tbl of summarized log data
##' 
##' @return A tbl_df
##' 
cleanLog <- function(data){
  data %<>%
    mutate(across(matches("User"), ~parseEmail(.))) %>% 
    mutate(across(matches("PI"), ~parseEmail(.))) %>% 
    mutate(across(matches("Department"), ~replace(., (. =="" | is.na(.)), "Unknown"))) %>% 
    mutate(across(matches("Project"), ~replace(., (. =="" | is.na(.)), "Unknown"))) %>%
    mutate(across(matches("PI"), ~replace(., (. =="" | is.na(.)), "Unknown"))) %>% 
    mutate(across(matches("Cost"), ~mycurrency(.)))
    
    return(data)
}

#' Calculate billing cycle
#'
#' @description Calculate the billing cycle of a job based on the end_datetm
#'   field. Ideally this function should be translatable by dbplyr in SQL and
#'   run on the server side.
#'   
#' @param data A tbl_lazy object
#' @param field A field containing the job date to parse
#' 
#' @return A tbl_lazy object with new billing_cycle field
#' 
#' @examples 
#' dates <- hpclog %>% select(end_datetm)
#' 
#' foo <- billingCycle(hpclog)
#' foo
#'
#' bar <- hpclog %>% select(end_datetm) %>% mutate(billing_date =.billingCycle(end_datetm)) %>% show_query()
#' bar



billingCycle <- function(data, field) {
  data <- data %>%
    mutate(day = lubridate::day(end_datetm),
           month = lubridate::month(end_datetm),
           year = lubridate::year(end_datetm)) %>% 
    mutate(billing_month = ifelse(day >=20, month+1, month))  %>% 
    mutate(rundate = TO_DATE(paste(year, billing_month, '20', sep="-"), 'yyyy-mm-dd')) %>% 
    select(-c(day, month, year, billing_month))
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

#' Count total investigators  in the database
#'
#' Convenience function for counting the total number of Investigators
#' associated with LANs in the lans table
#'
#' @return A numeric vector of length 1
#' @examples
#' \dontrun{
#' data <- getTotalPIs()
#' data
#' }

getTotalPIs <- function() {
  totaldept <- projectFilter() %>% 
    pull(pi_code) %>% 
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
  
  ## Collect all users in the registry
  data <- users %>%
    select(user_code, username, user_email) %>%
    arrange(username) %>%
    collect() 
  
  ## Optionally select a subset of users. Useful for returning e.g. metadata on investigators
  if(!is.null(usercode)){
    data %<>%
      filter(user_code %in% usercode)
  }
  
  ## Return a named vector. Values are the usercode, names contain pretty name,
  ## userid (username), and usercode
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
#' @param projectcode,lancode,picode,departmentcode,queuename A vector of codes for
#'   filtering the associations
#'
#' @return A tbl_lazy object with several columns containing codes pertaining to the
#'   defined associations
#'
#' @examples
#' data <- projectFilter(start = "2022-06-20", end = "2022-07-20", picode=staylo)
#' data
#' data <- projectFilter(start = "2022-06-20", end = "2022-07-20", queuename="sceaq")
#' data
#' 
#' data <- projectFilter(start = "2022-06-20", end = "2022-07-20")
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
      filter(end_datetm >= TO_DATE(start, 'yyyy-MM-DD') & 
               end_datetm < TO_DATE(end, 'yyyy-MM-DD')) %>%
      filter(queue %in% queuename) %>% 
      select(project_code) %>% 
      distinct() %>% 
      pull()
    
    data %<>%
      filter(project_code %in% queuedata)
  }
  
  # data %<>% collect()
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
#' @param projectcode,usercode,userid A vector of codes for filtering the associations
#'
#' @return A tbl_lazy object with several columns containing codes pertaining to the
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
  
  # data %<>% collect()
  
  return(data)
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
#' @return A tbl-lazy object or NULL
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
    filter(end_datetm >= TO_DATE(start, 'yyyy-MM-DD') & 
             end_datetm < TO_DATE(end, 'yyyy-MM-DD')) %>%
    select(event_jobid, queue, ncpus, duration_min, start_datetm, end_datetm,
           units, project_code, user_name, account)
  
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

#' Annotate logs
#'
#' @description Annotate hpc logs with human readable metadata
#'
#' @param start,end The start date and end dates to filter on. Jobs are filtered
#'   on end_datetm (i.e. when the job completes, not when it was queued or
#'   started.) Lan information is also mapped to the end_datetm field.
#' @param interval A character string with value of either `week`, `month`, or
#'   `year`. Used to determine the time interval to aggregate and summarize
#'   logs.
#' @param ... Parameters to passed to filterLogs
#'
#' @return A tbl_lzy object or NULL
#'
#' @examples
#' data1 <- annotateLogs(start='2022-06-20', end='2022-06-21', projectcode=RSC)
#' data1
#' data2 <- annotateLogs(start='2022-06-20', end='2022-06-21', projectcode=RSC, interval='year')
#' data2
#' data3 <- annotateLogs(start='2020-06-20', end='2022-07-20')
#' data3
#' 
#' ## Make sure no duplication over LAN boundaries
#' start <- '2023-08-30'
#' end <- '2023-09-01'
#' projectcode <- '9e1e1ca0-127c-4d1c-b021-aeedac3115cb'
#' logs <- filterLogs(start=start, end=end, projectcode=projectcode)
#' data4 <- annotateLogs(start=start, end=end, projectcode=projectcode, interval='Billing')
#' data4
#' 
#' ## Compare billing totals
#' start <- "2023-07-20"
#' end <- "2023-08-20"
#' logs <- filterLogs(start=start, end=end, projectcode=RSC)
#' data5 <- annotateLogs(start=start, end=end, projectcode=RSC)
#' data5
#' 
#' ## Examine all dates
#' start <- service_date
#' end <- today()
#' logs <- filterLogs (start, end)
#' data6 <- .annotateLogs(start, end)
#' 

annotateLogs <- function(start, end, interval='Month', ...) {
  stopifnot(interval %in% c("Week", "Month", "Year", "Billing"))
  
  data <- filterLogs(start, end, ...)
  
  if(is.null(data)){
    return(NULL)
  }
  
  ## Calculate rundate based in interval;
  if(interval == 'Billing'){
    data %<>% billingCycle()
  } else {
    data %<>%
      mutate(rundate = DATE_TRUNC(interval, end_datetm))
  }
  
  ## Calculate tier based on queue
  ## rename queue field
  data %<>%
    mutate(
      Tier = case_when(
        queue == 'freeq' ~ 'Tier 1',
        queue == 'paidq' ~ 'Tier 2',
        queue == 'longq' ~ 'LongQ',
        queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
        TRUE ~ 'Tier 3'
      )
    ) %>% 
    rename("Queue"="queue")
  
  ## Join to project table to add Project field containing project pretty name
  data %<>%
    left_join((project %>%
                 select(project_code, project_name)), 
              by="project_code") %>%
    rename("Project"="project_name")
  
  ## Join to user table to add user_code, username, and user_email
  data %<>%
    left_join((users %>%
                 select(user_code, username, user_email)), 
              by=c("user_name"="username")
    ) %>%
    mutate(User = user_email) %>% 
    mutate(User = coalesce(User, user_name))

  ## Filter valid lan codes
  validlan <- project_lan %>% 
    right_join(
      (lan %>%
         filter(lan_validated_yn == "Y") %>% 
         select(lan_code)), 
      by="lan_code")
  
  ## Join data to valid lancodes and filter such that job end date is within the
  ## effective range of the project-lan association. Jobs submitted before
  ## core_date will not have valid project-lan associations but should not be
  ## excluded
  data %<>%
    left_join(validlan, by = "project_code") %>%
    filter(is.na(Project) ||
             (floor_date(end_datetm, unit='day') >= effective_start_date &&
             floor_date(end_datetm, unit='day') <= effective_end_date)) %>%
    select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date))
  
  # data %<>% 
  #   left_join(validlan, by = "project_code") 
  # 
  # d1 <- data %>% 
  #   filter(is.na(Project))
  # 
  # d2 <- data %>%
  #   filter(floor_date(end_datetm, unit='day') >= effective_start_date &
  #            floor_date(end_datetm, unit='day') <= effective_end_date) 
  # 
  # data <- union(d1, d2) %>% 
  #   select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date))
  
 
  ## Some projects have project-lan associations with the same expiration. Apply
  ## rank ordering on the one with the most recent creation date and take the
  ## top.
  # data %<>% 
  #   group_by(event_jobid) %>% 
  #   mutate(rank = row_number(create_datetm)) %>% 
  #   ungroup() %>% 
  #   filter(rank == 1 || is.na(rank)) %>% 
  #   select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date, rank))
  
  
  
  ## Join to results of project filter to get pi_code
  data %<>%
    left_join(projectFilter(start=start, end=end), by=c("lan_code", "project_code"))
  
  ## Join to users table to get PI name and department
  data %<>%
    left_join((users %>% 
                 select(user_code, user_email) %>% 
                 rename("pi_email"="user_email")), 
              by=c("pi_code"="user_code")) %>% 
    mutate(account = stringr::str_remove_all(account, "[^[:alnum:]]")) %>% 
    mutate(PI = coalesce(pi_email, account)) %>% 
    rename("Department"='department') %>% 
    select(-pi_email)

    return(data)
}

.annotateLogs <- function(start, end, interval='Month', ...) {
  stopifnot(interval %in% c("Week", "Month", "Year", "Billing"))
  
  data <- filterLogs(start, end, ...)
  
  if(is.null(data)){
    return(NULL)
  }
  
  ## Calculate rundate based in interval;
  if(interval == 'Billing'){
    data %<>% billingCycle()
  } else {
    data %<>%
      mutate(rundate = DATE_TRUNC(interval, end_datetm))
  }
  
  ## Calculate tier based on queue
  ## rename queue field
  data %<>%
    mutate(
      Tier = case_when(
        queue == 'freeq' ~ 'Tier 1',
        queue == 'paidq' ~ 'Tier 2',
        queue == 'longq' ~ 'LongQ',
        queue %in% c('testq', 'highmemq', 'gpuq', 'gpoq', 'workq') ~ 'Legacy',
        TRUE ~ 'Tier 3'
      )
    ) %>% 
    rename("Queue"="queue")
  
  ## Join to project table to add Project field containing project pretty name
  data %<>%
    left_join((project %>%
                 select(project_code, project_name)), 
              by="project_code") %>%
    rename("Project"="project_name")
  
  ## Join to user table to add user_code, username, and user_email
  data %<>%
    left_join((users %>%
                 select(user_code, username, user_email)), 
              by=c("user_name"="username")
    ) %>%
    mutate(User = user_email) %>% 
    mutate(User = coalesce(User, user_name))
  
  ## Filter valid lan codes
  validlan <- project_lan %>% 
    right_join(
      (lan %>%
         filter(lan_validated_yn == "Y") %>% 
         select(lan_code)), 
      by="lan_code")
  
  ## Join data to valid lancodes and filter such that job end date is within the
  ## effective range of the project-lan association. Jobs submitted before
  ## core_date will not have valid project-lan associations but should not be
  ## excluded
  # data %<>%
  #   left_join(validlan, by = "project_code") %>%
  #   filter(is.na(Project) ||
  #            (floor_date(end_datetm, unit='day') >= effective_start_date &&
  #               floor_date(end_datetm, unit='day') <= effective_end_date)) %>%
  #   select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date))
  
  data %<>%
    left_join(validlan, by = "project_code")

  d1 <- data %>%
    filter(is.na(Project))%>%
    select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date))

  d2 <- data %>%
    filter(floor_date(end_datetm, unit='day') >= effective_start_date &
             floor_date(end_datetm, unit='day') <= effective_end_date) %>%
    select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date)) %>% 
    left_join(projectFilter(start=start, end=end), by=c("lan_code", "project_code")) %>% 
    left_join((users %>% 
                 select(user_code, user_email) %>% 
                 rename("pi_email"="user_email")), 
              by=c("pi_code"="user_code"))
    

  data <- union(d1, d2)
  #   select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date))
  
  
  ## Some projects have project-lan associations with the same expiration. Apply
  ## rank ordering on the one with the most recent creation date and take the
  ## top.
  # data %<>% 
  #   group_by(event_jobid) %>% 
  #   mutate(rank = row_number(create_datetm)) %>% 
  #   ungroup() %>% 
  #   filter(rank == 1 || is.na(rank)) %>% 
  #   select(-c(update_datetm, create_datetm, effective_end_date, effective_start_date, rank))
  
  
  
  ## Join to results of project filter to get pi_code
  # data %<>%
  #   left_join(projectFilter(start=start, end=end), by=c("lan_code", "project_code"))
  
  ## Join to users table to get PI name and department
  data %<>%
    # left_join((users %>% 
    #              select(user_code, user_email) %>% 
    #              rename("pi_email"="user_email")), 
    #           by=c("pi_code"="user_code")) %>% 
    mutate(account = stringr::str_remove_all(account, "[^[:alnum:]]")) %>% 
    mutate(PI = coalesce(pi_email, account)) %>% 
    rename("Department"='department') %>% 
    select(-pi_email)
  
  return(data)
}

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
#' @param logs A tbl_lazy object of annotated logs, usually generated by `annotateLogs`
#' @param groups A character vector specifying one field to group by for
#'   summarizing, usually queue or tier
#'   
#' @return A tbl_df object or NULL
#'
#' @examples
#' logs <- annotateLogs(start='2022-06-20', end='2022-07-20', projectcode=RSC)
#' 
#' data <- getUsage(logs, groups='Queue')
#' data
#' data <- getUsage(logs, groups='User')
#' data
#' data <- getUsage(logs, groups='User')
#' data
#' 
#' logs <- annotateLogs(start='2018-06-20', end='2018-07-20')
#' data <- getUsage(logs, groups='User')
#' data
#' data <- getUsage(logs, groups='Department')
#' data

getUsage <- function(logs=NULL, groups=NULL){
  
  stopifnot(!is.reactive(groups))
  stopifnot(!is.reactive(logs))
  
  ## Return NULL if logs are empty 
  if(is.null(logs)){
    return(NULL)
  }
  
  ## Check if the data can be grouped by the value in groups parameter
  if(!is.null(groups) && !groups%in%colnames(logs)) {
    message("groups is not in colnames(logs)")
  }
  
  ## Group by rundate, and optionally the groups parameter
  data <- logs
  if(is.null(groups) || !groups%in%colnames(logs)) {
    data %<>% group_by(rundate)
  } else {
    data %<>% group_by(rundate, .data[[groups]])
  }
  
  ## Aggregate the data to show cpu_hours and usage across rundate and groups
  data %<>%
    summarize(cpu_hours = (sum(ncpus * duration_min / 60, na.rm=TRUE)), 
              Usage = sum(units, na.rm = TRUE),
              Cost = sum(units, na.rm=TRUE) * 0.0002 ) %>%
    arrange(rundate) %>% 
    collect() %>%
    mutate(rundate = as.Date(rundate)) %>% 
    cleanLog()

  return(data)
}

#' Summarize usage
#' 
#' @description Create a summary table of usage, grouped by a given field. Used to produce
#'   a top chart
#'
#' @param logs A tbl_lazy object of annotated logs, usually generated by `annotateLogs`
#' @param groups A character vector specifying one field to group by for
#'   summarizing, usually queue or tier
#' 
#' @return A tbl or NULL
#' 
#' @examples 
#' logs <- annotateLogs(start='2022-06-20', end='2022-07-20', projectcode=RSC)
#' 
#' ## Summarize by user
#' data <- summarizeUsage(logs, groups="User")
#' data
#' 
#' ## Summarize by queue, filter on project
#' data2 <- summarizeUsage(logs, groups="Queue")
#' data2
#' 
#' ## Summarize by project
#' data3 <- summarizeUsage(logs, groups="Project")
#' data3
#' 
#' ## Summarize by Department
#' data4 <- summarizeUsage(logs, groups="Department")
#' data4
#' 
#' ## No grouping
#' data5 <- summarizeUsage(logs, groups=NULL)
#' data5
summarizeUsage <- function(logs, groups){
  if(is.null(logs)){
    return(NULL)
  }
  
  if(groups=="none" || is.null(groups)){
    validate("No grouping specified")
  }
  
  stopifnot(groups%in%colnames(logs)) 

  data <- logs %>%
    group_by(.data[[groups]]) %>% 
    summarize(Usage = sum(units, na.rm=TRUE),
              Cost = sum(units, na.rm=TRUE) * 0.0002 ) %>%
    arrange(desc(Usage)) %>% 
    collect() %>% 
    cleanLog()
  
  data[[groups]] <- forcats::fct_reorder(data[[groups]], data$Usage)
  
  return(data)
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
    filter(end_datetm >= TO_DATE(start, 'yyyy-MM-DD') & 
             end_datetm < TO_DATE(end, 'yyyy-MM-DD')) %>%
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
#' @return A tbl_df with meta data on projects along with (optionally) associated LANs
#'
#' @examples
#'
#' data <- getProjectLanInfo(projectcode = RSC)
#' data
#'
getProjectLanInfo <- function(projectcode, lancode=NULL, nolan=FALSE){
  
  data <- project %>% 
    filter(project_code %in% projectcode) %>% 
    select(project_code, project_name, project_created_datetm, project_updated_datetm) 

  if(nolan){
    data %<>% collect()
    return(data)
  }
  
  landata <- getLanInfo()
    
  data %<>% 
    left_join(project_lan, by = "project_code")
  
  if(!is.null(lancode)){
    data %<>%
      filter(lan_code %in% lancode)
  }
  
  data %<>%
    inner_join(landata, by = "lan_code") %>%
    select(project_code, project_name, lan, accounting_unit, PI, expiration_date,
           effective_start_date, effective_end_date, create_datetm, update_datetm,
           lan_validated_yn,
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
  data <- lan %>% 
    filter(lan_validated_yn == "Y") %>% 
    filter(!is.na(lan_validated_yn))

  if(!is.null(lancode)){
    data %<>%
      filter(lan_code %in% lancode)
  }
  
  data %<>% 
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>% 
    select(lan_code, lan, accounting_unit, PI, expiration_date, lan_validated_yn) 
  
  return(data)
}

#' Populate Info boxes on subtabs
#'
#' @description Helper function that parses the hpclogs for metadata related to
#'   the major components of the backend (i.e. users, projects, LANs, etc). Used
#'   to populate the info boxes on each sub tab of the interface.
#'
#' @param tabname A character vector specifying the subject of an individual
#'   tab, and thus dictating what information to parse and pass along.
#' @param usercode Parameter to be passed to underlying getUserInfo function.
#'   
#' @return An HTML string
#'   
#' @examples 
#' data <- parseInfo(tabname = "User", usercode=staylo)
#' 
parseInfo <- function(tabname, usercode=NULL, projectcode=NULL, picode=NULL, lancode=NULL) {
  stopifnot(tabname %in% c("User", "Project", "Investigator", "LAN", "Department", "Queue"))
  
  if(tabname == "User" & !is.null(usercode)){
    userInfo <- getUserInfo(usercode)
    
    str1 <- paste0("<h4>User ID:</h4> ", userInfo$username)
    str2 <- paste0("<h4>User email:</h4> ",userInfo$user_email)
    str3 <- paste0("<h4>Department:</h4> ",userInfo$department)
    str4 <- paste0("<h4>Title:</h4> ",userInfo$job_title)
    str5 <- paste0("<h4>User code:</h4> ",userInfo$user_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  if(tabname == "Project" & !is.null(projectcode)){
    projectInfo <- getProjectLanInfo(projectcode=projectcode, nolan=TRUE)
    
    str1 <- paste0("<h4>Project Name:</h4> ",projectInfo$project_name)
    str2 <- paste0("<h4>Project Code:</h4> ",projectInfo$project_code)
    str3 <- paste0("<h4>Date project created:</h4> ",projectInfo$project_created_datetm)
    str4 <- paste0("<h4>Date project modified:</h4> ",projectInfo$project_updated_datetm)
    
    return(HTML(paste(str1, str2, str3, str4, sep='<br/>')))
  }
  
  if(tabname == "Investigator" & !is.null(picode)){
    userInfo <- getUserInfo(usercode=picode)
    
    str1 <- paste0("<h4>User ID:</h4> ", userInfo$username)
    str2 <- paste0("<h4>User email:</h4> ",userInfo$user_email)
    str3 <- paste0("<h4>Department:</h4> ",userInfo$department)
    str4 <- paste0("<h4>Title:</h4> ",userInfo$job_title)
    str5 <- paste0("<h4>User code:</h4> ",userInfo$user_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  if(tabname == "LAN" & !is.null(lancode)){
    lanInfo <- getLanInfo(lancode = lancode)
    
    str1 <- paste0("<h4>LAN ID:</h4> ", userInfo$lan)
    str2 <- paste0("<h4>Accounting Unit:</h4> ",userInfo$accounting_unit)
    str3 <- paste0("<h4>Owner:</h4> ",userInfo$PI)
    str4 <- paste0("<h4>Expiration:</h4> ",userInfo$expiration_date)
    str5 <- paste0("<h4>LAN code:</h4> ",userInfo$lan_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  
  return (HTML("No data"))
}
