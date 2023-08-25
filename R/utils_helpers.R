# These files are auto-sourced by the package
# source("R/dbconnection.R")

## Initial variables ----------------
service_date <- lubridate::parse_date_time('2017-09', "ym")
core_date <- lubridate::parse_date_time('2020-08', "ym")
RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"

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

selectChoices <- function(x){
  
  stopifnot(x %in% c("User", "Project", "Investigator", "Department"))
  
  selectionChoices <- switch(x,
                             "User" =  getUserList(),
                             "Project" = getProjectList(),
                             "Investigator" = setNames(getPIList()$user_code, getPIList()$PI.name),
                             "Department" = getDeptList()
  )
  
  selectionDefault <- switch(x,
                             "User" =  staylo,
                             "Project" = RSC,
                             "Investigator" = staylo,
                             "Department" = 'Research Scientific Computing'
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
                                    None = "none")
  )
  
  groupDefault <- switch(x,
                         "User" =  "project_name",
                         "Project" = "queue",
                         "Investigator" = "project_name",
                         "Department" = "project_name"
  )
  
  return(
    list(
      selectionChoices, selectionDefault, groupChoices, groupDefault
    )
  )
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
#' getProjectList()
#' }

getProjectList <- function(){
  data <- project %>%
    select(project_name, project_code) %>%
    arrange(project_name) %>%
    collect() %>%
    tibble::deframe()
}


#' List all the users in the users registry
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A named character vector of user codes
#' @examples
#' \dontrun{
#' getUserList()
#' }

getUserList <- function(){
  data <- users %>%
    select(user_code, username, user_email) %>%
    arrange(username) %>%
    collect() 
  
  
  user.name <- gsub("(.+)@.+", "\\1", data$user_email)
  name <- paste0(data$username, " (", user.name, ")")
  usercode <- data$user_code
  names(usercode) <- name
  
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

#' List all the PIs associated with any project
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A dataframe of PI names, codes, departments, etc
#' @examples
#' \dontrun{
#' getPIList()
#' }

getPIList <- function() {
  data <- lan %>%
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
    select(PI) %>%
    distinct() %>%
    left_join(users, by=c("PI"="user_email")) %>%
    filter(!is.na(user_code)) %>% 
    collect() %>%
    mutate(PI.name = gsub("(.+)@.+", "\\1", PI)) %>% 
    arrange(PI)
}

## Parameterized queries ----------------

#' Return utilization summary
#' 
#' @description 
#' Returns summary of utilization between a specified start date and the
#' present. Utilization is binned by month and tier. Additional filters can be
#' added using the projectcode and groups parameters. If a given query yields no
#' records, a NULL result is returned. 
#' 
#' This function is mostly used in conjunction with `utilChartServer` to
#' generate the total utilzation plots.
#'
#' @param start The start date, usually the date Cybertron went in service, or
#'   the date when the core was formed
#' @param end End date
#' @param projectcode A character vector specifying one or more project codes
#'   to filter on
#' @param usercode A character vector of length 1 specifying the user code
#'   to filter on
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
#' data <- getUtilization(start='2022-06-20', end='2022-07-20', projectcode=RSC, groups='queue')
#' data
#' data <- getUtilization(start='2022-06-20', end='2022-07-20', usercode=staylo, groups='project_name')
#' data


getUtilization <- function(start, end=today()+1, projectcode=NULL, usercode=NULL, groups=NULL, threshold = 1000000){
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
              Utilization = sum(units, na.rm = TRUE)) %>%
    arrange(rundate) %>% 
    collect() %>%
    mutate(rundate = as.Date(rundate))
}


#' Return utilization
#'
#' @description A finer grained version of `getUtilization`. This calculates
#'   utilization per user, usually filtered by projectcode.If a given query
#'   yields no records, a NULL result is returned.
#'
#'   The output is usually further summarized and refined using
#'   `getUserUtilization` or `getQueueUtilization`.
#'
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code to
#'   filter on.
#' @param projectcode A character vector specifying the project codes
#'   to filter on
#'
#' @return A tibble or NULL
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- filterUtilization(start='2022-06-20', end='2022-07-19', usercode=staylo, projectcode=RSC)
#' data

filterUtilization <- function(start, end, usercode=NULL, projectcode=NULL){
  data <- hpclog %>%
    filter(end_datetm >= to_date(start, 'yyyy-MM-DD') & 
             end_datetm < to_date(end, 'yyyy-MM-DD')) %>%
    select(queue, units, user_name, project_code)
  
  
  if(!is.null(projectcode)){
    data %<>%
      filter(project_code %in% projectcode)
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

#' Summarize utilization by user
#'
#' @description Further refinement of `filterUtilization`. Summarizes
#'   utilization and cost per user, usually for a given project. Used to produce
#'   a top chart by user.
#'
#' @param start Start date
#' @param end End date
#' @param usernames A character vector specifying one or more usernames to
#'   filter on.
#' @param projectcode A character vector specifying one or more project codes
#'   to filter on
#'
#' @return A tibble or NULL
#'
#' @examples
#'  RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#' 
#' data <- getUserUtilization(start='2022-06-20', end='2022-07-20', usercode=staylo, projectcode=RSC)
#' data
#' 
getUserUtilization <- function(start, end, usercode=NULL, projectcode=NULL){
  data <- filterUtilization(start, end, usercode, projectcode)
  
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
    mutate(user_name = forcats::fct_reorder(user_name, utilization),
           cost = mycurrency(cost)) %>% 
    rename(User = user_name,
           Utilization = utilization,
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
#' @param threshold An integer value specifiying the monthly utilization threshold 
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
    summarise(utilization = sum(units, na.rm=TRUE)) %>%
    
    group_by(rundate) %>%
    mutate(
      usertype = case_when(
        utilization >= threshold ~ "Power users",
        utilization > 0 ~ "Regular users"
        )
      ) %>%
    
    group_by(rundate, usertype) %>%
    summarize(count=n()) %>%
    arrange(desc(rundate)) %>%
    collect() %>%
    mutate(rundate = as.Date(rundate))
  }

#' Summarize utilization by queue
#'
#' @description Further refinement of `filterUtilization`. Summarizes
#'   utilization and cost per queue, usually for a given project.Used to produce
#'   a top chart by queue.
#'
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 the user code to
#'   filter on.
#' @param projectcode A character vector specifying the project codes
#'   to filter on
#'
#' @return A tibble or NULL
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- getQueueUtilization(start="2022-06-20", end="2022-07-20", usercode=staylo, projectcode=RSC)
#' data
#'
getQueueUtilization <- function(start, end, usercode=NULL, projectcode=NULL){
  data <- filterUtilization(start, end, usercode, projectcode)
  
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
    mutate(queue = forcats::fct_reorder(queue, utilization),
           cost = mycurrency(cost)) %>% 
    rename(Queue = queue,
           Utilization = utilization,
           Cost =cost)
  
}

#' Summarize utilization by project
#'
#' @description Summarizes utilization and cost per project, for a given date
#'   range. Used to produce a top chart by project.
#'
#' @param start Start date
#' @param end End date
#' @param usercode A character vector of length 1 specifying the user code
#'   to filter on
#' @param projectcode A character vector specifying the project codes
#'   to filter on
#'   
#' @return A tibble or NULL
#'
#' @examples
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#' data <- getProjectUtilization(start='2022-06-20', end='2022-07-20', usercode=staylo)
#' data
#' 
#' projectcode <- c('207f23bf-acb6-4835-8bfe-142436acb58c', '9164fb2f-42f9-4075-a1f9-e5e52f22fcfc')
#' data <- getProjectUtilization(start='2022-06-20', end='2022-07-20', projectcode=projectcode)
#' data
#' 
    
getProjectUtilization <- function(start, end, usercode=NULL, projectcode=NULL){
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
  
  
  data %<>%
    select(project_name, units, end_datetm) %>%
    group_by(project_name) %>%
    summarize(utilization = sum(units, na.rm=TRUE),
              cost = sum(units, na.rm=TRUE) * 0.0002) %>%
    collect() 
  
  data %<>%
    tidyr::replace_na(list(project_name="Unknown")) %>%
    ungroup() %>%
    arrange(desc(utilization)) %>%
    mutate(project_name = forcats::fct_reorder(project_name, utilization),
           cost = mycurrency(cost)) %>% 
    rename(Project = project_name,
           Utilization = utilization,
           Cost = cost)
  
}

#' Summarize utilization by department
#'
#' @description Summarizes utilization and cost per department, for a given date
#'   range. Used to produce a top chart by department
#'
#' @param start Start date
#' @param end End date
#'
#' @return A tibble or NULL
#'
#' @examples
#' data <- getDeptUtilization(start='2022-06-20', end='2022-07-20')
#' data
#' 
    
getDeptUtilization <- function(start, end){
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
    summarize(utilization = sum(units, na.rm=TRUE)) %>%
    collect() %>%
    mutate(department = replace(department, (department =="" | is.na(department)), "Unknown")) %>%
    ungroup() %>%
    arrange(desc(utilization)) %>%
    mutate(department = forcats::fct_reorder(department, utilization)) %>% 
    rename(Department = department,
           Utilization = utilization) 
  
}


#' Get summary information describing a given LAN
#'
#' @description Returns a data table detailing information relating to a given
#'   LAN, including the LAN, accounting unit, iLab PI, iLab owner (if
#'   different), expirate dates and effective dates.
#'
#' @param projectcode A character vector specifying the project code
#'   to filter on.
#'   
#' @return A tibble
#' 
#' @examples 
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' 
#' getLanInfo(projectcode = RSC)
#' 

getLanInfo <- function(projectcode){
  data <- project_lan %>%
    filter(project_code %in% projectcode) %>%
    inner_join(lan, by = "lan_code") %>%
    select(lan, accounting_unit, pi_email_or_group_id, owner_email,
           expiration_date, effective_start_date, effective_end_date) %>%
    collect() %>% 
    unique()
  
  return(data)
}

#' Get project metadata
#'
#' @description Returns a data table containing the record of the specified
#'   project from project table in registry.
#'
#' @param projectcode A character vector of length 1 specifying the project code
#'   to filter on.
#'
#' @return A tibble
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#'
#' getProjectInfo(projectcode = RSC)
#' 

getProjectInfo <- function(projectcode){
  data <- project %>%
    filter(project_code==projectcode) %>%
    collect()
  return(data)
}



#' Get data on projects and their corresponding LANs
#'
#' @description Returns a data table containing the record of the specified
#'   project from project table in registry joined to relevant LAN information
#'   associated with that project. Designed for use in the users tab to show
#'   project-LAN associations that are available to the user.
#'
#' @param usercode A character vector of length 1 specifying the user code
#'   to filter on.
#'
#' @return A tibble
#'
#' @examples
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- getProjectLanInfo(usercode = staylo)
#' data
#'

getProjectLanInfo <- function(usercode){
  data <- project_user %>%
    filter(user_code %in% usercode) %>%
    inner_join(project, by = "project_code") %>%
    inner_join(project_lan, by = "project_code") %>%
    inner_join(lan, by = "lan_code") %>%
    select(project_code, project_name, lan, accounting_unit, pi_email_or_group_id, expiration_date.y) %>%
    mutate(project_expiration=expiration_date.y,
           PI = pi_email_or_group_id) %>%
    select(-c(expiration_date.y, pi_email_or_group_id)) %>%
    arrange(project_name) %>%
    collect()
  
  return(data)
}

#' Get list of authorized users
#'
#' @description Returns a data table detailing information on the authorized
#'   users for a given project.
#'
#' @param projectcode A character vector of length 1 specifying the project code
#'   to filter on.
#'
#' @return A tibble
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#'
#' getProjectUsers(projectcode = RSC)
#' 

getProjectUsers <- function(projectcode){
  data <- project_user %>%
    filter(project_code %in% projectcode) %>%
    inner_join(users, by = "user_code") %>%
    select(username, user_email, department, job_title) %>%
    collect() %>% 
    unique() %>% 
    arrange(username)
  
  return(data)
}


#' Get summary information describing a given user
#'
#' @description Returns a data table detailing information relating to a given
#'   user, including the user id, user email, department, and job title.
#'
#' @param usercode A character vector of length 1 specifying the user code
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
    filter(user_code==usercode) %>%
    collect()
  return(data)
}

#' Get summary information describing project codes for a department
#'
#' @description Returns a data table detailing information relating to all
#'   project codes where the PI is affiliated with a specified department.
#'
#' @param dept A character vector specifying the departments to
#'   filter on. Must be a value(s) returned by `getDeptList`.
#' @param start Start date
#' @param end End date
#'
#' @return A tibble
#'
#' @examples
#' dept <- "Global Infectious Disease"
#'
#' data <- getDeptProjects(dept = dept, start='2022-06-20', end='2022-07-20')
#' data
#' 

getDeptProjects <- function(dept, start=core_date, end=today()-1){
  
  stopifnot(dept %in% getDeptList())
  
  deptLanInfo <- users %>%
    filter(department %in% dept) %>%
    select(user_email) %>%
    inner_join(
      (lan %>%
         mutate(PI = coalesce(owner_email, pi_email_or_group_id))
      ), 
      by=c('user_email'='PI')) 
  
  deptLanInfo %<>% 
    inner_join(project_lan, by="lan_code") %>%
    inner_join(project, by="project_code") %>%
    filter(effective_end_date >= start &
             effective_start_date < end
    ) %>% 
    rename(PI = user_email) %>%
    select(PI, project_code, project_name, lan, accounting_unit, effective_start_date, effective_end_date) %>%
    collect() %>% 
    arrange(PI, project_name) 
  
  return(deptLanInfo)
}

#' Get summary information describing project codes for a PI
#'
#' @description Returns a data table detailing information relating to all
#'   project codes for a PI
#'
#' @param dept A character vector specifying the PI user_code to
#'   filter on. Must be a usercode value(s) returned by `getPIList`.
#' @param start Start date
#' @param end End date
#'
#' @return A tibble
#'
#' @examples
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- getPIProjects(user = staylo, start='2022-06-20', end='2022-07-20')
#' data
#' 

getPIProjects <- function(user, start=core_date, end=today()-1){
  
  stopifnot(user %in% getPIList()$user_code)
  
  pi_lans <- lan %>%
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
    select(PI, lan_code, lan, accounting_unit) %>%
    distinct() %>%
    left_join(users, by=c("PI"="user_email")) %>%
    select(user_code, username, PI, lan_code, lan, accounting_unit) %>%
    filter(user_code == user)
  
  piLanInfo<- pi_lans %>%
    inner_join(project_lan, by="lan_code") %>%
    inner_join(project, by="project_code") %>%
    filter(effective_end_date >= start &
             effective_start_date < end
    ) %>%
    select(PI, project_code, project_name, lan, accounting_unit, effective_start_date, effective_end_date) %>%
    collect() %>% 
    arrange(PI, project_name) 
  
  return(piLanInfo)
}