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
  
  stopifnot(x %in% c("User", "Project", "Investigator", "Department"))
  
  selectionChoices <- switch(x,
                             "User" =  getUserList(),
                             "Project" = getProjectList(),
                             "Investigator" = getUserList(projectFilter()$user_code),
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

  user.name <- gsub("(.+)\\.(.+)@.+", "\\2, \\1", data$user_email) %>%
    stringr::str_to_title()
  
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

#' List all the PIs associated with any project
#'
#' Used to populate `selectInput` dropdown
#'
#' @return A dataframe of PI names, codes, departments, etc
#' @examples
#' \dontrun{
#' getPIList()
#' }

.getPIList <- function() {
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
#' data <- getUsage(start='2022-06-20', end='2022-07-20', projectcode=RSC, groups='queue')
#' data
#' data <- getUsage(start='2022-06-20', end='2022-07-20', usercode=staylo, groups='project_name')
#' data


getUsage <- function(start, end=today()+1, projectcode=NULL, usercode=NULL, groups=NULL, threshold = 1000000){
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
              Usage = sum(units, na.rm = TRUE)) %>%
    arrange(rundate) %>% 
    collect() %>%
    mutate(rundate = as.Date(rundate))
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
#'
#' @return A tibble or NULL
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- filterUsage(start='2022-06-20', end='2022-07-19', usercode=staylo, projectcode=RSC)
#' data

filterUsage <- function(start, end, usercode=NULL, projectcode=NULL){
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
getUserUsage <- function(start, end, usercode=NULL, projectcode=NULL){
  data <- filterUsage(start, end, usercode, projectcode)
  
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
#'
#' @return A tibble or NULL
#'
#' @examples
#' RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- getQueueUsage(start="2022-06-20", end="2022-07-20", usercode=staylo, projectcode=RSC)
#' data
#'
getQueueUsage <- function(start, end, usercode=NULL, projectcode=NULL){
  data <- filterUsage(start, end, usercode, projectcode)
  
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
    
getProjectUsage <- function(start, end, usercode=NULL, projectcode=NULL){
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
#' 
    
getDeptUsage <- function(start, end){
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


#' Get summary information describing a given LAN
#'
#' @description Returns a data table detailing information relating to a given
#'   LAN, including the LAN, accounting unit, iLab PI, iLab owner (if
#'   different), and expiration dates.
#'
#' @param lancode A character vector specifying the lan codes
#'   to filter on. Use `projectFilter` for intelligent ways to generate a list of
#'   lan codes
#'   
#' @return A tibble
#' 
#' @examples 
#' RSClan <- "c2ad554a-c32c-45b7-bd47-6b0e01c46e8e"
#' 
#' data <- getLanInfo(lancode = RSClan)
#' data
#' 

getLanInfo <- function(lancode){
  data <- lan %>% 
    filter(lan_code %in% lancode) %>% 
    select(lan, accounting_unit, pi_email_or_group_id, owner_email,
           expiration_date) %>%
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
#' data <- getProjectInfo(projectcode = RSC)
#' data
#' 

getProjectInfo <- function(projectcode){
  data <- project %>%
    filter(project_code %in% projectcode) %>%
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
#' @param usercode A character vector  specifying the project code(s)
#'   to filter on.
#'
#' @return A tibble
#'
#' @examples
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- getProjectLanInfo(projectcode = staylo)
#' data
#'

.getProjectLanInfo <- function(usercode){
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

getProjectLanInfo <- function(projectcode){
  landata <- lan %>% 
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>% 
    select(lan_code, lan, accounting_unit, PI, expiration_date)
    
  data <- project %>% 
    filter(project_code %in% projectcode) %>% 
    select(project_code, project_name) %>% 
    left_join(project_lan, by = "project_code") %>%
    left_join(landata, by = "lan_code") %>%
    select(project_code, project_name, lan, accounting_unit, PI, expiration_date,
           effective_start_date, effective_end_date, create_datetm, update_datetm) %>%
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

.getProjectUsers <- function(projectcode){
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
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- projectFilter(picode=staylo)
#' data
#' 

projectFilter <- function(start=service_date, 
                          end=today(), 
                          projectcode=NULL, 
                          lancode=NULL, 
                          picode=NULL, 
                          departmentcode=NULL) {
  data <- project_lan %>% 
    filter(effective_end_date >= start &
             effective_start_date < end
    ) %>% 
    select(project_code, lan_code)
  
  investigator <- lan %>% 
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
    select(PI, lan_code) %>% 
    left_join(users, by=c("PI"="user_email")) %>% 
    select(user_code, department, lan_code)
  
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
      filter(user_code %in% picode)
  }
  
  if(!is.null(departmentcode)) {
    data %<>%
      filter(department %in% departmentcode)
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
#' staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
#'
#' data <- userFilter(projectcode=RSC)
#' data
#' 

userFilter <- function(start=cli_date, end=today(), usercode = NULL, projectcode=NULL) {
  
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
  
  data %<>% collect()
  
  return(data)
}