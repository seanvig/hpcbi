# These files are auto-sourced by the package
# source("R/dbconnection.R")

## Initial variables ----------------
service_date <- lubridate::parse_date_time('2017-09', "ym")
core_date <- lubridate::parse_date_time('2020-08', "ym")
cli_date <- as.Date('2022-04-29')
bracket_date <- as.Date("2023-06-21")
RSC <- "207f23bf-acb6-4835-8bfe-142436acb58c"
staylo <- "c663d2be-2e84-4b34-abc9-1ca8f90ea9c6"
RSClan <- "c2ad554a-c32c-45b7-bd47-6b0e01c46e8e"

milestones <- data.frame(
  date=as.Date(c("2018-10-01", "2020-03-01", "2020-03-15", "2020-07-01", 
         "2021-05-01", "2022-05-01", "2023-06-21")),
  event=c("CIDR", "COVID", "Showback", "Chargeback", 
          "T2 Rate increase", "T2 Rate decrease", "T2 rate brackets")
)

unitrate <- 0.0002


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
  if(is.null(df)){
    return(NULL)
  }
  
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
#' function receives a character string corresponding to the specific screen that
#' the selector is appearing in. It then generates an appropriate set of choices
#' for the common set of selectInput boxes for that screen.
#'
#' @param x A character string indicating which screen to format the return values for.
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
    mutate(across(matches("PI"), ~gsub('\\"', '',.))) %>% 
    mutate(across(matches("Department"), ~replace(., (. =="" | is.na(.)), "Unknown"))) %>% 
    mutate(across(matches("Project"), ~replace(., (. =="" | is.na(.)), "Unknown"))) %>%
    mutate(across(matches("PI"), ~replace(., (. =="" | is.na(.)), "Unknown"))) %>% 
    mutate(across(matches("Cost"), ~mycurrency(.)))
    
    return(data)
}

#' Set color palatte for top plots
#'
#' @description Changes the color palatte for top plots depending on the groups
#'   
#' @param groups A character vector specifying the grouping variable
#' 
#' @return A list of colors to be used to plot the top charts
#' 
#' @examples 
#' colors <- topPlotColorPalette("User")
#' 

topPlotColorPalette <- function(groups){
  colorpalatte <- switch(
    groups,
    "User" = list(background = "green",
                  line.color = "#7CAE00",
                  point.color = "#00BE67",
                  icon = icon("user")),
    "Project" = list(background = "blue",
                     line.color = "#00BFC4",
                     point.color = "#00A9FF",
                     icon = icon("file")),
    "PI" = list(background = "purple",
                line.color = "#FF61CC",
                point.color = "#C77CFF",
                icon = icon("flask")),
    "Department" = list(background = "olive",
                        line.color = "#307a59",
                        point.color = "#1e4c38",
                        icon=icon("building")),
    "Queue" = list(background = "orange",
                   line.color = "#754C00",
                   point.color = "#FFA500",
                   icon=icon("laptop")),
    "Tier" = list(background = "maroon",
                  line.color = "#800000",
                  point.color = "#AE0000",
                  icon=icon("laptop")),
    list(background = "black",
         line.color = "999999",
         point.color = "454545",
         icon=icon("battery-empty"))
  )
  
  return(colorpalatte)
}

#' Calculate marginal unit rates
#' @description Helper function to calculate marginal rates based on a bracket
#'   system where rates get lower over certain usage thresholds. Implemented in
#'   07/20/23.
#'   
#' @param units A numeric vector of the units
#' @return An unformated numeric vector of the cost
#' @examples 
#' units <- c(3034296.92,23239986.30,2517895.80)
#' units <- 17903765.93
#' cost <- calculateCost(units, '2023-07-19') 
#' cost
#' 
calculateCost <- Vectorize(function(units, date=NULL){
  if(date < bracket_date || is.null(date)){
    cost <- units*unitrate
    return(cost)
  }
  
  brackets <- c(2.5E6,5E6,10E6,20E6,30E6,40E6,Inf)
  rates <- c(unitrate, unitrate*0.8, unitrate*0.4, unitrate*0.2, unitrate*0.1, unitrate*0.05, unitrate*0.025)
  
  # Note, diff operates pairwise across a vector and will zero out repeated
  # values at the end from the `pmin`
  cost <- sum(diff(c(0,pmin(units, brackets)))* rates)
  return(cost)
}) 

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

#' Count total records for specific field  in the database
#'
#' Convenience function for counting the total number of Users, Investigators, Projects, etc
#'
#' @return A numeric vector of length 1
#' @examples
#' \dontrun{
#' data <- getTotals(groups="PI")
#' data
#' }

getTotals <- function(groups) {
  stopifnot(groups %in% c("User", "Project", "PI", "Department", "Queue", "Tier", "none"))
  
  if(groups == "PI"){
    totalpi <- projectFilter() %>% 
      pull(pi_code) %>% 
      n_distinct()
    
    return(totalpi)
  }
  
  if(groups == "Department"){
    totaldept <- users %>%
      select(department) %>%
      pull() %>%
      n_distinct()
    
    return(totaldept)
  }
  
  if(groups == "Project") {
    totalprojects <- project %>%
      select(project_code) %>%
      summarize(n()) %>%
      pull()
    
    return(totalprojects)
  }
  
  if(groups == "User"){
    totalusers <- users %>%
      select(user_code) %>%
      summarize(n()) %>%
      pull()
    
    return(totalusers)
  }
  
  if(groups == "Queue"){
    totalqueues <- hpclog %>% 
      select(queue) %>% 
      distinct() %>% 
      summarize(n()) %>% 
      pull()
    
    return(totalqueues)
  } else {
    validate("NA")
  }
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
  ## project_lan associations filtered by effective dates overlapping a given date range
  data <- project_lan %>% 
    filter(effective_end_date >= start &
             effective_start_date < end
    ) %>% 
    select(project_code, lan_code)
  
  ## Owners in lan table identified in user table and their user_code and department returned
  investigator <- lan %>% 
    mutate(PI = coalesce(owner_email, pi_email_or_group_id)) %>%
    select(PI, lan_code) %>% 
    left_join(users, by=c("PI"="user_email")) %>% 
    select(user_code, department, lan_code) %>% 
    rename(pi_code = user_code)
  
  ## Join pi_code to project and lan codes
  data %<>%
    left_join(investigator, by="lan_code")
  
  ## filter by project code
  if(!is.null(projectcode)) {
    data %<>%
      filter(project_code %in% projectcode)
  }
  
  ## filter by lan code
  if(!is.null(lancode)) {
    data %<>%
      filter(lan_code %in% lancode)
  }
  
  ## filter by pi code
  if(!is.null(picode)) {
    data %<>%
      filter(pi_code %in% picode)
  }
  
  ## filter by department name
  if(!is.null(departmentcode)) {
    data %<>%
      filter(department %in% departmentcode)
  }
  
  ## filter on project codes associated with jobs submitted to queue within date range
  if(!is.null(queuename)){
    queuedata <- hpclog %>% 
      filter(end_datetm >= !!start &
               end_datetm < !!end) %>%
      filter(queue %in% queuename) %>%
      select(project_code) %>% 
      distinct() %>% 
      # show_query()
      pull()
    
    data %<>%
      filter(project_code %in% queuedata)
  }
  
  ## Keep only unique rows
  data %<>% distinct()
  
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
#'   started.)
#' @param groups A character vector specifying one field to group by for
#'   summarizing, usually queue or tier
#' @param ... Parameters passed to `summarizeLogs`
#'   
#' @return A tbl_df object or NULL
#'
#' @examples
#' start='2022-06-20'
#' end='2022-07-20'
#' data <- getUsage(start, end, groups='Queue')
#' data
#' data <- getUsage(start, end, groups='User')
#' data
#' data <- getUsage(start, end, groups='User')
#' data
#' data <- getUsage(start, end, groups='Department')
#' data
#' data <- getUsage(start, end, projectcode=RSC, groups="none")
#' data

getUsage <- function(start, end, groups=NULL, ...){
  
  stopifnot(!is.reactive(groups))

  logs <- summarizeLogs(start=start, end=end, groups=groups, ...)
  
  ## Return NULL if logs are empty 
  if(is.null(logs)){
    return(NULL)
  }
  
  logs %<>% collect()
  
  ## Check if the data has been grouped by the value in groups parameter
  if(!is.null(groups) && !groups%in%colnames(logs)) {
    message("groups is not in colnames(logs)")
  }
  
  ## Calculate the cost
  logs %<>%
    mutate(Cost = calculateCost(Usage, rundate)) %>%
    arrange(rundate) %>% 
    mutate(rundate = as.Date(rundate)) %>% 
    cleanLog()
  
  return(logs)
}


#' Summarize usage
#' 
#' @description Create a summary table of usage, grouped by a given field. Used to produce
#'   a top chart
#'
#' @param start,end The start date and end dates to filter on. Jobs are filtered
#'   on end_datetm (i.e. when the job completes, not when it was queued or
#'   started.)
#' @param groups A character vector specifying one field to group by for
#'   summarizing, usually queue or tier
#' @param ... Parameters passed to `summarizeLogs`
#' 
#' @return A tbl_df or NULL
#' 
#' @examples 
#' start='2022-06-20'
#' end='2022-07-20'
#' 
#' ## Summarize by user
#' data <- summarizeUsage(start, end, groups="User")
#' data
#' 
#' ## Summarize by queue, filter on project
#' data2 <- summarizeUsage(start, end, groups="Queue")
#' data2
#' 
#' ## Summarize by project
#' data3 <- summarizeUsage(start, end, groups="Project")
#' data3
#' 
#' ## Summarize by Department
#' data4 <- summarizeUsage(start, end, groups="Department")
#' data4
#' 
#' ## No grouping
#' data5 <- summarizeUsage(start, end)
#' data5

summarizeUsage <- function(start, end, groups='none', ...){
  if(groups == "none"){
    return(NULL)
  }
  
  if(is.null(groups)){
    validate("No grouping specified")
  }
  
  logs <- summarizeLogs(start=start, end=end, groups=groups, ...)
  
  if(is.null(logs)){
    return(NULL)
  }
  
  logs %<>% collect()
  
  logs %<>%
    mutate(Cost = calculateCost(Usage, rundate))
  
  data <- logs %>%
    group_by(.data[[groups]]) %>% 
    summarize(Usage = sum(Usage),
              Cost = sum(Cost)) %>% 
    # mutate(Cost = calculateCost(Usage, rundate)) %>%
    # mutate(Cost = Usage * unitrate) %>%
    cleanLog() %>% 
    arrange(desc(Usage)) 
  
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
    filter(end_datetm >= !!start &
             end_datetm < !!end) %>%
    select(user_name, end_datetm, units) %>%
    collect() %>%
    mutate(
      end_datetm = as.POSIXct(end_datetm, tz = "UTC"),
      rundate = floor_date(end_datetm, 'month'),
    ) %>%
    group_by(user_name, rundate) %>%
    summarise(usage = sum(units, na.rm=TRUE), .groups = "drop") %>%

    group_by(rundate) %>%
    mutate(
      usertype = case_when(
        usage >= threshold ~ "Power users",
        usage > 0 ~ "Regular users"
        )
      ) %>%

    group_by(rundate, usertype) %>%
    summarize(count=n(), .groups = "drop") %>%
    arrange(desc(rundate)) %>%
    mutate(rundate = as.Date(rundate))
  }

#' Get data on projects and their corresponding LANs
#'
#' @description Returns a data table containing the record of the specified
#'   project from project table in registry joined to relevant LAN information
#'   associated with that project. Designed for use in the users screen to show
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
    # filter(lan_validated_yn == "Y") %>% 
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

#' Populate Info boxes on screens
#'
#' @description Helper function that parses the hpclogs for metadata related to
#'   the major components of the backend (i.e. users, projects, LANs, etc). Used
#'   to populate the info boxes on each screen of the interface.
#'
#' @param screenname A character vector specifying the subject of an individual
#'   screen, and thus dictating what information to parse and pass along.
#' @param usercode Parameter to be passed to underlying getUserInfo function.
#'   
#' @return An HTML string
#'   
#' @examples 
#' data <- parseInfo(screenname = "User", usercode=staylo)
#' data
#' 
#' data <- parseInfo(screenname = "LAN", lancode = RSClan)
#' data
#' 
parseInfo <- function(screenname, usercode=NULL, projectcode=NULL, picode=NULL, lancode=NULL) {
  stopifnot(screenname %in% c("User", "Project", "Investigator", "LAN", "Department", "Queue"))
  
  if(screenname == "User" & !is.null(usercode)){
    userInfo <- getUserInfo(usercode)
    
    str1 <- paste0("<h4>User ID:</h4> ", userInfo$username)
    str2 <- paste0("<h4>User email:</h4> ",userInfo$user_email)
    str3 <- paste0("<h4>Department:</h4> ",userInfo$department)
    str4 <- paste0("<h4>Title:</h4> ",userInfo$job_title)
    str5 <- paste0("<h4>User code:</h4> ",userInfo$user_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  if(screenname == "Project" & !is.null(projectcode)){
    projectInfo <- getProjectLanInfo(projectcode=projectcode, nolan=TRUE)
    
    str1 <- paste0("<h4>Project Name:</h4> ",projectInfo$project_name)
    str2 <- paste0("<h4>Project Code:</h4> ",projectInfo$project_code)
    str3 <- paste0("<h4>Date project created:</h4> ",projectInfo$project_created_datetm)
    str4 <- paste0("<h4>Date project modified:</h4> ",projectInfo$project_updated_datetm)
    
    return(HTML(paste(str1, str2, str3, str4, sep='<br/>')))
  }
  
  if(screenname == "Investigator" & !is.null(picode)){
    userInfo <- getUserInfo(usercode=picode)
    
    str1 <- paste0("<h4>User ID:</h4> ", userInfo$username)
    str2 <- paste0("<h4>User email:</h4> ",userInfo$user_email)
    str3 <- paste0("<h4>Department:</h4> ",userInfo$department)
    str4 <- paste0("<h4>Title:</h4> ",userInfo$job_title)
    str5 <- paste0("<h4>User code:</h4> ",userInfo$user_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  if(screenname == "LAN" & !is.null(lancode)){
    lanInfo <- getLanInfo(lancode = lancode) %>% collect()
    
    str1 <- paste0("<h4>LAN ID:</h4> ", lanInfo$lan)
    str2 <- paste0("<h4>Accounting Unit:</h4> ",lanInfo$accounting_unit)
    str3 <- paste0("<h4>Owner:</h4> ",lanInfo$PI)
    str4 <- paste0("<h4>Expiration:</h4> ",lanInfo$expiration_date)
    str5 <- paste0("<h4>LAN code:</h4> ",lanInfo$lan_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  
  return (HTML("No data"))
}
