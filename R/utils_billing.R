## Helper functions for ETM and billing info -----------------

#' Load etm data
#'
#' @description Pull a global copy of the current etm data from the Netezza
#'   database. This uses a JDBC connection and java has been squirrely. The
#'   workaround is to just pull in all the data once and filter it in R.
#'   
#' @param lans A integer vector of LANs to filter on
#' @param start A character string of 'YYYY-MM-DD' or date object 
#' @param end 
#' 
#' @return A dataframe containing the etm data resulting from the query
#' 
#' @examples 
#' data <- loadETMData()
#' data
loadETMData <- function(lans=c('41000', '39435', '38400L')){
  data <- etm %>%
    select(EMPLOYEENAME, HOURS, DST_ACCT_UNIT, DST_ACCT_UNIT_NM, ACTIVITY, DESCRIPTION, FY, PAYPRD, TR_DATE) %>%
    filter(DST_ACCT_UNIT %in% lans) %>%
    collect()
  
  return(data)
}


#' Get list of grants charged through FTE support via ETM
#'
#' @description Returns a data table summarizing hours and %FTE charged via ETM
#'   to the specified lans for each pay period
#'
#' @param start Start date
#' @param end End date
#' @param ... Additional arguments, such as `lans` passed to `loadETMData()`
#'
#' @return A tibble
#' 
#' @examples 
#' ftedata <- getFTECharges(start=core_date, end=core_date %m+% months(1))
#' ftedata
#' 
#' ftedata <- getFTECharges(start='2023-01-20', end='2023-02-20')
#' ftedata
#' 
getFTECharges <- function(start=core_date, end=today(), ...){
  
  data <- loadETMData(...)
  
  data %<>% 
    mutate(TR_DATE=date(TR_DATE)) %>% # convert string to date/time and extract the date
    filter(TR_DATE >= start & TR_DATE <= end) %>% 
    mutate(EMPLOYEENAME = gsub("(\\w+,\\s\\w+)\\s.*", "\\1", EMPLOYEENAME),
           Pay_period=TR_DATE-(as.numeric(TR_DATE)-4)%%14 + 13,
           YM = floor_date(Pay_period, "month")) %>%
    # filter(YM >= start) %>%
    arrange(TR_DATE, EMPLOYEENAME) %>%
    group_by(EMPLOYEENAME, Pay_period, YM, ACTIVITY, DESCRIPTION, DST_ACCT_UNIT, DST_ACCT_UNIT_NM) %>%
    summarize(grants = n_distinct(ACTIVITY),
              FTE = sum(HOURS)/80,
              Hours = sum(HOURS),
              service_type = "FTE")
  return(data)
}


#' Helper function to query iLab API
#'
#' @description Uses the iLab API to query Consulting Service requests in iLab.
#'   Parses the json output and extracts information relating to LAN, account,
#'   hours charged, etc.
#'
#' @param url A url for the iLab API
#'
#' @return A tibble
#'
#' @examples
#' # Returns null
#' data <- getIlabBillingInfo(start=core_date, end=core_date %m+% months(1))
#' data
#' 
#' # Returns a record
#' data <- getIlabBillingInfo(start='2023-01-20', end='2023-02-20')
#' data
#' 
getIlabBillingInfo <- function(url=consulting_url, start=core_date, end=today()){
  
  newurl <- paste0(url, "&from_date=", start, "&to_date=", end)
  
  # Query ilab API
  response <- queryIlab(newurl)
  
  if(length(response$ilab_response$service_requests)==0){
    return(NULL)
  }
  
  # Get list of consulting service requests and associated urls for charges
  consulting_srs <- purrr::map_df(response$ilab_response$service_requests, ~{
    tibble(
      id = .x$id,
      name = .x$name,
      state = .x$state,
      completed_on = .x$completed_on,
      owner_last_name = .x$owner$last_name,
      owner_first_name = .x$owner$first_name, 
      list_charges_url = .x$actions$list_charges$url,
      assigned_to = .x$assigned_to[[1]]
      
    )
  }) %>%
    mutate(id = as.character(id))
  
  # Query each url
  ilabBills <- purrr::map(setNames(consulting_srs$list_charges_url, consulting_srs$id), queryIlab)
  
  # Parse the responses into tibbles
  consulting_bill <- purrr::map(ilabBills, ~ {
    tibble(
      quantity = .x$ilab_response$charges[[1]]$quantity,
      cart_price = .x$ilab_response$charges[[1]]$cart_price,
      status = .x$ilab_response$charges[[1]]$status,
      billing_status = .x$ilab_response$charges[[1]]$billingstatus,
      payment_method = .x$ilab_response$charges[[1]]$cost_allocations[[1]]$payment_options,
      lan = tryCatch(
        .x$ilab_response$charges[[1]]$cost_allocations[[1]]$payment_number$n1, 
        error=function(cond) {
          return(.x$ilab_response$charges[[1]]$cost_allocations[[1]]$payment_number)
        }),
      au = tryCatch(
        .x$ilab_response$charges[[1]]$cost_allocations[[1]]$payment_number$n2,
        error=function(cond) {
          return(NA)
        }),
      description = tryCatch(
        .x$ilab_response$charges[[1]]$cost_allocations[[1]]$payment_number$description,
        error=function(cond) {
          return(.x$ilab_response$charges[[1]]$cost_allocations[[1]]$payment_number)
        }),
      note = .x$ilab_response$charges[[1]]$note[[1]]
    )
  })
  
  # Merge all responses into a single tibble
  consulting_bill <- purrr::list_rbind(consulting_bill, names_to='id')
  
  # Merge service request and billing info
  consulting <- consulting_srs %>%
    left_join(consulting_bill, by='id')

  return(consulting)
}


#' Get list of grants charged through hourly support via iLab
#'
#' @description Returns a data table summarizing hours and %FTE charged via iLab
#'   to the specified lans for each pay period
#'
#' @param url A url for the iLab API
#' @param start Start date
#' @param end End date
#'
#' @return A tibble
#' 
#' @examples 
#' # Returns null
#' data <- getHourlyCharges(start=core_date, end=core_date %m+% months(1))
#' data
#' 
#' # Returns a record
#' data <- getHourlyCharges(start='2023-01-20', end='2023-02-20')
#' data
getHourlyCharges <- function(url=consulting_url, start=core_date, end=today()){
  
  # Fetch data from api
  data <- getIlabBillingInfo(url, start, end)
  
  if(is.null(data)){
    return(NULL)
  }

  # Clean the data to match ETM format
  data %<>%
    mutate(TR_DATE=date(completed_on)) %>%
    mutate(EMPLOYEENAME = gsub("(\\w+)\\s(\\w+)", "\\2, \\1", assigned_to),
           Pay_period=TR_DATE-(as.numeric(TR_DATE)-4)%%14 + 13,
           YM = floor_date(Pay_period, "month"),
           ACTIVITY = lan,
           DESCRIPTION = description,
           DST_ACCT_UNIT = au,
           DST_ACCT_UNIT_NM = NA,
           HOURS = as.numeric(quantity)
    ) %>%
    arrange(TR_DATE, EMPLOYEENAME) %>%
    group_by(EMPLOYEENAME, Pay_period, YM, ACTIVITY, DESCRIPTION, DST_ACCT_UNIT, DST_ACCT_UNIT_NM) %>%
    summarize(grants = n_distinct(ACTIVITY),
              FTE = sum(HOURS)/80,
              Hours = sum(HOURS),
              service_type = "Hourly")
  
  return(data)
  
}
  
  
#' Summarize grants charged by month
#'
#' @description Returns a data table summarizing hours and %FTE charged to the
#'   specified lans for each month
#'
#' @param start Start date
#' @param end End date
#' @param url A url for the iLab API
#' @param ... Additional arguments, such as `lans` passed to `loadETMData()`
#'
#' @return A tibble
#' 
#' @examples 
#' grantsMonthly <- getGrantsMonth(start=core_date, end=core_date %m+% months(1))
#' grantsMonthly
#' 
#' grantsMonthly <- getGrantsMonth(start='2023-01-20', end='2023-02-20')
#' grantsMonthly

getGrantsMonth <- function(start=core_date, end=today(),url=consulting_url, ...){
  fte <- getFTECharges(start=start, end=end, ...)
  hourly <- getHourlyCharges(url=url, start=start, end=end)
  
  data <- rbind(fte, hourly)
  
  data %<>% group_by(EMPLOYEENAME, YM, ACTIVITY, DESCRIPTION, DST_ACCT_UNIT_NM, DST_ACCT_UNIT, service_type) %>%
    summarize(grants = n_distinct(ACTIVITY),
              meanFTE = mean(FTE),
              Hours = sum(Hours))
  
  return(data)
}




