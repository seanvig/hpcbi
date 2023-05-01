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
#' data <- loadETMData(start = '2019-06-01')
#' data
loadETMData <- function(lans=c(41000L, 39435L)){
  data <- etm %>%
    select(EMPLOYEENAME, HOURS, DST_ACCT_UNIT, DST_ACCT_UNIT_NM, ACTIVITY, DESCRIPTION, FY, PAYPRD, TR_DATE) %>%
    filter(DST_ACCT_UNIT %in% lans) %>%
    collect()

  return(data)
}


#' Get list of grants charged
#'
#' @description Returns a data table summarizing hours and %FTE charged to the
#'   specified lans for each pay period
#'
#' @param start Start date
#' @param end End date
#' @param df A data frame of etm data to filter; usually the result of `loadETMData()`
#' 
#' @return A tibble
#' 
#' @examples 
#' grantsdata <- getGrants(start='2019-06-01')
#' grantsdata
#' 
getGrants <- function(start=core_date, end=today(), df){
  data %<>% 
    mutate(TR_DATE=date(TR_DATE)) %>% # convert string to date/time and extract the date
    mutate(Pay_period=TR_DATE-(as.numeric(TR_DATE)-4)%%14 + 13,
           YM = floor_date(Pay_period, "month")) %>%
    filter(YM >= start) %>%
    arrange(TR_DATE, EMPLOYEENAME) %>%
    group_by(EMPLOYEENAME, Pay_period, YM, ACTIVITY, DESCRIPTION, DST_ACCT_UNIT, DST_ACCT_UNIT_NM) %>%
    summarize(grants = n_distinct(ACTIVITY),
              FTE = sum(HOURS)/80,
              Hours = sum(HOURS))
  return(data)
}


#' Summarize grants charged by month
#'
#' @description Returns a data table summarizing hours and %FTE charged to the
#'   specified lans for each month
#'
#' @param start Start date
#' @param end End date
#' @param df A data frame of etm data to filter; usually the result of `loadETMData()`
#'
#' @return A tibble
#' 
#' @examples 
#' grantsMonthly <- getGrantsMonth(start = '2019-06-01')
#' grantsMonthly

getGrantsMonth <- function(start, df, ...){
  data <- getGrants(start, df, ...)
  
  data %<>% group_by(EMPLOYEENAME, YM, ACTIVITY, DESCRIPTION, DST_ACCT_UNIT_NM, DST_ACCT_UNIT) %>%
    summarize(grants = n_distinct(ACTIVITY),
              meanFTE = mean(FTE),
              Hours = sum(Hours))
  
  return(data)
}


