#' netezza
#'
#' @description Values and functions setting up the netezza connection to the
#'   etm data
#'
#' @noRd
#'
#' 

options(java.parameters = "-Xmx2g") # Increase Java Memory

# DB connection ---------------------

## Set up connection
bearpool <- pool::dbPool(
  drv = RJDBC::JDBC("org.netezza.Driver", "/depot/jars/nzjdbc.jar"),
  url = "jdbc:netezza://PPLEDW01:5480/L_BEAR",
  user = "svc_rsc_hpc_log",
  password = system("cat /depot/apps/.svc/.ro", intern=TRUE)

)
onStop(function() {
  pool::poolClose(bearpool)
})


## Alternative option using direct SQL to pull the etm data. Use this if you
## start getting weird java errors

# loadETMData <- function(lans=c(41000L, 39435L)){
#   sql <- ""
#   sql <- paste(sql, "SELECT")
#   sql <- paste(sql, "EMPLOYEENAME,")
#   sql <- paste(sql, "HOURS,")
#   sql <- paste(sql, "DST_ACCT_UNIT,")
#   sql <- paste(sql, "DST_ACCT_UNIT_NM,")
#   sql <- paste(sql, "ACTIVITY,")
#   sql <- paste(sql, "DESCRIPTION,")
#   sql <- paste(sql, "FY,")
#   sql <- paste(sql, "PAYPRD,")
#   sql <- paste(sql, "TR_DATE")
#   sql <- paste(sql, "from SECURE_CUB.BEAR_PAYROLL_DATA_NEW_20220906")
#   sql <- paste(sql, "WHERE")
#   sql <- paste(sql, "DST_ACCT_UNIT in (", lans, ")")
#   # sql <- paste0(sql, "SELECT")
#   # sql <- paste0(sql, "SELECT")
#   # sql <- paste0(sql, "SELECT")
#   
#   data <- DBI::dbGetQuery(bearpool, sql)
#   
#   return(data)
# }

## connect to tables
# etm <- dplyr::tbl(bearpool, dbplyr::in_schema("SECURE_CUB", "BEAR_PAYROLL_DATA_NEW_20220906"))

#' #' Load etm data
#' #'
#' #' @description Pull a global copy of the current etm data from the Netezza
#' #'   database. This uses a JDBC connection and java has been squirrely. The
#' #'   workaround is to just pull in all the data once and filter it in R.
#' #'   
#' #' @param lans A integer vector of LANs to filter on
#' #' @param start A character string of 'YYYY-MM-DD' or date object 
#' #' @param end 
#' #' 
#' #' @return A dataframe containing the etm data resulting from the query
#' #' 
#' #' @examples 
#' #' data <- loadETMData()
#' #' data
#' loadETMData <- function(lans=c(41000L, 39435L)){
#'   data <- etm %>%
#'     select(EMPLOYEENAME, HOURS, DST_ACCT_UNIT, DST_ACCT_UNIT_NM, ACTIVITY, DESCRIPTION, FY, PAYPRD, TR_DATE) %>%
#'     filter(DST_ACCT_UNIT %in% lans) %>%
#'     collect()
#'   
#'   return(data)
#' }

