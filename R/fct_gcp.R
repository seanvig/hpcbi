#' gcp 
#'
#' @description Values and functions setting up the GCP connection to the
#'   L_BEAR_SECURE_CUB schema
#'
#' @return The return value, if any, from executing the function.
#'
#' @noRd


## Authenticate
bigrquery::bq_auth(path="/home/staylo/.ssh/RSC_GCP.json")
project_id <- "prod-scheduled-reports"

# bigrquery::bq_projects(page_size = 100, max_pages = 1, warn = TRUE) 
# bigrquery::bq_project_datasets("labs-369000")

## Set up connection

bearcub <- bigrquery::dbConnect(
  bigrquery::bigquery(),
  project = 'labs-369000',
  dataset = 'L_BEAR_SECURE_CUB',
  billing = project_id,
  bigint = "numeric"
)

# DBI::dbListTables(bear)
# DBI::dbListFields(bear, "BEAR_PAYROLL_DATA_NEW_20220906")


## connect to tables
# sql <- "SELECT * FROM INFORMATION_SCHEMA.COLUMNS;"
# sql <- "SELECT CAST(PAYPRD AS NUMERIC) FROM BEAR_PAYROLL_DATA_NEW_20220906;"
# sql <- "SELECT table_name, view_definition FROM INFORMATION_SCHEMA.VIEWS;"
# 
# data <- DBI::dbGetQuery(bear, sql)
# 

etm <- dplyr::tbl(bearcub,"BEAR_PAYROLL_DATA_NEW_20220906") %>%
  mutate(PAYPRD = as.numeric(PAYPRD)) 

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

