#' netezza 
#'
#' @description Values and functions setting up the netezza connection
#'
#' @noRd
#' 
#' 

options(java.parameters = "--Xmx2g") # Increase Java Memory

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





# bearpool <- DBI::dbConnect(
#   # drv = RJDBC::JDBC("org.netezza.Driver", "/depot/jars/nzjdbc.jar"),
#   drv = RJDBC::JDBC("org.netezza.Driver","/active/taylor_s/people/jwendl/Netezza/nzjdbc3.jar"),
#   url = "jdbc:netezza://PPLEDW01:5480/L_BEAR",
#   user = "svc_rsc_hpc_log",
#   password = system("cat /depot/apps/.svc/.ro", intern=TRUE)
#   
# )


## connect to tables
etm <- dplyr::tbl(bearpool, dbplyr::in_schema("SECURE_CUB", "BEAR_PAYROLL_DATA_NEW_20220906"))

loadETMData <- function(lans=c(41000L, 39435L)){
  data <- etm %>%
    select(EMPLOYEENAME, HOURS, DST_ACCT_UNIT, DST_ACCT_UNIT_NM, ACTIVITY, DESCRIPTION, FY, PAYPRD, TR_DATE) %>%
    filter(DST_ACCT_UNIT %in% lans) %>%
    collect()
  
  return(data)
}


# etmdata <-loadETMData()





# Trouble shooting

# getCostInformation <- function(){
#   drv <- RJDBC::JDBC("org.netezza.Driver","/active/taylor_s/people/jwendl/Netezza/nzjdbc3.jar")
#
#   conn <- DBI::dbConnect(drv, "jdbc:netezza://ppledw01:5480/P_DL_LAWSON_ACTIVITY_MANAGEMENT",
#                     user=system("cat ~/.ssh/sch-uname", intern=TRUE),
#                     password=system("cat ~/.ssh/sch-passwd", intern=TRUE))
#   DBI::dbGetQuery(conn, chargeableSQL)
# }

# conn %>% dplyr::tbl("ACACCTCAT")
#
