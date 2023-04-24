#' postgres
#'
#' @description Values and functions setting up the postgress connection to the
#'   hpc logs
#'
#' @noRd


# DB connection ---------------------

## Set up connection
pgdrv <- DBI::dbDriver(drvName = "PostgreSQL")

db <- pool::dbPool(
  pgdrv,
  dbname="p_hpc_registration",
  host="ppldss01",
  user="svc_rsc_hpc_log",
  password = system("cat /depot/apps/.svc/.ro", intern=TRUE)
)
onStop(function() {
  pool::poolClose(db)
})

## connect to tables
hpclog <- dplyr::tbl(db, "hpc_log") %>% filter(start_datetm != "1970-01-01")
project <- dplyr::tbl(db, "project")
users <- dplyr::tbl(db, "users")
project_lan <- dplyr::tbl(db, "project_lan")
project_user <- dplyr::tbl(db, "project_user")
lan <- dplyr::tbl(db, "lan")
