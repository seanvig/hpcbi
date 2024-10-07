#' postgres
#'
#' @description Values and functions setting up the postgress connection to the
#'   hpc logs
#'   
#' @import RPostgreSQL
#'
#' @noRd


# DB connection ---------------------

## Set up connection
pgdrv <- DBI::dbDriver(drvName = "PostgreSQL")

db <- pool::dbPool(
  pgdrv,
  dbname="p_hpc_registration",
  host="ppldss01.childrens.sea.kids",
  user="svc_rsc_hpc_log",
  password = system("cat ~/.ssh/.svc/.ro", intern=TRUE)
)
onStop(function() {
  pool::poolClose(db)
})

## connect to tables
hpclog <- dplyr::tbl(db, "hpc_log") %>% filter(start_datetm != "1970-01-01")
project <- dplyr::tbl(db, "project")
users <- dplyr::tbl(db, "users")
lan <- dplyr::tbl(db, "lan") %>% filter(lan_validated_yn == "Y")
project_lan <- dplyr::tbl(db, "project_lan") %>% right_join(lan %>% select(lan_code), by="lan_code")
project_user <- dplyr::tbl(db, "project_user")
