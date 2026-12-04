#' sqlite
#'
#' @description Sets up the SQLite database connection using the bundled mock
#'   database for demo deployment.
#'
#' @noRd


# DB connection ---------------------

db <- DBI::dbConnect(RSQLite::SQLite(),
                     system.file("extdata", "mock.db", package = "hpcbi"))
onStop(function() {
  DBI::dbDisconnect(db)
})

## connect to tables
hpclog       <- dplyr::tbl(db, "hpc_log") %>% filter(start_datetm != "1970-01-01")
project      <- dplyr::tbl(db, "project")
users        <- dplyr::tbl(db, "users")
lan          <- dplyr::tbl(db, "lan") %>% filter(lan_validated_yn == "Y")
project_lan  <- dplyr::tbl(db, "project_lan") %>% right_join(lan %>% select(lan_code), by = "lan_code")
project_user <- dplyr::tbl(db, "project_user")
