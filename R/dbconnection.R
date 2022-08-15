
# DB connection ---------------------

# Set up connection
pgdrv <- DBI::dbDriver(drvName = "PostgreSQL")

db <- DBI::dbConnect(
  pgdrv,
  dbname="p_hpc_registration",
  host="ppldss01",
  user="svc_rsc_hpc_log",
  password = system("cat /depot/apps/.svc/.ro", intern=TRUE)
)

## connect to tables
hpclog <- dplyr::tbl(db, "hpc_log")
project <- dplyr::tbl(db, "project")
users <- dplyr::tbl(db, "users")
project_lan <- dplyr::tbl(db, "project_lan")
project_user <- dplyr::tbl(db, "project_user")
lan <- dplyr::tbl(db, "lan")

# pool connection

