#' gcp 
#'
#' @description Values and functions setting up the GCP connection to the
#'   L_BEAR_SECURE_CUB schema
#'
#' @return The return value, if any, from executing the function.
#'
#' @noRd


## Authenticate
bigrquery::bq_auth(path="/depot/apps/.svc/.RSC_GCP.json")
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

etm <- dplyr::tbl(bearcub,"BEAR_PAYROLL_DATA_NEW_20220906") %>%
  mutate(PAYPRD = as.numeric(PAYPRD)) 


